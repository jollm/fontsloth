;;; fontsloth-layout-bidi.el --- Core Unicode bidi level resolution -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

;; Author: Jo Gay <jo.gay@mailfence.com>
;; Version: 0.23.0
;; Homepage: https://github.com/jollm/fontsloth
;; Keywords: data, font, ttf, otf, parsing

;; This program is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the Free
;; Software Foundation, either version 3 of the License, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for
;; more details.

;; You should have received a copy of the GNU General Public License along with
;; this program. If not, see <https://www.gnu.org/licenses/>.

;; This file is NOT part of GNU Emacs.

;;; Commentary:

;; Core UAX #9 level resolution for fontsloth-layout.  This implements
;; paragraph splitting, explicit embeddings and isolates, isolating run
;; sequences, weak types, bracket-pair resolution, neutral resolution,
;; implicit levels, and paragraph-level trailing-whitespace handling.

;;; Code:

(require 'cl-lib)

(defun fontsloth-layout-bidi--class (character)
  "Return CHARACTER's bidi class, defaulting to L."
  (or (get-char-code-property character 'bidi-class) 'L))

(defun fontsloth-layout-bidi--strong-type (type)
  "Return the strong direction represented by TYPE, or nil."
  (pcase type
    ('L 'L)
    ((or 'R 'AL 'EN 'AN) 'R)
    (_ nil)))

(defun fontsloth-layout-bidi--base-level (chars direction)
  "Return the paragraph base level for CHARS and DIRECTION.
Auto direction skips characters inside isolate initiator/PDI pairs."
  (pcase direction
    ('ltr 0)
    ('rtl 1)
    (_ (catch 'done
         (let ((depth 0))
           (dotimes (i (length chars))
             (let ((type (fontsloth-layout-bidi--class (aref chars i))))
               (cond ((memq type '(LRI RLI FSI))
                      (setq depth (1+ depth)))
                     ((eq type 'PDI)
                      (when (> depth 0) (setq depth (1- depth))))
                     ((= depth 0)
                      (cond ((memq type '(R AL)) (throw 'done 1))
                            ((eq type 'L) (throw 'done 0))))))))
         0))))

(defun fontsloth-layout-bidi--next-even-level (level)
  "Return the next greater even level after LEVEL."
  (if (zerop (logand level 1)) (+ level 2) (1+ level)))

(defun fontsloth-layout-bidi--next-odd-level (level)
  "Return the next greater odd level after LEVEL."
  (if (zerop (logand level 1)) (1+ level) (+ level 2)))

(defun fontsloth-layout-bidi--followed-by-text-p (types start)
  "Return non-nil when TYPES has meaningful text after START."
  (cl-block done
    (cl-loop for j from start below (length types)
             for type = (aref types j) do
             (cond ((memq type '(S B))
                    (cl-return-from done nil))
                   ((not (memq type '(BN LRE RLE LRO RLO PDF
                                        LRI RLI FSI PDI WS)))
                    (cl-return-from done t))))
    nil))

(defun fontsloth-layout-bidi--chars-followed-by-text-p (chars start)
  "Return non-nil when CHARS has meaningful text after START."
  (cl-block done
    (cl-loop for j from start below (length chars)
             for class = (fontsloth-layout-bidi--class (aref chars j)) do
             (cond ((memq class '(S B))
                    (cl-return-from done nil))
                   ((not (memq class '(BN LRE RLE LRO RLO PDF
                                        LRI RLI FSI PDI WS)))
                    (cl-return-from done t))))
    nil))

(defun fontsloth-layout-bidi--fsi-direction (types start)
  "Return `rtl' or `ltr' for the FSI at START in TYPES.
Scan only to the matching PDI, if any, and skip nested isolates."
  (cl-block done
    (let ((depth 0))
      (cl-loop for i from (1+ start) below (length types)
               for type = (aref types i) do
               (cond ((memq type '(LRI RLI FSI))
                      (setq depth (1+ depth)))
                     ((eq type 'PDI)
                      (if (> depth 0)
                          (setq depth (1- depth))
                        (cl-return-from done nil)))
                     ((= depth 0)
                      (cond ((memq type '(R AL))
                             (cl-return-from done 'rtl))
                            ((eq type 'L)
                             (cl-return-from done 'ltr)))))))
    nil))

(defun fontsloth-layout-bidi--resolve-explicit (types base-level)
  "Resolve explicit embeddings and isolates in TYPES.
Return (LEVELS . TYPES) with BASE-LEVEL as the paragraph level."
  (let* ((n (length types))
         (levels (make-vector n base-level))
         (original-types (copy-sequence types))
         (types (copy-sequence types))
         (stack (list (list base-level nil nil)))
         (overflow-isolate-count 0)
         (overflow-embedding-count 0)
         (valid-isolate-count 0))
    (dotimes (i n)
      (let ((type (aref types i)))
        (pcase type
          ((or 'LRE 'RLE 'LRO 'RLO)
           (let* ((current (car (car stack)))
                  (new (if (memq type '(LRE LRO))
                           (fontsloth-layout-bidi--next-even-level current)
                         (fontsloth-layout-bidi--next-odd-level current)))
                  (valid (and (<= new 125)
                              (zerop overflow-isolate-count)
                              (zerop overflow-embedding-count))))
             (aset levels i current)
             (cond
              (valid
               (push (list new (cond ((eq type 'LRO) 'L)
                                     ((eq type 'RLO) 'R)
                                     (t nil))
                           nil)
                     stack))
              ((zerop overflow-isolate-count)
               (setq overflow-embedding-count
                     (1+ overflow-embedding-count))))))
          ((or 'LRI 'RLI 'FSI)
           (let* ((current (car (car stack)))
                  (override (nth 1 (car stack)))
                  (rtl? (if (eq type 'FSI)
                            (eq (fontsloth-layout-bidi--fsi-direction
                                 original-types i)
                                'rtl)
                          (eq type 'RLI)))
                  (new (if rtl?
                           (fontsloth-layout-bidi--next-odd-level current)
                         (fontsloth-layout-bidi--next-even-level current)))
                  (valid (and (<= new 125)
                              (zerop overflow-isolate-count)
                              (zerop overflow-embedding-count))))
             (aset levels i current)
             (when override
               (aset types i override))
             (cond
              (valid
               (push (list new nil t) stack)
               (setq valid-isolate-count (1+ valid-isolate-count)))
              (t
               (setq overflow-isolate-count
                     (1+ overflow-isolate-count))))))
          ('PDI
           (let ((overflow-match (> overflow-isolate-count 0))
                 (valid-match (> valid-isolate-count 0)))
             (cond
              (overflow-match
               (setq overflow-isolate-count
                     (1- overflow-isolate-count)))
              (valid-match
               (setq overflow-embedding-count 0)
               (while (and stack (not (nth 2 (car stack))))
                 (pop stack))
               (when stack (pop stack))
               (setq valid-isolate-count
                     (1- valid-isolate-count))))
             (aset levels i
                   (if (or overflow-match valid-match
                           (and (> i 0)
                                (memq (aref original-types (1- i))
                                      '(LRE RLE LRO RLO))))
                       (car (car stack))
                     (if (fontsloth-layout-bidi--followed-by-text-p
                          original-types (1+ i))
                         (car (car stack))
                       base-level)))
             (let ((override (nth 1 (car stack))))
               (when (and override (or overflow-match valid-match))
                 (aset types i override)))))
          ('PDF
           (aset levels i (car (car stack)))
           (cond
            ((> overflow-isolate-count 0))
            ((> overflow-embedding-count 0)
             (setq overflow-embedding-count
                   (1- overflow-embedding-count)))
            ((and (> (length stack) 1)
                  (not (nth 2 (car stack))))
             (pop stack))))
          (_
           (aset levels i (car (car stack)))
           (let ((override (nth 1 (car stack))))
             (when override
               (aset types i override)))))))
    (let ((stack nil)
          (matching (make-vector n nil)))
      (dotimes (i n)
        (let ((type (aref original-types i)))
          (cond ((memq type '(LRI RLI FSI))
                 (push i stack))
                ((eq type 'PDI)
                 (when stack
                   (aset matching (pop stack) i))))))
      (dotimes (i n)
        (when (and (memq (aref original-types i) '(LRI RLI FSI))
                   (null (aref matching i)))
          (let ((previous (and (> i 0) (aref original-types (1- i)))))
            (unless (or (memq previous '(LRE RLE LRO RLO))
                        (fontsloth-layout-bidi--followed-by-text-p
                         original-types (1+ i)))
              (aset levels i base-level)))))
      (dotimes (i n)
        (when (and (memq (aref original-types i) '(LRI RLI FSI))
                   (aref matching i))
          (let* ((close (aref matching i))
                 (meaningful
                  (cl-loop for j from (1+ i) below close
                           for type = (aref original-types j)
                           when (not (memq type
                                           '(BN LRE RLE LRO RLO PDF
                                                LRI RLI FSI PDI S B WS)))
                           return t)))
            (when (and (not meaningful)
                       (not (fontsloth-layout-bidi--followed-by-text-p
                             original-types (1+ close))))
              (aset levels i base-level)
              (aset levels close base-level))))))
    (cons levels types)))

(defun fontsloth-layout-bidi--resolve-weak (types sos &optional original-types)
  "Resolve weak bidi types in TYPES using SOS.
ORIGINAL-TYPES, when given, is used to recognise isolate controls whose
types were changed by X5a/X5b or X6a."
  (let ((n (length types))
        (original (or original-types types))
        (last-strong sos))
    ;; W1: nonspacing marks inherit the previous type, except after isolate
    ;; initiators or PDI, where they become Other Neutral.
    (dotimes (i n)
      (when (eq (aref types i) 'NSM)
        (aset types i
              (if (zerop i)
                  sos
                (if (memq (aref original (1- i)) '(LRI RLI FSI PDI))
                    'ON
                  (aref types (1- i)))))))
    ;; W2: EN after an Arabic letter becomes AN.
    (dotimes (i n)
      (let ((type (aref types i)))
        (cond ((memq type '(L R AL))
               (setq last-strong type))
              ((and (eq type 'EN) (eq last-strong 'AL))
               (aset types i 'AN)))))
    ;; W3: AL becomes R.
    (dotimes (i n)
      (when (eq (aref types i) 'AL)
        (aset types i 'R)))
    ;; W4: separators between same-direction numbers.
    (let ((i 1))
      (while (< i (1- n))
        (let ((type (aref types i))
              (previous (aref types (1- i)))
              (next (aref types (1+ i))))
          (cond ((and (eq type 'ES) (eq previous 'EN) (eq next 'EN))
                 (aset types i 'EN))
                ((and (eq type 'CS) (eq previous 'EN) (eq next 'EN))
                 (aset types i 'EN))
                ((and (eq type 'CS) (eq previous 'AN) (eq next 'AN))
                 (aset types i 'AN))))
        (setq i (1+ i))))
    ;; W5: ET adjacent to EN becomes EN.
    (let ((i 0))
      (while (< i n)
        (if (eq (aref types i) 'ET)
            (let ((j i))
              (while (and (< j n) (eq (aref types j) 'ET))
                (setq j (1+ j)))
              (when (or (and (> i 0) (eq (aref types (1- i)) 'EN))
                        (and (< j n) (eq (aref types j) 'EN)))
                (cl-loop for k from i below j do (aset types k 'EN)))
              (setq i j))
          (setq i (1+ i)))))
    ;; W6: remaining separators become ON.
    (dotimes (i n)
      (when (memq (aref types i) '(ES ET CS))
        (aset types i 'ON)))
    ;; W7: EN after L becomes L.
    (setq last-strong sos)
    (dotimes (i n)
      (let ((type (aref types i)))
        (cond ((memq type '(L R))
               (setq last-strong type))
              ((and (eq type 'EN) (eq last-strong 'L))
               (aset types i 'L)))))))

(defun fontsloth-layout-bidi--bracket-type (character)
  "Return CHARACTER's bracket type, `o' or `c', if any."
  (let ((type (get-char-code-property character 'bracket-type)))
    (when (memq type '(o c)) type)))

(defun fontsloth-layout-bidi--bracket-close-matches-p (expected character)
  "Return non-nil when CHARACTER closes a bracket expecting EXPECTED.
U+232A/U+3009 and U+2329/U+3008 are canonically equivalent bracket pairs."
  (or (= expected character)
      (and (memq expected '(#x232A #x3009))
           (memq character '(#x232A #x3009)))))

(defun fontsloth-layout-bidi--resolve-brackets (chars types levels sos)
  "Resolve bracket pairs in CHARS and TYPES using LEVELS and SOS.
Pairs are processed from the outermost opening bracket inward."
  (let ((stack nil)
        (pairs nil)
        (overflow nil))
    (dotimes (i (length chars))
      (when (eq (aref types i) 'ON)
        (let ((character (aref chars i))
              (bracket-type (fontsloth-layout-bidi--bracket-type
                             (aref chars i))))
          (pcase bracket-type
            ('o
             (unless overflow
               (let ((paired (get-char-code-property character 'paired-bracket)))
                 (if (>= (length stack) 63)
                     (progn
                       (setq overflow t)
                       (setq stack nil))
                   (when paired
                     (push (cons i paired) stack))))))
            ('c
             (let ((entry (cl-find-if
                           (lambda (candidate)
                             (fontsloth-layout-bidi--bracket-close-matches-p
                              (cdr candidate) character))
                           stack)))
               (when entry
                 ;; Discard any unmatched opens above the matching entry.
                 (setq stack (cdr (memq entry stack)))
                 (push (cons (car entry) i) pairs))))))))
    (unless overflow
      (dolist (pair (sort pairs (lambda (a b) (< (car a) (car b)))))
        (let* ((open-index (car pair))
             (close-index (cdr pair))
             (level (aref levels open-index))
             (embedding (if (zerop (logand level 1)) 'L 'R))
             (inside-l nil)
             (inside-r nil)
             (before nil)
             (resolved nil))
        (when (= level (aref levels close-index))
          (cl-loop for k from (1+ open-index) below close-index
                   for type = (aref types k) do
                   (cond ((eq type 'L) (setq inside-l t))
                         ((memq type '(R EN AN)) (setq inside-r t))))
          (setq before
                (cl-loop for k from (1- open-index) downto 0
                         for type = (fontsloth-layout-bidi--strong-type
                                     (aref types k))
                         when type return type
                         finally return sos))
          (setq resolved
                (cond ((eq embedding 'L)
                       (cond (inside-l 'L)
                             (inside-r (if (eq before 'R) 'R 'L))))
                      ((eq embedding 'R)
                       (cond (inside-r 'R)
                             (inside-l (if (eq before 'L) 'L 'R))))))
            (when resolved
              (aset types open-index resolved)
              (aset types close-index resolved))))))))

(defun fontsloth-layout-bidi--resolve-nsm-after-brackets (chars types sos)
  "Reapply W1 inheritance to NSM characters in CHARS and TYPES using SOS."
  (dotimes (i (length types))
    (when (eq (fontsloth-layout-bidi--class (aref chars i)) 'NSM)
      (aset types i
            (if (zerop i)
                sos
              (let ((previous-class
                     (fontsloth-layout-bidi--class (aref chars (1- i)))))
                (if (memq previous-class '(LRI RLI FSI PDI))
                    'ON
                  (aref types (1- i)))))))))

(defun fontsloth-layout-bidi--resolve-neutrals (types sos eos embedding-level)
  "Resolve neutral bidi types in TYPES using SOS, EOS and EMBEDDING-LEVEL."
  (let ((n (length types))
        (i 0))
    (while (< i n)
      (if (memq (aref types i) '(B S WS ON LRI RLI FSI PDI))
          (let ((j i))
            (while (and (< j n)
                        (memq (aref types j)
                              '(B S WS ON LRI RLI FSI PDI)))
              (setq j (1+ j)))
            (let* ((before (if (> i 0)
                               (fontsloth-layout-bidi--strong-type
                                (aref types (1- i)))
                             sos))
                   (after (if (< j n)
                              (fontsloth-layout-bidi--strong-type
                               (aref types j))
                            eos))
                   (resolved (if (and before after (eq before after))
                                 before
                               (if (zerop (logand embedding-level 1)) 'L 'R))))
              (cl-loop for k from i below j do
                       (aset types k resolved)))
            (setq i j))
        (setq i (1+ i))))))

(defun fontsloth-layout-bidi--resolve-implicit
    (types levels &optional original-types matching)
  "Resolve implicit levels in LEVELS using TYPES.
ORIGINAL-TYPES and MATCHING identify unmatched isolate initiators, whose
levels are fixed by X5a/X5c instead of being adjusted by I1/I2."
  (let ((original (or original-types types)))
    (dotimes (i (length levels))
      (let ((kind (aref original i)))
        (unless (and (memq kind '(LRI RLI FSI))
                     matching
                     (null (aref matching i)))
          (let ((type (aref types i))
                (level (aref levels i)))
            (if (zerop (logand level 1))
                (cond ((eq type 'R) (aset levels i (1+ level)))
                      ((memq type '(EN AN)) (aset levels i (+ level 2))))
              (when (memq type '(L EN AN))
                (aset levels i (1+ level))))))))))

(defun fontsloth-layout-bidi--removed-class-p (class)
  "Return non-nil when CLASS is removed by rule X9."
  (memq class '(BN LRE RLE LRO RLO PDF)))

(defun fontsloth-layout-bidi--level-runs (levels chars)
  "Return X9-filtered runs of LEVELS from CHARS as index vectors."
  (let ((runs nil)
        (current nil)
        (current-level nil))
    (dotimes (i (length levels))
      (unless (fontsloth-layout-bidi--removed-class-p
               (fontsloth-layout-bidi--class (aref chars i)))
        (let ((level (aref levels i)))
          (if (and current (= level current-level))
              (push i current)
            (when current
              (push (vconcat (nreverse current)) runs))
            (setq current (list i)
                  current-level level)))))
    (when current
      (push (vconcat (nreverse current)) runs))
    (nreverse runs)))

(defun fontsloth-layout-bidi--boundary-level (levels chars index step base-level)
  "Return the nearest non-removed LEVELS entry around CHARS at INDEX.
Move by STEP and fall back to BASE-LEVEL."
  (let ((i index)
        (n (length levels)))
    (while (and (>= i 0) (< i n)
                (fontsloth-layout-bidi--removed-class-p
                 (fontsloth-layout-bidi--class (aref chars i))))
      (setq i (+ i step)))
    (if (and (>= i 0) (< i n))
        (aref levels i)
      base-level)))

(defun fontsloth-layout-bidi--run-boundaries
    (levels chars run base-level &optional matching)
  "Return (SOS . EOS) directions for RUN in LEVELS, CHARS and BASE-LEVEL.
MATCHING is the isolate-initiator to PDI map from `--matching-pdis'."
  (let* ((first (aref run 0))
         (last (aref run (1- (length run))))
         (matching (or matching (fontsloth-layout-bidi--matching-pdis chars)))
         (run-level (aref levels first))
         (previous-level (fontsloth-layout-bidi--boundary-level
                          levels chars (1- first) -1 base-level))
         (next-level (fontsloth-layout-bidi--boundary-level
                      levels chars (1+ last) 1 base-level))
         (sos-level (max run-level previous-level))
         (eos-level
          (if (and (memq (fontsloth-layout-bidi--class (aref chars last))
                         '(LRI RLI FSI))
                   (null (aref matching last)))
              base-level
            (max run-level next-level))))
    (cons (if (zerop (logand sos-level 1)) 'L 'R)
          (if (zerop (logand eos-level 1)) 'L 'R))))

(defun fontsloth-layout-bidi--matching-pdis (chars)
  "Return a vector mapping CHARS isolate initiators to matching PDI indices."
  (let ((matching (make-vector (length chars) nil))
        (stack nil))
    (dotimes (i (length chars))
      (let ((type (fontsloth-layout-bidi--class (aref chars i))))
        (cond ((memq type '(LRI RLI FSI))
               (push i stack))
              ((eq type 'PDI)
               (when stack
                 (let ((open (pop stack)))
                   (aset matching open i)))))))
    matching))

(defun fontsloth-layout-bidi--isolating-run-sequences (chars levels)
  "Return isolating run sequences for CHARS and LEVELS.
Each sequence is a vector of character indices."
  (let* ((runs (fontsloth-layout-bidi--level-runs levels chars))
         (matching (fontsloth-layout-bidi--matching-pdis chars))
         (run-by-start (make-hash-table :test 'eql))
         (used (make-hash-table :test 'eql))
         (sequences nil))
    (dolist (run runs)
      (puthash (aref run 0) run run-by-start))
    (dolist (run runs)
      (unless (gethash (aref run 0) used)
        (let ((sequence nil)
              (current run))
          (while current
            (puthash (aref current 0) t used)
            (setq sequence (append sequence (append current nil)))
            (let* ((last-index (aref current (1- (length current))))
                   (next-start (aref matching last-index)))
              (setq current
                    (and next-start
                         (not (gethash next-start used))
                         (gethash next-start run-by-start)))))
        (push (vconcat sequence) sequences))))
    (nreverse sequences)))

(defun fontsloth-layout-bidi--resolve-single
    (text &optional direction no-l1)
  "Resolve TEXT as a single B-free paragraph using DIRECTION.
Return (LEVELS . BASE-LEVEL).  When NO-L1 is non-nil, leave L1 line
adjustments to the caller."
  (let* ((chars (vconcat text))
         (original-types (vconcat
                          (cl-loop for character across chars
                                   collect (fontsloth-layout-bidi--class
                                            character))))
         (types (copy-sequence original-types))
         (base-level (fontsloth-layout-bidi--base-level chars direction))
         (matching (fontsloth-layout-bidi--matching-pdis chars))
         (explicit (fontsloth-layout-bidi--resolve-explicit
                    types base-level))
         (levels (car explicit))
         (types (cdr explicit)))
    (dolist (run (fontsloth-layout-bidi--isolating-run-sequences
                  chars levels))
      (let* ((run-level (aref levels (aref run 0)))
             (boundaries (fontsloth-layout-bidi--run-boundaries
                          levels chars run base-level matching))
             (run-sos (car boundaries))
             (run-eos (cdr boundaries))
             (run-types (vconcat
                         (cl-loop for index across run
                                  collect (aref types index))))
             (run-original-types (vconcat
                                  (cl-loop for index across run
                                           collect (aref original-types index))))
             (run-chars (vconcat
                         (cl-loop for index across run
                                  collect (aref chars index))))
             (run-levels (make-vector (length run) run-level)))
        (fontsloth-layout-bidi--resolve-weak
         run-types run-sos run-original-types)
        (fontsloth-layout-bidi--resolve-brackets
         run-chars run-types run-levels run-sos)
        (fontsloth-layout-bidi--resolve-nsm-after-brackets
         run-chars run-types run-sos)
        (fontsloth-layout-bidi--resolve-neutrals
         run-types run-sos run-eos run-level)
        (cl-loop for position from 0 below (length run)
                 for index = (aref run position) do
                 (aset types index (aref run-types position))
                 (aset levels index (aref run-levels position)))))
    (fontsloth-layout-bidi--resolve-implicit
     types levels original-types matching)
    ;; PDF is a formatting character.  Give it the level of the preceding
    ;; resolved character, matching the visual run it terminates.
    (dotimes (i (length levels))
      (when (and (eq (aref types i) 'PDF) (> i 0))
        (aset levels i (aref levels (1- i)))))
    (unless no-l1
      (fontsloth-layout-bidi--resolve-l1 chars levels base-level)
      (fontsloth-layout-bidi--resolve-trailing-whitespace
       chars levels base-level))
    (cons levels base-level)))

(defun fontsloth-layout-bidi--resolve-l1 (chars levels base-level)
  "Reset separators and preceding whitespace in CHARS and LEVELS to BASE-LEVEL."
  (dotimes (i (length levels))
    (let ((class (fontsloth-layout-bidi--class (aref chars i))))
      (when (memq class '(B S LRI RLI FSI))
        (when (memq class '(B S))
          (aset levels i base-level))
        (when (or (memq class '(B S))
                  (not (fontsloth-layout-bidi--chars-followed-by-text-p
                        chars (1+ i))))
          (let ((j (1- i)))
            (while (>= j 0)
              (let ((previous (fontsloth-layout-bidi--class (aref chars j))))
                (cond ((fontsloth-layout-bidi--removed-class-p previous)
                       (setq j (1- j)))
                      ((memq previous '(WS LRI RLI FSI PDI))
                       (aset levels j base-level)
                       (setq j (1- j)))
                      (t (setq j -1)))))))))))

(defun fontsloth-layout-bidi--resolve-trailing-whitespace
    (chars levels base-level)
  "Reset trailing CHARS whitespace in LEVELS to BASE-LEVEL."
  (let ((index (1- (length levels))))
    (while (>= index 0)
      (let ((class (fontsloth-layout-bidi--class (aref chars index))))
        (cond ((fontsloth-layout-bidi--removed-class-p class)
               (setq index (1- index)))
              ((memq class '(WS B S LRI RLI FSI PDI))
               (aset levels index base-level)
               (setq index (1- index)))
              (t (setq index -1)))))))

(defun fontsloth-layout-bidi-resolve
    (text &optional direction no-l1 with-bases)
  "Return (LEVELS . BASE-LEVEL) for TEXT and DIRECTION.
Each paragraph separated by a bidi paragraph separator is resolved
independently.  DIRECTION is `ltr', `rtl', or nil/`auto'.  When NO-L1 is
non-nil, leave L1 line adjustments to the caller.  When WITH-BASES is
non-nil, return (LEVELS BASE-LEVEL BASES), where BASES maps every
character to its paragraph embedding level."
  (let ((chars (vconcat text))
        (start 0)
        (levels nil)
        (bases nil)
        (first-base nil))
    (cl-flet ((append-part (result)
                (let ((base (cdr result)))
                  (unless first-base (setq first-base base))
                  (setq levels (append levels (append (car result) nil)))
                  (setq bases (append bases (make-list (length (car result))
                                                       base))))))
      (dotimes (i (length chars))
        (when (eq (fontsloth-layout-bidi--class (aref chars i)) 'B)
          (let* ((part (substring text start i))
                 (result (fontsloth-layout-bidi--resolve-single
                          part direction no-l1))
                 (base (cdr result)))
            (unless first-base (setq first-base base))
            (setq levels (append levels (append (car result) nil)))
            (setq bases (append bases (make-list (length (car result)) base)))
            (setq levels (append levels (list base)))
            (setq bases (append bases (list base)))
            (setq start (1+ i)))))
      (append-part (fontsloth-layout-bidi--resolve-single
                    (substring text start) direction no-l1)))
    (if with-bases
        (list (vconcat levels) (or first-base 0) (vconcat bases))
      (cons (vconcat levels) (or first-base 0)))))

(defun fontsloth-layout-bidi-reorder (levels)
  "Return the visual order of non-nil LEVELS as a list of indices.
LEVELS may contain nil for characters removed by rule X9."
  (let* ((indices (cl-loop for index from 0 below (length levels)
                           when (aref levels index) collect index))
         (valid-levels (vconcat
                        (cl-loop for index in indices
                                 collect (aref levels index)))))
    (if (null indices)
        nil
      (let* ((n (length indices))
             (max-level (cl-loop for level across valid-levels maximize level))
             (lowest-odd
              (cl-loop for level across valid-levels
                       when (and (> level 0) (cl-oddp level))
                       minimize level)))
        (if (or (null lowest-odd) (= max-level 0))
            indices
          (let ((order (number-sequence 0 (1- n))))
            (cl-loop for level from max-level downto lowest-odd do
                     (let ((i 0))
                       (while (< i n)
                         (if (>= (aref valid-levels (nth i order)) level)
                             (let ((j i))
                               (while (and (< j n)
                                           (>= (aref valid-levels
                                                       (nth j order))
                                               level))
                                 (setq j (1+ j)))
                               (setq order
                                     (append (cl-subseq order 0 i)
                                             (reverse (cl-subseq order i j))
                                             (cl-subseq order j)))
                               (setq i j))
                           (setq i (1+ i))))))
            (mapcar (lambda (position) (nth position indices)) order)))))))

(provide 'fontsloth-layout-bidi)
;;; fontsloth-layout-bidi.el ends here
