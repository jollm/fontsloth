;;; fontsloth-layout-bidi-test.el --- Tests for bidi resolution -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

;; Author: Jo Gay <jo.gay@mailfence.com>
;; Version: 0.22.0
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

;; Expected levels below were generated with GNU FriBidi 1.0.12.

;;; Code:

(require 'ert)
(require 'fontsloth-layout-bidi)

(defun fontsloth-layout-bidi-test--levels (text &optional direction)
  "Return TEXT's resolved bidi levels."
  (append (car (fontsloth-layout-bidi-resolve text direction)) nil))

(ert-deftest fontsloth-layout-bidi-test-levels ()
  "Check core UAX #9 levels against FriBidi goldens."
  (dolist (case '(("abc" 0 0 0)
                  ("אבג" 1 1 1)
                  ("abc אבג" 0 0 0 0 1 1 1)
                  ("אבג abc" 1 1 1 1 2 2 2)
                  ("abc 123" 0 0 0 0 0 0 0)
                  ("אבג 123" 1 1 1 1 2 2 2)
                  ("A(אב)" 0 0 1 1 0)
                  ("אב(A)" 1 1 1 2 1)))
    (pcase-let ((`(,text . ,expected) case))
      (should (equal (fontsloth-layout-bidi-test--levels text)
                     expected)))))

(ert-deftest fontsloth-layout-bidi-test-forced-direction ()
  "Check forced LTR and RTL paragraph directions."
  (should (equal (fontsloth-layout-bidi-test--levels "אבג" 'ltr)
                 '(1 1 1)))
  (should (equal (fontsloth-layout-bidi-test--levels "abc" 'rtl)
                 '(2 2 2))))

(ert-deftest fontsloth-layout-bidi-test-explicit-embeddings ()
  "Check explicit embeddings and overrides against FriBidi goldens."
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string ?a #x202A ?א ?ב #x202C ?b))
                 '(0 0 3 3 3 0)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string ?a #x202B ?א ?ב #x202C ?b))
                 '(0 0 1 1 1 0)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string ?a #x202D ?א ?ב #x202C ?b))
                 '(0 0 2 2 2 0)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string ?a #x202E ?א ?ב #x202C ?b))
                 '(0 0 1 1 1 0))))

(ert-deftest fontsloth-layout-bidi-test-isolates ()
  "Check isolates and first-strong isolate direction."
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string ?a #x2066 ?א ?ב #x2069 ?b))
                 '(0 0 3 3 0 0)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string ?a #x2067 ?א ?ב #x2069 ?b))
                 '(0 0 1 1 0 0)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string ?a #x2068 ?א ?ב #x2069 ?b))
                 '(0 0 1 1 0 0)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string ?a #x2068 ?b ?c #x2069 ?b))
                 '(0 0 2 2 0 0)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string ?a #x202B ?א ?ב #x2067 ?c ?d #x2069 #x202C ?b))
                 '(0 0 1 1 1 4 4 1 1 0))))

(ert-deftest fontsloth-layout-bidi-test-brackets ()
  "Check bracket-pair (N0) resolution against FriBidi goldens."
  (dolist (case '(("(אב)" 1 1 1 1)
                  ("a (אב) b" 0 0 0 1 1 0 0 0)
                  ("אב(a)" 1 1 1 2 1)
                  ("(a)אב" 0 0 0 1 1)
                  ("a(אב)b" 0 0 1 1 0 0)
                  ("[אב]" 1 1 1 1)
                  ("a[אב]b" 0 0 1 1 0 0)
                  ("אב[a]" 1 1 1 2 1)))
    (pcase-let ((`(,text . ,expected) case))
      (should (equal (fontsloth-layout-bidi-test--levels text)
                     expected)))))

(ert-deftest fontsloth-layout-bidi-test-paragraphs ()
  "Resolve each bidi paragraph with its own base direction."
  (should (equal (fontsloth-layout-bidi-test--levels "abc
אבג")
                 '(0 0 0 0 1 1 1)))
  (should (equal (fontsloth-layout-bidi-test--levels "אבג
abc")
                 '(1 1 1 1 0 0 0)))
  (should (equal (fontsloth-layout-bidi-test--levels "abc

אבג")
                 '(0 0 0 0 0 1 1 1))))

(ert-deftest fontsloth-layout-bidi-test-trailing-whitespace ()
  "Reset trailing whitespace to the paragraph level."
  (should (equal (fontsloth-layout-bidi-test--levels "abc  " 'rtl)
                 '(2 2 2 1 1))))

(ert-deftest fontsloth-layout-bidi-test-isolate-levels ()
  "Check isolate initiator and PDI level assignment."
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x5D0 #x2066 #x202A #x2069 #x5D1))
                 '(1 1 2 1 1)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string ?a #x2067 #x202A #x2069 ?b) 'rtl)
                 '(2 2 3 2 2)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x5D0 #x29 #x2066 #x202B #x2069 #x627))
                 '(1 1 1 2 1 1)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x202A #x2066))
                 '(0 0)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x202A #x2066 ?a #x2069 ?a))
                 '(0 2 4 2 2))))

(ert-deftest fontsloth-layout-bidi-test-l1-whitespace ()
  "Reset whitespace before segment separators to the paragraph level."
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x5D0 ?\s ?\t #x5D0) 'ltr)
                 '(1 0 0 1)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string ?a ?\s ?\t ?a) 'rtl)
                 '(2 1 1 2))))

(ert-deftest fontsloth-layout-bidi-test-isolate-base-level ()
  "Auto base direction ignores strong text inside isolates."
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x2066 #x5D0))
                 '(0 3)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x2067 #x5D0))
                 '(0 1)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x2068 #x5D0))
                 '(0 1))))

(ert-deftest fontsloth-layout-bidi-test-pdi-boundaries ()
  "Check unmatched PDIs before text versus at the paragraph end."
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x202B #x2069 #x2b #x2b))
                 '(0 1 1 1)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x202A #x2069))
                 '(0 0)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x202A #x2069 #x31 #x31))
                 '(0 2 2 2)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x202E #x31 #x2069 #x31))
                 '(0 1 1 1))))

(ert-deftest fontsloth-layout-bidi-test-unmatched-isolate-before-text ()
  "Keep an unmatched isolate initiator at its embedding level before text."
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string ?1 #x202B #x2066 ?1))
                 '(0 0 1 2))))

(ert-deftest fontsloth-layout-bidi-test-nsm-after-isolate ()
  "W1 turns NSM after an isolate initiator or PDI into ON."
  (let ((types (vector 'LRI 'NSM 'PDI 'NSM 'AL 'NSM)))
    (fontsloth-layout-bidi--resolve-weak types 'L)
    (should (eq (aref types 1) 'ON))
    (should (eq (aref types 3) 'ON))
    ;; NSM after AL first inherits AL, then W3 changes AL to R.
    (should (eq (aref types 5) 'R))))

(ert-deftest fontsloth-layout-bidi-test-isolate-override-type ()
  "X5a/X5b apply the active override to isolate initiator types."
  (let* ((rtl-lri (cdr (fontsloth-layout-bidi--resolve-explicit
                        (vector 'RLO 'LRI) 0)))
         (rtl-rli (cdr (fontsloth-layout-bidi--resolve-explicit
                        (vector 'RLO 'RLI) 0)))
         (ltr-lri (cdr (fontsloth-layout-bidi--resolve-explicit
                        (vector 'LRO 'LRI) 0)))
         (ltr-rli (cdr (fontsloth-layout-bidi--resolve-explicit
                        (vector 'LRO 'RLI) 0)))
         ;; An isolate starts a neutral-override scope, so a nested isolate
         ;; does not inherit the surrounding override.
         (nested (cdr (fontsloth-layout-bidi--resolve-explicit
                       (vector 'RLO 'LRI 'RLI) 0)))
         (pdi-rtl (cdr (fontsloth-layout-bidi--resolve-explicit
                        (vector 'RLO 'LRI 'PDI) 0)))
         (pdi-ltr (cdr (fontsloth-layout-bidi--resolve-explicit
                        (vector 'LRO 'LRI 'PDI) 0)))
         ;; An unmatched PDI does not match an isolate and is ignored.
         (pdi-unmatched (cdr (fontsloth-layout-bidi--resolve-explicit
                              (vector 'RLO 'PDI) 0))))
    (should (eq (aref rtl-lri 1) 'R))
    (should (eq (aref rtl-rli 1) 'R))
    (should (eq (aref ltr-lri 1) 'L))
    (should (eq (aref ltr-rli 1) 'L))
    (should (eq (aref nested 2) 'RLI))
    (should (eq (aref pdi-rtl 2) 'R))
    (should (eq (aref pdi-ltr 2) 'L))
    (should (eq (aref pdi-unmatched 1) 'PDI))))

(ert-deftest fontsloth-layout-bidi-test-w1-original-isolate-type ()
  "W1 recognises overridden isolate controls from their original types."
  (let ((types (vector 'L 'NSM))
        (original (vector 'LRI 'NSM)))
    (fontsloth-layout-bidi--resolve-weak types 'L original)
    (should (eq (aref types 1) 'ON))))

(ert-deftest fontsloth-layout-bidi-test-fsi-scope ()
  "X5c scans only the matching PDI and skips nested isolates."
  (should (null (fontsloth-layout-bidi--fsi-direction
                 (vector 'FSI 'PDI 'R) 0)))
  (should (eq (fontsloth-layout-bidi--fsi-direction
               (vector 'FSI 'LRI 'R 'PDI 'L 'PDI) 0)
              'ltr))
  (should (eq (fontsloth-layout-bidi--fsi-direction
               (vector 'FSI 'R 'PDI 'L) 0)
              'rtl))
  (should (null (fontsloth-layout-bidi--fsi-direction
                 (vector 'FSI 'LRI 'R 'PDI 'PDI) 0))))

(ert-deftest fontsloth-layout-bidi-test-unmatched-isolate-eos ()
  "X10 uses the paragraph level for an unmatched isolate initiator's eos."
  (let* ((chars (vector #x2066 ?a))
         (levels (vector 0 1))
         (run (vector 0))
         (matching (fontsloth-layout-bidi--matching-pdis chars))
         (boundaries (fontsloth-layout-bidi--run-boundaries
                      levels chars run 0 matching)))
    (should (eq (car boundaries) 'L))
    (should (eq (cdr boundaries) 'L))))

(ert-deftest fontsloth-layout-bidi-test-overflow-embedding ()
  "X2/X7 track overflow embeddings instead of popping the stack."
  (let* ((types (vconcat (make-vector 63 'LRE)
                         (vector 'PDF 'LRE)))
         (levels (car (fontsloth-layout-bidi--resolve-explicit types 0))))
    (should (= 65 (length levels)))
    (should (= 122 (aref levels 61)))
    (should (= 124 (aref levels 62)))
    ;; The 63rd LRE overflows; PDF consumes the overflow embedding rather
    ;; than popping the valid level-124 embedding.
    (should (= 124 (aref levels 63)))
    (should (= 124 (aref levels 64)))))

(ert-deftest fontsloth-layout-bidi-test-bracket-overflow-empty ()
  "BD16 reports no bracket pairs after a stack overflow."
  (let* ((chars (vconcat (string ?\( ?a ?\))
                         (make-vector 64 ?\( )))
         (types (make-vector (length chars) 'ON))
         (levels (make-vector (length chars) 0)))
    (aset types 1 'L)
    (fontsloth-layout-bidi--resolve-brackets chars types levels 'L)
    ;; The complete pair before the overflow must not be applied.
    (should (eq (aref types 0) 'ON))
    (should (eq (aref types 2) 'ON))))

(ert-deftest fontsloth-layout-bidi-test-paragraph-bases ()
  "Return one paragraph base level per character when requested."
  (let ((result (fontsloth-layout-bidi-resolve "a
א" nil nil t)))
    (should (equal (nth 2 result) [0 0 1]))))

(ert-deftest fontsloth-layout-bidi-test-unmatched-isolate-implicit-level ()
  "Unmatched isolate initiators keep their explicit level through I1/I2."
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x202B ?a #x2066 ?a))
                 '(0 2 1 2))))

;;; Compensating-heuristic regression tests.
;;
;; These document behaviors that are not direct one-line TR9 rules but
;; preserve the intended X5/X6a/X10/L1 outcomes for edge cases.

(ert-deftest fontsloth-layout-bidi-test-heuristic-unmatched-isolate-trailing ()
  "An unmatched trailing isolate initiator falls back to the base level."
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x202B #x2066))
                 '(0 0))))

(ert-deftest fontsloth-layout-bidi-test-heuristic-empty-isolate ()
  "An empty isolate resets to base only when no meaningful text follows."
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x202A #x2066 #x2069))
                 '(0 0 0)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x202A #x2066 #x2069 ?a))
                 '(0 2 2 2))))

(ert-deftest fontsloth-layout-bidi-test-heuristic-unmatched-pdi ()
  "An unmatched PDI uses the embedding level before text and base at line end."
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x202B #x2069 #x2b #x2b))
                 '(0 1 1 1)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x202A #x2069))
                 '(0 0))))

(ert-deftest fontsloth-layout-bidi-test-heuristic-pdi-override ()
  "Only a matched PDI receives the surrounding override type."
  (let* ((matched (cdr (fontsloth-layout-bidi--resolve-explicit
                        (vector 'RLO 'LRI 'PDI) 0)))
         (unmatched (cdr (fontsloth-layout-bidi--resolve-explicit
                          (vector 'RLO 'PDI) 0))))
    (should (eq (aref matched 2) 'R))
    (should (eq (aref unmatched 1) 'PDI))))

(ert-deftest fontsloth-layout-bidi-test-heuristic-l1-before-isolate ()
  "L1 resets whitespace before an isolate only when no text follows."
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x202A ?\s #x2066 ?a))
                 '(0 2 2 4)))
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string #x202A ?\s #x2066))
                 '(0 0 0))))

(ert-deftest fontsloth-layout-bidi-test-heuristic-pdf-level ()
  "PDF is assigned the level of the preceding resolved character."
  (should (equal (fontsloth-layout-bidi-test--levels
                  (string ?a #x202B ?b #x202C ?c))
                 '(0 0 2 2 0))))

(defconst fontsloth-layout-bidi-test--isolate-matrix
  '((R ES RLE (ltr (1 1 nil 0)) (auto (1 1 nil 0)) (rtl (1 1 nil 1)))
    (R ES LRE (ltr (1 0 nil 0)) (auto (1 0 nil 0)) (rtl (1 1 nil 1)))
    (R ON RLE (ltr (1 1 nil 0)) (auto (1 1 nil 0)) (rtl (1 1 nil 1)))
    (R ON LRE (ltr (1 0 nil 0)) (auto (1 0 nil 0)) (rtl (1 1 nil 1)))
    (L ES RLE (ltr (0 0 nil 0)) (auto (0 0 nil 0)) (rtl (2 1 nil 1)))
    (L ES LRE (ltr (0 0 nil 0)) (auto (0 0 nil 0)) (rtl (2 2 nil 1)))
    (L ON RLE (ltr (0 0 nil 0)) (auto (0 0 nil 0)) (rtl (2 1 nil 1)))
    (L ON LRE (ltr (0 0 nil 0)) (auto (0 0 nil 0)) (rtl (2 2 nil 1)))
    (AN ES RLE (ltr (2 1 nil 0)) (auto (2 1 nil 0)) (rtl (2 1 nil 1)))
    (AN ES LRE (ltr (2 0 nil 0)) (auto (2 0 nil 0)) (rtl (2 1 nil 1)))
    (AN ON RLE (ltr (2 1 nil 0)) (auto (2 1 nil 0)) (rtl (2 1 nil 1)))
    (AN ON LRE (ltr (2 0 nil 0)) (auto (2 0 nil 0)) (rtl (2 1 nil 1))))
  "Expected levels for the isolate-control-after-embedding matrix.")

(ert-deftest fontsloth-layout-bidi-test-isolate-matrix ()
  "TR9-derived matrix for unmatched isolate initiators and PDIs after embeddings."
  (let ((chars '((R . #x5D0) (L . ?a) (AN . #x661)
                 (ES . ?+) (ON . ?!)
                 (RLE . #x202B) (LRE . #x202A)))
        (controls '((LRI . #x2066) (PDI . #x2069))))
    (dolist (entry fontsloth-layout-bidi-test--isolate-matrix)
      (let* ((prefix (nth 0 entry))
             (separator (nth 1 entry))
             (embedding (nth 2 entry)))
        (dolist (control controls)
          (let ((text (concat (string (alist-get prefix chars))
                              (string (alist-get separator chars))
                              (string (alist-get embedding chars))
                              (string (cdr control)))))
            (dolist (case (nthcdr 3 entry))
              ;; BidiTest has explicit LTR/RTL rows for this matrix; auto is
              ;; covered by the conformance harness separately.
              (unless (eq (car case) 'auto)
                (let* ((direction (car case))
                       (expected (cadr case))
                       (actual (fontsloth-layout-bidi-test--levels
                                text direction)))
                  (should (cl-loop for e in expected for a in actual
                                   always (or (null e) (= e a)))))))))))))

(provide 'fontsloth-layout-bidi-test)

;;; fontsloth-layout-bidi-test.el ends here
