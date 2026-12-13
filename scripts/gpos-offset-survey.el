;;; gpos-offset-survey.el --- Audit GPOS offsets and advances -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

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

;;; Commentary:

;; Compare the GPOS offsets and advances fontsloth produces for every
;; shaping golden case with hb-shape.  The committed goldens compare only
;; glyph ids and clusters, so a positioning regression is invisible there;
;; this survey is the audit that catches it.
;;
;; Run it from the repository root:
;;
;;   emacs --batch -L . -l scripts/gpos-offset-survey.el
;;   maak gpos-survey
;;
;; Requires the HarfBuzz `hb-shape' tool on PATH.
;;
;; Optional environment variables:
;;
;;   FONTSLOTH_SURVEY_STRICT=1
;;     Exit non-zero when any case differs.  Without it the survey only
;;     reports, which is useful while a known gap is being worked on.
;;   FONTSLOTH_SURVEY_FILTER=REGEXP
;;     Only check cases whose label or font matches REGEXP.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'fontsloth)
(require 'fontsloth-shape)
(require 'fontsloth-test-util)

(defvar fontsloth-shape-hb-test--goldens nil
  "Recorded hb-shape cases, loaded from the committed golden file.")

(defconst fontsloth-gpos-survey--golden-file
  (expand-file-name
   "test/data/shaping-golden.el"
   (file-name-directory (locate-library "fontsloth-test-util")))
  "Committed shaping goldens, relative to the repository root.")

(defun fontsloth-gpos-survey--hb-rows (path text direction features)
  "Return hb-shape's JSON rows for TEXT in PATH, or nil.
DIRECTION and FEATURES are hb-shape options or nil.  A failed run or an
empty result yields nil so the caller can skip the case."
  (with-temp-buffer
    (let* ((args (append (list "--no-glyph-names" "--output-format=json")
                         (when direction
                           (list (format "--direction=%s" direction)))
                         (when features
                           (list (format "--features=%s" features)))
                         (list path text)))
           (status (apply #'call-process "hb-shape" nil t nil args)))
      (when (and (eq status 0) (> (buffer-size) 0))
        (goto-char (point-min))
        (condition-case nil
            (json-parse-string (buffer-string)
                               :object-type 'alist :array-type 'list)
          (error nil))))))

(defun fontsloth-gpos-survey--row-less-p (a b)
  "Order (GLYPH-ID DX DY) rows by glyph id and then offset."
  (or (< (car a) (car b))
      (and (= (car a) (car b))
           (or (< (cadr a) (cadr b))
               (and (= (cadr a) (cadr b))
                    (< (caddr a) (caddr b)))))))

(defun fontsloth-gpos-survey--advance-less-p (a b)
  "Order (GLYPH-ID . ADVANCE) rows by glyph id and then advance."
  (or (< (car a) (car b))
      (and (= (car a) (car b))
           (< (cdr a) (cdr b)))))

(defun fontsloth-gpos-survey--ours (font data text feature-tags)
  "Return (OFFSETS . ADVANCES) fontsloth produces for TEXT.
OFFSETS are (GLYPH-ID DX DY) rows with a non-zero offset.  ADVANCES are
(GLYPH-ID . ADVANCE) rows for every glyph, including the font advance."
  (let ((glyphs (fontsloth-shape-glyphs font text nil nil feature-tags)))
    (cons
     (cl-loop for glyph in glyphs
              when (or (/= 0 (fontsloth-shape-glyph-x-offset glyph))
                       (/= 0 (fontsloth-shape-glyph-y-offset glyph)))
              collect (list (fontsloth-shape-glyph-glyph-id glyph)
                            (fontsloth-shape-glyph-x-offset glyph)
                            (fontsloth-shape-glyph-y-offset glyph)))
     (cl-loop for glyph in glyphs
              collect (cons (fontsloth-shape-glyph-glyph-id glyph)
                            (+ (or (fontsloth-otf-glyph-hor-advance
                                    (fontsloth-shape-glyph-glyph-id glyph)
                                    data)
                                   0)
                               (fontsloth-shape-glyph-x-advance glyph)))))))

(defun fontsloth-gpos-survey--hb (path text direction features)
  "Return (OFFSETS . ADVANCES) hb-shape produces for TEXT, or nil.
Rows are normalized the same way as `fontsloth-gpos-survey--ours'."
  (when-let* ((rows (fontsloth-gpos-survey--hb-rows
                     path text direction features)))
    (cons
     (cl-loop for row in rows
              when (or (/= 0 (alist-get 'dx row))
                       (/= 0 (alist-get 'dy row)))
              collect (list (alist-get 'g row)
                            (alist-get 'dx row)
                            (alist-get 'dy row)))
     (cl-loop for row in rows
              collect (cons (alist-get 'g row)
                            (alist-get 'ax row))))))

(defun fontsloth-gpos-survey--matched-p (golden filter)
  "Return non-nil when GOLDEN's label or font matches FILTER.
FILTER is a regexp and matching ignores case."
  (or (null filter)
      (let ((case-fold-search t))
        (or (string-match-p filter (or (plist-get golden :label) ""))
            (string-match-p filter (or (plist-get golden :font) ""))))))

(defun fontsloth-gpos-survey--main ()
  "Survey each golden case and report offset/advance mismatches."
  (unless (executable-find "hb-shape")
    (error "hb-shape is required on PATH"))
  (unless (file-exists-p fontsloth-gpos-survey--golden-file)
    (error "Missing %s" fontsloth-gpos-survey--golden-file))
  (load fontsloth-gpos-survey--golden-file nil t)
  (let ((filter (let ((value (getenv "FONTSLOTH_SURVEY_FILTER")))
                  (and value (not (string-empty-p value)) value)))
        (fonts (make-hash-table :test 'equal))
        (checked 0)
        (skipped 0)
        (offset-cases 0)
        (offset-mismatches 0)
        (advance-mismatches 0))
    (dolist (golden fontsloth-shape-hb-test--goldens)
      (when (fontsloth-gpos-survey--matched-p golden filter)
        (let* ((font-name (plist-get golden :font))
               (path (fontsloth-test--fixture-font font-name))
               (text (plist-get golden :text))
               (label (plist-get golden :label)))
          (if (not (file-exists-p path))
              (progn
                (cl-incf skipped)
                (princ (format "SKIP    %-32s %-42s missing font\n"
                               label font-name)))
            (let* ((entry (or (gethash path fonts)
                              (puthash path
                                       (let ((font (fontsloth-load-font
                                                    path :cache 'bypass)))
                                         (cons font (fontsloth--font-data font)))
                                       fonts)))
                   (font (car entry))
                   (data (cdr entry))
                   (ours (fontsloth-gpos-survey--ours
                          font data text (plist-get golden :feature-tags)))
                   (hb (fontsloth-gpos-survey--hb
                        path text
                        (plist-get golden :hb-direction)
                        (plist-get golden :hb-features))))
              (if (null hb)
                  (progn
                    (cl-incf skipped)
                    (princ (format
                            "SKIP    %-32s %-42s no hb-shape rows\n"
                            label font-name)))
                (cl-incf checked)
                (let* ((ours-offsets (car ours))
                       (hb-offsets (car hb))
                       (ours-advances (cdr ours))
                       (hb-advances (cdr hb))
                       (offsets-differ
                        (not (equal
                              (cl-stable-sort (copy-sequence ours-offsets)
                                              #'fontsloth-gpos-survey--row-less-p)
                              (cl-stable-sort (copy-sequence hb-offsets)
                                              #'fontsloth-gpos-survey--row-less-p))))
                       (advances-differ
                        (not (equal
                              (cl-stable-sort (copy-sequence ours-advances)
                                              #'fontsloth-gpos-survey--advance-less-p)
                              (cl-stable-sort (copy-sequence hb-advances)
                                              #'fontsloth-gpos-survey--advance-less-p)))))
                  (when (or ours-offsets hb-offsets)
                    (cl-incf offset-cases))
                  (when offsets-differ
                    (cl-incf offset-mismatches)
                    (princ (format "OFFSET  %-32s %-42s ours=%S hb=%S\n"
                                   label font-name ours-offsets hb-offsets)))
                  (when advances-differ
                    (cl-incf advance-mismatches)
                    (princ (format "ADVANCE %-32s %-42s ours=%S hb=%S\n"
                                   label font-name ours-advances hb-advances))))))))))
    (princ (format
            "Surveyed %d cases (%d skipped), %d with offsets: %d offset mismatch%s, %d advance mismatch%s.\n"
            checked skipped offset-cases
            offset-mismatches (if (= 1 offset-mismatches) "" "es")
            advance-mismatches (if (= 1 advance-mismatches) "" "es")))
    (when (and (getenv "FONTSLOTH_SURVEY_STRICT")
               (> (+ offset-mismatches advance-mismatches) 0))
      (kill-emacs 1))))

(fontsloth-gpos-survey--main)
;;; gpos-offset-survey.el ends here
