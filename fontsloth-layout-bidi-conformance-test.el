;;; fontsloth-layout-bidi-conformance-test.el --- UAX #9 conformance -*- lexical-binding: t -*-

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

;; Runs a checked-in subset of the Unicode BidiCharacterTest.txt file
;; against `fontsloth-layout-bidi-resolve'.  The full Unicode files are
;; intentionally not committed.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)

(require 'fontsloth-layout-bidi)

(defvar fontsloth-layout-bidi-conformance-test--data-dir
  (expand-file-name
   "test/bidi"
   (file-name-directory (or load-file-name buffer-file-name)))
  "Directory containing checked-in bidi conformance fragments.")

(defconst fontsloth-layout-bidi-conformance-test--class-chars
  '(("L" . ?a)
    ("R" . ?א)
    ("AL" . ?ا)
    ("EN" . ?1)
    ("ES" . ?+)
    ("ET" . ?#)
    ("AN" . ?١)
    ("CS" . ?,)
    ("NSM" . ?́)
    ("BN" . ?­)
    ("B" . ? )
    ("S" . ?	)
    ("WS" . ?\s)
    ("ON" . ?!)
    ("LRE" . ?‪)
    ("RLE" . ?‫)
    ("LRO" . ?‭)
    ("RLO" . ?‮)
    ("PDF" . ?‬)
    ("LRI" . ?⁦)
    ("RLI" . ?⁧)
    ("FSI" . ?⁨)
    ("PDI" . ?⁩))
  "Representative characters for BidiTest class names.")

(defun fontsloth-layout-bidi-conformance-test--cases (file)
  "Return non-comment records from FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let (cases)
      (while (not (eobp))
        (let ((line (buffer-substring-no-properties
                     (line-beginning-position) (line-end-position))))
          (unless (or (string-empty-p (string-trim line))
                      (string-prefix-p "#" (string-trim line)))
            (push line cases)))
        (forward-line 1))
      (nreverse cases))))

(defun fontsloth-layout-bidi-conformance-test--direction (field)
  "Return a direction symbol for FIELD."
  (pcase (string-to-number field)
    (0 'ltr)
    (1 'rtl)
    (_ nil)))

(defun fontsloth-layout-bidi-conformance-test--codepoints (field)
  "Return a string from hexadecimal codepoints in FIELD."
  (apply #'string
         (mapcar (lambda (value) (string-to-number value 16))
                 (split-string field "[ \t]+" t))))

(defun fontsloth-layout-bidi-conformance-test--levels (field)
  "Return LEVELS from FIELD, preserving x as nil."
  (mapcar (lambda (value)
            (unless (string= value "x") (string-to-number value)))
          (split-string field "[ \t]+" t)))

(defun fontsloth-layout-bidi-conformance-test--reorder (field)
  "Return reorder indices from FIELD."
  (mapcar #'string-to-number (split-string field "[ \t]+" t)))

(defun fontsloth-layout-bidi-conformance-test--level-mask (expected actual)
  "Return ACTUAL levels with nil wherever EXPECTED is nil."
  (vconcat (cl-loop for expected-level in expected
                    for actual-level in actual
                    collect (and expected-level actual-level))))

(defun fontsloth-layout-bidi-conformance-test--class-char (name)
  "Return the representative character for class NAME."
  (or (cdr (assoc name fontsloth-layout-bidi-conformance-test--class-chars))
      (error "Unknown BidiTest class %s" name)))

(defun fontsloth-layout-bidi-conformance-test--classes->string (field)
  "Return a string for class names in FIELD."
  (apply #'string
         (mapcar #'fontsloth-layout-bidi-conformance-test--class-char
                 (split-string field "[ \t]+" t))))

(defun fontsloth-layout-bidi-conformance-test--bidi-test-cases (file)
  "Return parsed BidiTest cases from FILE."
  (let ((levels nil)
        (order nil)
        (cases nil))
    (dolist (line (fontsloth-layout-bidi-conformance-test--cases file))
      (cond
       ((string-prefix-p "@Levels:" line)
        (setq levels (fontsloth-layout-bidi-conformance-test--levels
                      (substring line (length "@Levels:")))))
       ((string-prefix-p "@Reorder:" line)
        (setq order (fontsloth-layout-bidi-conformance-test--reorder
                     (substring line (length "@Reorder:")))))
       ((string-prefix-p "@" line) nil)
       (t
        (let* ((fields (mapcar #'string-trim (split-string line ";")))
               (text (fontsloth-layout-bidi-conformance-test--classes->string
                      (nth 0 fields)))
               (bits (string-to-number (nth 1 fields) 16)))
          (dolist (direction '((1 . nil) (2 . ltr) (4 . rtl)))
            (when (/= 0 (logand bits (car direction)))
              (push (list :line line :text text
                          :direction (cdr direction)
                          :levels levels :order order)
                    cases)))))))
    (nreverse cases)))

(ert-deftest fontsloth-layout-bidi-conformance-test-character ()
  "Check the checked-in BidiCharacterTest subset."
  (let ((file (expand-file-name
               "BidiCharacterTest-subset.txt"
               fontsloth-layout-bidi-conformance-test--data-dir)))
    (skip-unless (file-exists-p file))
    (dolist (line (fontsloth-layout-bidi-conformance-test--cases file))
      (let* ((fields (mapcar #'string-trim (split-string line ";")))
             (text (fontsloth-layout-bidi-conformance-test--codepoints
                    (nth 0 fields)))
             (direction (fontsloth-layout-bidi-conformance-test--direction
                         (nth 1 fields)))
             (expected-base (string-to-number (nth 2 fields)))
             (expected-levels (fontsloth-layout-bidi-conformance-test--levels
                               (nth 3 fields)))
             (expected-order (fontsloth-layout-bidi-conformance-test--reorder
                              (nth 4 fields)))
             (result (fontsloth-layout-bidi-resolve text direction))
             (actual-levels (append (car result) nil))
             (actual-base (cdr result))
             (masked-levels (fontsloth-layout-bidi-conformance-test--level-mask
                             expected-levels actual-levels)))
        (unless (= actual-base expected-base)
          (ert-fail (format "Base level mismatch for %S: expected %s, got %s"
                            line expected-base actual-base)))
        (cl-loop for expected in expected-levels
                 for actual in actual-levels
                 for index from 0
                 when expected do
                 (unless (= expected actual)
                   (ert-fail
                    (format "Level mismatch at %s for %S: expected %s, got %s"
                            index line expected actual))))
        (should (equal (fontsloth-layout-bidi-reorder masked-levels)
                       expected-order))))))

(ert-deftest fontsloth-layout-bidi-conformance-test-bidi-test ()
  "Check the checked-in BidiTest subset."
  (let ((file (expand-file-name
               "BidiTest-subset.txt"
               fontsloth-layout-bidi-conformance-test--data-dir)))
    (skip-unless (file-exists-p file))
    (dolist (case (fontsloth-layout-bidi-conformance-test--bidi-test-cases
                   file))
      (let* ((line (plist-get case :line))
             (expected-levels (plist-get case :levels))
             (expected-order (plist-get case :order))
             (result (fontsloth-layout-bidi-resolve
                      (plist-get case :text)
                      (plist-get case :direction)))
             (actual-levels (append (car result) nil))
             (masked-levels (fontsloth-layout-bidi-conformance-test--level-mask
                             expected-levels actual-levels)))
        (cl-loop for expected in expected-levels
                 for actual in actual-levels
                 for index from 0
                 when expected do
                 (unless (= expected actual)
                   (ert-fail
                    (format "Level mismatch at %s for %S: expected %s, got %s"
                            index line expected actual))))
        (when expected-order
          (should (equal (fontsloth-layout-bidi-reorder masked-levels)
                         expected-order)))))))

(provide 'fontsloth-layout-bidi-conformance-test)
;;; fontsloth-layout-bidi-conformance-test.el ends here
