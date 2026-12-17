;;; generate-indic-tables.el --- Generate Indic category tables -*- lexical-binding: t -*-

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

;; Regenerate fontsloth-shape-tables.el from the Unicode Character Database:
;;   FONTSLOTH_UCD_DIR=/path/to/ucd emacs --batch -L . -l scripts/generate-indic-tables.el
;;
;; The directory must hold IndicSyllabicCategory.txt and
;; IndicPositionalCategory.txt.  It defaults to /usr/share/unicode, the
;; location the Guix `ucd' package installs to (often a versioned subdirectory
;; such as .../share/ucd).
;;
;; The generated file holds code point ranges rather than the UCD files
;; themselves, because fontsloth is pure elisp with no runtime data
;; dependencies.  Run this only when the Unicode data or the range layout
;; changes, and include the regenerated file in the same commit.

;;; Code:

(require 'cl-lib)

(defconst generate-indic-tables--ucd-directory
  (or (getenv "FONTSLOTH_UCD_DIR") "/usr/share/unicode")
  "Directory holding the Unicode Character Database files.")

(defconst generate-indic-tables--output-file
  (expand-file-name "fontsloth-shape-tables.el"
                    (file-name-directory (directory-file-name
                                          (file-name-directory
                                           load-file-name))))
  "File this script writes, resolved next to the repository root.")

(defun generate-indic-tables--read (file field)
  "Return (LOW HIGH VALUE) triples read from FILE's FIELD.
Comment text after `#' is ignored, as are blank lines."
  (let (triples)
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (while (not (eobp))
        (let* ((line (car (split-string (buffer-substring
                                         (line-beginning-position)
                                         (line-end-position))
                                        "#")))
               (fields (and (string-match-p ";" line)
                            (mapcar #'string-trim (split-string line ";")))))
          (when (and fields (nth field fields))
            (let* ((range (nth 0 fields))
                   (value (nth field fields))
                   (bounds (mapcar (lambda (part) (string-to-number part 16))
                                   (split-string range "\\.\\."))))
              (push (list (car bounds) (car (last bounds)) value) triples))))
        (forward-line 1)))
    (nreverse triples)))

(defun generate-indic-tables--ranges (triples)
  "Return TRIPLES sorted by code point, adjacent equal values merged.
The UCD files group entries by category, so the ranges have to be sorted
before neighbours can be merged."
  (let (ranges)
    (dolist (triple (sort (copy-sequence triples)
                          (lambda (a b) (< (car a) (car b)))))
      (let ((low (nth 0 triple))
            (high (nth 1 triple))
            (value (nth 2 triple)))
        (if (and ranges
                 (= low (1+ (nth 1 (car ranges))))
                 (equal value (nth 2 (car ranges))))
            (setf (nth 1 (car ranges)) high)
          (push (list low high value) ranges))))
    (nreverse ranges)))

(defun generate-indic-tables--insert-ranges (ranges)
  "Insert RANGES as (LOW HIGH VALUE) lines at point."
  (dolist (range ranges)
    (insert (format "    (#x%04X #x%04X %s)\n"
                    (nth 0 range) (nth 1 range) (nth 2 range)))))

(defun generate-indic-tables--insert-const (name ranger docstring)
  "Insert a defconst NAME built from RANGER with DOCSTRING."
  (insert (format "(defconst %s\n  '(" name))
  (insert ";; LOW HIGH CATEGORY, in ascending code point order.\n")
  (generate-indic-tables--insert-ranges ranger)
  ;; Keep the closing paren on the last range line (package-lint hygiene).
  (when ranger (delete-char -1))
  (insert (format ")\n  \"%s\")\n\n" docstring)))

(defun generate-indic-tables--write ()
  "Write the tables to `generate-indic-tables--output-file'."
  (let* ((directory generate-indic-tables--ucd-directory)
         (syllabic (generate-indic-tables--ranges
                    (generate-indic-tables--read
                     (expand-file-name "IndicSyllabicCategory.txt" directory)
                     1)))
         (positional (generate-indic-tables--ranges
                      (generate-indic-tables--read
                       (expand-file-name "IndicPositionalCategory.txt" directory)
                       1))))
    (with-temp-file generate-indic-tables--output-file
      (insert ";;; fontsloth-shape-tables.el --- Indic category tables -*- lexical-binding: t -*-\n\n")
      (insert ";; This file is NOT part of GNU Emacs.\n\n")
      (insert ";; This program is free software: you can redistribute it and/or modify it\n")
      (insert ";; under the terms of the GNU General Public License as published by the Free\n")
      (insert ";; Software Foundation, either version 3 of the License, or (at your option)\n")
      (insert ";; any later version.\n;;\n")
      (insert ";; This program is distributed in the hope that it will be useful, but WITHOUT\n")
      (insert ";; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or\n")
      (insert ";; FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for\n")
      (insert ";; more details.\n;;\n")
      (insert ";; You should have received a copy of the GNU General Public License along with\n")
      (insert ";; this program.  If not, see <http://www.gnu.org/licenses/>.\n\n")
      (insert ";;; Commentary:\n\n")
      (insert ";; Generated from the Unicode Character Database by\n")
      (insert ";; scripts/generate-indic-tables.el.  Do not edit by hand.\n\n")
      (insert ";;; Code:\n\n")
      (generate-indic-tables--insert-const
       "fontsloth-shape-indic-syllabic-categories" syllabic
       "Indic_Syllabic_Category code point ranges.
The shaper uses these to tell a stacker (Virama, Invisible_Stacker) from
a killer or a reordering consonant without matching character names.")
      (generate-indic-tables--insert-const
       "fontsloth-shape-indic-positional-categories" positional
       "Indic_Positional_Category code point ranges.
A category whose name contains Left renders before its base, which is
what the shaper reorders.")
      (insert "(provide 'fontsloth-shape-tables)\n")
      (insert ";;; fontsloth-shape-tables.el ends here\n"))
    (message "wrote %s: %d syllabic, %d positional ranges"
             generate-indic-tables--output-file (length syllabic)
             (length positional))))

(generate-indic-tables--write)

(provide 'generate-indic-tables)
;;; generate-indic-tables.el ends here
