;;; fontsloth-shape.el --- Basic OpenType shaping -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

;; Author: Jo Gay <jo.gay@mailfence.com>
;; Version: 0.22.0
;; Homepage: https://github.com/jollm/fontsloth
;; Keywords: data, font, ttf, otf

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

;; A small first-pass shaper.  It currently applies GSUB type-4 ligature
;; substitutions from the selected liga/rlig lookups.  It intentionally does
;; not yet handle contextual substitutions, Arabic joining, marks, or
;; positioning.

;;; Code:

(require 'cl-lib)

(require 'fontsloth)
(require 'fontsloth-otf-typo)

(cl-defstruct (fontsloth-shape-glyph
               (:constructor fontsloth-shape-glyph-create)
               (:copier nil))
  "One shaped glyph."
  (glyph-id 0 :type 'fixed)
  (cluster 0 :type 'fixed
           :documentation "Logical index of the first source character.")
  (ligature? nil :type 'boolean))

(defun fontsloth-shape--coverage-index (coverage glyph-id)
  "Return COVERAGE's index for GLYPH-ID, or nil."
  (fontsloth-otf-typo-gpos-get-coverage-index coverage glyph-id))

(defun fontsloth-shape--match-ligature (glyphs index ligature)
  "Return the matching LIGATURE for GLYPHS at INDEX, or nil."
  (let ((components (alist-get 'component-glyph-ids ligature))
        (j (1+ index)))
    (cl-loop for component across components
             for position from j
             for glyph = (nth position glyphs)
             when (or (null glyph)
                      (/= component (fontsloth-shape-glyph-glyph-id glyph)))
             return nil
             finally return ligature)))

(defun fontsloth-shape--apply-subtable (glyphs index subtable)
  "Try to match one SUBTABLE at INDEX in GLYPHS.
Return (LIGATURE-GLYPH-ID . COMPONENT-COUNT) or nil."
  (let ((coverage (alist-get 'coverage subtable))
        (current (nth index glyphs)))
    (when current
      (let* ((glyph-id (fontsloth-shape-glyph-glyph-id current))
             (coverage-index
              (fontsloth-shape--coverage-index coverage glyph-id))
             (sets (alist-get 'ligature-sets subtable)))
        (when (and coverage-index
                   (< coverage-index (length sets)))
          (let ((set (aref sets coverage-index)))
            (cl-loop for ligature across (alist-get 'ligatures set)
                     for match = (fontsloth-shape--match-ligature
                                  glyphs index ligature)
                     when match
                     return (cons (alist-get 'ligature-glyph ligature)
                                  (alist-get 'component-count ligature))
                     finally return nil)))))))

(defun fontsloth-shape-apply-ligature-lookup (glyphs lookup)
  "Apply GSUB LOOKUP to GLYPHS and return the shaped glyph list."
  (if (or (null glyphs) (/= 4 (alist-get 'lookup-type lookup)))
      glyphs
    (let ((subtables (alist-get 'subtables lookup))
          (result nil)
          (index 0)
          (length (length glyphs)))
      (while (< index length)
        (let ((match nil))
          (cl-loop for subtable across subtables
                   while (null match) do
                   (setq match (fontsloth-shape--apply-subtable
                                glyphs index subtable)))
          (if match
              (let* ((first (nth index glyphs))
                     (count (cdr match))
                     (glyph (fontsloth-shape-glyph-create
                             :glyph-id (car match)
                             :cluster (fontsloth-shape-glyph-cluster first)
                             :ligature? t)))
                (push glyph result)
                (setq index (+ index count)))
            (push (nth index glyphs) result)
            (setq index (1+ index)))))
      (nreverse result))))

(defun fontsloth-shape-apply-lookups (glyphs lookups)
  "Apply GSUB LOOKUPS in order to GLYPHS."
  (let ((result glyphs))
    (dolist (lookup lookups result)
      (setq result (fontsloth-shape-apply-ligature-lookup result lookup)))))

(defun fontsloth-shape-glyphs (font text &optional script lang)
  "Return shape glyphs for TEXT using FONT's type-4 ligature lookups.
SCRIPT and LANG select the GSUB language system."
  (let* ((data (fontsloth--font-data font))
         (glyphs
          (cl-loop for character across text
                   for cluster from 0
                   for glyph-id = (or (fontsloth-font-glyph-id font character) 0)
                   collect (fontsloth-shape-glyph-create
                            :glyph-id glyph-id :cluster cluster)))
         (lookups (fontsloth-otf-typo-gsub-ligature-lookups
                   script lang data)))
    (fontsloth-shape-apply-lookups glyphs lookups)))

(provide 'fontsloth-shape)
;;; fontsloth-shape.el ends here
