;;; fontsloth-layout.el --- Elisp otf/ttf layout organizer -*- lexical-binding: t -*-

;; Copyright (C) 2021 Jo Gay <jo.gay@mailfence.com>

;; Author: Jo Gay <jo.gay@mailfence.com>
;; Version: 0.23.0
;; Homepage: https://github.com/jollm/fontsloth
;; Keywords: data, font, bindat, ttf, otf, parsing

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

;; GNU Emacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; GNU Emacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Part of fontsloth: the slowest font renderer in the world written in pure
;; elisp.  inspired by fontdue

;; fontsloth-layout (this file): glyph layout helpers

;; To use this module by itself, load and enable it as follows:
;;   (use-package fontsloth-layout)
;;

;;; Code:

(require 'cl-lib)
(cl-float-limits)

(require 'fontsloth)
(require 'fontsloth-layout-bidi)
(require 'fontsloth-layout-linebreak)
(require 'fontsloth-shape)

(defconst fontsloth-layout-subpixel-phases 8
  "Number of subpixel phases per pixel for a glyph raster config.
Positions are rounded to whole pixels and the remainder is recorded in
the config, so a glyph is cached once per (glyph, px, phase) instead of
once per distinct fractional position.  Eight phases are a compromise
between cache size and preserving ligature joins.  Skia uses four.")

(defun fontsloth-layout--quantize-phase (value)
  "Return VALUE's position within a pixel quantized to a raster phase."
  (let ((phase (/ (round (* (mod value 1.0)
                            fontsloth-layout-subpixel-phases))
                  (float fontsloth-layout-subpixel-phases))))
    (if (= phase 1.0) 0.0 phase)))

(cl-defstruct (fontsloth-layout-glyph-raster-config
               (:constructor fontsloth-layout-glyph-raster-config-create)
               (:copier nil))
  "This is a key for indexing a rastered glyph."
  (glyph-id 0 :type 'fixed)
  (px 12.0 :type 'number)
  (font-identity "" :type 'string)
  (phase-x 0.0 :type 'number
           :documentation "Horizontal subpixel phase, in pixels in [0, 1).
Set by a layout with `subpixel-positions?' enabled and used when the
glyph is rasterized, so callers draw the mask at the integer position.")
  (phase-y 0.0 :type 'number
           :documentation "Vertical subpixel phase, in pixels in [0, 1)."))

(defun fontsloth-layout-glyph-rasterize (font position)
  "Rasterize POSITION's glyph with FONT, honoring its subpixel phase.
POSITION is a `fontsloth-layout-glyph-position'.  Its raster config
carries the phase a subpixel layout rounded out of the draw position.
The returned `fontsloth-metrics+pixmap' is drawn at the position's X and
Y."
  (let ((config (fontsloth-layout-glyph-position-key position)))
    (fontsloth-font-rasterize
     font
     (fontsloth-layout-glyph-raster-config-glyph-id config)
     (fontsloth-layout-glyph-raster-config-px config)
     nil
     (fontsloth-layout-glyph-raster-config-phase-x config)
     (fontsloth-layout-glyph-raster-config-phase-y config))))

(cl-defstruct (fontsloth-layout-glyph-position
               (:constructor fontsloth-layout-glyph-position-create)
               (:copier nil))
  "Describe a position in a text layout."
  (key nil :type 'fontsloth-layout-glyph-raster-config)
  (parent nil :type 'character
          :documentation
          "First source character of this glyph's cluster.")
  (x nil :type 'number)
  (y nil :type 'number)
  (width nil :type 'fixed)
  (height nil :type 'fixed)
  (char-data nil :type 'fontsloth-layout-linebreak-char-data)
  (font-index 0 :type 'fixed)
  (logical-index 0 :type 'fixed
                 :documentation
                 "Index of the first source character of this glyph's cluster.")
  (bidi-level 0 :type 'fixed
               :documentation
               "Resolved bidi embedding level for this glyph.")
  (bidi-base-level 0 :type 'fixed
                    :documentation
                    "Paragraph embedding level for this glyph.")
  (advance 0.0 :type 'number
           :documentation
           "Advance width from the selected font, excluding kerning.")
  (x-offset 0.0 :type 'number
             :documentation
             "Glyph origin offset, including bearing and kerning.")
  (user-data nil))

(cl-defstruct (fontsloth-layout-text-style
               (:constructor fontsloth-layout-text-style-create)
               (:copier nil))
  "Describe text to layout."
  (text nil :type 'string)
  (px 12.0 :type 'number)
  (font-index 0 :type 'fixed)
  (fallback-font-indices nil :type 'list
                         :documentation
                         "Ordered fallback font indices used per character.")
  (placeholder-character nil :type 'character
                          :documentation
                          "Character used for missing glyphs, or nil to omit.")
  (bidi-direction 'auto :type 'symbol
                  :documentation
                  "Paragraph direction: auto, ltr, or rtl.")
  (user-data nil)
  (horizontal-kern? t :type 'boolean)
  (feature-tags nil :type 'list
                :documentation
                "Alist of OpenType feature tags to enable or disable.
Each element is (TAG . VALUE), where TAG is a feature tag such as
\"liga\".  A value of t or a positive integer enables the feature, the
integer selecting an alternate.  Nil or 0 disables it.  Tags without an
entry keep their default state.  The alist configures both GSUB and
GPOS, so an entry such as (\"cpsp\" . t) opts into that GPOS feature."))

(cl-defstruct (fontsloth-layout-line-metrics
               (:constructor fontsloth-layout-line-metrics-create)
               (:copier nil))
  "Describe metrics for a layout line."
  (padding 0.0 :type 'number)
  (ascent 0.0 :type 'number)
  (x-start 0.0 :type 'number)
  (new-line-size 0.0 :type 'number)
  (end-index 0 :type 'fixed))

(cl-defstruct (fontsloth-layout-settings
               (:constructor fontsloth-layout-settings-create)
               (:copier nil))
  "Describe the layout settings."
  (x 0.0 :type 'number)
  (y 0.0 :type 'number)
  (max-width nil :type 'fixed)
  (max-height nil :type 'fixed)
  (horizontal-align 'left)
  (vertical-align 'top)
  (wrap-style 'word)
  (wrap-hard-breaks t :type 'boolean)
  (subpixel-positions? nil :type 'boolean
                       :documentation
                       "Keep glyph positions fractional instead of snapping them.
When non-nil, advances and glyph origins stay on their true fractional
device positions, so a renderer that supports subpixel placement can
preserve overlaps such as ligature joins.  The default rounds each glyph
to the pixel grid."))

(cl-defstruct (fontsloth-layout
               (:constructor fontsloth-layout-create)
               (:copier nil))
  "Describe the layout."
  (flip nil :type 'boolean)
  (x 0.0 :type 'number)
  (y 0.0 :type 'number)
  (wrap-mask nil :type 'fontsloth-layout-linebreak-data)
  (max-width 0.0 :type 'number)
  (max-height 0.0 :type 'number)
  (vertical-align 0.0  :type 'number)
  (horizontal-align 0.0 :type 'number)
  (bidi-base-level 0 :type 'fixed)
  (horizontal-align-directional? nil :type 'boolean)
  (output nil :type 'vector)
  (glyphs nil :type 'vector)
  (line-metrics nil :type 'list)
  (linebreaker (fontsloth-layout-linebreak-er-create)
               :type 'fontsloth-layout-linebreak-er)
  (linebreak-prev fontsloth-layout-linebreak-none
                  :type 'fontsloth-layout-linebreak-data)
  (linebreak-pos 0.0 :type 'number)
  (linebreak-idx 0 :type 'fixed)
  (current-pos 0.0 :type 'number)
  (current-ascent 0.0 :type 'number)
  (current-new-line 0.0 :type 'number)
  (current-px 0.0 :type 'number)
  (start-pos 0.0 :type 'number)
  (subpixel-positions? nil :type 'boolean)
  (height 0.0 :type 'number))

(defun fontsloth-layout-reset (layout settings)
  "Reset LAYOUT with SETTINGS."
  (setf (fontsloth-layout-x layout)
        (fontsloth-layout-settings-x settings)
        (fontsloth-layout-y layout)
        (fontsloth-layout-settings-y settings)
        (fontsloth-layout-wrap-mask layout)
        (fontsloth-layout-linebreak-data-from-mask
         (eq (fontsloth-layout-settings-wrap-style settings) 'word)
         (fontsloth-layout-settings-wrap-hard-breaks settings)
         (fontsloth-layout-settings-max-width settings))
        (fontsloth-layout-max-width layout)
        (or (fontsloth-layout-settings-max-width settings)
            cl-most-positive-float)
        (fontsloth-layout-max-height layout)
        (or (fontsloth-layout-settings-max-height settings)
            cl-most-positive-float)
        (fontsloth-layout-vertical-align layout)
        (if (fontsloth-layout-settings-max-height settings)
            (cl-case (fontsloth-layout-settings-vertical-align settings)
              (top 0.0)
              (middle 0.5)
              (bottom 1.0))
          0.0)
        (fontsloth-layout-horizontal-align layout)
        (if (fontsloth-layout-settings-max-width settings)
            (cl-case (fontsloth-layout-settings-horizontal-align settings)
              ((left start) 0.0)
              (center 0.5)
              ((right end) 1.0))
          0.0)
        (fontsloth-layout-horizontal-align-directional? layout)
        (memq (fontsloth-layout-settings-horizontal-align settings)
              '(start end))
        (fontsloth-layout-bidi-base-level layout) 0
        (fontsloth-layout-subpixel-positions? layout)
        (fontsloth-layout-settings-subpixel-positions? settings))
  (fontsloth-layout-clear layout))

(defun fontsloth-layout-clear (layout)
  "Clear LAYOUT."
  (setf (fontsloth-layout-glyphs layout) nil
        (fontsloth-layout-output layout) nil
        (fontsloth-layout-line-metrics layout)
        `(,(fontsloth-layout-line-metrics-create))
        (fontsloth-layout-linebreak-prev layout)
        fontsloth-layout-linebreak-none
        (fontsloth-layout-linebreak-pos layout) 0.0
        (fontsloth-layout-linebreak-idx layout) 0
        (fontsloth-layout-current-pos layout) 0.0
        (fontsloth-layout-current-ascent layout) 0.0
        (fontsloth-layout-current-new-line layout) 0.0
        (fontsloth-layout-current-px layout) 0.0
        (fontsloth-layout-start-pos layout) 0.0
        (fontsloth-layout-height layout) 0.0
        (fontsloth-layout-bidi-base-level layout) 0)
  (fontsloth-layout-linebreak-er-reset
   (fontsloth-layout-linebreaker layout)))

(defsubst fontsloth-layout-current-height (layout)
  "Calculate the current height of LAYOUT."
  (if-let* ((line (car (fontsloth-layout-line-metrics layout))))
      (+ (fontsloth-layout-height layout)
         (fontsloth-layout-line-metrics-new-line-size line))
    0.0))

(defsubst fontsloth-layout-lines (layout)
  "Return the number of lines in LAYOUT."
  (length (fontsloth-layout-line-metrics layout)))

(defun fontsloth-layout--font-at (fonts index)
  "Return the font at INDEX in FONTS, or signal an error."
  (unless (and (integerp index) (<= 0 index) (< index (length fonts)))
    (error "Font index %s is out of range" index))
  (elt fonts index))

(defun fontsloth-layout--resolve-character (fonts font-indices character)
  "Return (FONT-INDEX GLYPH-ID FONT) for CHARACTER, or nil.
FONT-INDICES is an ordered list of indices into FONTS."
  (cl-loop for index in font-indices
           for font = (fontsloth-layout--font-at fonts index)
           when (fontsloth-font-has-glyph-p font character)
           return (list index (fontsloth-font-glyph-id font character) font)))

(defun fontsloth-layout--bidi-reorder (glyphs)
  "Return GLYPHS in visual order using their Level 1 bidi levels."
  (let* ((n (length glyphs))
         (levels (vconcat
                  (mapcar #'fontsloth-layout-glyph-position-bidi-level glyphs)))
         (max-level (cl-loop for level across levels maximize level))
         (lowest-odd
          (cl-loop for level across levels
                   when (and (> level 0) (cl-oddp level))
                   minimize level)))
    (if (or (null lowest-odd) (= max-level 0))
        glyphs
      (let ((order (number-sequence 0 (1- n))))
        (cl-loop for level from max-level downto lowest-odd do
                 (let ((i 0))
                   (while (< i n)
                     (if (>= (aref levels (nth i order)) level)
                         (let ((j i))
                           (while (and (< j n)
                                       (>= (aref levels (nth j order)) level))
                             (setq j (1+ j)))
                           (setq order
                                 (append (cl-subseq order 0 i)
                                         (reverse (cl-subseq order i j))
                                         (cl-subseq order j)))
                           (setq i j))
                       (setq i (1+ i))))))
        (mapcar (lambda (index) (nth index glyphs)) order)))))

(defun fontsloth-layout--apply-line-l1 (glyphs)
  "Apply UAX #9 L1 to GLYPHS on one line using per-glyph paragraph levels."
  (cl-flet ((glyph-class (position)
              (fontsloth-layout-bidi--class
               (fontsloth-layout-glyph-position-parent position)))
            (base-level (position)
              (fontsloth-layout-glyph-position-bidi-base-level position)))
    (let ((n (length glyphs)))
      (dotimes (i n)
        (let ((class (glyph-class (nth i glyphs))))
          (when (memq class '(B S))
            (let ((base (base-level (nth i glyphs))))
              (setf (fontsloth-layout-glyph-position-bidi-level
                     (nth i glyphs))
                    base)
              (let ((j (1- i)))
                (while (and (>= j 0)
                            (memq (glyph-class (nth j glyphs))
                                  '(WS LRI RLI FSI PDI)))
                  (setf (fontsloth-layout-glyph-position-bidi-level
                         (nth j glyphs))
                        base)
                  (setq j (1- j))))))))
      (let ((j (1- n)))
        (while (and (>= j 0)
                    (memq (glyph-class (nth j glyphs))
                          '(WS B S LRI RLI FSI PDI)))
          (setf (fontsloth-layout-glyph-position-bidi-level
                 (nth j glyphs))
                (base-level (nth j glyphs)))
          (setq j (1- j)))))))

(defun fontsloth-layout--apply-bidi (layout)
  "Reorder LAYOUT's glyphs per line and assign visual x positions."
  (let ((glyphs (fontsloth-layout-glyphs layout))
        (subpixel? (fontsloth-layout-subpixel-positions? layout))
        (start 0))
    (setf (fontsloth-layout-glyphs layout)
          (cl-loop for line in (fontsloth-layout-line-metrics layout)
                   for end = (fontsloth-layout-line-metrics-end-index line)
                   for line-glyphs =
                   (cl-loop for index from start below end
                            collect (nth index glyphs))
                   do (fontsloth-layout--apply-line-l1 line-glyphs)
                   for visual = (fontsloth-layout--bidi-reorder line-glyphs)
                   append
                   (progn
                     (when (cl-some
                            (lambda (glyph)
                              (> (fontsloth-layout-glyph-position-bidi-level
                                  glyph)
                                 0))
                            visual)
                       (let ((cursor (fontsloth-layout-line-metrics-x-start line)))
                         (dolist (glyph visual)
                           (let* ((offset
                                   (fontsloth-layout-glyph-position-x-offset
                                    glyph))
                                  (x (floor (+ cursor offset))))
                             (when subpixel?
                               (setf (fontsloth-layout-glyph-raster-config-phase-x
                                      (fontsloth-layout-glyph-position-key glyph))
                                     (fontsloth-layout--quantize-phase cursor)))
                             (setf (fontsloth-layout-glyph-position-x glyph) x))
                           (setq cursor
                                 (+ cursor
                                    (fontsloth-layout-glyph-position-advance
                                     glyph))))))
                     (setq start end)
                     visual)))))

(defun fontsloth-layout--character-info
    (character level fonts font-indices primary-font placeholder-character)
  "Return an alist describing CHARACTER's glyph resolution.
LEVEL is the character's bidi level, FONTS and FONT-INDICES describe the
candidate fonts, PRIMARY-FONT supplies the fallback, and
PLACEHOLDER-CHARACTER stands in for a missing glyph.  The alist has
glyph-id, font-index, font, real, display-character, and raw-glyph-id.
Mirrored characters are resolved first at odd LEVEL."
  (let* ((mirrored (and (cl-oddp level)
                        (get-char-code-property character 'mirroring)))
         (render (or mirrored character))
         (resolved (fontsloth-layout--resolve-character
                    fonts font-indices render))
         (original (and (not resolved) mirrored
                        (fontsloth-layout--resolve-character
                         fonts font-indices character)))
         (placeholder (and (not (or resolved original)) placeholder-character
                           (fontsloth-layout--resolve-character
                            fonts font-indices placeholder-character)))
         (selected (or resolved original placeholder)))
    (list (cons 'glyph-id (and selected (nth 1 selected)))
          (cons 'font-index (and selected (nth 0 selected)))
          (cons 'font (and selected (nth 2 selected)))
          (cons 'real (and (or resolved original) t))
          (cons 'display-character
                (cond (resolved render)
                      (original character)
                      (t (or placeholder-character character))))
          (cons 'raw-glyph-id
                (fontsloth-font-glyph-id primary-font character)))))

(defun fontsloth-layout--unit-metrics (unit char-data px)
  "Return metrics for UNIT, or empty metrics when it has no glyph.
CHAR-DATA decides whether control characters are zero-width.  PX is the
font scale."
  (if (or (null unit)
          (null (alist-get 'glyph-id unit))
          (fontsloth-layout-linebreak-char-data-control-p char-data))
      (fontsloth-metrics-create)
    (fontsloth-font-metrics (alist-get 'font unit)
                            (alist-get 'glyph-id unit) px)))

(defun fontsloth-layout--shape-run
    (start end infos font-index font style unit-at script)
  "Shape the resolved characters for START to END into UNIT-AT.
INFOS holds the per-character resolution.  Its display characters are what
get shaped, so mirroring, fallback, and placeholders are respected.  FONT
is the run's font and FONT-INDEX its index.  STYLE supplies the feature
overrides.  SCRIPT is the run's OpenType script tag.

UNIT-AT entries are lists of units.  A glyph whose cluster matches the
previous glyph's cluster is appended at the same source character
instead of replacing it, and a cluster that regresses is clamped to the
previous unit's start, so no shaped glyph is dropped."
  (let* ((run-text
          (apply #'string
                 (cl-loop for index from start below end
                          collect (alist-get 'display-character
                                             (aref infos index)))))
         (feature-tags (fontsloth-layout-text-style-feature-tags style))
         (kern? (and (fontsloth-layout-text-style-horizontal-kern? style)
                     (fontsloth-shape-feature-value "kern" feature-tags
                                                    '("kern"))))
         ;; Disabling kerning in the style must reach the shaper, or GPOS
         ;; kern adjustments would still be baked into the advances.
         (shape-tags (if kern?
                         feature-tags
                       (cons (cons "kern" nil) feature-tags)))
         ;; The legacy kern table is only a fallback: when GPOS kerning
         ;; applies, the shaped advances already carry it.
         (gpos-kern?
          (and kern?
               (fontsloth-shape-gpos-kern-applied-p
                font (or script (fontsloth-shape-text-script run-text))
                nil shape-tags)))
         (glyphs (fontsloth-shape-glyphs
                  font run-text script nil shape-tags
                  (fontsloth-layout-text-style-px style))))
    (let ((previous-start -1))
        (cl-loop for glyph in glyphs
                 for next in (append (cdr glyphs) (list nil))
                 for cluster = (fontsloth-shape-glyph-cluster glyph)
                 for next-cluster = (if next
                                        (fontsloth-shape-glyph-cluster next)
                                      (- end start))
                 for unit-start = (max previous-start (+ start cluster))
                 for unit-end = (max (1+ unit-start)
                                     (min end (+ start next-cluster)))
                 when (< unit-start end)
                 do (aset unit-at unit-start
                          (append
                           (aref unit-at unit-start)
                           (list
                            (list (cons 'start unit-start)
                                  (cons 'end unit-end)
                                  (cons 'glyph-id
                                        (fontsloth-shape-glyph-glyph-id glyph))
                                  (cons 'font-index font-index)
                                  (cons 'font font)
                                  (cons 'real t)
                                  (cons 'kern? (and kern? t))
                                  (cons 'gpos-kern? gpos-kern?)
                                  (cons 'x-offset
                                        (fontsloth-shape-glyph-x-offset glyph))
                                  (cons 'y-offset
                                        (fontsloth-shape-glyph-y-offset glyph))
                                  (cons 'x-advance
                                        (fontsloth-shape-glyph-x-advance glyph))
                                  (cons 'display-character
                                        (alist-get 'display-character
                                                   (aref infos unit-start)))))))
                 do (setq previous-start unit-start)))))

(defun fontsloth-layout--shape-units (text levels fonts font-indices
                                           primary-font style)
  "Return (INFOS . UNIT-AT) for TEXT at bidi LEVELS.
INFOS is a vector of per-character resolution alists.  UNIT-AT maps the
source character where a glyph is emitted to its unit.  Characters
consumed by a multi-character glyph are nil.  FONTS, FONT-INDICES, and
PRIMARY-FONT select glyphs, and STYLE supplies the feature tags.  Shaping
runs are split at font, bidi level, and non-real-glyph boundaries."
  (let* ((n (length text))
         (infos (make-vector n nil))
         (unit-at (make-vector n nil))
         (placeholder (fontsloth-layout-text-style-placeholder-character
                       style)))
    (dotimes (i n)
      (aset infos i
            (fontsloth-layout--character-info
             (aref text i) (aref levels i) fonts font-indices primary-font
             placeholder)))
    (let ((i 0))
      (while (< i n)
        (let* ((info (aref infos i))
               (font-index (alist-get 'font-index info))
               (level (aref levels i)))
          (if (not (alist-get 'real info))
              (progn
                (aset unit-at i
                      (list
                       (list (cons 'start i)
                             (cons 'end (1+ i))
                             (cons 'glyph-id (alist-get 'glyph-id info))
                             (cons 'font-index font-index)
                             (cons 'font (alist-get 'font info))
                             (cons 'real nil)
                             (cons 'display-character
                                   (alist-get 'display-character info))
                             (cons 'last-character (aref text i)))))
                (setq i (1+ i)))
            (let ((end (1+ i))
                  (script (fontsloth-shape-script-tag (aref text i))))
              (while (and (< end n)
                          (let ((next (aref infos end)))
                            (and (alist-get 'real next)
                                 (eql font-index
                                      (alist-get 'font-index next))
                                 (eql level (aref levels end))
                                 (let ((tag (fontsloth-shape-script-tag
                                             (aref text end))))
                                   (or (null tag)
                                       (null script)
                                       (equal tag script))))))
                (unless script
                  (setq script (fontsloth-shape-script-tag
                                (aref text end))))
                (setq end (1+ end)))
              (fontsloth-layout--shape-run
               i end infos font-index (alist-get 'font info) style
               unit-at script)
              (setq i end))))))
    (list infos unit-at)))

(defun fontsloth-layout-append (layout fonts style)
  "Append text in STYLE to LAYOUT using FONTS."
  ;; TODO: rewrite this because, well, just look
  (pcase-let* (((cl-struct fontsloth-layout
                           flip max-width wrap-mask linebreaker
                           subpixel-positions?) layout)
               ((cl-struct fontsloth-layout-text-style
                           text px font-index fallback-font-indices
                           bidi-direction
                           user-data horizontal-kern?)
                style)
               (primary-font (fontsloth-layout--font-at fonts font-index))
               (bidi (fontsloth-layout-bidi-resolve
                      text bidi-direction t t))
               (levels (car bidi))
               (base-level (nth 1 bidi))
               (bases (nth 2 bidi))
               (font-indices (cl-remove-duplicates
                              (cons font-index fallback-font-indices)
                              :test #'eql))
               (metrics
                (fontsloth-scale-horizontal-line-metrics primary-font px))
               ((cl-struct fontsloth-line-metrics ascent new-line-size) metrics)
               (current-ascent (ceiling ascent))
               (current-new-line (ceiling new-line-size))
               (shaping (fontsloth-layout--shape-units
                         text levels fonts font-indices primary-font style))
               (infos (car shaping))
               (unit-at (nth 1 shaping)))
    (setf (fontsloth-layout-bidi-base-level layout) base-level)
    (dolist (index font-indices)
      (fontsloth-layout--font-at fonts index))
    (when-let* ((line (car (fontsloth-layout-line-metrics layout))))
      (when (< (fontsloth-layout-line-metrics-ascent line)
               current-ascent)
        (setf (fontsloth-layout-line-metrics-ascent line) current-ascent))
      (when (< (fontsloth-layout-line-metrics-new-line-size line)
               current-new-line)
        (setf (fontsloth-layout-line-metrics-new-line-size line)
              current-new-line)))
    (cl-loop for character across text
             for logical-index from 0
             for line-start? = t then nil
             for level = (aref levels logical-index)
             for base = (aref bases logical-index)
             for info = (aref infos logical-index)
             for units = (aref unit-at logical-index)
             with prev-glyph-id = nil
             with prev-kern? = nil
             with prev-gpos-kern? = nil
             with prev-font-index = nil
             with prev-real? = nil
             do
             (pcase-let* ((linebreak
                          (fontsloth-layout-linebreak-data-mask
                      (fontsloth-layout-linebreak-er-next linebreaker character)
                      wrap-mask))
                    (char-data
                     (fontsloth-layout-linebreak-char-data-classify
                      character
                      (if (alist-get 'real info)
                          (alist-get 'glyph-id info)
                        (or (alist-get 'raw-glyph-id info) 0))))
                    ((cl-struct fontsloth-metrics advance-width)
                     (fontsloth-layout--unit-metrics (car units) char-data px))
                    (advance (round advance-width)))
               (when (<= (fontsloth-layout-linebreak-data-bits
                          (fontsloth-layout-linebreak-prev layout))
                         (fontsloth-layout-linebreak-data-bits linebreak))
                 (setf (fontsloth-layout-linebreak-prev layout) linebreak
                       (fontsloth-layout-linebreak-pos layout)
                       (fontsloth-layout-current-pos layout)
                       (fontsloth-layout-linebreak-idx layout)
                       (length (fontsloth-layout-glyphs layout))))
               (when (or (fontsloth-layout-linebreak-data-hard-p linebreak)
                         (< max-width
                            (+ advance
                               (- (fontsloth-layout-current-pos layout)
                                  (fontsloth-layout-start-pos layout)))))
                 (setf (fontsloth-layout-linebreak-prev layout)
                       fontsloth-layout-linebreak-none)
                 (setq line-start? t)
                 (when-let* ((line
                              (car (fontsloth-layout-line-metrics layout))))
                   (setf (fontsloth-layout-line-metrics-end-index line)
                         (fontsloth-layout-linebreak-idx layout)
                         (fontsloth-layout-line-metrics-padding line)
                         (- max-width
                            (- (fontsloth-layout-linebreak-pos layout)
                               (fontsloth-layout-start-pos layout)))
                         (fontsloth-layout-height layout)
                         (+ (fontsloth-layout-height layout)
                            (fontsloth-layout-line-metrics-new-line-size line))))
                 (push (fontsloth-layout-line-metrics-create
                        :padding 0.0
                        :ascent current-ascent
                        :x-start (fontsloth-layout-linebreak-pos layout)
                        :new-line-size current-new-line
                        :end-index 0)
                       (fontsloth-layout-line-metrics layout))
                 (setf (fontsloth-layout-start-pos layout)
                       (fontsloth-layout-linebreak-pos layout)))
               (dolist (unit units)
                 (when-let* ((glyph-id (alist-get 'glyph-id unit))
                             (selected-font (alist-get 'font unit))
                             (selected-font-index
                              (alist-get 'font-index unit)))
                   (pcase-let* (((cl-struct fontsloth-metrics
                                            width height advance-width bounds)
                                 (fontsloth-layout--unit-metrics
                                  unit char-data px))
                                ((cl-struct fontsloth-glyph-outline-bounds
                                          xmin ymin (height bounds.height))
                                 bounds)
                                (advance (if subpixel-positions?
                                             advance-width
                                           (round advance-width)))
                                (dx (if (and unit selected-font)
                                        (let ((value
                                               (* (or (alist-get 'x-offset unit) 0)
                                                  (/ px
                                                     (fontsloth-font-units-per-em
                                                      selected-font)))))
                                          (if subpixel-positions?
                                              value
                                            (round value)))
                                      0))
                                (dadv (if (and unit selected-font)
                                          (let ((value
                                                 (* (or (alist-get 'x-advance unit) 0)
                                                    (/ px
                                                       (fontsloth-font-units-per-em
                                                        selected-font)))))
                                            (if subpixel-positions?
                                                value
                                              (round value)))
                                        0))
                                (dy (if (and unit selected-font)
                                        (let ((value
                                               (* (or (alist-get 'y-offset unit) 0)
                                                  (/ px
                                                     (fontsloth-font-units-per-em
                                                      selected-font)))))
                                          (if subpixel-positions?
                                              value
                                            (round value)))
                                      0))
                                (should-kern? (and horizontal-kern?
                                                   (not line-start?) prev-glyph-id
                                                   prev-real?
                                                   prev-kern?
                                                   (not prev-gpos-kern?)
                                                   (not (alist-get 'gpos-kern? unit))
                                                   (eq prev-font-index
                                                       selected-font-index)))
                                (kern (if should-kern?
                                          (fontsloth-font-horizontal-kern-by-id
                                           selected-font prev-glyph-id
                                           glyph-id px)
                                        0))
                                (origin-x (+ (fontsloth-layout-current-pos layout)
                                             kern dx))
                                (x (floor (+ origin-x xmin)))
                                (phase-x (if subpixel-positions?
                                             (fontsloth-layout--quantize-phase
                                              origin-x)
                                           0.0))
                                (baseline-y (if flip
                                                (- (* -1 bounds.height) ymin)
                                              ymin))
                                (y (if subpixel-positions?
                                       (floor (+ baseline-y dy))
                                     (+ (floor baseline-y) dy)))
                                (phase-y (if subpixel-positions?
                                             (fontsloth-layout--quantize-phase
                                              (+ baseline-y dy))
                                           0.0)))
                     (when (/= 0 kern)
                       (fontsloth:verbose* fontsloth-log "kerning %s %s by %s"
                                           prev-glyph-id glyph-id kern))
                     (push
                      (fontsloth-layout-glyph-position-create
                       :key (fontsloth-layout-glyph-raster-config-create
                             :glyph-id glyph-id
                             :px px
                             :font-identity (fontsloth-font-identity
                                             selected-font)
                             :phase-x phase-x
                             :phase-y phase-y)
                       :parent character
                       :x x
                       :y y
                       :width width
                       :height height
                       :char-data char-data
                       :font-index selected-font-index
                       :logical-index logical-index
                       :bidi-level level
                       :bidi-base-level base
                       :advance (+ advance dadv)
                       :x-offset (+ xmin kern dx)
                       :user-data user-data)
                      (fontsloth-layout-glyphs layout))
                     (setf (fontsloth-layout-current-pos layout)
                           (+ kern advance dadv
                              (fontsloth-layout-current-pos layout))
                           prev-glyph-id glyph-id
                           prev-kern? (alist-get 'kern? unit)
                           prev-gpos-kern? (alist-get 'gpos-kern? unit)
                           prev-font-index selected-font-index
                           prev-real? (alist-get 'real unit)))))))
    (when-let* ((line (car (fontsloth-layout-line-metrics layout))))
      (setf (fontsloth-layout-line-metrics-padding line)
            (- max-width (- (fontsloth-layout-current-pos layout)
                            (fontsloth-layout-start-pos layout)))
            (fontsloth-layout-line-metrics-end-index line)
            (length (fontsloth-layout-glyphs layout))))
    (setf (fontsloth-layout-line-metrics layout)
          (nreverse (fontsloth-layout-line-metrics layout))
          (fontsloth-layout-glyphs layout)
          (nreverse (fontsloth-layout-glyphs layout)))
    (fontsloth-layout--apply-bidi layout)))

(defun fontsloth-layout-finalize (layout)
  "Finalize LAYOUT and return a list of `fontsloth-layout-glyph-position'."
  (if (= (length (fontsloth-layout-glyphs layout))
         (length (fontsloth-layout-output layout)))
      (fontsloth-layout-output layout)
    (pcase-let* (((cl-struct fontsloth-layout
                             flip x y max-height height line-metrics
                             glyphs horizontal-align vertical-align
                             bidi-base-level horizontal-align-directional?)
                         layout)
                 (dir (if flip -1.0 1.0))
                 (y (- y (* dir (floor (- max-height height)) vertical-align)))
                 (idx 0))
      (pcase-dolist ((cl-struct fontsloth-layout-line-metrics
                                x-start padding ascent end-index
                                new-line-size) line-metrics)
        (setf y (- y (* dir ascent)))
        (let* ((align (if horizontal-align-directional?
                          (if (= bidi-base-level 1)
                              (- 1.0 horizontal-align)
                            horizontal-align)
                        horizontal-align))
               (x (+ (- x x-start) (floor (* padding align)))))
          (cl-loop for glyph-idx from idx below end-index do
                   (let ((glyph (elt glyphs glyph-idx)))
                     (setf (fontsloth-layout-glyph-position-x glyph)
                           (+ x (fontsloth-layout-glyph-position-x glyph))
                           (fontsloth-layout-glyph-position-y glyph)
                           (+ y (fontsloth-layout-glyph-position-y glyph)))
                     (push glyph
                           (fontsloth-layout-output layout))))
          (setq idx end-index)
          (setf y (- y (* dir (- new-line-size ascent))))
          (setf (fontsloth-layout-current-pos layout)
                (+ x (fontsloth-layout-current-pos layout)))))
      (setf (fontsloth-layout-output layout)
            (nreverse (fontsloth-layout-output layout)))
      (fontsloth-layout-output layout))))

(provide 'fontsloth-layout)
;;; fontsloth-layout.el ends here
