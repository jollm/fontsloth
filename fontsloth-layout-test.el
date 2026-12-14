;;; fontsloth-layout-test.el --- Fontsloth tests -*- lexical-binding: t -*-

;; Copyright (C) 2021 Jo Gay <jo.gay@mailfence.com>

;; Author: Jo Gay <jo.gay@mailfence.com>
;; Version: 0.23.0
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

;; fontsloth-layout-test.el:
;; Tests for fontsloth-layout.el
;;

;;; Code:

(require 'ert)
(require 'f)
(require 'fontsloth-layout)
(require 'fontsloth-test-util)

(defvar fontsloth-layout-test--font
  (fontsloth-test--fixture-font "IBMPlexSerif-Regular-subset.otf"))

(cl-defun fontsloth-layout-test--verify-glyph-position
    (pos &key ekey eparent ex ey ewidth eheight echar-data euser-data)
  "Check POS against expected values.
EKEY expected key
EPARENT expected parent
EX EY expected x,y
EWIDTH EHEIGHT expected width and height
ECHAR-DATA expected char data
EUSER-DATA expected user data"
  (pcase-let (((cl-struct fontsloth-layout-glyph-position
                          key parent x y width height char-data user-data)
               pos))
    (should (equal key ekey))
    (should (eq parent eparent))
    (should (eql x ex))
    (should (eql y ey))
    (should (eq width ewidth))
    (should (eq height eheight))
    (should (equal char-data echar-data))
    (should (equal user-data euser-data))))

(defun fontsloth-layout-test--shaped-position (font text glyph-id)
  "Return the final layout position for GLYPH-ID in TEXT.
The layout runs at the font's own units-per-em, so shaping offsets and
advances apply unscaled."
  (let ((layout (fontsloth-layout-create))
        (px (fontsloth-font-units-per-em font)))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (fontsloth-layout-append
     layout (list font)
     (fontsloth-layout-text-style-create
      :text text :px px :font-index 0 :horizontal-kern? t))
    (cl-find glyph-id (fontsloth-layout-finalize layout)
             :key (lambda (position)
                    (fontsloth-layout-glyph-raster-config-glyph-id
                     (fontsloth-layout-glyph-position-key position))))))

(ert-deftest fontsloth-layout-test-simple ()
  "Simple hello world test for layout."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let ((font (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
        (layout (fontsloth-layout-create)))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (fontsloth-layout-append layout `(,font) (fontsloth-layout-text-style-create
                                              :text "Hello world!"
                                              :px 35.0 :font-index 0
                                              :horizontal-kern? nil))
    (let ((output (fontsloth-layout-finalize layout)))
      (should (= (length output) 12))
      (cl-loop
       for pos in output
       for (parent x y width height glyph-id bits) in
       '((?H 1.0 -36.0 25 25 34 0)
         (?e 29.0 -37.0 17 20 5 0)
         (?l 48.0 -36.0 9 27 12 0)
         (?l 59.0 -36.0 9 27 12 0)
         (?o 70.0 -37.0 18 20 15 0)
         (?\s 89.0 -36.0 0 0 158 1)
         (?w 97.0 -36.0 27 19 23 0)
         (?o 125.0 -37.0 18 20 15 0)
         (?r 145.0 -36.0 15 19 18 0)
         (?l 161.0 -36.0 9 27 12 0)
         (?d 172.0 -37.0 20 28 4 0)
         (?! 194.0 -37.0 6 26 80 0))
       do
       (fontsloth-layout-test--verify-glyph-position
        pos
        :ekey (fontsloth-layout-glyph-raster-config-create
               :glyph-id glyph-id :px 35.0
               :font-identity (fontsloth-font-identity font))
        :eparent parent :ex x :ey y :ewidth width :eheight height
        :echar-data (fontsloth-layout-linebreak-char-data-create :bits bits))))))

(ert-deftest fontsloth-layout-test-reset-settings ()
  "Check settings propagation and default line state."
  (let ((layout (fontsloth-layout-create))
        (settings (fontsloth-layout-settings-create
                   :x 5.0 :y 7.0 :max-width 100 :max-height 200
                   :horizontal-align 'center :vertical-align 'middle)))
    (fontsloth-layout-reset layout settings)
    (should (= (fontsloth-layout-x layout) 5.0))
    (should (= (fontsloth-layout-y layout) 7.0))
    (should (= (fontsloth-layout-max-width layout) 100))
    (should (= (fontsloth-layout-max-height layout) 200))
    (should (= (fontsloth-layout-horizontal-align layout) 0.5))
    (should (= (fontsloth-layout-vertical-align layout) 0.5))
    (should (= (fontsloth-layout-linebreak-data-bits
                (fontsloth-layout-wrap-mask layout))
               3))
    (should (= (fontsloth-layout-lines layout) 1))
    (should (= (fontsloth-layout-current-height layout) 0.0))))

(ert-deftest fontsloth-layout-test-clear ()
  "Check that clearing resets glyphs, output, and line state."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let ((font (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
        (layout (fontsloth-layout-create)))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (fontsloth-layout-append layout `(,font)
                             (fontsloth-layout-text-style-create
                              :text "Hello" :px 35.0 :font-index 0))
    (should (> (fontsloth-layout-current-height layout) 0.0))
    (should (= (fontsloth-layout-lines layout) 1))
    (fontsloth-layout-clear layout)
    (should (null (fontsloth-layout-glyphs layout)))
    (should (null (fontsloth-layout-output layout)))
    (should (= (fontsloth-layout-lines layout) 1))
    (should (= (fontsloth-layout-current-height layout) 0.0))))

(ert-deftest fontsloth-layout-test-empty-text ()
  "Check that appending empty text is a no-op."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let ((font (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
        (layout (fontsloth-layout-create)))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (fontsloth-layout-append layout `(,font)
                             (fontsloth-layout-text-style-create
                              :text "" :px 35.0 :font-index 0))
    (should (= (fontsloth-layout-lines layout) 1))
    (should-not (fontsloth-layout-finalize layout))))

(ert-deftest fontsloth-layout-test-missing-glyph ()
  "Check that code points without a glyph are skipped."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let ((font (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
        (layout (fontsloth-layout-create)))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (should-not (fontsloth-font-glyph-id font ?→))
    (fontsloth-layout-append layout `(,font)
                             (fontsloth-layout-text-style-create
                              :text "→" :px 35.0 :font-index 0))
    (should (= (fontsloth-layout-lines layout) 1))
    (should-not (fontsloth-layout-finalize layout))))

(ert-deftest fontsloth-layout-test-kerning ()
  "Check that horizontal kerning shifts the second glyph."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let* ((font (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
         (kern (fontsloth-font-horizontal-kern-by-code-point
                font ?& ?δ 1000.0))
         (positions
          (cl-loop
           for kern? in '(nil t)
           collect
           (let ((layout (fontsloth-layout-create)))
             (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
             (fontsloth-layout-append
              layout `(,font)
              (fontsloth-layout-text-style-create
               :text "&δ" :px 1000.0 :font-index 0
               :horizontal-kern? kern?))
             (let ((output (fontsloth-layout-finalize layout)))
               (list (fontsloth-layout-glyph-position-x (elt output 0))
                     (fontsloth-layout-glyph-position-x (elt output 1))))))))
    (should (= kern -5.0))
    (should (= (- (elt (elt positions 1) 1)
                  (elt (elt positions 0) 1))
               kern))))

(defvar fontsloth-layout-test--kern-font
  (fontsloth-test--fixture-font "fontsloth-test-kern.ttf")
  "Fixture font carrying the same pairs in a legacy kern table and in GPOS.")

(ert-deftest fontsloth-layout-test-kerning-applies-once ()
  "GPOS kerning and the legacy `kern' table must not both move the pen.
The fixture stores A/V -100 in both tables, so a doubling consumer
advances A by 400 units instead of 500."
  (skip-unless (f-exists-p fontsloth-layout-test--kern-font))
  (let* ((font (fontsloth-load-font fontsloth-layout-test--kern-font
                                    :cache 'bypass))
         (upem (fontsloth-font-units-per-em font))
         (advances
          (cl-loop
           for kern? in '(nil t)
           collect
           (let ((layout (fontsloth-layout-create)))
             (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
             (fontsloth-layout-append
              layout `(,font)
              (fontsloth-layout-text-style-create
               :text "AV" :px (float upem) :font-index 0
               :horizontal-kern? kern?))
             (fontsloth-layout-glyph-position-advance
              (elt (fontsloth-layout-finalize layout) 0))))))
    ;; Kerning off: the plain horizontal advance, with no GPOS kern baked in.
    (should (= 600 (elt advances 0)))
    ;; Kerning on: one application of A/V = -100, not two.
    (should (= 500 (elt advances 1)))))

(ert-deftest fontsloth-layout-test-legacy-kerning-fallback ()
  "The legacy `kern' table applies when GPOS has no kern feature.
Layout only reaches for the legacy table when the run's shaping did not
already apply GPOS kerning."
  (skip-unless (f-exists-p fontsloth-layout-test--kern-font))
  (let* ((font (fontsloth-load-font fontsloth-layout-test--kern-font
                                    :cache 'bypass))
         (data (fontsloth--font-data font))
         (upem (fontsloth-font-units-per-em font)))
    ;; Drop GPOS so the run has no GPOS kerning to fall back from.
    (remhash "GPOS" (fontsloth-otf-font-tables data))
    (let ((layout (fontsloth-layout-create)))
      (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
      (fontsloth-layout-append
       layout `(,font)
       (fontsloth-layout-text-style-create
        :text "AV" :px (float upem) :font-index 0 :horizontal-kern? t))
      (let* ((output (fontsloth-layout-finalize layout))
             (advance (fontsloth-layout-glyph-position-advance (elt output 0))))
        ;; The legacy table moves the pen, so the kern shows up in the
        ;; second glyph's position rather than in A's advance.
        (should (= 600 advance))
        (should (= 500 (- (fontsloth-layout-glyph-position-x (elt output 1))
                          (fontsloth-layout-glyph-position-x (elt output 0)))))))))

(ert-deftest fontsloth-layout-test-text-style-fallback-indices ()
  "Check that text styles retain an ordered fallback font list."
  (let ((default (fontsloth-layout-text-style-create :text "x"))
        (styled (fontsloth-layout-text-style-create
                 :text "x" :fallback-font-indices '(1 2 0))))
    (should-not (fontsloth-layout-text-style-fallback-font-indices default))
    (should (equal '(1 2 0)
                   (fontsloth-layout-text-style-fallback-font-indices styled)))))

(ert-deftest fontsloth-layout-test-text-style-feature-tags ()
  "Check that text styles retain an OpenType feature tag alist."
  (let ((default (fontsloth-layout-text-style-create :text "x"))
        (styled (fontsloth-layout-text-style-create
                 :text "x"
                 :feature-tags '(("liga" . t) ("calt" . t) ("ss01" . nil)))))
    (should-not (fontsloth-layout-text-style-feature-tags default))
    (should (equal '(("liga" . t) ("calt" . t) ("ss01" . nil))
                   (fontsloth-layout-text-style-feature-tags styled)))))

(ert-deftest fontsloth-layout-test-shaping-ligature ()
  "Shaped run glyphs carry their clusters into layout."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let* ((font (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
         (layout (fontsloth-layout-create))
         (feature-tags '(("liga" . nil) ("ss01" . t)))
         (seen nil))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (cl-letf (((symbol-function 'fontsloth-shape-glyphs)
               (lambda (run-font text &optional script lang tags _ppem)
                 (ignore script lang)
                 (setq seen tags)
                 (if (equal text "fik")
                     (list (fontsloth-shape-glyph-create
                            :glyph-id 9 :cluster 0 :ligature? t)
                           (fontsloth-shape-glyph-create
                            :glyph-id (fontsloth-font-glyph-id run-font ?k)
                            :cluster 2))
                   (cl-loop for character across text
                            for cluster from 0
                            collect (fontsloth-shape-glyph-create
                                     :glyph-id (fontsloth-font-glyph-id
                                                run-font character)
                                     :cluster cluster))))))
      (fontsloth-layout-append
       layout `(,font)
       (fontsloth-layout-text-style-create
        :text "fik" :px 35.0 :font-index 0
        :horizontal-kern? nil
        :feature-tags feature-tags)))
    (let ((output (fontsloth-layout-finalize layout)))
      ;; Kerning is off for this run, so layout disables GPOS kern too.
      (should (equal feature-tags (cdr seen)))
      (should-not (cdr (assoc "kern" seen)))
      (should (= 2 (length output)))
      (should (= 9 (fontsloth-layout-glyph-raster-config-glyph-id
                    (fontsloth-layout-glyph-position-key (nth 0 output)))))
      (should (= 0 (fontsloth-layout-glyph-position-logical-index
                    (nth 0 output))))
      (should (eq ?f (fontsloth-layout-glyph-position-parent (nth 0 output))))
      (should (= 2 (fontsloth-layout-glyph-position-logical-index
                    (nth 1 output))))
      (should (eq ?k (fontsloth-layout-glyph-position-parent (nth 1 output)))))))

(ert-deftest fontsloth-layout-test-shaping-duplicate-clusters ()
  "Glyphs sharing a cluster are all emitted instead of overwritten."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let* ((font (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
         (layout (fontsloth-layout-create)))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (cl-letf (((symbol-function 'fontsloth-shape-glyphs)
               (lambda (run-font text &optional _script _lang _tags _ppem)
                 (unless (equal text "ab")
                   (error "Unexpected shaping run %S" text))
                 (list (fontsloth-shape-glyph-create
                        :glyph-id (fontsloth-font-glyph-id run-font ?a)
                        :cluster 0)
                       (fontsloth-shape-glyph-create
                        :glyph-id (fontsloth-font-glyph-id run-font ?b)
                        :cluster 0)))))
      (fontsloth-layout-append
       layout `(,font)
       (fontsloth-layout-text-style-create
        :text "ab" :px 35.0 :font-index 0
        :horizontal-kern? nil)))
    (let ((output (fontsloth-layout-finalize layout)))
      (should (= 2 (length output)))
      (should (equal (list (fontsloth-font-glyph-id font ?a)
                           (fontsloth-font-glyph-id font ?b))
                     (mapcar (lambda (position)
                               (fontsloth-layout-glyph-raster-config-glyph-id
                                (fontsloth-layout-glyph-position-key position)))
                             output)))
      (should (equal '(0 0)
                     (mapcar #'fontsloth-layout-glyph-position-logical-index
                             output))))))

(ert-deftest fontsloth-layout-test-fira-code-ligature ()
  "Layout uses the shaped calt glyphs from the Fira Code fixture."
  (skip-unless (fontsloth-test--fixture-font-p "FiraCode-Regular-subset.ttf"))
  (let* ((path (fontsloth-test--fixture-font "FiraCode-Regular-subset.ttf"))
         (font (fontsloth-load-font path :cache 'bypass))
         (layout (fontsloth-layout-create))
         (shaped (fontsloth-shape-glyphs font "=>" nil nil nil)))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (fontsloth-layout-append
     layout `(,font)
     (fontsloth-layout-text-style-create
      :text "=>" :px 20.0 :font-index 0
      :horizontal-kern? nil))
    (let ((output (fontsloth-layout-finalize layout)))
      (should (= 2 (length shaped)))
      (should (= 2 (length output)))
      (should (equal (mapcar #'fontsloth-shape-glyph-glyph-id shaped)
                     (mapcar (lambda (position)
                               (fontsloth-layout-glyph-raster-config-glyph-id
                                (fontsloth-layout-glyph-position-key position)))
                             output)))
      (should (equal '(0 1)
                     (mapcar #'fontsloth-layout-glyph-position-logical-index
                             output))))))

(ert-deftest fontsloth-layout-test-subpixel-positions ()
  "Subpixel positions round the draw point and record the x phase.
At 15.6px Fira Code's `=>' pieces advance 9.6px rather than the rounded
10px, and their fractional horizontal origin is stored as a raster phase
instead of being thrown away.  Drawing the resulting masks at the integer
positions preserves the ligature's sub-pixel overlap.  Vertical positions
stay on the pixel grid, and the default mode leaves the phase at zero."
  (skip-unless (fontsloth-test--fixture-font-p "FiraCode-Regular-subset.ttf"))
  (let* ((path (fontsloth-test--fixture-font "FiraCode-Regular-subset.ttf"))
         (font (fontsloth-load-font path :cache 'bypass))
         (layout (fontsloth-layout-create))
         positions config first second mp metrics)
    (fontsloth-layout-reset
     layout (fontsloth-layout-settings-create :subpixel-positions? t))
    (fontsloth-layout-append
     layout (list font)
     (fontsloth-layout-text-style-create
      :text "=>" :px 15.6 :font-index 0 :horizontal-kern? t))
    (setq positions (fontsloth-layout-finalize layout))
    (setq first (nth 0 positions)
          second (nth 1 positions))
    (should (= 2 (length positions)))
    (should (equal '(369 373)
                   (mapcar (lambda (position)
                             (fontsloth-layout-glyph-raster-config-glyph-id
                              (fontsloth-layout-glyph-position-key position)))
                           positions)))
    (should (< (abs (- 9.6 (fontsloth-layout-glyph-position-advance first)))
               1e-9))
    (should (< (abs (- 9.6 (fontsloth-layout-glyph-position-advance second)))
               1e-9))
    ;; The draw positions stay on the pixel grid.
    (should (equal '(1.0 9.0)
                   (mapcar #'fontsloth-layout-glyph-position-x positions)))
    (should (equal '(-13.0 -15.0)
                   (mapcar #'fontsloth-layout-glyph-position-y positions)))
    ;; The horizontal remainder moves into the raster config.
    (should (equal '(0.875 0.375)
                   (mapcar (lambda (position)
                             (fontsloth-layout-glyph-raster-config-phase-x
                              (fontsloth-layout-glyph-position-key position)))
                           positions)))
    ;; The raster helper applies the phase, so the mask's ink lands at the
    ;; continuous position when drawn at the integer x.
    (setq config (fontsloth-layout-glyph-position-key first)
          mp (fontsloth-layout-glyph-rasterize font first)
          metrics (fontsloth-metrics+pixmap-metrics mp))
    (should (< (abs (- 1.992
                       (+ (fontsloth-layout-glyph-position-x first)
                          (fontsloth-metrics-offset-x metrics))))
               (/ 1.0 8)))
    (should-not (equal (fontsloth-metrics+pixmap-pixmap mp)
                       (fontsloth-metrics+pixmap-pixmap
                        (fontsloth-font-rasterize
                         font
                         (fontsloth-layout-glyph-raster-config-glyph-id config)
                         (fontsloth-layout-glyph-raster-config-px config)))))
    (setq config (fontsloth-layout-glyph-position-key second)
          mp (fontsloth-layout-glyph-rasterize font second)
          metrics (fontsloth-metrics+pixmap-metrics mp))
    (should (< (abs (- 9.44
                       (+ (fontsloth-layout-glyph-position-x second)
                          (fontsloth-metrics-offset-x metrics))))
               (/ 1.0 8)))
    (should-not (equal (fontsloth-metrics+pixmap-pixmap mp)
                       (fontsloth-metrics+pixmap-pixmap
                        (fontsloth-font-rasterize
                         font
                         (fontsloth-layout-glyph-raster-config-glyph-id config)
                         (fontsloth-layout-glyph-raster-config-px config)))))
    ;; The default rounds the same run and leaves the phase nil.
    (let ((layout (fontsloth-layout-create)))
      (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
      (fontsloth-layout-append
       layout (list font)
       (fontsloth-layout-text-style-create
        :text "=>" :px 15.6 :font-index 0 :horizontal-kern? t))
      (setq positions (fontsloth-layout-finalize layout))
      (should (equal '(10 10)
                     (mapcar #'fontsloth-layout-glyph-position-advance
                             positions)))
      (should (equal '(1.0 9.0)
                     (mapcar #'fontsloth-layout-glyph-position-x positions)))
      (should (equal '(-13.0 -15.0)
                     (mapcar #'fontsloth-layout-glyph-position-y positions)))
      (should (equal '(nil nil)
                     (mapcar (lambda (position)
                               (fontsloth-layout-glyph-raster-config-phase-x
                                (fontsloth-layout-glyph-position-key position)))
                             positions))))))

(ert-deftest fontsloth-layout-test-quantize-phase ()
  "Phases quantize down so they never wrap into the next pixel.
Rounding a phase near 1 up to 0 would move the mask a whole pixel.  The
layout reports the pixel origin, so the phase must stay in its pixel."
  (should (= 0.875 (fontsloth-layout--quantize-phase 0.95)))
  (should (= 0.875 (fontsloth-layout--quantize-phase 0.999)))
  (should (= 0.0 (fontsloth-layout--quantize-phase 0.0)))
  (should (= 0.125 (fontsloth-layout--quantize-phase 0.2))))

(ert-deftest fontsloth-layout-test-missing-glyph-linebreak ()
  "A missing glyph must still advance the linebreak state."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let ((font (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
        (layout (fontsloth-layout-create)))
    (should-not (fontsloth-font-glyph-id font ?\n))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (fontsloth-layout-append layout `(,font)
                             (fontsloth-layout-text-style-create
                              :text "A\nB" :px 35.0 :font-index 0))
    (should (= 2 (fontsloth-layout-lines layout)))
    (let ((output (fontsloth-layout-finalize layout)))
      (should (= 2 (length output)))
      (should (< (fontsloth-layout-glyph-position-y (elt output 1))
                 (fontsloth-layout-glyph-position-y (elt output 0)))))))

(ert-deftest fontsloth-layout-test-placeholder-character ()
  "Use the configured placeholder for missing glyphs."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let* ((font (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
         (layout (fontsloth-layout-create))
         (placeholder-id (fontsloth-font-glyph-id font ?A)))
    (should-not (fontsloth-font-glyph-id font ?→))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (fontsloth-layout-append
     layout `(,font)
     (fontsloth-layout-text-style-create
      :text "→" :px 35.0 :font-index 0 :placeholder-character ?A))
    (let ((output (fontsloth-layout-finalize layout)))
      (should (= 1 (length output)))
      (let ((position (elt output 0)))
        (should (eq (fontsloth-layout-glyph-position-parent position) ?→))
        (should (= (fontsloth-layout-glyph-raster-config-glyph-id
                    (fontsloth-layout-glyph-position-key position))
                   placeholder-id))
        (should (fontsloth-layout-linebreak-char-data-missing-p
                 (fontsloth-layout-glyph-position-char-data position)))))))

(ert-deftest fontsloth-layout-test-fallback-font ()
  "Resolve a character from the fallback font and record its index."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let* ((fallback-path (fontsloth-test--fixture-font "fontsloth-test.ttf"))
         (font (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
         (fallback (fontsloth-load-font fallback-path :cache 'bypass))
         (character #x1f600)
         (layout (fontsloth-layout-create)))
    (skip-unless (and (f-exists-p fallback-path)
                      (not (fontsloth-font-has-glyph-p font character))
                      (fontsloth-font-has-glyph-p fallback character)))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (fontsloth-layout-append
     layout (list font fallback)
     (fontsloth-layout-text-style-create
      :text (string character) :px 35.0 :font-index 0
      :fallback-font-indices '(1)))
    (let ((output (fontsloth-layout-finalize layout)))
      (should (= 1 (length output)))
      (let* ((position (elt output 0))
             (key (fontsloth-layout-glyph-position-key position)))
        (should (= 1 (fontsloth-layout-glyph-position-font-index position)))
        (should (= (fontsloth-font-glyph-id fallback character)
                   (fontsloth-layout-glyph-raster-config-glyph-id key)))
        (should (equal (fontsloth-font-identity fallback)
                       (fontsloth-layout-glyph-raster-config-font-identity key)))
        (should-not (fontsloth-layout-linebreak-char-data-missing-p
                     (fontsloth-layout-glyph-position-char-data position)))))))

(ert-deftest fontsloth-layout-test-fallback-order ()
  "Skip fallback fonts that also lack the character."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let* ((cover-path (fontsloth-test--fixture-font "fontsloth-test.ttf"))
         (miss-path (fontsloth-test--fixture-font "Cantarell-VF-subset.otf"))
         (primary (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
         (miss (fontsloth-load-font miss-path :cache 'bypass))
         (cover (fontsloth-load-font cover-path :cache 'bypass))
         (character #x1f600)
         (layout (fontsloth-layout-create)))
    (skip-unless (and (f-exists-p cover-path) (f-exists-p miss-path)
                      (not (fontsloth-font-has-glyph-p primary character))
                      (not (fontsloth-font-has-glyph-p miss character))
                      (fontsloth-font-has-glyph-p cover character)))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (fontsloth-layout-append
     layout (list primary miss cover)
     (fontsloth-layout-text-style-create
      :text (string character) :px 35.0 :font-index 0
      :fallback-font-indices '(1 2)))
    (let ((output (fontsloth-layout-finalize layout)))
      (should (= 1 (length output)))
      (should (= 2 (fontsloth-layout-glyph-position-font-index
                    (elt output 0)))))))

(ert-deftest fontsloth-layout-test-primary-wins-over-fallback ()
  "Use the primary font when it already has the glyph."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let* ((fallback-path (fontsloth-test--fixture-font "fontsloth-test.ttf"))
         (primary (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
         (fallback (fontsloth-load-font fallback-path :cache 'bypass))
         (layout (fontsloth-layout-create)))
    (skip-unless (and (f-exists-p fallback-path)
                      (fontsloth-font-has-glyph-p primary ?A)))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (fontsloth-layout-append
     layout (list primary fallback)
     (fontsloth-layout-text-style-create
      :text "A" :px 35.0 :font-index 0 :fallback-font-indices '(1)))
    (let* ((output (fontsloth-layout-finalize layout))
           (position (elt output 0)))
      (should (= 0 (fontsloth-layout-glyph-position-font-index position)))
      (should (equal (fontsloth-font-identity primary)
                     (fontsloth-layout-glyph-raster-config-font-identity
                      (fontsloth-layout-glyph-position-key position)))))))

(ert-deftest fontsloth-layout-test-fallback-placeholder ()
  "Placeholder characters can themselves come from a fallback font."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let* ((fallback-path (fontsloth-test--fixture-font "fontsloth-test.ttf"))
         (primary (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
         (fallback (fontsloth-load-font fallback-path :cache 'bypass))
         (layout (fontsloth-layout-create))
         (missing ?→)
         (placeholder #x1f600))
    (skip-unless (and (f-exists-p fallback-path)
                      (not (fontsloth-font-has-glyph-p primary missing))
                      (not (fontsloth-font-has-glyph-p primary placeholder))
                      (fontsloth-font-has-glyph-p fallback placeholder)))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (fontsloth-layout-append
     layout (list primary fallback)
     (fontsloth-layout-text-style-create
      :text (string missing) :px 35.0 :font-index 0
      :fallback-font-indices '(1) :placeholder-character placeholder))
    (let ((output (fontsloth-layout-finalize layout)))
      (should (= 1 (length output)))
      (let ((position (elt output 0)))
        (should (= 1 (fontsloth-layout-glyph-position-font-index position)))
        (should (= (fontsloth-font-glyph-id fallback placeholder)
                   (fontsloth-layout-glyph-raster-config-glyph-id
                    (fontsloth-layout-glyph-position-key position))))
        (should (fontsloth-layout-linebreak-char-data-missing-p
                 (fontsloth-layout-glyph-position-char-data position)))))))

(ert-deftest fontsloth-layout-test-invalid-fallback-index ()
  "Reject fallback indices that are outside FONTS."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let ((font (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
        (layout (fontsloth-layout-create)))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (should-error
     (fontsloth-layout-append
      layout (list font)
      (fontsloth-layout-text-style-create
       :text "A" :px 35.0 :font-index 0 :fallback-font-indices '(2))))))

(ert-deftest fontsloth-layout-test-fallback-no-hit ()
  "Do not emit a glyph when no fallback covers the character."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let* ((miss-path (fontsloth-test--fixture-font "Cantarell-VF-subset.otf"))
         (primary (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
         (miss (fontsloth-load-font miss-path :cache 'bypass))
         (layout (fontsloth-layout-create)))
    (skip-unless (and (f-exists-p miss-path)
                      (not (fontsloth-font-has-glyph-p primary ?→))
                      (not (fontsloth-font-has-glyph-p miss ?→))))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (fontsloth-layout-append
     layout (list primary miss)
     (fontsloth-layout-text-style-create
      :text "→" :px 35.0 :font-index 0 :fallback-font-indices '(1)))
    (should (= 1 (fontsloth-layout-lines layout)))
    (should-not (fontsloth-layout-finalize layout))))

(ert-deftest fontsloth-layout-test-fallback-primary-line-metrics ()
  "Keep line metrics from the primary font when using a fallback glyph."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let* ((fallback-path (fontsloth-test--fixture-font "fontsloth-test.ttf"))
         (primary (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
         (fallback (fontsloth-load-font fallback-path :cache 'bypass))
         (character #x1f600)
         (layout (fontsloth-layout-create))
         (primary-line (fontsloth-scale-horizontal-line-metrics primary 35.0))
         (fallback-line (fontsloth-scale-horizontal-line-metrics fallback 35.0)))
    (skip-unless (and (f-exists-p fallback-path)
                      (not (fontsloth-font-has-glyph-p primary character))
                      (fontsloth-font-has-glyph-p fallback character)
                      (not (= (fontsloth-line-metrics-ascent primary-line)
                              (fontsloth-line-metrics-ascent fallback-line)))))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (fontsloth-layout-append
     layout (list primary fallback)
     (fontsloth-layout-text-style-create
      :text (string character) :px 35.0 :font-index 0
      :fallback-font-indices '(1)))
    (let ((line (car (fontsloth-layout-line-metrics layout))))
      (should (= (fontsloth-layout-line-metrics-ascent line)
                 (ceiling (fontsloth-line-metrics-ascent primary-line))))
      (should (= (fontsloth-layout-line-metrics-new-line-size line)
                 (ceiling (fontsloth-line-metrics-new-line-size primary-line))))
      (should (= 1 (fontsloth-layout-glyph-position-font-index
                    (elt (fontsloth-layout-finalize layout) 0)))))))

(ert-deftest fontsloth-layout-test-fallback-no-cross-font-kerning ()
  "Do not kern a fallback glyph against a primary-font glyph."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let* ((fallback-path (fontsloth-test--fixture-font "fontsloth-test.ttf"))
         (primary (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
         (fallback (fontsloth-load-font fallback-path :cache 'bypass))
         (character #x1f600)
         (layout (fontsloth-layout-create))
         (calls nil))
    (skip-unless (and (f-exists-p fallback-path)
                      (fontsloth-font-has-glyph-p primary ?A)
                      (not (fontsloth-font-has-glyph-p primary character))
                      (fontsloth-font-has-glyph-p fallback character)))
    (cl-letf (((symbol-function 'fontsloth-font-horizontal-kern-by-code-point)
               (lambda (_font _left _right _px)
                 (push t calls)
                 -1000.0)))
      (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
      (fontsloth-layout-append
       layout (list primary fallback)
       (fontsloth-layout-text-style-create
        :text (concat "A" (string character)) :px 35.0 :font-index 0
        :fallback-font-indices '(1)))
      (let ((output (fontsloth-layout-finalize layout)))
        (should (= 2 (length output)))
        (should (= 0 (fontsloth-layout-glyph-position-font-index
                      (elt output 0))))
        (should (= 1 (fontsloth-layout-glyph-position-font-index
                      (elt output 1))))
        (should-not calls)))))

(ert-deftest fontsloth-layout-test-fallback-advance-wraps ()
  "Fallback advances participate in line wrapping."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let* ((fallback-path (fontsloth-test--fixture-font "fontsloth-test.ttf"))
         (primary (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
         (fallback (fontsloth-load-font fallback-path :cache 'bypass))
         (character #x1f600)
         (a-id (fontsloth-font-glyph-id primary ?A))
         (space-id (fontsloth-font-glyph-id primary ?\s))
         (smile-id (fontsloth-font-glyph-id fallback character))
         (layout (fontsloth-layout-create)))
    (skip-unless (and (f-exists-p fallback-path)
                      a-id space-id smile-id
                      (not (fontsloth-font-has-glyph-p primary character))))
    (let* ((a-advance (fontsloth-metrics-advance-width
                       (fontsloth-font-metrics primary a-id 35.0)))
           (space-advance (fontsloth-metrics-advance-width
                           (fontsloth-font-metrics primary space-id 35.0)))
           (max-width (+ a-advance space-advance 1.0)))
      (fontsloth-layout-reset
       layout (fontsloth-layout-settings-create :max-width max-width))
      (fontsloth-layout-append
       layout (list primary fallback)
       (fontsloth-layout-text-style-create
        :text (concat "A " (string character)) :px 35.0 :font-index 0
        :fallback-font-indices '(1)))
      (should (= 2 (fontsloth-layout-lines layout)))
      (should (= 3 (length (fontsloth-layout-finalize layout)))))))

(ert-deftest fontsloth-layout-test-logical-metadata ()
  "Record logical text indices and bidi levels on positioned glyphs."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let* ((fallback-path (fontsloth-test--fixture-font "fontsloth-test.ttf"))
         (primary (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
         (fallback (fontsloth-load-font fallback-path :cache 'bypass))
         (character #x1f600)
         (layout (fontsloth-layout-create)))
    (skip-unless (and (f-exists-p fallback-path)
                      (fontsloth-font-has-glyph-p primary ?A)
                      (not (fontsloth-font-has-glyph-p primary character))
                      (fontsloth-font-has-glyph-p fallback character)))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (fontsloth-layout-append
     layout (list primary fallback)
     (fontsloth-layout-text-style-create
      :text (concat "A" (string character)) :px 35.0 :font-index 0
      :fallback-font-indices '(1)))
    (let ((output (fontsloth-layout-finalize layout)))
      (should (= 2 (length output)))
      (cl-loop for position across (vconcat output)
               for expected-index from 0 do
               (should (= expected-index
                          (fontsloth-layout-glyph-position-logical-index
                           position)))
               (should (= 0 (fontsloth-layout-glyph-position-bidi-level
                             position))))
      (should (= 1 (fontsloth-layout-glyph-position-font-index
                    (elt output 1)))))))

(defun fontsloth-layout-test--bidi-oracle (text &optional direction)
  "Return (LEVELS ORDER PARENTS) for TEXT from the bidi resolver."
  (let* ((levels (car (fontsloth-layout-bidi-resolve text direction)))
         (order (fontsloth-layout-bidi-reorder levels))
         (chars (vconcat text)))
    (list levels order
          (mapcar (lambda (index) (aref chars index)) order))))

(ert-deftest fontsloth-layout-test-bidi-rtl ()
  "Reverse a pure RTL line while preserving logical metadata."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let* ((text "אבג")
         (oracle (fontsloth-layout-test--bidi-oracle text))
         (levels (nth 0 oracle))
         (order (nth 1 oracle))
         (parents (nth 2 oracle))
         (font (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
         (layout (fontsloth-layout-create)))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (fontsloth-layout-append
     layout (list font)
     (fontsloth-layout-text-style-create
      :text text :px 35.0 :font-index 0
      :placeholder-character ?A))
    (let ((output (fontsloth-layout-finalize layout)))
      (should (= 3 (length output)))
      (should (equal (mapcar #'fontsloth-layout-glyph-position-parent output)
                     parents))
      (should (equal (mapcar #'fontsloth-layout-glyph-position-logical-index
                             output)
                     order))
      (should (equal (mapcar #'fontsloth-layout-glyph-position-bidi-level
                             output)
                     (append levels nil))))))

(ert-deftest fontsloth-layout-test-bidi-mixed-ltr-base ()
  "Reverse only the RTL run in an LTR paragraph."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let* ((text "Aאב")
         (oracle (fontsloth-layout-test--bidi-oracle text))
         (levels (nth 0 oracle))
         (order (nth 1 oracle))
         (parents (nth 2 oracle))
         (font (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
         (layout (fontsloth-layout-create)))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (fontsloth-layout-append
     layout (list font)
     (fontsloth-layout-text-style-create
      :text text :px 35.0 :font-index 0
      :placeholder-character ?A))
    (let ((output (fontsloth-layout-finalize layout)))
      (should (= 3 (length output)))
      (should (equal (mapcar #'fontsloth-layout-glyph-position-parent output)
                     parents))
      (should (equal (mapcar #'fontsloth-layout-glyph-position-logical-index
                             output)
                     order))
      (should (equal (mapcar #'fontsloth-layout-glyph-position-bidi-level
                             output)
                     (append levels nil))))))

(ert-deftest fontsloth-layout-test-bidi-mirroring ()
  "Render the mirrored glyph for an odd-level character."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let* ((font (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
         (left (string-to-char "("))
         (right (string-to-char ")"))
         (right-id (fontsloth-font-glyph-id font right))
         (layout (fontsloth-layout-create)))
    (skip-unless (and (fontsloth-font-has-glyph-p font left)
                      (fontsloth-font-has-glyph-p font right)))
    (fontsloth-layout-reset layout (fontsloth-layout-settings-create))
    (fontsloth-layout-append
     layout (list font)
     (fontsloth-layout-text-style-create
      :text (concat "א" (string left)) :px 35.0 :font-index 0
      :placeholder-character ?A))
    (let ((output (fontsloth-layout-finalize layout)))
      (should (= 2 (length output)))
      (let ((position (elt output 0)))
        (should (= left (fontsloth-layout-glyph-position-parent position)))
        (should (= right-id
                   (fontsloth-layout-glyph-raster-config-glyph-id
                    (fontsloth-layout-glyph-position-key position))))))))

(ert-deftest fontsloth-layout-test-bidi-directional-alignment ()
  "Align a start-aligned RTL line to the right."
  (skip-unless (f-exists-p fontsloth-layout-test--font))
  (let* ((font (fontsloth-load-font fontsloth-layout-test--font :cache 'bypass))
         (layout (fontsloth-layout-create)))
    (fontsloth-layout-reset
     layout (fontsloth-layout-settings-create
             :max-width 200.0 :horizontal-align 'start))
    (fontsloth-layout-append
     layout (list font)
     (fontsloth-layout-text-style-create
      :text "אב" :px 35.0 :font-index 0 :placeholder-character ?A))
    (let ((output (fontsloth-layout-finalize layout)))
      (should (= 2 (length output)))
      (should (> (fontsloth-layout-glyph-position-x (elt output 0)) 0.0)))))

(ert-deftest fontsloth-layout-test-line-l1 ()
  "L1 resets separators and trailing whitespace per line."
  (let* ((glyphs (list
                  (fontsloth-layout-glyph-position-create
                   :parent ?A :bidi-level 2 :bidi-base-level 1)
                  (fontsloth-layout-glyph-position-create
                   :parent ?\s :bidi-level 2 :bidi-base-level 1)
                  (fontsloth-layout-glyph-position-create
                   :parent ?\t :bidi-level 2 :bidi-base-level 1)
                  (fontsloth-layout-glyph-position-create
                   :parent ?A :bidi-level 2 :bidi-base-level 1)))
         (trailing (list
                    (fontsloth-layout-glyph-position-create
                     :parent ?A :bidi-level 2 :bidi-base-level 1)
                    (fontsloth-layout-glyph-position-create
                     :parent #x2066 :bidi-level 2 :bidi-base-level 1)
                    (fontsloth-layout-glyph-position-create
                     :parent ?\s :bidi-level 2 :bidi-base-level 1))))
    (fontsloth-layout--apply-line-l1 glyphs)
    (should (= 2 (fontsloth-layout-glyph-position-bidi-level (nth 0 glyphs))))
    (should (= 1 (fontsloth-layout-glyph-position-bidi-level (nth 1 glyphs))))
    (should (= 1 (fontsloth-layout-glyph-position-bidi-level (nth 2 glyphs))))
    (should (= 2 (fontsloth-layout-glyph-position-bidi-level (nth 3 glyphs))))
    (fontsloth-layout--apply-line-l1 trailing)
    (should (= 2 (fontsloth-layout-glyph-position-bidi-level (nth 0 trailing))))
    (should (= 1 (fontsloth-layout-glyph-position-bidi-level (nth 1 trailing))))
    (should (= 1 (fontsloth-layout-glyph-position-bidi-level (nth 2 trailing))))
    (let ((mixed (list
                  (fontsloth-layout-glyph-position-create
                   :parent ?\s :bidi-level 2 :bidi-base-level 0)
                  (fontsloth-layout-glyph-position-create
                   :parent ?\s :bidi-level 2 :bidi-base-level 1))))
      (fontsloth-layout--apply-line-l1 mixed)
      (should (= 0 (fontsloth-layout-glyph-position-bidi-level
                    (nth 0 mixed))))
      (should (= 1 (fontsloth-layout-glyph-position-bidi-level
                    (nth 1 mixed)))))))

(ert-deftest fontsloth-layout-test-shaping-offsets ()
  "Shaped mark and base offsets reach the final glyph positions.
`مَ' gives the fatha dx 101 and dy -76, and `र्क' gives its second glyph
dx -221.  At units-per-em scale layout must place each glyph at its
outline offset plus the shaped offset."
  (let ((arabic (fontsloth-test--fixture-font
                 "NotoSansArabic-Regular-subset.otf")))
    (skip-unless (f-exists-p arabic))
    (let* ((font (fontsloth-load-font arabic :cache 'bypass))
           (px (fontsloth-font-units-per-em font))
           (text "مَ")
           (shaped (fontsloth-shape-glyphs font text nil nil nil))
           (base-id (fontsloth-shape-glyph-glyph-id (car shaped)))
           (fatha (cl-find 208 shaped
                           :key #'fontsloth-shape-glyph-glyph-id))
           (position (fontsloth-layout-test--shaped-position
                      font text 208))
           (base-position (fontsloth-layout-test--shaped-position
                           font text base-id))
           (metrics (fontsloth-font-metrics font 208 px))
           (base-metrics (fontsloth-font-metrics font base-id px)))
      (should fatha)
      (should (= base-id 64))
      (should (= 101 (fontsloth-shape-glyph-x-offset fatha)))
      (should (= -76 (fontsloth-shape-glyph-y-offset fatha)))
      (should position)
      (should base-position)
      ;; The line baseline cancels in the difference, so this pins the
      ;; shaped dy rather than the line's own vertical shift.
      (should (= (- (fontsloth-layout-glyph-position-y position)
                    (fontsloth-layout-glyph-position-y base-position))
                 (- (+ (fontsloth-metrics-ymin metrics) -76)
                    (fontsloth-metrics-ymin base-metrics))))
      (should (= (+ (fontsloth-metrics-xmin metrics) 101)
                 (fontsloth-layout-glyph-position-x-offset position)))))
  (let ((devanagari (fontsloth-test--fixture-font
                     "NotoSansDevanagari-Regular-subset.otf")))
    (skip-unless (f-exists-p devanagari))
    (let* ((font (fontsloth-load-font devanagari :cache 'bypass))
           (px (fontsloth-font-units-per-em font))
           (shaped (fontsloth-shape-glyphs font "र्क" "deva" nil nil))
           (mark (cl-find 145 shaped
                          :key #'fontsloth-shape-glyph-glyph-id))
           (position (fontsloth-layout-test--shaped-position
                      font "र्क" 145))
           (metrics (fontsloth-font-metrics font 145 px)))
      (should mark)
      (should (= -221 (fontsloth-shape-glyph-x-offset mark)))
      (should position)
      (should (= (+ (fontsloth-metrics-xmin metrics) -221)
                 (fontsloth-layout-glyph-position-x-offset position))))))

(ert-deftest fontsloth-layout-test-shaping-advance ()
  "A shaped advance adjustment reaches the layout glyph's advance.
`हिन्दी' shortens one glyph by 49 units.  At units-per-em scale the
layout advance is the font advance plus that adjustment."
  (let ((path (fontsloth-test--fixture-font
               "NotoSansDevanagari-Regular-subset.otf")))
    (skip-unless (f-exists-p path))
    (let* ((font (fontsloth-load-font path :cache 'bypass))
           (px (fontsloth-font-units-per-em font))
           (text "हिन्दी")
           (shaped (fontsloth-shape-glyphs font text "deva" nil nil))
           (adjusted (cl-find-if
                      (lambda (glyph)
                        (/= 0 (fontsloth-shape-glyph-x-advance glyph)))
                      shaped))
           (glyph-id (fontsloth-shape-glyph-glyph-id adjusted))
           (position (fontsloth-layout-test--shaped-position
                      font text glyph-id))
           (metrics (fontsloth-font-metrics font glyph-id px)))
      (should adjusted)
      (should position)
      (should (= (+ (round (fontsloth-metrics-advance-width metrics))
                    (fontsloth-shape-glyph-x-advance adjusted))
                 (fontsloth-layout-glyph-position-advance position))))))

(provide 'fontsloth-layout-test)
;;; fontsloth-layout-test.el ends here
