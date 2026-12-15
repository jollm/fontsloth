;;; fontsloth-otf.el --- Elisp otf/ttf bindat parser -*- lexical-binding: t -*-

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

;; fontsloth-otf (this file): uses bindat to parse otf/ttf files

;; To use this module by itself, load and enable it as follows:
;;   (use-package fontsloth-otf)
;;

;;; Code:

(defvar bindat--v)
(require 'bindat)
(require 'cl-lib)

(require 'fontsloth-log)
(require 'fontsloth-otf--mac-names)
(require 'fontsloth-otf-)
(require 'fontsloth-otf-cff)
(require 'fontsloth-otf-cff2)
(require 'fontsloth-otf-glyf)
(require 'fontsloth-otf-gvar)
(require 'fontsloth-otf-hvar)
(require 'fontsloth-otf-kern)
(require 'fontsloth-otf-typo)
(require 'fontsloth-otf-var)
(require 'fontsloth-woff)

(defvar fontsloth-otf--header-spec
  (bindat-type
    (sfnt-version str 4)
    (num-tables uint 16)
    (search-range uint 16)
    (entry-selector uint 16)
    (range-shift uint 16))
  "Bindat spec for the OTF/TTF table directory header.
see URL https://docs.microsoft.com/en-us/typography/opentype/spec/otff#tabledirectory")

(defvar fontsloth-otf--sfnt-start 0
  "Offset of the selected sfnt face in the current font file.")

(defvar fontsloth-otf--maybe-woff-header-spec
  (bindat-type
    (--sig str 4)
    (_ unit (progn (setq bindat-idx fontsloth-otf--sfnt-start) nil))
    (_ type
       (if (equal "wOFF" --sig)
           fontsloth-woff--header-spec
         fontsloth-otf--header-spec))))

(defvar fontsloth-otf--table-props-spec
  (bindat-type
    (tag str 4)
    (checksum uint 32)
    (offset uint 32)
    (length uint 32))
  "Bindat spec for a single entry in the OTF/TTF table directory.
see URL https://docs.microsoft.com/en-us/typography/opentype/spec/otff#tabledirectory")

(defvar fontsloth-otf--tables-spec
  (bindat-type
    (header type fontsloth-otf--maybe-woff-header-spec)
    (table-props repeat (alist-get 'num-tables header)
                 type (if (equal "wOFF" (alist-get 'signature header))
                          fontsloth-woff--table-props-spec
                        fontsloth-otf--table-props-spec)))
  "Bindat spec for the OTF/TTF table directory, including the header.
see URL https://docs.microsoft.com/en-us/typography/opentype/spec/otff#tabledirectory")

(bindat-defmacro ttf-fixed ()
  "Fixed signed 32 bit integer with 16 fractional bits."
  (let ((bl (make-symbol "bitlen")))
    `(let ((,bl 32))
       (struct :pack-var v
               (v sint ,bl nil :pack-val v ; TODO pack correctly
                  )
               :unpack-val
               (+ (/ v (ash 1 16))
                  (/ (* 1.0 (logand v #xffff)) #x10000))))))

(bindat-defmacro v16.16 ()
  "Version16Dot16 OTF/TTF version number format."
  (let ((bl (make-symbol "bitlen")))
    `(let ((,bl 32))
       (struct :pack-var v
               (v sint ,bl nil :pack-val v ; TODO pack correctly
                  )
               :unpack-val
               (+ (/ v (ash 1 16))
                  (let ((frac (logand v #xffff)))
                    (if (= 0 frac) frac
                      (/ frac (expt 10.0 (1+ (truncate (log frac 10))))))))))))

(bindat-defmacro f-2.14 ()
  "Fixed signed 16 bit integer with 14 fractional bits."
  (let ((bl (make-symbol "bitlen")))
    `(let ((,bl 16))
       (struct :pack-var v
               (v sint ,bl nil :pack-val v ; TODO pack correctly
                  )
               :unpack-val
               (+ (/ v (ash 1 14))
                  (/ (* 1.0 (logand v #x3fff)) #x4000))))))

(defvar fontsloth-otf--head-spec
  (bindat-type
    (major-version uint 16)
    (minor-version uint 16)
    (font-revision ttf-fixed)
    (checksum-adjustment uint 32)
    (magic-number uint 32)
    (flags uint 16)
    (units-per-em uint 16)
    (created uint 64)
    (modified uint 64)
    (x-min sint 16 nil)
    (y-min sint 16 nil)
    (x-max sint 16 nil)
    (y-max sint 16 nil)
    (mac-style uint 16)
    (lowest-rec-ppem uint 16)
    (font-direction-hint uint 16)
    (index-to-loc-format sint 16 nil)
    (glyph-data-format uint 16))
  "Bindat spec for the OTF/TTF head table.
see URL https://docs.microsoft.com/en-us/typography/opentype/spec/head")

(defvar fontsloth-otf--maxp-spec
  (bindat-type
    (version v16.16)
    (num-glyphs uint 16)
    (max-points uint 16)
    (max-contours uint 16)
    (max-composite-points uint 16)
    (max-composite-contours uint 16)
    (max-zones uint 16)
    (max-twilight-points uint 16)
    (max-storage uint 16)
    (max-function-defs uint 16)
    (max-instruction-defs uint 16)
    (max-stack-elements uint 16)
    (max-size-of-instructions uint 16)
    (max-component-elements uint 16)
    (max-component-depth uint 16))
  "Bindat spec for the OTF/TTF maxp table.
see URL https://docs.microsoft.com/en-us/typography/opentype/spec/maxp")

(defvar fontsloth-otf--hhea-spec
  (bindat-type
    (version ttf-fixed)
    (ascent sint 16 nil)
    (descent sint 16 nil)
    (line-gap sint 16 nil)
    (advance-width-max uint 16)
    (min-left-side-bearing sint 16 nil)
    (min-right-side-bearing sint 16 nil)
    (x-max-extent sint 16 nil)
    (caret-slope-rise sint 16 nil)
    (caret-slope-run sint 16 nil)
    (caret-offset sint 16 nil)
    (reserved-0 uint 16) (reserved-1 uint 16)
    (reserved-2 uint 16) (reserved-3 uint 16)
    (metric-data-format sint 16 nil)
    (num-of-long-hor-metrics uint 16))
  "Bindat spec for the OTF/TTF hhea table.
see URL https://docs.microsoft.com/en-us/typography/opentype/spec/hhea")

(defvar fontsloth-otf--current-font-bytes nil)
(defvar fontsloth-otf--current-tables nil)
(defvar fontsloth-otf--current-font nil
  "The explicitly current `fontsloth-otf-font', if any.
Bind this with `fontsloth-otf-with-font' rather than setting it directly.")

(cl-defstruct
    (fontsloth-otf-font
     (:constructor fontsloth-otf-font-create)
     (:copier nil))
  "A loaded OTF/TTF font's parsed tables and a hash of the source bytes."
  (tables nil :type hash-table
          :documentation "tag -> parsed table data")
  (bytes nil :type string
         :documentation "Raw bytes during parsing, nil after the load completes")
  (hash nil :type string
        :documentation "SHA-1 of the original font bytes"))

(defsubst fontsloth-otf--font-tables (font)
  "Return FONT's table map, or the dynamically current map when FONT is nil."
  (if font (fontsloth-otf-font-tables font) fontsloth-otf--current-tables))

(defsubst fontsloth-otf--font-bytes (font)
  "Return FONT's raw bytes, or the dynamically current bytes when FONT is nil."
  (if font (fontsloth-otf-font-bytes font) fontsloth-otf--current-font-bytes))

(defmacro fontsloth-otf-with-font (font &rest body)
  "Evaluate BODY with FONT as the current font.
When FONT is nil, keep the existing dynamic font context."
  (declare (indent 1) (debug (form body)))
  (let ((f (make-symbol "font")))
    `(let* ((,f ,font)
            (fontsloth-otf--current-font (or ,f fontsloth-otf--current-font))
            (fontsloth-otf--current-tables
             (if ,f (fontsloth-otf-font-tables ,f)
               fontsloth-otf--current-tables))
            (fontsloth-otf--current-font-bytes
             (if ,f (fontsloth-otf-font-bytes ,f)
               fontsloth-otf--current-font-bytes)))
       ,@body)))

(defun fontsloth-otf--get-table-value (field tag &optional font)
  "Get FIELD from TAG in FONT's tables, or the current tables when FONT is nil.
FIELD the table field
TAG the table tag
FONT an optional `fontsloth-otf-font'"
  (alist-get field (gethash tag (fontsloth-otf--font-tables font))))

(defvar fontsloth-otf--hmtx-spec
  (cl-flet ((num-hor-metrics ()
              (fontsloth-otf--get-table-value 'num-of-long-hor-metrics "hhea"))
            (num-glyphs ()
              (fontsloth-otf--get-table-value 'num-glyphs "maxp")))
    (bindat-type
      (hmetrics vec (num-hor-metrics)
        type (bindat-type
               (advance-width uint 16)
               (left-side-bearing sint 16 nil)))
      (left-side-bearing vec (- (num-glyphs) (num-hor-metrics))
        sint 16 nil)))
  "Bindat spec for the OTF/TTF hmtx table.
see URL https://docs.microsoft.com/en-us/typography/opentype/spec/hmtx")

(defvar fontsloth-otf--loca-spec
  (bindat-type
    (glyph-index-to-location
     vec (1+ (fontsloth-otf--get-table-value 'num-glyphs "maxp"))
     type (if (eq 0
                  (fontsloth-otf--get-table-value 'index-to-loc-format "head"))
              (bindat-type
                :pack-var v
                (loc uint 16 :pack-val (ash v -1))
                :unpack-val (ash loc 1))
            (bindat-type uint 32))))
  "Bindat spec for the TrueType loca table.
see URL https://docs.microsoft.com/en-us/typography/opentype/spec/loca")

(defun fontsloth-otf--has-missing-char? (glyph-locations)
  "Test whether the first glyph in glyf is the missing character.
GLYPH-LOCATIONS sequence of glyph locations from the loca table"
  (not (eq (elt glyph-locations 0)
           (elt glyph-locations 1))))

(defun fontsloth-otf--glyph-data-range (index glyph-locations)
  "Calculate data range of glyph `index' in glyf given glyph-locations.
INDEX the glyph index
GLYPH-LOCATIONS sequence of glyph locations from the loca table"
  (let ((range (- (elt glyph-locations (1+ index))
                  (elt glyph-locations index))))
    (unless (>= 0 range) range)))

(defun fontsloth-otf--simple-glyf-flag (sym byte)
  "Return flag in BYTE matching SYM.

SYM ::= one of
  on-curve-point
  x-short-vector
  y-short-vector
  repeat
  x-is-same-or-pos-x-short-vec
  y-is-same-or-pos-y-short-vec
  overlap-simple
  reserved"
  (cl-case sym
    (on-curve-point (eq 1 (logand 1 byte)))
    (x-short-vector (eq 2 (logand 2 byte)))
    (y-short-vector (eq 4 (logand 4 byte)))
    (repeat (eq 8 (logand 8 byte)))
    (x-is-same-or-pos-x-short-vec (eq 16 (logand 16 byte)))
    (y-is-same-or-pos-y-short-vec (eq 32 (logand 32 byte)))
    (overlap-simple (eq 64 (logand 64 byte)))
    (reserved (eq 128 (logand 128 byte)))))

;; TODO compute-x and compute-y could be done with a macro or wrapper fn

(defun fontsloth-otf--prev-coord (prev idx)
  "Return the previous coord given seq PREV and IDX."
  (if (= 0 idx) 0
    (elt prev (1- idx))))

;; TODO: determine how to make bindat vec with dynamically determined
;; types efficient
(defun fontsloth-otf--make-simple-glyf-flags-vec (num-points)
  "Make a simple glyf flags vector with NUM-POINTS flags."
  (cl-loop for i from 0 below num-points
           with flag-repeat-counter = 0
           with flag-to-repeat = nil
           with res = (make-vector num-points 0)
           do (if (>= 0 flag-repeat-counter)
                  (let* ((flag (bindat--unpack-u8))
                         (repeat (when (fontsloth-otf--simple-glyf-flag 'repeat flag)
                                   (bindat--unpack-u8))))
                    (when repeat
                      (setf flag-repeat-counter repeat
                            flag-to-repeat flag))
                    (aset res i flag))
                (aset res i flag-to-repeat)
                (cl-decf flag-repeat-counter))
           finally return res))

;; TODO: determine how to make bindat vec with dynamically determined
;; types efficient
(defun fontsloth-otf--make-simple-glyf-coords-vec
    (flags num-points short-vec is-same)
  "Given FLAGS, make a simple glyf coords vector with NUM-POINTS coords.

SHORT-VEC ::= the flag to check for short-vector
IS-SAME ::= the flag to check for is-same-or-pos-short-vec"
  (cl-loop for i from 0 below num-points
           for flag = (elt flags i)
           for short-vector = (fontsloth-otf--simple-glyf-flag short-vec flag)
           for is-same-or-pos-short-vec = (fontsloth-otf--simple-glyf-flag
                                           is-same flag)
           for dx = (if short-vector
                        (if is-same-or-pos-short-vec
                            (bindat--unpack-u8)
                          (- (bindat--unpack-u8)))
                      (if is-same-or-pos-short-vec
                          0
                        (let ((n (bindat--unpack-u16))
                              (max (ash 1 (1- 16))))
                          (if (>= n max) (- n (+ max max)) n))))
           with res = (make-vector num-points 0)
           do (aset res i (+ dx (fontsloth-otf--prev-coord res i)))
           finally return res))

(defun fontsloth-otf--make-simple-glyf-data-spec (num-contours range)
  "Given number of contours make a bindat spec to parse simple glyph data.
NUM-CONTOURS number of contours for the glyph, positive for simple data
RANGE length in bytes from loca for data, excluding header size"
  (let ((fill-to))
    (bindat-type
      (_ unit (progn (setf fill-to (+ bindat-idx range)) nil))
      (end-pts vec num-contours uint 16)
      (instruction-length uint 16)
      (instructions vec instruction-length uint 8)
      (num-points unit (1+ (elt end-pts (1- num-contours))))
      (flags unit (fontsloth-otf--make-simple-glyf-flags-vec num-points))
      (x-coords unit (fontsloth-otf--make-simple-glyf-coords-vec
                      flags num-points
                      'x-short-vector 'x-is-same-or-pos-x-short-vec))
      (y-coords unit (fontsloth-otf--make-simple-glyf-coords-vec
                      flags num-points
                      'y-short-vector 'y-is-same-or-pos-y-short-vec))
      (_ fill (- fill-to bindat-idx)))))

(defvar fontsloth-otf--component-flag-spec
  (bindat-type
    :pack-var f
    (word uint 16 :pack-val f)           ; TODO pack properly
    :unpack-val
    `((args-are-words . ,(= 1 (logand 1 word)))
      (args-are-xy . ,(= 2 (logand 2 word)))
      (round-xy-to-grid . ,(= 4 (logand 4 word)))
      (we-have-a-scale . ,(= 8 (logand 8 word)))
      (more-components . ,(= 32 (logand 32 word)))
      (we-have-an-xy-scale . ,(= 64 (logand 64 word)))
      (we-have-a-two-by-two . ,(= 128 (logand 128 word)))
      (we-have-instructions . ,(= 256 (logand 256 word)))
      (use-my-metrics . ,(= 512 (logand 512 word)))
      (overlap-compound . ,(= 1024 (logand 1024 word))))))

(defun fontsloth-otf--make-component-argument-spec (flags)
  "Given FLAGS, make a bindat spec to for a component-argument."
  (pcase `(,(alist-get 'args-are-words flags)
           ,(alist-get 'args-are-xy flags))
    ('(t t) (bindat-type sint 16 nil))
    ('(t nil) (bindat-type uint 16))
    ('(nil t) (bindat-type sint 8 nil))
    ('(nil nil) (bindat-type uint 8))))

(defun fontsloth-otf--make-transform-option-spec (flags)
  "Given FLAGS, make a bindat spec to for a transform-option."
  (pcase `(,(alist-get 'we-have-a-scale flags)
           ,(alist-get 'we-have-an-xy-scale flags)
           ,(alist-get 'we-have-a-two-by-two flags))
    ('(nil nil nil) (bindat-type
                      (a unit 1.0) (b unit 0.0)
                      (c unit 0.0) (d unit 1.0)))
    ('(t nil nil) (bindat-type
                    (a f-2.14) (b unit 0.0)
                    (c unit 0.0) (d unit a)))
    ('(nil t nil) (bindat-type
                    (a f-2.14) (b unit 0.0)
                    (c unit 0.0) (d f-2.14)))
    ('(nil nil t) (bindat-type
                    (a f-2.14) (b f-2.14)
                    (c f-2.14) (d f-2.14)))))

(defun fontsloth-otf--make-composite-glyf-data-spec (range)
  "Given RANGE make a bindat spec to parse composite glyph data.
RANGE length in bytes from loca for data, excluding header size"
  (let ((component-start) (fill-to))
    (bindat-type
      (_ unit (progn (setf component-start bindat-idx
                           fill-to (+ bindat-idx range)) nil))
      (flags type fontsloth-otf--component-flag-spec)
      (glyph-id uint 16)
      (argument1 type (fontsloth-otf--make-component-argument-spec flags))
      (argument2 type (fontsloth-otf--make-component-argument-spec flags))
      (transform-option type (fontsloth-otf--make-transform-option-spec flags))
      (next-component type (if (alist-get 'more-components flags)
                               (fontsloth-otf--make-composite-glyf-data-spec
                                (- range (- bindat-idx component-start)))
                             (bindat-type (_ unit nil))))
      ;; TODO: we-have-instructions
      (_ fill (- fill-to bindat-idx)))))

(defun fontsloth-otf--unpack-s16 ()
  "Read a signed 16-bit big-endian integer at `bindat-idx'."
  (let ((n (bindat--unpack-u16)))
    (if (>= n #x8000) (- n #x10000) n)))

(defun fontsloth-otf--unpack-f2dot14 ()
  "Read a signed 16.14 fixed value at `bindat-idx'.
Matches the historical `f-2.14' bindat type used by the composite spec."
  (let ((v (fontsloth-otf--unpack-s16)))
    (+ (/ v (ash 1 14))
       (/ (* 1.0 (logand v #x3fff)) #x4000))))

(defun fontsloth-otf--unpack-simple-glyf-data (num-contours range)
  "Read simple glyf data for NUM-CONTOURS points of RANGE bytes.
Returns the same alist shape as the former dynamic bindat spec."
  (let* ((start bindat-idx)
         (end (+ start range))
         (end-pts (make-vector num-contours 0))
         (instruction-length nil)
         (instructions nil)
         (num-points 0)
         (flags (make-vector 0 0))
         (x-coords (make-vector 0 0))
         (y-coords (make-vector 0 0)))
    (dotimes (i num-contours)
      (aset end-pts i (bindat--unpack-u16)))
    (setq instruction-length (bindat--unpack-u16))
    (setq instructions (make-vector instruction-length 0))
    (dotimes (i instruction-length)
      (aset instructions i (bindat--unpack-u8)))
    (when (> num-contours 0)
      (setq num-points (1+ (aref end-pts (1- num-contours))))
      (setq flags (fontsloth-otf--make-simple-glyf-flags-vec num-points))
      (setq x-coords
            (fontsloth-otf--make-simple-glyf-coords-vec
             flags num-points 'x-short-vector 'x-is-same-or-pos-x-short-vec))
      (setq y-coords
            (fontsloth-otf--make-simple-glyf-coords-vec
             flags num-points 'y-short-vector 'y-is-same-or-pos-y-short-vec)))
    ;; Glyph records are padded to the loca range.
    (setq bindat-idx end)
    (list (cons 'end-pts end-pts)
          (cons 'instruction-length instruction-length)
          (cons 'instructions instructions)
          (cons 'num-points num-points)
          (cons 'flags flags)
          (cons 'x-coords x-coords)
          (cons 'y-coords y-coords))))

(defun fontsloth-otf--unpack-component-flags ()
  "Read a composite component flag word into the historical alist."
  (let ((word (bindat--unpack-u16)))
    (list (cons 'args-are-words (/= 0 (logand 1 word)))
          (cons 'args-are-xy (/= 0 (logand 2 word)))
          (cons 'round-xy-to-grid (/= 0 (logand 4 word)))
          (cons 'we-have-a-scale (/= 0 (logand 8 word)))
          (cons 'more-components (/= 0 (logand 32 word)))
          (cons 'we-have-an-xy-scale (/= 0 (logand 64 word)))
          (cons 'we-have-a-two-by-two (/= 0 (logand 128 word)))
          (cons 'we-have-instructions (/= 0 (logand 256 word)))
          (cons 'use-my-metrics (/= 0 (logand 512 word)))
          (cons 'overlap-compound (/= 0 (logand 1024 word))))))

(defun fontsloth-otf--unpack-component-argument (flags)
  "Read one component argument according to FLAGS."
  (let ((words (alist-get 'args-are-words flags))
        (xy (alist-get 'args-are-xy flags)))
    (cond ((and words xy) (fontsloth-otf--unpack-s16))
          (words (bindat--unpack-u16))
          (xy (let ((n (bindat--unpack-u8)))
                (if (>= n #x80) (- n #x100) n)))
          (t (bindat--unpack-u8)))))

(defun fontsloth-otf--unpack-transform-option (flags)
  "Read a component transform option according to FLAGS."
  (cond
   ((alist-get 'we-have-a-scale flags)
    (let ((a (fontsloth-otf--unpack-f2dot14)))
      (list (cons 'a a) (cons 'b 0.0) (cons 'c 0.0) (cons 'd a))))
   ((alist-get 'we-have-an-xy-scale flags)
    (let ((a (fontsloth-otf--unpack-f2dot14))
          (d (fontsloth-otf--unpack-f2dot14)))
      (list (cons 'a a) (cons 'b 0.0) (cons 'c 0.0) (cons 'd d))))
   ((alist-get 'we-have-a-two-by-two flags)
    (list (cons 'a (fontsloth-otf--unpack-f2dot14))
          (cons 'b (fontsloth-otf--unpack-f2dot14))
          (cons 'c (fontsloth-otf--unpack-f2dot14))
          (cons 'd (fontsloth-otf--unpack-f2dot14))))
   (t (list (cons 'a 1.0) (cons 'b 0.0)
            (cons 'c 0.0) (cons 'd 1.0)))))

(defun fontsloth-otf--unpack-composite-glyf-data (range)
  "Read composite glyf data of RANGE bytes at `bindat-idx'."
  (let ((end (+ bindat-idx range)))
    (cl-labels
        ((read-component ()
           (let* ((flags (fontsloth-otf--unpack-component-flags))
                  (glyph-id (bindat--unpack-u16))
                  (argument1 (fontsloth-otf--unpack-component-argument flags))
                  (argument2 (fontsloth-otf--unpack-component-argument flags))
                  (transform (fontsloth-otf--unpack-transform-option flags))
                  (next (when (alist-get 'more-components flags)
                          (read-component))))
             (list (cons 'flags flags)
                   (cons 'glyph-id glyph-id)
                   (cons 'argument1 argument1)
                   (cons 'argument2 argument2)
                   (cons 'transform-option transform)
                   (cons 'next-component next)))))
      (prog1 (read-component)
        ;; Skip any instructions/padding to the next glyph.
        (setq bindat-idx end)))))

(defun fontsloth-otf--unpack-glyf-glyphs ()
  "Read every glyph in the current glyf table.
Uses the loca and maxp tables from the dynamically current font."
  (let* ((loca (fontsloth-otf--get-table-value
                'glyph-index-to-location "loca"))
         (num-glyphs (fontsloth-otf--get-table-value 'num-glyphs "maxp"))
         (glyphs (make-vector num-glyphs nil)))
    (dotimes (glyph-id num-glyphs)
      (let ((range (fontsloth-otf--glyph-data-range glyph-id loca)))
        (if (null range)
            (aset glyphs glyph-id '((missing . missing-char)))
          (let* ((start bindat-idx)
                 (number-of-contours (fontsloth-otf--unpack-s16))
                 (x-min (fontsloth-otf--unpack-s16))
                 (y-min (fontsloth-otf--unpack-s16))
                 (x-max (fontsloth-otf--unpack-s16))
                 (y-max (fontsloth-otf--unpack-s16))
                 (data-range (- range 10))
                 (data (if (> 0 number-of-contours)
                           (fontsloth-otf--unpack-composite-glyf-data
                            data-range)
                         (fontsloth-otf--unpack-simple-glyf-data
                          number-of-contours data-range))))
            (aset glyphs glyph-id
                  (list (cons 'number-of-contours number-of-contours)
                        (cons 'x-min x-min)
                        (cons 'y-min y-min)
                        (cons 'x-max x-max)
                        (cons 'y-max y-max)
                        (cons 'data data)))
            (setq bindat-idx (+ start range))))))
    glyphs))

(defvar fontsloth-otf--glyf-spec
  (bindat-type
    (glyphs unit (fontsloth-otf--unpack-glyf-glyphs)))
  "Bindat spec for the TrueType glyf table.
see URL https://docs.microsoft.com/en-us/typography/opentype/spec/glyf")

(defvar fontsloth-otf--format0-spec
  (let ((header-size 6))                ; includes format uint 16
    (bindat-type
      (length uint 16)
      (language uint 16)
      (data vec (max 0 (- length header-size)) uint 8)))
  "Bindat spec for the Format 0 section of the cmap table.
see URL https://docs.microsoft.com/en-us/typography/opentype/spec/cmap#format-0-byte-encoding-table")

(defvar fontsloth-otf--format6-spec
  (bindat-type
    (length uint 16)
    (language uint 16)
    (first-code uint 16)
    (entry-count uint 16)
    (data vec entry-count uint 16))
  "Bindat spec for the Format 6 section of the cmap table.
see URL https://docs.microsoft.com/en-us/typography/opentype/spec/cmap#format-6-trimmed-table-mapping")

 (defun fontsloth-otf--calc-glyph-id-offset
    (bytes char-code segment start id-range-offset-start offset)
  "Calculate the format 4 glyphid index for the given CHAR-CODE.
BYTES font with uncompressed cmap table
CHAR-CODE a format 4 char code
SEGMENT the format 4 segment
START the start char code of the current SEGMENT
ID-RANGE-OFFSET-START the absolute offset of the format 4 index data in cmap
OFFSET the current id range offset for SEGMENT"
  (if (= 0 offset)
      char-code
    (let* ((current-range-offset (* 2 segment))
           (glyphid-offset
            (+ id-range-offset-start
               current-range-offset
               offset
               (* 2 (- char-code start)))))
      (+ (ash (aref bytes glyphid-offset) 8)
         (aref bytes (1+ glyphid-offset))))))

(defun fontsloth-otf--glyph-index-map (bytes end-code
                                             start-code
                                             id-delta id-range-offset-start
                                             id-range-offset)
  "Compute the format 4 char -> glyph index mapping for each segment in cmap.
BYTES font bytes with the cmap table uncompressed.
END-CODE sequence of char end-codes from cmap
START-CODE sequence of char start-codes from cmap
ID-DELTA sequence of index deltas from cmap
ID-RANGE-OFFSET-START the absolute offset of the format 4 index data in cmap
ID-RANGE-OFFSET sequence of id range offsets from cmap"
  (cl-loop for end across end-code
           for start across start-code
           for delta across id-delta
           for offset across id-range-offset
           for i from 0
           append
           (cl-loop for c from start to end
                    collect
                    (cons c
                          (mod (+ (fontsloth-otf--calc-glyph-id-offset
                                   bytes c i start id-range-offset-start
                                   offset)
                                  delta)
                               #x10000)))))

(defun fontsloth-otf--parse-format4-cmap (bytes offset)
  "Parse the format 4 cmap section from BYTES at OFFSET.
OFFSET points just past the format field, at the length field.
Returns the historical alist fields without the leading `format' key."
  (let* ((length (fontsloth-otf--read-u16 bytes offset))
         (language (fontsloth-otf--read-u16 bytes (+ offset 2)))
         (seg-count-x2 (fontsloth-otf--read-u16 bytes (+ offset 4)))
         (seg-count (ash seg-count-x2 -1))
         (search-range (fontsloth-otf--read-u16 bytes (+ offset 6)))
         (entry-selector (fontsloth-otf--read-u16 bytes (+ offset 8)))
         (range-shift (fontsloth-otf--read-u16 bytes (+ offset 10)))
         (end-code
          (make-vector seg-count 0))
         (reserved-offset (+ offset 12 (* 2 seg-count)))
         (start-code
          (make-vector seg-count 0))
         (id-delta (make-vector seg-count 0)))
    (dotimes (i seg-count)
      (aset end-code i
            (fontsloth-otf--read-u16 bytes (+ offset 12 (* i 2)))))
    (let* ((reserved (fontsloth-otf--read-u16 bytes reserved-offset))
           (start-code-offset (+ reserved-offset 2))
           (id-delta-offset (+ start-code-offset (* 2 seg-count))))
      (dotimes (i seg-count)
        (aset start-code i
              (fontsloth-otf--read-u16 bytes (+ start-code-offset (* i 2))))
        (let ((value (fontsloth-otf--read-u16
                      bytes (+ id-delta-offset (* i 2)))))
          (aset id-delta i (if (>= value #x8000) (- value #x10000) value))))
      (let* ((id-range-offset-start (+ id-delta-offset (* 2 seg-count)))
             (id-range-offset (make-vector seg-count 0)))
        (dotimes (i seg-count)
          (aset id-range-offset i
                (fontsloth-otf--read-u16
                 bytes (+ id-range-offset-start (* i 2)))))
        (list (cons 'length length)
              (cons 'language language)
              (cons 'seg-count-x2 seg-count-x2)
              (cons 'seg-count seg-count)
              (cons 'search-range search-range)
              (cons 'entry-selector entry-selector)
              (cons 'range-shift range-shift)
              (cons 'end-code end-code)
              (cons 'reserved reserved)
              (cons 'start-code start-code)
              (cons 'id-delta id-delta)
              (cons 'id-range-offset-start id-range-offset-start)
              (cons 'id-range-offset id-range-offset)
              (cons 'glyph-index-map
                    (fontsloth-otf--glyph-index-map
                     bytes end-code start-code id-delta
                     id-range-offset-start id-range-offset)))))))

(defvar fontsloth-otf--format12-spec
  (bindat-type
    (reserved uint 16)
    (length uint 32)
    (lang uint 32)
    (count uint 32)
    (groups vec count type (bindat-type
                             (start-char-code uint 32)
                             (end-char-code uint 32)
                             (start-glyph-id uint 32))))
  "Bindat spec for the Format 12 section of the cmap table.
see URL https://docs.microsoft.com/en-us/typography/opentype/spec/cmap#format-12-segmented-coverage")

(defun fontsloth-otf--parse-cmap-subtable (bytes offset)
  "Parse one cmap subtable from BYTES at OFFSET.
Returns the historical alist shape with a leading `format' key."
  (let ((format (fontsloth-otf--read-u16 bytes offset)))
    (pcase format
      (4 (cons (cons 'format 4)
               (fontsloth-otf--parse-format4-cmap bytes (+ offset 2))))
      (0 (cons (cons 'format 0)
               (bindat-unpack fontsloth-otf--format0-spec bytes (+ offset 2))))
      (6 (cons (cons 'format 6)
               (bindat-unpack fontsloth-otf--format6-spec bytes (+ offset 2))))
      (12 (cons (cons 'format 12)
                (bindat-unpack fontsloth-otf--format12-spec
                               bytes (+ offset 2))))
      (_ (list (cons 'format format)
               (cons 'unknown-format nil))))))

(defun fontsloth-otf--parse-cmap (bytes offset)
  "Parse the cmap table from BYTES at OFFSET.
Returns the historical alist shape with `start' set to OFFSET."
  (let* ((start offset)
         (version (fontsloth-otf--read-u16 bytes offset))
         (num-tables (fontsloth-otf--read-u16 bytes (+ offset 2)))
         (encodings (make-vector num-tables nil)))
    (dotimes (i num-tables)
      (let ((record (+ offset 4 (* i 8))))
        (aset encodings i
              (list (cons 'platform-id
                          (fontsloth-otf--read-u16 bytes record))
                    (cons 'encoding-id
                          (fontsloth-otf--read-u16 bytes (+ record 2)))
                    (cons 'offset
                          (fontsloth-otf--read-u32 bytes (+ record 4)))))))
    (let ((sub-tables (make-vector num-tables nil)))
      (dotimes (i num-tables)
        (let* ((encoding (aref encodings i))
               (subtable-offset (+ start (alist-get 'offset encoding)))
               (duplicate
                (cl-loop for j below i
                         for earlier = (aref encodings j)
                         when (= (alist-get 'offset encoding)
                                 (alist-get 'offset earlier))
                         return earlier)))
          (aset sub-tables i
                (if duplicate
                    (list (cons 'duplicate duplicate))
                  (fontsloth-otf--parse-cmap-subtable
                   bytes subtable-offset)))))
      (list (cons 'start start)
            (cons 'version version)
            (cons 'num-tables num-tables)
            (cons 'encodings encodings)
            (cons 'sub-tables sub-tables)))))

(bindat-defmacro pascal-str ()
  "A pascal string, starts with non-inclusive length."
  `(struct :pack-var v
           (length uint 8 :pack-val (length v))
           (name str length :pack-val v)
           :unpack-val name))

(defvar fontsloth-otf--post-spec
  (let ((num-pascal-names 0))
    (cl-flet ((pack-idx (idx) (if (consp idx) (+ 258 (cdr idx)) idx))
              (unpack-idx (idx) (if (>= 257 idx) idx
                                  (progn (cl-incf num-pascal-names)
                                         `(pstr . ,(- idx 258))))))
      (bindat-type
        (version v16.16)
        (italic-angle ttf-fixed)
        (underline-position sint 16 nil)
        (underline-thickness sint 16 nil)
        (is-fixed-pitch uint 32)
        (min-mem-type-42 uint 32)
        (max-mem-type-42 uint 32)
        (min-mem-type-1 uint 32)
        (max-mem-type-1 uint 32)
        (name-mapping
          type (progn
                 (setf num-pascal-names 0)
                 (cond ((= 2.0 version)
                        (bindat-type
                          :pack-var v
                          (num-glyphs uint 16 :pack-val (length v))
                          (glyph-name-index vec num-glyphs uint 16
                                            :pack-val (seq-map #'pack-idx v))
                          :unpack-val (apply #'vector
                                             (seq-map #'unpack-idx
                                                      glyph-name-index))))
                       ((= 3.0 version)
                        (bindat-type unit 'no-name-information-provided))
                       (t (bindat-type unit 'unhandled-name-format)))))
        (names vec num-pascal-names pascal-str))))
  "Bindat spec for the OTF/TTF post table.
see URL https://docs.microsoft.com/en-us/typography/opentype/spec/post")

(defun fontsloth-otf--index-table-props (table-props-list)
  "Convert the `table-props-list' into a map.
TABLE-PROPS-LIST the list of table props to index"
  (let ((m (make-hash-table :test 'equal)))
    (dolist (tprops table-props-list)
      (puthash (alist-get 'tag tprops) tprops m))
    m))

(defun fontsloth-otf--read-font-bytes (path)
  "Read file at PATH as a unibyte string of raw bytes."
  (let ((file-name-handler-alist nil)
        (auto-mode-alist nil))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally path)
      (buffer-string))))

(defun fontsloth-otf--read-u32 (bytes offset)
  "Read a big-endian uint32 from BYTES at OFFSET."
  (+ (ash (aref bytes offset) 24)
     (ash (aref bytes (1+ offset)) 16)
     (ash (aref bytes (+ offset 2)) 8)
     (aref bytes (+ offset 3))))

(defun fontsloth-otf--read-u16 (bytes offset)
  "Read a big-endian uint16 from BYTES at OFFSET."
  (+ (ash (aref bytes offset) 8) (aref bytes (1+ offset))))

(defun fontsloth-otf--ttc-p (bytes)
  "Return non-nil if BYTES begin with a TTC header."
  (and (<= 4 (length bytes))
       (string-equal (substring bytes 0 4) "ttcf")))

(defun fontsloth-otf--ttc-header (bytes)
  "Validate and return TTC header data from BYTES.
Returns (MAJOR MINOR NUM-FONTS OFFSETS)."
  (unless (fontsloth-otf--ttc-p bytes)
    (error "Not a font collection"))
  (unless (<= 12 (length bytes))
    (error "Truncated TTC header"))
  (let* ((major (fontsloth-otf--read-u16 bytes 4))
         (minor (fontsloth-otf--read-u16 bytes 6))
         (num-fonts (fontsloth-otf--read-u32 bytes 8))
         (offsets-end (+ 12 (* 4 num-fonts))))
    (unless (memql major '(1 2))
      (error "Unsupported TTC version %s.%s" major minor))
    (unless (< 0 num-fonts)
      (error "TTC contains no faces"))
    (unless (<= offsets-end (length bytes))
      (error "Truncated TTC face offset table"))
    (let ((offsets (make-vector num-fonts 0)))
      (dotimes (i num-fonts)
        (let ((offset (fontsloth-otf--read-u32 bytes (+ 12 (* 4 i)))))
          (unless (and (<= offsets-end offset)
                       (< offset (length bytes)))
            (error "TTC face %s has invalid offset %s" i offset))
          (aset offsets i offset)))
      (list major minor num-fonts offsets))))

(defun fontsloth-otf--ttc-face-offset (bytes coll-index)
  "Return the face offset for COLL-INDEX in TTC BYTES."
  (pcase-let ((`(,_major ,_minor ,num-fonts ,offsets)
               (fontsloth-otf--ttc-header bytes)))
    (unless (and (integerp coll-index)
                 (<= 0 coll-index)
                 (< coll-index num-fonts))
      (error "Collection index %s out of range 0..%s"
             coll-index (1- num-fonts)))
    (aref offsets coll-index)))

(defun fontsloth-otf-ttc-num-fonts (path)
  "Return the number of faces in the font collection at PATH."
  (nth 2 (fontsloth-otf--ttc-header
          (fontsloth-otf--read-font-bytes path))))

(defun fontsloth-otf--face-offset (bytes coll-index)
  "Return the sfnt face offset for COLL-INDEX in BYTES."
  (cond ((fontsloth-otf--ttc-p bytes)
         (fontsloth-otf--ttc-face-offset bytes coll-index))
        ((= coll-index 0) 0)
        (t (error "Collection index %s given for a non-collection font"
                  coll-index))))

(defun fontsloth-otf--table-data (tag props bytes)
  "Return TAG's raw table bytes from PROPS and BYTES."
  (when-let* ((table-props (gethash tag props)))
    (let* ((data (fontsloth-woff--maybe-decompress-table table-props bytes))
           (offset (alist-get 'offset table-props))
           (length (or (alist-get 'length table-props)
                       (alist-get 'orig-length table-props))))
      (substring data offset (+ offset length)))))

(defun fontsloth-otf--parse-tables (bytes coll-index)
  "Parse font BYTES into a tag -> table map.
COLL-INDEX selects a face when BYTES is a font collection."
  (let* ((face-offset (fontsloth-otf--face-offset bytes coll-index))
         (fontsloth-otf--sfnt-start face-offset)
         (fontsloth-otf--current-tables (make-hash-table :test 'equal))
         (fontsloth-otf--current-font-bytes bytes)
         (fontsloth-otf--current-font
          (fontsloth-otf-font-create :tables fontsloth-otf--current-tables
                                     :bytes bytes))
         (header+table-props
          (bindat-unpack fontsloth-otf--tables-spec bytes face-offset))
         ;; sfnt-ver to check if there is either TrueType or CFF data
         (sfnt-ver (bindat-get-field header+table-props 'header 'sfnt-version))
         (props (fontsloth-otf--index-table-props
                 (bindat-get-field header+table-props 'table-props))))
    (cl-flet ((unpack-table (tag spec &optional local-offset)
                (let ((props (gethash tag props)))
                  (unless props
                    (error "Fontsloth-otf: font has no %s table" tag))
                  (bindat-unpack spec (fontsloth-woff--maybe-decompress-table
                                       props fontsloth-otf--current-font-bytes)
                                 (+ (or local-offset 0)
                                    (alist-get 'offset props)))))
              (put-table (tag data)
                (puthash tag data fontsloth-otf--current-tables)))
      (put-table "table-directory" props)
      (put-table "head" (unpack-table "head" fontsloth-otf--head-spec))
      (put-table "maxp" (unpack-table "maxp" fontsloth-otf--maxp-spec))
      (put-table "hhea" (unpack-table "hhea" fontsloth-otf--hhea-spec))
      (put-table "hmtx" (unpack-table "hmtx" fontsloth-otf--hmtx-spec))
      (let ((cmap-props (gethash "cmap" props)))
        (put-table "cmap"
                   (fontsloth-otf--parse-cmap
                    (fontsloth-woff--maybe-decompress-table
                     cmap-props fontsloth-otf--current-font-bytes)
                    (alist-get 'offset cmap-props))))
      (put-table "post" (unpack-table "post" fontsloth-otf--post-spec))
      (when (gethash "fvar" props)
        (put-table "fvar"
                   (fontsloth-otf-var--parse-fvar
                    (fontsloth-otf--table-data
                     "fvar" props fontsloth-otf--current-font-bytes))))
      (when (gethash "HVAR" props)
        (put-table "HVAR"
                   (fontsloth-otf-hvar--parse
                    (fontsloth-otf--table-data
                     "HVAR" props fontsloth-otf--current-font-bytes))))
      (when (gethash "gvar" props)
        (put-table "gvar"
                   (fontsloth-otf-gvar--parse
                    (fontsloth-otf--table-data
                     "gvar" props fontsloth-otf--current-font-bytes))))
      (cond ((string-equal "   " sfnt-ver)
             (put-table "loca" (unpack-table "loca" fontsloth-otf--loca-spec))
             (put-table "glyf" (unpack-table "glyf" fontsloth-otf--glyf-spec)))
            ((string-equal "OTTO" sfnt-ver)
             (cond
              ((gethash "CFF2" props)
               (put-table "CFF2"
                          (fontsloth-otf-cff2--parse
                           (fontsloth-otf--table-data
                            "CFF2" props fontsloth-otf--current-font-bytes))))
              ((gethash "CFF " props)
               (fontsloth:info
                fontsloth-log
                "Fontsloth-otf: cannot yet fully handle OpenType CFF")
               (let ((cff-props (gethash "CFF " props)))
                (put-table "CFF "
                           (fontsloth-otf-cff--parse
                            (fontsloth-woff--maybe-decompress-table
                             cff-props fontsloth-otf--current-font-bytes)
                            (alist-get 'offset cff-props)))))
              (t (error "Fontsloth-otf: no CFF/CFF2 table"))))
            (t (error "Fontsloth-otf: Unknown sfnt-ver %s" sfnt-ver)))
      (when (gethash "kern" props)
        (put-table
         "kern"
         (fontsloth-otf-kern--parse
          (fontsloth-otf--table-data
           "kern" props fontsloth-otf--current-font-bytes))))
      (when (gethash "GDEF" props)
        (put-table "GDEF"
                   (fontsloth-otf-typo--parse-gdef-item-var-store
                    (unpack-table "GDEF" fontsloth-otf-typo-gdef-spec)
                    (fontsloth-woff--maybe-decompress-table
                     (gethash "GDEF" props)
                     fontsloth-otf--current-font-bytes))))
      (when (gethash "GPOS" props)
        (let ((gpos-bytes (fontsloth-otf--table-data
                           "GPOS" props fontsloth-otf--current-font-bytes)))
          (put-table "GPOS"
                     (fontsloth-otf-typo--unwrap-gpos-extensions
                      (fontsloth-otf-typo--parse-gpos-context-subtables
                       (fontsloth-otf-typo--parse-gpos gpos-bytes)
                       gpos-bytes)))))
      (when (gethash "GSUB" props)
        (put-table "GSUB"
                   (fontsloth-otf-typo--parse-gsub
                    (fontsloth-otf--table-data
                     "GSUB" props fontsloth-otf--current-font-bytes))))
      fontsloth-otf--current-tables)))

(cl-defun fontsloth-otf-load-font-data (ttf-path &key (coll-index 0))
  "Read `ttf-path' into a `fontsloth-otf-font' suitable for rendering.
TTF-PATH the path to a ttf file
:COLL-INDEX the collection index if this file is a collection, default 0"
  (let* ((bytes (fontsloth-otf--read-font-bytes ttf-path))
         (hash (secure-hash 'sha1 bytes))
         (tables (fontsloth-otf--parse-tables bytes coll-index)))
    ;; Tables are fully parsed and WOFF tables are decompressed by now
    ;; the raw bytes are no longer needed.
    (fontsloth-otf-font-create :tables tables :bytes nil :hash hash)))

(cl-defun fontsloth-otf-load-font (ttf-path &key (coll-index 0))
  "Read `ttf-path' into an abstract representation suitable for rendering.
Returns the table map and makes it the current dynamic font context.
Use `fontsloth-otf-load-font-data' to get an explicit
`fontsloth-otf-font' instead.
TTF-PATH the path to a ttf file
:COLL-INDEX the collection index if this file is a collection, default 0"
  (let ((font (fontsloth-otf-load-font-data ttf-path :coll-index coll-index)))
    (setq fontsloth-otf--current-font font
          fontsloth-otf--current-tables (fontsloth-otf-font-tables font)
          fontsloth-otf--current-font-bytes (fontsloth-otf-font-bytes font))
    fontsloth-otf--current-tables))

(defun fontsloth-otf-num-glyphs (&optional font)
  "If a font is loaded, find its specified number of glyphs.
FONT an optional `fontsloth-otf-font', defaults to the current context.
VARIATION-COORDS optional normalized variation-coordinate vector."
  (when-let* ((maxp (gethash "maxp" (fontsloth-otf--font-tables font))))
    (alist-get 'num-glyphs maxp)))

(defun fontsloth-otf-units-per-em (&optional font)
  "If a font is loaded, find its units-per-em.
FONT an optional `fontsloth-otf-font', defaults to the current context."
  (when-let* ((head (gethash "head" (fontsloth-otf--font-tables font))))
    (alist-get 'units-per-em head)))

(defun fontsloth-otf-char-to-glyph-map (&optional font)
  "Get the font's code-point -> glyph id mapping.
FONT an optional `fontsloth-otf-font', defaults to the current context."
  (when-let* ((cmap (gethash "cmap" (fontsloth-otf--font-tables font)))
              (sub-tables (alist-get 'sub-tables cmap))
              (map (make-hash-table
                    :size (ash (fontsloth-otf-num-glyphs font) 1)
                    :test 'eq)))
    (cl-loop for tbl across sub-tables do
             (cl-case (alist-get 'format tbl)
               (4 (cl-loop for (c . g) in (alist-get 'glyph-index-map tbl) do
                           (puthash c g map)))
               (0 (cl-loop for c from 0
                           for g across (alist-get 'data tbl) do
                           (puthash c g map)))
               (6 (let ((first-c (alist-get 'first-code tbl)))
                    (cl-loop for c from first-c
                             for g across (alist-get 'data tbl) do
                             (puthash c g map))))
               (12 (cl-loop for ((_ . sc) (_ . ec) (_ . sg)) across
                            (alist-get 'groups tbl) do
                            (cl-loop for c from sc
                                     for g from sg
                                     while (<= c ec) do
                                     (puthash c g map))))
               (_))
             finally return map)))

(defun fontsloth-otf-glyph-id-for-code-point (code-point &optional font)
  "Return the font's glyph index for a given code point or nil if not found.
CODE-POINT a character code point
FONT an optional `fontsloth-otf-font', defaults to the current context."
  (when-let* ((glyph-index-map (fontsloth-otf-char-to-glyph-map font)))
    (gethash code-point glyph-index-map)))

(defun fontsloth-otf-glyph-name (glyph-id &optional font)
  "Return the name the font specifies for the glyph or nil if none is given.
GLYPH-ID the glyph-id
FONT an optional `fontsloth-otf-font', defaults to the current context."
  (when-let* ((post (gethash "post" (fontsloth-otf--font-tables font)))
              (name-map (alist-get 'name-mapping post)))
    (when (vectorp name-map)
      (let ((idx (elt name-map glyph-id)))
        (if (consp idx)
            (elt (alist-get 'names post) (cdr idx))
          (elt fontsloth-otf--mac-names idx))))))

(defun fontsloth-otf-ascender (&optional font)
  "Return the font's horizontal face ascender.
FONT an optional `fontsloth-otf-font', defaults to the current context."
  ;; TODO: parse OS/2 table
  ;; TODO: support variation axes
  (when-let* ((hhea (gethash "hhea" (fontsloth-otf--font-tables font))))
    (alist-get 'ascent hhea)))

(defun fontsloth-otf-descender (&optional font)
  "Return the font's horizontal face descender.
FONT an optional `fontsloth-otf-font', defaults to the current context."
  ;; TODO: parse OS/2 table
  ;; TODO: support variation axes
  (when-let* ((hhea (gethash "hhea" (fontsloth-otf--font-tables font))))
    (alist-get 'descent hhea)))

(defun fontsloth-otf-line-gap (&optional font)
  "Return the font's horizontal face line gap.
FONT an optional `fontsloth-otf-font', defaults to the current context."
  ;; TODO: parse OS/2 table
  ;; TODO: support variation axes
  (when-let* ((hhea (gethash "hhea" (fontsloth-otf--font-tables font))))
    (alist-get 'line-gap hhea)))

(defun fontsloth-otf-cff2 (&optional font)
  "Return FONT's parsed CFF2 table, if any.
FONT an optional `fontsloth-otf-font', defaults to the current context."
  (gethash "CFF2" (fontsloth-otf--font-tables font)))

(defun fontsloth-otf-gvar (&optional font)
  "Return FONT's parsed gvar table, if any.
FONT an optional `fontsloth-otf-font', defaults to the current context."
  (gethash "gvar" (fontsloth-otf--font-tables font)))

(defun fontsloth-otf-hvar (&optional font)
  "Return FONT's parsed HVAR table, if any.
FONT an optional `fontsloth-otf-font', defaults to the current context."
  (gethash "HVAR" (fontsloth-otf--font-tables font)))

(defun fontsloth-otf-fvar (&optional font)
  "Return FONT's parsed fvar table, if any.
FONT an optional `fontsloth-otf-font', defaults to the current context."
  (gethash "fvar" (fontsloth-otf--font-tables font)))

(defun fontsloth-otf-fvar-axes (&optional font)
  "Return FONT's variation axes as a vector of alists.
FONT an optional `fontsloth-otf-font', defaults to the current context."
  (when-let* ((fvar (fontsloth-otf-fvar font)))
    (alist-get 'axes (alist-get 'axes fvar))))

(defun fontsloth-otf-fvar-instances (&optional font)
  "Return FONT's named instances as a vector of alists.
FONT an optional `fontsloth-otf-font', defaults to the current context."
  (when-let* ((fvar (fontsloth-otf-fvar font)))
    (alist-get 'instances (alist-get 'instances fvar))))

(defun fontsloth-otf-fvar-axis (tag &optional font)
  "Return FONT's axis alist for TAG, or nil.
TAG a four-character axis tag such as wght
FONT an optional `fontsloth-otf-font', defaults to the current context."
  (when-let* ((axes (fontsloth-otf-fvar-axes font)))
    (cl-find tag axes :key (lambda (axis) (alist-get 'tag axis))
             :test #'equal)))

(defun fontsloth-otf--glyph-variation-point-count (glyph-id &optional font)
  "Return GLYPH-ID's GVAR point count including four phantom points.
FONT an optional `fontsloth-otf-font', defaults to the current context."
  (when-let* ((glyf (gethash "glyf" (fontsloth-otf--font-tables font)))
              (glyph (elt (alist-get 'glyphs glyf) glyph-id)))
    (let ((contours (alist-get 'number-of-contours glyph)))
      (cond
       ((< 0 contours)
        (when-let* ((data (alist-get 'data glyph)))
          (+ (alist-get 'num-points data) 4)))
       ((= 0 contours) 4)
       (t
        (let ((count 1)
              (comp (alist-get 'data glyph)))
          (while (setq comp (alist-get 'next-component comp))
            (cl-incf count))
          (+ count 4)))))))

(defun fontsloth-otf-glyph-hor-advance
    (glyph-id &optional font variation-coords)
  "Return the horizontal advance for GLYPH-ID.
FONT an optional `fontsloth-otf-font', defaults to the current context.
VARIATION-COORDS is an optional normalized variation-coordinate vector.
It is threaded here for HVAR support."
  (when-let* ((hmtx (gethash "hmtx" (fontsloth-otf--font-tables font)))
              (metrics (alist-get 'hmetrics hmtx))
              (num-glyphs (fontsloth-otf-num-glyphs font)))
    (let* ((num-metrics
            (fontsloth-otf--get-table-value 'num-of-long-hor-metrics "hhea"
                                            font))
           (advance
            (unless (<= num-glyphs glyph-id)
              ;; 'As an optimization, the number of records can be less than
              ;; the number of glyphs, in which case the advance width value
              ;; of the last record applies to all remaining glyph IDs.'
              (if (< glyph-id num-metrics)
                  (alist-get 'advance-width (elt metrics glyph-id))
                (alist-get 'advance-width (elt metrics (1- num-metrics)))))))
      (if (and advance variation-coords)
          (let* ((hvar (fontsloth-otf-hvar font))
                 (gvar (fontsloth-otf-gvar font))
                 (delta
                  (cond
                   (hvar
                    (fontsloth-otf-hvar-advance-delta
                     hvar glyph-id variation-coords))
                   (gvar
                    (when-let* ((point-count
                                (fontsloth-otf--glyph-variation-point-count
                                 glyph-id font)))
                      (fontsloth-otf-gvar-advance-delta
                       gvar glyph-id point-count variation-coords)))
                   (t nil))))
            (+ advance (or delta 0.0)))
        advance))))

(defun fontsloth-otf-glyph-ver-advance (glyph-id &optional font)
  "Return the vertical advance for a GLYPH-ID.
FONT is ignored, vertical metrics are not implemented yet."
  (ignore glyph-id font)
  ;; TODO: parse vmtx
  ;; TODO: support font variations
  (error "Glyph-ver-advance not yet implemented"))

(defun fontsloth-otf-find-hkern-mappings (&optional font)
  "Try to find indexed horizontal pair kern mappings for the current font.
FONT an optional `fontsloth-otf-font', defaults to the current context.
A legacy `kern' table that has pairs is preferred; otherwise the mapping
is built from the GPOS `kern' feature and cached on the parsed table it
came from, so repeated lookups do not rebuild it."
  (when-let* ((tables (fontsloth-otf--font-tables font)))
    (let ((legacy (alist-get 'mappings (gethash "kern" tables))))
      (if (and legacy (not (zerop (hash-table-count legacy))))
          legacy
        (let* ((tag (if (gethash "GPOS" tables) "GPOS" "kern"))
               (table (gethash tag tables)))
          (when table
            (or (alist-get 'mappings table)
                (let ((mappings
                       (fontsloth-otf-typo-gpos-build-kern-mappings font)))
                  (setf (gethash tag tables)
                        (cons (cons 'mappings mappings) table))
                  mappings))))))))

;;; generics for glyph outline construction (not table specific):

(cl-defgeneric fontsloth-otf-move-to (outliner x y)
  "Move to the start of a contour.
OUTLINER contour outliner implementation
X x coord of the start point
Y y coord of the start point"
  (ignore outliner)
  (fontsloth:verbose fontsloth-log "Noop outline move-to %s %s" x y))

(cl-defgeneric fontsloth-otf-line-to (outliner x y)
  "Append a line-to segment to OUTLINER's contour.
X x coord of the line end point
Y y coord of the line end point"
  (ignore outliner)
  (fontsloth:verbose fontsloth-log "Noop outline line-to %s %s" x y))

(cl-defgeneric fontsloth-otf-quad-to (outliner x1 y1 x y)
  "Append a quad-to segment to OUTLINER's contour.
X1 x coord of control point
Y1 y coord of control point
X x coord of curve end
Y y coord of curve end"
  (ignore outliner)
  (fontsloth:verbose fontsloth-log "Noop outline quad-to %s %s %s %s"
                     x1 y1 x y))

(cl-defgeneric fontsloth-otf-curve-to (outliner x1 y1 x2 y2 x y)
  "Append a curve-to segment to OUTLINER's contour.
X1 x coord of control point
Y1 y coord of control point
X2 x coord of control point
Y2 y coord of control point
X x coord of curve end
Y y coord of curve end"
  (ignore outliner)
  (fontsloth:verbose fontsloth-log "Noop outline curve-to %s %s %s %s %s %s"
                     x1 y1 x2 y2 x y))

(cl-defgeneric fontsloth-otf-close-contour (outliner)
  "End OUTLINER's contour."
  (ignore outliner)
  (fontsloth:verbose fontsloth-log "Noop outline close contour"))

;;; glyph outlining fns

(defun fontsloth-otf-outline-glyph
    (glyph-id outliner &optional font variation-coords)
  "Outline a glyph using a caller provided outliner.
The caller is expected to define methods for the following
generics to dispatch on their outliner type:
`fontsloth-otf-move-to'
`fontsloth-otf-line-to'
`fontsloth-otf-quad-to'
`fontsloth-otf-curve-to'
`fontsloth-otf-close-contour'
GLYPH-ID the id of the glyph to outline
OUTLINER the caller's outliner implementation
FONT an optional `fontsloth-otf-font', defaults to the current context.
VARIATION-COORDS optional normalized variation-coordinate vector."
  ;; TODO gvar
  (fontsloth-otf-with-font font
    (if-let* ((glyf (gethash "glyf" (fontsloth-otf--font-tables font))))
        (fontsloth-otf-glyf-outline
         (alist-get 'glyphs glyf) glyph-id outliner
         (fontsloth-otf-gvar font) variation-coords)
      (if-let* ((cff2 (gethash "CFF2" (fontsloth-otf--font-tables font))))
          (fontsloth-otf-cff2-outline cff2 glyph-id outliner variation-coords)
        (when-let* ((cff (gethash "CFF " (fontsloth-otf--font-tables font))))
          (fontsloth-otf-cff-outline cff glyph-id outliner))))))

(provide 'fontsloth-otf)
;;; fontsloth-otf.el ends here
