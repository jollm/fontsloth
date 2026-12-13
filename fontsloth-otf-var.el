;;; fontsloth-otf-var.el --- OTF/TTF variation support -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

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

;; fontsloth-otf-var.el:
;; Parses the fvar table and the ItemVariationStore used by CFF2, GVAR,
;; HVAR, MVAR, COLR, BASE, GDEF, GPOS, and JSTF.
;;
;; The variation store query here takes already-normalized axis coordinates
;; (each coordinate in [-1, 1]); use `fontsloth-otf-var-normalize' to map
;; user-space values onto that range.
;;

;;; Code:

(require 'bindat)
(require 'cl-lib)

(require 'fontsloth-otf-)

(bindat-defmacro fontsloth-otf-var--fixed ()
  "Fixed signed 32-bit number with 16 fractional bits."
  (let ((bl (make-symbol "bitlen")))
    `(let ((,bl 32))
       (struct :pack-var v
               (v sint ,bl nil :pack-val v)
               :unpack-val (/ v 65536.0)))))

(bindat-defmacro fontsloth-otf-var--f2dot14 ()
  "Fixed signed 16-bit number with 14 fractional bits."
  (let ((bl (make-symbol "bitlen")))
    `(let ((,bl 16))
       (struct :pack-var v
               (v sint ,bl nil :pack-val v)
               :unpack-val (/ v 16384.0)))))

(defsubst fontsloth-otf-var--read-u16 (data offset)
  "Read a big-endian uint16 from DATA at OFFSET."
  (logior (ash (aref data offset) 8)
          (aref data (1+ offset))))

(defsubst fontsloth-otf-var--read-s32 (data offset)
  "Read a big-endian signed 32-bit integer from DATA at OFFSET."
  (let ((value (logior (ash (aref data offset) 24)
                       (ash (aref data (+ offset 1)) 16)
                       (ash (aref data (+ offset 2)) 8)
                       (aref data (+ offset 3)))))
    (if (>= value #x80000000)
        (- value #x100000000)
      value)))

(defun fontsloth-otf-var--read-fixed (data offset)
  "Read a 16.16 fixed-point number from DATA at OFFSET."
  (/ (fontsloth-otf-var--read-s32 data offset) 65536.0))

(defun fontsloth-otf-var--read-tag (data offset)
  "Read a four-byte tag from DATA at OFFSET as a unibyte string."
  (let ((tag (substring data offset (+ offset 4))))
    (if (stringp tag)
        tag
      (apply #'unibyte-string (append tag nil)))))

(defun fontsloth-otf-var--parse-fvar (data)
  "Parse fvar table DATA into the same alist shape as the old bindat spec."
  (let* ((major-version (fontsloth-otf-var--read-u16 data 0))
         (minor-version (fontsloth-otf-var--read-u16 data 2))
         (axes-array-offset (fontsloth-otf-var--read-u16 data 4))
         (reserved (fontsloth-otf-var--read-u16 data 6))
         (axis-count (fontsloth-otf-var--read-u16 data 8))
         (axis-size (fontsloth-otf-var--read-u16 data 10))
         (instance-count (fontsloth-otf-var--read-u16 data 12))
         (instance-size (fontsloth-otf-var--read-u16 data 14))
         (axes (make-vector axis-count nil))
         (instances (make-vector instance-count nil))
         (axis-data-offset axes-array-offset)
         (instance-data-offset (+ axes-array-offset
                                  (* axis-count axis-size))))
    (dotimes (i axis-count)
      (let ((offset (+ axis-data-offset (* i axis-size))))
        (aset axes i
              (list (cons 'tag (fontsloth-otf-var--read-tag data offset))
                    (cons 'min-value
                          (fontsloth-otf-var--read-fixed data (+ offset 4)))
                    (cons 'default-value
                          (fontsloth-otf-var--read-fixed data (+ offset 8)))
                    (cons 'max-value
                          (fontsloth-otf-var--read-fixed data (+ offset 12)))
                    (cons 'flags
                          (fontsloth-otf-var--read-u16 data (+ offset 16)))
                    (cons 'name-id
                          (fontsloth-otf-var--read-u16 data (+ offset 18)))))))
    (dotimes (i instance-count)
      (let* ((offset (+ instance-data-offset (* i instance-size)))
             (coordinates (make-vector axis-count 0.0)))
        (dotimes (j axis-count)
          (aset coordinates j
                (fontsloth-otf-var--read-fixed data
                                               (+ offset 4 (* j 4)))))
        (aset instances i
              (list (cons 'subfamily-name-id
                          (fontsloth-otf-var--read-u16 data offset))
                    (cons 'flags
                          (fontsloth-otf-var--read-u16 data (+ offset 2)))
                    (cons 'coordinates coordinates)
                    (cons 'postscript-name-id
                          (when (> instance-size (+ 4 (* axis-count 4)))
                            (fontsloth-otf-var--read-u16
                             data (+ offset 4 (* axis-count 4)))))))))
    (list (cons 'table-start 0)
          (cons 'major-version major-version)
          (cons 'minor-version minor-version)
          (cons 'axes-array-offset axes-array-offset)
          (cons 'reserved reserved)
          (cons 'axis-count axis-count)
          (cons 'axis-size axis-size)
          (cons 'instance-count instance-count)
          (cons 'instance-size instance-size)
          (cons 'axes (list (cons 'axes axes)))
          (cons 'instances (list (cons 'instances instances))))))

(defsubst fontsloth-otf-var--read-u32 (data offset)
  "Read a big-endian uint32 from DATA at OFFSET."
  (logior (ash (fontsloth-otf-var--read-u16 data offset) 16)
          (fontsloth-otf-var--read-u16 data (+ offset 2))))

(defsubst fontsloth-otf-var--read-s16 (data offset)
  "Read a big-endian signed 16-bit integer from DATA at OFFSET."
  (let ((value (fontsloth-otf-var--read-u16 data offset)))
    (if (>= value #x8000) (- value #x10000) value)))

(defsubst fontsloth-otf-var--read-s8 (data offset)
  "Read a sign-extended byte from DATA at OFFSET."
  (let ((value (aref data offset)))
    (if (>= value #x80) (- value #x100) value)))

(defsubst fontsloth-otf-var--read-f2dot14 (data offset)
  "Read an F2Dot14 number from DATA at OFFSET."
  (/ (fontsloth-otf-var--read-s16 data offset) 16384.0))

(defun fontsloth-otf-var--parse-item-variation-store (data &optional offset)
  "Parse an ItemVariationStore from DATA at OFFSET.
Return the same alist shape as the former bindat spec."
  (let* ((offset (or offset 0))
         (format (fontsloth-otf-var--read-u16 data offset))
         (region-list-offset
          (fontsloth-otf-var--read-u32 data (+ offset 2)))
         (count (fontsloth-otf-var--read-u16 data (+ offset 6)))
         (offsets (make-vector count 0))
         (variation-data (make-vector count nil)))
    (dotimes (i count)
      (aset offsets i
            (fontsloth-otf-var--read-u32 data (+ offset 8 (* i 4)))))
    (let* ((region-base (+ offset region-list-offset))
           (axis-count (fontsloth-otf-var--read-u16 data region-base))
           (region-count
            (fontsloth-otf-var--read-u16 data (+ region-base 2)))
           (regions (make-vector region-count nil)))
      (dotimes (r region-count)
        (let* ((region-offset (+ region-base 4 (* r axis-count 6)))
               (coords (make-vector axis-count nil)))
          (dotimes (a axis-count)
            (let ((axis-offset (+ region-offset (* a 6))))
              (aset coords a
                    (list (cons 'start-coord
                                (fontsloth-otf-var--read-f2dot14
                                 data axis-offset))
                          (cons 'peak-coord
                                (fontsloth-otf-var--read-f2dot14
                                 data (+ axis-offset 2)))
                          (cons 'end-coord
                                (fontsloth-otf-var--read-f2dot14
                                 data (+ axis-offset 4)))))))
          (aset regions r (list (cons 'coords coords)))))
      (dotimes (i count)
        (let* ((data-offset (+ offset (aref offsets i)))
               (item-count (fontsloth-otf-var--read-u16 data data-offset))
               (word-delta-flags
                (fontsloth-otf-var--read-u16 data (+ data-offset 2)))
               (region-index-count
                (fontsloth-otf-var--read-u16 data (+ data-offset 4)))
               (region-indices (make-vector region-index-count 0))
               (has-long-words (/= 0 (logand word-delta-flags #x8000)))
               (word-delta-count (logand word-delta-flags #x7fff))
               (byte-delta-count
                (max 0 (- region-index-count word-delta-count)))
               (delta-size (+ (* word-delta-count (if has-long-words 4 2))
                              (* byte-delta-count (if has-long-words 2 1))))
               (deltas (make-vector item-count nil)))
          (dotimes (j region-index-count)
            (aset region-indices j
                  (fontsloth-otf-var--read-u16
                   data (+ data-offset 6 (* j 2)))))
          (dotimes (j item-count)
            (let* ((delta-offset (+ data-offset 6 (* region-index-count 2)
                                    (* j delta-size)))
                   (word-deltas (make-vector word-delta-count 0))
                   (byte-deltas (make-vector byte-delta-count 0)))
              (dotimes (k word-delta-count)
                (aset word-deltas k
                      (if has-long-words
                          (fontsloth-otf-var--read-s32
                           data (+ delta-offset (* k 4)))
                        (fontsloth-otf-var--read-s16
                         data (+ delta-offset (* k 2))))))
              (let ((byte-offset
                     (+ delta-offset (* word-delta-count
                                        (if has-long-words 4 2)))))
                (dotimes (k byte-delta-count)
                  (aset byte-deltas k
                        (if has-long-words
                            (fontsloth-otf-var--read-s16
                             data (+ byte-offset (* k 2)))
                          (fontsloth-otf-var--read-s8
                           data (+ byte-offset k))))))
              (aset deltas j
                    (list (cons 'word-deltas word-deltas)
                          (cons 'byte-deltas byte-deltas)))))
          (aset variation-data i
                (list (cons 'item-count item-count)
                      (cons 'word-delta-flags word-delta-flags)
                      (cons 'region-index-count region-index-count)
                      (cons 'region-indices region-indices)
                      (cons 'has-long-words has-long-words)
                      (cons 'word-delta-count word-delta-count)
                      (cons 'byte-delta-count byte-delta-count)
                      (cons 'deltas deltas)))))
      (list (cons 'table-start offset)
            (cons 'format format)
            (cons 'region-list-offset region-list-offset)
            (cons 'count count)
            (cons 'offsets offsets)
            (cons 'regions
                  (list (cons 'axis-count axis-count)
                        (cons 'region-count region-count)
                        (cons 'regions regions)))
            (cons 'variation-data variation-data)))))

(defun fontsloth-otf-var-coords-vector (axes coords)
  "Return a vector of normalized coordinates for AXES.
COORDS is an alist of axis tag to normalized value in [-1, 1], missing
axes default to 0.0."
  (let ((result (make-vector (length axes) 0.0)))
    (cl-loop for axis across axes
             for i from 0
             for tag = (alist-get 'tag axis)
             for entry = (assoc-string tag coords)
             for value = (if entry (cdr entry) 0.0)
             do (aset result i (max -1.0 (min 1.0 value))))
    result))

(defun fontsloth-otf-var-normalize (axis value)
  "Normalize VALUE against fvar AXIS.
AXIS is an fvar axis alist with `min-value', `default-value', and
`max-value'."
  (let ((min (alist-get 'min-value axis))
        (default (alist-get 'default-value axis))
        (max (alist-get 'max-value axis)))
    (cond ((< value default)
           (if (= min default) 0.0
             (/ (- value default) (- default min))))
          ((> value default)
           (if (= max default) 0.0
             (/ (- value default) (- max default))))
          (t 0.0))))

(defun fontsloth-otf-var--region-scalar (region coords)
  "Return the scalar for REGION at normalized COORDS."
  (let ((coords-vector (alist-get 'coords region))
        (scalar 1.0))
    (cl-loop for axis across coords-vector
             for i from 0
             for value = (if (and coords (< i (length coords)))
                             (aref coords i)
                           0.0)
             for start = (alist-get 'start-coord axis)
             for peak = (alist-get 'peak-coord axis)
             for end = (alist-get 'end-coord axis)
             do
             (setq scalar
                   (* scalar
                      (cond
                       ((= peak 0.0) 1.0)
                       ((or (< value start) (> value end)) 0.0)
                       ((= value peak) 1.0)
                       ((< value peak)
                        (if (= start peak) 0.0
                          (/ (- value start) (- peak start))))
                       (t (if (= end peak) 0.0
                            (/ (- end value) (- end peak)))))))
             until (= scalar 0.0))
    scalar))

(defun fontsloth-otf-var-region-scalars (store outer-index coords)
  "Return the scalar for each region in STORE's OUTER-INDEX data.
COORDS is a vector of normalized axis coordinates, or nil for the
default instance."
  (let* ((data (aref (alist-get 'variation-data store) outer-index))
         (indices (alist-get 'region-indices data))
         (regions (alist-get 'regions (alist-get 'regions store))))
    (mapcar (lambda (region-index)
              (fontsloth-otf-var--region-scalar
               (aref regions region-index) coords))
            (append indices nil))))

(defun fontsloth-otf-var-item-delta (store outer-index inner-index coords)
  "Return the variation delta from STORE.
OUTER-INDEX selects an ItemVariationData table, INNER-INDEX selects an
item, and COORDS is a vector of normalized axis coordinates."
  (let* ((data (aref (alist-get 'variation-data store) outer-index))
         (region-indices (alist-get 'region-indices data))
         (deltas (aref (alist-get 'deltas data) inner-index))
         (word-deltas (alist-get 'word-deltas deltas))
         (byte-deltas (alist-get 'byte-deltas deltas))
         (word-delta-count (alist-get 'word-delta-count data))
         (result 0.0))
    (cl-loop for region-index across region-indices
             for i from 0
             for delta = (if (< i word-delta-count)
                             (aref word-deltas i)
                           (aref byte-deltas (- i word-delta-count)))
             do
             (cl-incf result
                      (* delta
                         (fontsloth-otf-var--region-scalar
                          (aref (alist-get 'regions (alist-get 'regions store))
                                region-index)
                          coords))))
    result))

(provide 'fontsloth-otf-var)
;;; fontsloth-otf-var.el ends here
