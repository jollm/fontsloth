;;; fontsloth-otf-kern.el --- Kern table portion of an Elisp otf/ttf bindat parser -*- lexical-binding: t -*-

;; Copyright (C) 2021 Jo Gay <jo.gay@mailfence.com>

;; Author: Jo Gay <jo.gay@mailfence.com>
;; Version: 0.22.0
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

;; fontsloth-otf-typo (this file): uses bindat to parse kern table portion of
;; ttf files


;;; Code:

(require 'bindat)
(require 'cl-lib)

(defun fontsloth-otf-kern--format0-mappings (pairs)
  "Index TTF kern table format0 PAIRS."
  (let ((mappings (make-hash-table :test 'eq)))
    (cl-loop for p across pairs do
      (puthash (alist-get 'id p) (alist-get 'value p) mappings))
    mappings))

(defun fontsloth-otf-kern--format3-mappings
    (glyph-count
     left-hand-classes right-hand-classes
     left-hand-classes-count right-hand-classes-count
     indices kerning-values)
  "Index TTF kern table format3 classes.
GLYPH-COUNT number of glyphs
LEFT-HAND-CLASSES sequence of left glyph classes
RIGHT-HAND-CLASSES sequence of right glyph classes
LEFT-HAND-CLASSES-COUNT number of left glyph classes
RIGHT-HAND-CLASSES-COUNT number of right glyph classes
INDICES kerning indices by class pair
KERNING-VALUES the actual kerning values"
  (let ((mappings (make-hash-table :test 'eq)))
    (dotimes (left glyph-count)
      (dotimes (right glyph-count)
        (let ((left-class
               (elt left-hand-classes left))
              (right-class
               (elt right-hand-classes right)))
          ;; Class 0 means "not kerned"; classes outside the declared
          ;; ranges are invalid and are skipped as well.
          (when (and (< 0 left-class)
                     (< 0 right-class)
                     (< left-class left-hand-classes-count)
                     (< right-class right-hand-classes-count))
            (let* ((index (+ right-class
                             (* left-class
                                right-hand-classes-count)))
                   (index (elt indices index))
                   (id (logior (ash left 16) right)))
              (when (< index (length kerning-values))
                (puthash id (elt kerning-values index) mappings)))))))
    mappings))

(defvar fontsloth-otf-kern--format0-spec
  (bindat-type
    (num-pairs uint 16)
    (_ fill 6)
    (pairs vec num-pairs type
           (bindat-type
             (left uint 16)
             (right uint 16)
             (id unit (logior (ash left 16) right))
             (value sint 16 nil)))
    (mappings unit (fontsloth-otf-kern--format0-mappings pairs)))
  "A spec for kern table format0 pairwise kerning.
see URL `https://developer.apple.com/fonts/TrueType-Reference-Manual/RM06/Chap6kern.html'")

(defvar fontsloth-otf-kern--format3-spec
  (bindat-type
    (glyph-count uint 16)
    (kerning-values-count uint 8)
    (left-hand-classes-count uint 8)
    (right-hand-classes-count uint 8)
    (_ fill 1)
    (indices-count unit (* left-hand-classes-count
                           right-hand-classes-count))
    (kerning-values vec kerning-values-count
                    sint 16 nil)
    (left-hand-classes vec glyph-count uint 8)
    (right-hand-classes vec glyph-count uint 8)
    (indices vec indices-count uint 8)
    (mappings
     unit
     (fontsloth-otf-kern--format3-mappings
      glyph-count
      left-hand-classes right-hand-classes
      left-hand-classes-count
      right-hand-classes-count
      indices kerning-values)))
  "A spec for kern table format3 class based kerning.
see URL `https://developer.apple.com/fonts/TrueType-Reference-Manual/RM06/Chap6kern.html'")

(defvar fontsloth-otf-kern-spec
  (bindat-type
    (major-version uint 16)
    (minor-version type
                   (if (= 0 major-version)
                       (bindat-type unit nil)
                     (bindat-type uint 16)))
    (num-sub-tables type
                    (if (= 0 major-version)
                        (bindat-type uint 16)
                      (bindat-type uint 32)))
    (sub-tables type
                (if (= 0 major-version)
                    (bindat-type vec num-sub-tables type
                                 (bindat-type
                                   (version uint 16)
                                   (length uint 16)
                                   (format uint 8)
                                   (coverage uint 8)
                                   (tuple-index unit 0)))
                  (bindat-type vec num-sub-tables type
                               (bindat-type
                                 (length uint 32)
                                 (coverage uint 8)
                                 (format uint 8)
                                 (tuple-index uint 16)))))
    ;; only read the first subtable for now
    (_ type
       (cl-case (alist-get 'format (elt sub-tables 0))
         (0 fontsloth-otf-kern--format0-spec)
         (3 fontsloth-otf-kern--format3-spec)
         (t (bindat-type (mappings unit nil))))))
  "A spec for a TTF kern table.
see URL `https://developer.apple.com/fonts/TrueType-Reference-Manual/RM06/Chap6kern.html'")

(defun fontsloth-otf-kern--u16 (data offset)
  "Read a big-endian uint16 from DATA at OFFSET."
  (+ (ash (aref data offset) 8) (aref data (1+ offset))))

(defun fontsloth-otf-kern--u32 (data offset)
  "Read a big-endian uint32 from DATA at OFFSET."
  (+ (ash (fontsloth-otf-kern--u16 data offset) 16)
     (fontsloth-otf-kern--u16 data (+ offset 2))))

(defun fontsloth-otf-kern--s16 (data offset)
  "Read a big-endian int16 from DATA at OFFSET."
  (let ((value (fontsloth-otf-kern--u16 data offset)))
    (if (>= value #x8000) (- value #x10000) value)))

(defun fontsloth-otf-kern--format2-class (data table-offset glyph-id)
  "Return GLYPH-ID's class from a format 2 class table.
DATA is the subtable payload and TABLE-OFFSET is the class table start."
  (let* ((first-glyph (fontsloth-otf-kern--u16 data table-offset))
         (glyph-count (fontsloth-otf-kern--u16 data (+ table-offset 2)))
         (end (+ table-offset 4 (* 2 glyph-count))))
    (when (and (<= 0 (- glyph-id first-glyph))
               (< glyph-id (+ first-glyph glyph-count))
               (<= end (length data)))
      (fontsloth-otf-kern--u16
       data (+ table-offset 4 (* 2 (- glyph-id first-glyph)))))))

(defun fontsloth-otf-kern--format2-mappings (data)
  "Return the pair mappings in a format 2 kern subtable DATA."
  (let* ((row-width (fontsloth-otf-kern--u16 data 0))
         (left-offset (fontsloth-otf-kern--u16 data 2))
         (right-offset (fontsloth-otf-kern--u16 data 4))
         (array-offset (fontsloth-otf-kern--u16 data 6))
         (left-first (fontsloth-otf-kern--u16 data left-offset))
         (left-count (fontsloth-otf-kern--u16 data (+ left-offset 2)))
         (right-first (fontsloth-otf-kern--u16 data right-offset))
         (right-count (fontsloth-otf-kern--u16 data (+ right-offset 2)))
         (mappings (make-hash-table :test 'eq)))
    (dotimes (left-index left-count)
      (let* ((left (+ left-first left-index))
             (left-class (fontsloth-otf-kern--format2-class
                          data left-offset left)))
        (when (and left-class (< 0 left-class))
          (dotimes (right-index right-count)
            (let* ((right (+ right-first right-index))
                   (right-class (fontsloth-otf-kern--format2-class
                                 data right-offset right)))
              (when (and right-class (< 0 right-class))
                (let ((value-offset (+ array-offset
                                       (* 2 (+ (* left-class row-width)
                                               right-class)))))
                  (when (<= (+ value-offset 2) (length data))
                    (puthash (logior (ash left 16) right)
                             (fontsloth-otf-kern--s16 data value-offset)
                             mappings)))))))))
    mappings))

(defun fontsloth-otf-kern--parse (data)
  "Parse a complete kern table from DATA.
All subtables are parsed.  Formats 0, 2, and 3 are decoded.  Other
formats retain their raw payload and contribute no mappings."
  (let* ((length (length data))
         (major-version (if (<= 2 length) (fontsloth-otf-kern--u16 data 0) nil))
         (minor-version (if (and (not (= 0 major-version))
                                 (<= 4 length))
                            (fontsloth-otf-kern--u16 data 2)
                          nil))
         (count-offset (if (= 0 major-version) 2 4))
         (num-sub-tables (if (and major-version
                                  (<= (+ count-offset
                                         (if (= 0 major-version) 2 4))
                                      length))
                             (if (= 0 major-version)
                                 (fontsloth-otf-kern--u16 data count-offset)
                               (fontsloth-otf-kern--u32 data count-offset))
                           (error "Truncated kern table")))
         (subtable-header-size (if (= 0 major-version) 6 8))
         (offset (if (= 0 major-version) 4 8))
         (subtables nil)
         (mappings (make-hash-table :test 'eq)))
    (unless (or (= 0 major-version) (= 1 major-version))
      (error "Unsupported kern table version %s" major-version))
    (unless (<= offset length)
      (error "Truncated kern table"))
    (dotimes (_ num-sub-tables)
      (unless (<= (+ offset subtable-header-size) length)
        (error "Truncated kern subtable header"))
      (let* ((sub-version (if (= 0 major-version)
                              (fontsloth-otf-kern--u16 data offset)
                            1))
             (sub-length (if (= 0 major-version)
                             (fontsloth-otf-kern--u16 data (+ offset 2))
                           (fontsloth-otf-kern--u32 data offset)))
             (format (if (= 0 major-version)
                         (aref data (+ offset 4))
                       (aref data (+ offset 5))))
             (coverage (if (= 0 major-version)
                           (aref data (+ offset 5))
                         (aref data (+ offset 4))))
             (tuple-index (if (= 0 major-version)
                              0
                            (fontsloth-otf-kern--u16 data (+ offset 6))))
             (payload-start (+ offset subtable-header-size))
             (payload-end (+ offset sub-length)))
        (unless (and (<= subtable-header-size sub-length)
                     (<= payload-end length))
          (error "Truncated kern subtable"))
        (let* ((raw (substring data payload-start payload-end))
               (parsed
                (cl-case format
                  (0 (bindat-unpack fontsloth-otf-kern--format0-spec raw))
                  (2 (list (cons 'mappings
                                 (fontsloth-otf-kern--format2-mappings raw))))
                  (3 (bindat-unpack fontsloth-otf-kern--format3-spec raw))
                  (t nil)))
               (sub-mappings (or (alist-get 'mappings parsed)
                                 (make-hash-table :test 'eq))))
          (maphash (lambda (key value) (puthash key value mappings)) sub-mappings)
          (push (list (cons 'version sub-version)
                      (cons 'length sub-length)
                      (cons 'format format)
                      (cons 'coverage coverage)
                      (cons 'tuple-index tuple-index)
                      (cons 'raw raw)
                      (cons 'data parsed)
                      (cons 'mappings sub-mappings))
                subtables))
        (setq offset payload-end)))
    (list (cons 'major-version major-version)
          (cons 'minor-version minor-version)
          (cons 'num-sub-tables num-sub-tables)
          (cons 'sub-tables (apply #'vector (nreverse subtables)))
          (cons 'mappings mappings))))

(provide 'fontsloth-otf-kern)
;;; fontsloth-otf-kern.el ends here
