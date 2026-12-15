;;; fontsloth-otf-typo.el --- Advanced typography table portion of otf/ttf bindat parser -*- lexical-binding: t -*-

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

;; Part of fontsloth.

;; fontsloth-otf-typo.el: parses the advanced typography portions of
;; otf/ttf files.  GSUB and the hot GPOS paths are imperative.  GDEF and
;; the small GSUB/GPOS helper tables still use bindat per the parser
;; selection policy in README.org.


;;; Code:

(require 'bindat)
(require 'cl-lib)
(require 'map)
(require 'seq)

(require 'fontsloth-log)
(require 'fontsloth-otf-)
(require 'fontsloth-otf-var)

(defsubst fontsloth-otf-typo--offset-spec (offset spec)
  "Unpack SPEC at OFFSET, then carry on where the caller left off.
OFFSET is an absolute index, not relative.

Every use of this is a value field whose enclosing subtable keeps reading
after it, so the seek has to be bracketed: a seek that leaves
`bindat-idx' at the nested structure corrupts anything parsed in a loop,
because the next iteration resumes inside the structure just read.  That
is what broke a cursive subtable with more than one entry-exit record:
record 0's anchor moved the cursor onto itself, so record 1 was read out
of the anchor's bytes.  `fontsloth-otf--with-offset' saves and restores
the index for exactly this case."
  (fontsloth-otf--with-offset offset t spec))

(defvar fontsloth-otf-typo--glyph-range-spec
  (bindat-type
    (range-count uint 16)
    (ranges
     vec range-count
     type (bindat-type
            (start-glyph-id uint 16)
            (end-glyph-id uint 16)
            ;; this is the class id in a class def and the start coverage index
            ;; in a coverage table
            (index uint 16))))
  "A spec for glyph ranges used by class defs and coverage tables.")

(defvar fontsloth-otf-typo--gdef-glyph-class-def-spec
  (bindat-type
    (format uint 16)
    (_ type (cl-case format
              (1 (bindat-type
                   (start-glyph-id uint 16)
                   (glyph-count uint 16)
                   (class-value-array vec glyph-count uint 16)))
              (2 fontsloth-otf-typo--glyph-range-spec)
              (t (bindat-type unit nil)))))
  "A spec for a class def used by GPOS and GDEF.
see URL `https://docs.microsoft.com/en-us/typography/opentype/spec/chapter2#class-definition-table'")

(defvar fontsloth-otf-typo--coverage-spec
  (bindat-type
    (format uint 16)
    (_ type (cl-case format
              (1 (bindat-type
                   (glyph-count uint 16)
                   (glyphs vec glyph-count uint 16)))
              (2 fontsloth-otf-typo--glyph-range-spec)
              (t (bindat-type unit nil)))))
  "A spec for a GPOS Coverage table.
Note that this is very similar to class def table but not quite!
see URL `https://docs.microsoft.com/en-us/typography/opentype/spec/chapter2#coverage-table'")

(defvar fontsloth-otf-typo--mark-glyph-sets-spec
  (bindat-type
    (table-offset unit bindat-idx)
    (format uint 16)
    (count uint 16)
    (coverage-offsets vec count type (bindat-type (offset uint 32)))
    (coverages
     vec count type
     (fontsloth-otf-typo--offset-spec
      (+ table-offset
         (alist-get 'offset (elt coverage-offsets bindat--i)))
      fontsloth-otf-typo--coverage-spec)))
  "A spec for the GDEF MarkGlyphSetsDef table.
see URL `https://docs.microsoft.com/en-us/typography/opentype/spec/gdef#mark-glyph-sets-table'")

(defvar fontsloth-otf-typo-gdef-spec
  (bindat-type
    (table-offset unit bindat-idx)
    (major-version uint 16)
    (minor-version uint 16)
    (glyph-class-def-offset uint 16)
    (attach-list-offset uint 16)
    (lig-caret-offset uint 16)
    (mark-attach-class-def-offset uint 16)
    (mark-glyph-sets-def-offset
     type (if (>= minor-version 2) (bindat-type uint 16)
            (bindat-type unit nil)))
    (item-var-store-offset
     type (if (>= minor-version 3) (bindat-type uint 32)
            (bindat-type unit nil)))
    (glyph-class-def
     type
     (if (/= 0 glyph-class-def-offset)
         (fontsloth-otf-typo--offset-spec
          (+ table-offset glyph-class-def-offset)
          fontsloth-otf-typo--gdef-glyph-class-def-spec)
       (bindat-type unit nil)))
    (mark-attach-class-def
     type
     (if (/= 0 mark-attach-class-def-offset)
         (fontsloth-otf-typo--offset-spec
          (+ table-offset mark-attach-class-def-offset)
          fontsloth-otf-typo--gdef-glyph-class-def-spec)
       (bindat-type unit nil)))
    (mark-glyph-sets-def
     type
     (if (and (integerp mark-glyph-sets-def-offset)
              (/= 0 mark-glyph-sets-def-offset))
         (fontsloth-otf-typo--offset-spec
          (+ table-offset mark-glyph-sets-def-offset)
          fontsloth-otf-typo--mark-glyph-sets-spec)
       (bindat-type unit nil))))
  "A spec for OTF GDEF.
see URL `https://docs.microsoft.com/en-us/typography/opentype/spec/gdef'")

(defun fontsloth-otf-typo--parse-gdef-item-var-store (gdef data)
  "Attach GDEF's ItemVariationStore to GDEF, parsed from DATA.
The offset is relative to the GDEF table start.  A zero offset means the
table has none.  GPOS variation-index devices reference this store."
  (when-let* ((offset (alist-get 'item-var-store-offset gdef))
              ((integerp offset))
              ((> offset 0)))
    (setf (alist-get 'item-var-store gdef)
          (fontsloth-otf-var--parse-item-variation-store
           data (+ (alist-get 'table-offset gdef) offset))))
  gdef)

(defsubst fontsloth-otf-typo--read-u16 (data offset)
  "Read a big-endian uint16 from DATA at OFFSET."
  (logior (ash (aref data offset) 8) (aref data (1+ offset))))

(defsubst fontsloth-otf-typo--read-u32 (data offset)
  "Read a big-endian uint32 from DATA at OFFSET."
  (logior (ash (fontsloth-otf-typo--read-u16 data offset) 16)
          (fontsloth-otf-typo--read-u16 data (+ offset 2))))

(defsubst fontsloth-otf-typo--read-s16 (data offset)
  "Read a big-endian signed 16-bit integer from DATA at OFFSET."
  (let ((value (fontsloth-otf-typo--read-u16 data offset)))
    (if (>= value #x8000) (- value #x10000) value)))

(defun fontsloth-otf-typo--read-u16-vector (data offset count)
  "Read COUNT uint16 values from DATA at OFFSET."
  (let ((values (make-vector count 0)))
    (dotimes (i count)
      (aset values i (fontsloth-otf-typo--read-u16 data (+ offset (* i 2)))))
    values))


;;; GPOS parsing.
;;
;; The GPOS tables are on the hot parse path: real fonts can have tens of
;; thousands of pairs and anchors.  They are read imperatively so that no
;; bindat type or temporary value-record spec is allocated per element.

(defsubst fontsloth-otf-typo--value-record-size (format)
  "Return the byte size of a GPOS value record with FORMAT."
  (* 2 (logcount (logand format 255))))

(defun fontsloth-otf-typo--parse-device (data offset)
  "Parse a GPOS device table from DATA at OFFSET."
  (let* ((start-size (fontsloth-otf-typo--read-u16 data offset))
         (end-size (fontsloth-otf-typo--read-u16 data (+ offset 2)))
         (delta-format (fontsloth-otf-typo--read-u16 data (+ offset 4)))
         (words (when (memq delta-format '(1 2 3))
                  (let ((count (max 0 (1+ (ash (- end-size start-size)
                                                (- delta-format 4))))))
                    (list (cons 'values
                                (fontsloth-otf-typo--read-u16-vector
                                 data (+ offset 6) count)))))))
    (list (cons 'start-size start-size)
          (cons 'end-size end-size)
          (cons 'delta-format delta-format)
          (cons 'words words))))

(defun fontsloth-otf-typo-device-pixel-delta (device ppem)
  "Return DEVICE's signed pixel delta at PPEM, or nil.
DEVICE is a parsed device table.  A hinting device stores packed
2, 4, or 8-bit deltas for pixel sizes START-SIZE through END-SIZE."
  (let* ((start-size (alist-get 'start-size device))
         (end-size (alist-get 'end-size device))
         (delta-format (alist-get 'delta-format device))
         (words (alist-get 'words device))
         (words (if (vectorp words) words (alist-get 'values words))))
    (when (and words ppem
               (memq delta-format '(1 2 3))
               (>= ppem start-size) (<= ppem end-size))
      (let* ((f delta-format)
             (bits-per-value (ash 1 f))
             (values-per-word (ash 1 (- 4 f)))
             (index (- ppem start-size))
             (word (aref words (/ index values-per-word)))
             (slot (mod index values-per-word))
             (shift (- 16 (* (1+ slot) bits-per-value)))
             (mask (1- (ash 1 bits-per-value)))
             (value (logand mask (ash word (- shift)))))
        (if (>= value (ash 1 (1- bits-per-value)))
            (- value (ash 1 bits-per-value))
          value)))))


(defun fontsloth-otf-typo--parse-value-record (data offset format
                                                    &optional base-offset)
  "Parse a GPOS value record from DATA at OFFSET with FORMAT.
BASE-OFFSET is the enclosing subtable start, which device offsets are
relative to.  Without it the offsets are kept but no device is resolved.
A resolved device table is stored under the same field without
`-offset', for example `x-placement-device'."
  (let ((pos offset)
        (result nil))
    (when (/= 0 (logand format 1))
      (push (cons 'x-placement (fontsloth-otf-typo--read-s16 data pos))
            result)
      (setq pos (+ pos 2)))
    (when (/= 0 (logand format 2))
      (push (cons 'y-placement (fontsloth-otf-typo--read-s16 data pos))
            result)
      (setq pos (+ pos 2)))
    (when (/= 0 (logand format 4))
      (push (cons 'x-advance (fontsloth-otf-typo--read-s16 data pos))
            result)
      (setq pos (+ pos 2)))
    (when (/= 0 (logand format 8))
      (push (cons 'y-advance (fontsloth-otf-typo--read-s16 data pos))
            result)
      (setq pos (+ pos 2)))
    (cl-loop for (bit field) in
             '((16 x-placement-device)
               (32 y-placement-device)
               (64 x-advance-device)
               (128 y-advance-device))
             when (/= 0 (logand format bit))
             do (let ((offset-field (intern (format "%s-offset" field)))
                      (device-offset
                       (fontsloth-otf-typo--read-u16 data pos)))
                  (setq pos (+ pos 2))
                  (push (cons offset-field device-offset) result)
                  (push (cons field
                              (when (and base-offset (/= 0 device-offset))
                                (fontsloth-otf-typo--parse-device
                                 data (+ base-offset device-offset))))
                        result)))
    (nreverse result)))

(defun fontsloth-otf-typo--parse-anchor (data offset)
  "Parse a GPOS anchor table from DATA at OFFSET.
Format-3 device offsets are relative to the anchor itself."
  (let* ((format (fontsloth-otf-typo--read-u16 data offset))
         (x (fontsloth-otf-typo--read-s16 data (+ offset 2)))
         (y (fontsloth-otf-typo--read-s16 data (+ offset 4)))
         (anchor-point (when (= 2 format)
                         (fontsloth-otf-typo--read-u16 data (+ offset 6))))
         (x-device-offset (when (= 3 format)
                            (fontsloth-otf-typo--read-u16 data (+ offset 6))))
         (y-device-offset (when (= 3 format)
                            (fontsloth-otf-typo--read-u16 data (+ offset 8)))))
    (list (cons 'anchor-format format)
          (cons 'x-coord x)
          (cons 'y-coord y)
          (cons 'anchor-point anchor-point)
          (cons 'x-device-offset x-device-offset)
          (cons 'y-device-offset y-device-offset)
          (cons 'x-device
                (when (and (integerp x-device-offset)
                           (/= 0 x-device-offset))
                  (fontsloth-otf-typo--parse-device
                   data (+ offset x-device-offset))))
          (cons 'y-device
                (when (and (integerp y-device-offset)
                           (/= 0 y-device-offset))
                  (fontsloth-otf-typo--parse-device
                   data (+ offset y-device-offset)))))))

(defun fontsloth-otf-typo--parse-mark-array (data offset)
  "Parse a GPOS MarkArray table from DATA at OFFSET."
  (let* ((base offset)
         (count (fontsloth-otf-typo--read-u16 data offset))
         (records (make-vector count nil))
         (anchors (make-vector count nil)))
    (dotimes (i count)
      (let* ((record (+ offset 2 (* i 4)))
             (mark-class (fontsloth-otf-typo--read-u16 data record))
             (anchor-offset (fontsloth-otf-typo--read-u16 data (+ record 2))))
        (aset records i
              (list (cons 'mark-class mark-class)
                    (cons 'anchor-offset anchor-offset)))
        (aset anchors i
              (when (/= 0 anchor-offset)
                (fontsloth-otf-typo--parse-anchor
                 data (+ base anchor-offset))))))
    (list (cons 'mark-base-offset base)
          (cons 'mark-count count)
          (cons 'mark-records records)
          (cons 'anchors anchors))))

(defun fontsloth-otf-typo--parse-base-array (data offset class-count)
  "Parse a GPOS BaseArray with CLASS-COUNT mark classes from DATA at OFFSET."
  (let* ((base-count (fontsloth-otf-typo--read-u16 data offset))
         (total (* base-count class-count))
         (offsets (fontsloth-otf-typo--read-u16-vector
                   data (+ offset 2) total))
         (anchors (make-vector total nil)))
    (dotimes (i total)
      (let ((anchor-offset (aref offsets i)))
        (aset anchors i
              (when (/= 0 anchor-offset)
                (fontsloth-otf-typo--parse-anchor
                 data (+ offset anchor-offset))))))
    (list (cons 'base-offset offset)
          (cons 'base-count base-count)
          (cons 'base-anchor-offsets offsets)
          (cons 'anchors anchors))))

(defun fontsloth-otf-typo--parse-mark2-array (data offset class-count)
  "Parse a GPOS Mark2Array with CLASS-COUNT mark classes from DATA at OFFSET."
  (let* ((mark2-count (fontsloth-otf-typo--read-u16 data offset))
         (total (* mark2-count class-count))
         (offsets (fontsloth-otf-typo--read-u16-vector
                   data (+ offset 2) total))
         (anchors (make-vector total nil)))
    (dotimes (i total)
      (let ((anchor-offset (aref offsets i)))
        (aset anchors i
              (when (/= 0 anchor-offset)
                (fontsloth-otf-typo--parse-anchor
                 data (+ offset anchor-offset))))))
    (list (cons 'mark2-offset offset)
          (cons 'mark2-count mark2-count)
          (cons 'mark2-anchor-offsets offsets)
          (cons 'anchors anchors))))

(defun fontsloth-otf-typo--parse-ligature-attach (data offset class-count)
  "Parse a GPOS LigatureAttach with CLASS-COUNT classes from DATA at OFFSET."
  (let* ((component-count (fontsloth-otf-typo--read-u16 data offset))
         (total (* component-count class-count))
         (offsets (fontsloth-otf-typo--read-u16-vector
                   data (+ offset 2) total))
         (anchors (make-vector total nil)))
    (dotimes (i total)
      (let ((anchor-offset (aref offsets i)))
        (aset anchors i
              (when (/= 0 anchor-offset)
                (fontsloth-otf-typo--parse-anchor
                 data (+ offset anchor-offset))))))
    (list (cons 'attach-offset offset)
          (cons 'component-count component-count)
          (cons 'component-anchor-offsets offsets)
          (cons 'anchors anchors))))

(defun fontsloth-otf-typo--parse-ligature-array (data offset class-count)
  "Parse a GPOS LigatureArray with CLASS-COUNT classes from DATA at OFFSET."
  (let* ((count (fontsloth-otf-typo--read-u16 data offset))
         (offsets (fontsloth-otf-typo--read-u16-vector
                   data (+ offset 2) count))
         (attachments (make-vector count nil)))
    (dotimes (i count)
      (aset attachments i
            (fontsloth-otf-typo--parse-ligature-attach
             data (+ offset (aref offsets i)) class-count)))
    (list (cons 'ligature-array-offset offset)
          (cons 'ligature-count count)
          (cons 'ligature-attach-offsets offsets)
          (cons 'attachments attachments))))

(defun fontsloth-otf-typo--parse-single-pos (data offset)
  "Parse a GPOS single adjustment subtable from DATA at OFFSET."
  (let ((format (fontsloth-otf-typo--read-u16 data offset)))
    (append
     (list (cons 'offset offset)
           (cons 'single-pos-format format))
     (pcase format
       (1
        (let* ((coverage-offset
                (fontsloth-otf-typo--read-u16 data (+ offset 2)))
               (value-format
                (fontsloth-otf-typo--read-u16 data (+ offset 4))))
          (list (cons 'offset-base offset)
                (cons 'coverage-offset coverage-offset)
                (cons 'value-format value-format)
                (cons 'value
                      (fontsloth-otf-typo--parse-value-record
                       data (+ offset 6) value-format offset))
                (cons 'coverage
                      (fontsloth-otf-typo--parse-gsub-coverage
                       data (+ offset coverage-offset))))))
       (2
        (let* ((coverage-offset
                (fontsloth-otf-typo--read-u16 data (+ offset 2)))
               (value-format
                (fontsloth-otf-typo--read-u16 data (+ offset 4)))
               (value-count
                (fontsloth-otf-typo--read-u16 data (+ offset 6)))
               (size (fontsloth-otf-typo--value-record-size value-format))
               (values (make-vector value-count nil)))
          (dotimes (i value-count)
            (aset values i
                  (fontsloth-otf-typo--parse-value-record
                   data (+ offset 8 (* i size)) value-format offset)))
          (list (cons 'offset-base offset)
                (cons 'coverage-offset coverage-offset)
                (cons 'value-format value-format)
                (cons 'value-count value-count)
                (cons 'values values)
                (cons 'coverage
                      (fontsloth-otf-typo--parse-gsub-coverage
                       data (+ offset coverage-offset))))))
       (_ nil)))))

(defun fontsloth-otf-typo--parse-cursive-pos (data offset)
  "Parse a GPOS cursive attachment subtable from DATA at OFFSET."
  (let ((format (fontsloth-otf-typo--read-u16 data offset)))
    (append
     (list (cons 'offset offset)
           (cons 'cursive-pos-format format))
     (pcase format
       (1
        (let* ((coverage-offset
                (fontsloth-otf-typo--read-u16 data (+ offset 2)))
               (count (fontsloth-otf-typo--read-u16 data (+ offset 4)))
               (records (make-vector count nil)))
          (dotimes (i count)
            (let* ((record (+ offset 6 (* i 4)))
                   (entry-offset
                    (fontsloth-otf-typo--read-u16 data record))
                   (exit-offset
                    (fontsloth-otf-typo--read-u16 data (+ record 2))))
              (aset records i
                    (list (cons 'entry-anchor-offset entry-offset)
                          (cons 'entry-anchor
                                (when (/= 0 entry-offset)
                                  (fontsloth-otf-typo--parse-anchor
                                   data (+ offset entry-offset))))
                          (cons 'exit-anchor-offset exit-offset)
                          (cons 'exit-anchor
                                (when (/= 0 exit-offset)
                                  (fontsloth-otf-typo--parse-anchor
                                   data (+ offset exit-offset))))))))
          (list (cons 'offset-base offset)
                (cons 'coverage-offset coverage-offset)
                (cons 'entry-exit-count count)
                (cons 'entry-exit-records records)
                (cons 'coverage
                      (fontsloth-otf-typo--parse-gsub-coverage
                       data (+ offset coverage-offset))))))
       (_ nil)))))

(defun fontsloth-otf-typo--parse-pair-set (data offset value-format-1
                                                value-format-2 base-offset)
  "Parse a GPOS PairSet from DATA at OFFSET.
VALUE-FORMAT-1 and VALUE-FORMAT-2 describe the pair's value records, whose
device offsets are relative to BASE-OFFSET."
  (let* ((count (fontsloth-otf-typo--read-u16 data offset))
         (size1 (fontsloth-otf-typo--value-record-size value-format-1))
         (size2 (fontsloth-otf-typo--value-record-size value-format-2))
         (record-size (+ 2 size1 size2))
         (pos (+ offset 2))
         (pairs (make-vector count nil)))
    (dotimes (i count)
      (let ((second-glyph-id (fontsloth-otf-typo--read-u16 data pos)))
        (aset pairs i
              (list (cons 'second-glyph-id second-glyph-id)
                    (cons 'value-1
                          (when (/= 0 value-format-1)
                            (fontsloth-otf-typo--parse-value-record
                             data (+ pos 2) value-format-1 base-offset)))
                    (cons 'value-2
                          (when (/= 0 value-format-2)
                            (fontsloth-otf-typo--parse-value-record
                             data (+ pos 2 size1) value-format-2
                             base-offset)))))
        (setq pos (+ pos record-size))))
    (list (cons 'count count)
          (cons 'pair-values pairs))))

(defun fontsloth-otf-typo--parse-pair-pos (data offset)
  "Parse a GPOS pair adjustment subtable from DATA at OFFSET."
  (let ((format (fontsloth-otf-typo--read-u16 data offset)))
    (append
     (list (cons 'offset offset)
           (cons 'pair-pos-format format))
     (pcase format
       (1
        (let* ((coverage-offset
                (fontsloth-otf-typo--read-u16 data (+ offset 2)))
               (coverage
                (fontsloth-otf-typo--parse-gsub-coverage
                 data (+ offset coverage-offset)))
               (value-format-1
                (fontsloth-otf-typo--read-u16 data (+ offset 4)))
               (value-format-2
                (fontsloth-otf-typo--read-u16 data (+ offset 6)))
               (pair-set-count
                (fontsloth-otf-typo--read-u16 data (+ offset 8)))
               (pair-set-offsets
                (fontsloth-otf-typo--read-u16-vector
                 data (+ offset 10) pair-set-count))
               (pair-sets (make-vector pair-set-count nil)))
          (dotimes (i pair-set-count)
            (aset pair-sets i
                  (fontsloth-otf-typo--parse-pair-set
                   data (+ offset (aref pair-set-offsets i))
                   value-format-1 value-format-2 offset)))
          (list (cons 'coverage-offset coverage-offset)
                (cons 'mark-offset (+ offset 4))
                (cons 'coverage coverage)
                (cons 'value-format-1 value-format-1)
                (cons 'value-format-2 value-format-2)
                (cons 'pair-set-count pair-set-count)
                (cons 'pair-set-offsets pair-set-offsets)
                (cons 'pair-sets pair-sets))))
       (2
        (let* ((coverage-offset
                (fontsloth-otf-typo--read-u16 data (+ offset 2)))
               (coverage
                (fontsloth-otf-typo--parse-gsub-coverage
                 data (+ offset coverage-offset)))
               (value-format-1
                (fontsloth-otf-typo--read-u16 data (+ offset 4)))
               (value-format-2
                (fontsloth-otf-typo--read-u16 data (+ offset 6)))
               (class-def-1-offset
                (fontsloth-otf-typo--read-u16 data (+ offset 8)))
               (class-def-1
                (fontsloth-otf-typo--parse-gsub-class-def
                 data (+ offset class-def-1-offset)))
               (class-def-2-offset
                (fontsloth-otf-typo--read-u16 data (+ offset 10)))
               (class-def-2
                (when (/= 0 class-def-2-offset)
                  (fontsloth-otf-typo--parse-gsub-class-def
                   data (+ offset class-def-2-offset))))
               (class1-count
                (fontsloth-otf-typo--read-u16 data (+ offset 12)))
               (class2-count
                (fontsloth-otf-typo--read-u16 data (+ offset 14)))
               (size1 (fontsloth-otf-typo--value-record-size value-format-1))
               (size2 (fontsloth-otf-typo--value-record-size value-format-2))
               (record-size (+ size1 size2))
               (pos (+ offset 16))
               (class-records (make-vector class1-count nil)))
          (dotimes (i class1-count)
            (let ((row (make-vector class2-count nil)))
              (dotimes (j class2-count)
                (aset row j
                      (list (cons 'value-1
                                  (when (/= 0 value-format-1)
                                    (fontsloth-otf-typo--parse-value-record
                                     data pos value-format-1 offset)))
                            (cons 'value-2
                                  (when (/= 0 value-format-2)
                                    (fontsloth-otf-typo--parse-value-record
                                     data (+ pos size1) value-format-2
                                     offset)))))
                (setq pos (+ pos record-size)))
              (aset class-records i row)))
          (list (cons 'coverage-offset coverage-offset)
                (cons 'mark-offset1 (+ offset 4))
                (cons 'coverage coverage)
                (cons 'value-format-1 value-format-1)
                (cons 'value-format-2 value-format-2)
                (cons 'class-def-1-offset class-def-1-offset)
                (cons 'mark-offset2 (+ offset 10))
                (cons 'class-def-1 class-def-1)
                (cons 'class-def-2-offset class-def-2-offset)
                (cons 'mark-offset3 (+ offset 12))
                (cons 'class-def-2 class-def-2)
                (cons 'class1-count class1-count)
                (cons 'class2-count class2-count)
                (cons 'class-records class-records))))
       (_ nil)))))

(defun fontsloth-otf-typo--parse-mark-to-base (data offset)
  "Parse a GPOS mark-to-base format-1 subtable from DATA at OFFSET."
  (let* ((offset-base offset)
         (format (fontsloth-otf-typo--read-u16 data offset))
         (mark-coverage-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 2)))
         (base-coverage-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 4)))
         (class-count (fontsloth-otf-typo--read-u16 data (+ offset 6)))
         (mark-array-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 8)))
         (base-array-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 10))))
    (list (cons 'offset-base offset-base)
          (cons 'format format)
          (cons 'mark-coverage-offset mark-coverage-offset)
          (cons 'base-coverage-offset base-coverage-offset)
          (cons 'class-count class-count)
          (cons 'mark-array-offset mark-array-offset)
          (cons 'base-array-offset base-array-offset)
          (cons 'mark-coverage
                (fontsloth-otf-typo--parse-gsub-coverage
                 data (+ offset-base mark-coverage-offset)))
          (cons 'base-coverage
                (fontsloth-otf-typo--parse-gsub-coverage
                 data (+ offset-base base-coverage-offset)))
          (cons 'mark-array
                (fontsloth-otf-typo--parse-mark-array
                 data (+ offset-base mark-array-offset)))
          (cons 'base-array
                (fontsloth-otf-typo--parse-base-array
                 data (+ offset-base base-array-offset) class-count)))))

(defun fontsloth-otf-typo--parse-mark-to-ligature (data offset)
  "Parse a GPOS mark-to-ligature format-1 subtable from DATA at OFFSET."
  (let* ((offset-base offset)
         (format (fontsloth-otf-typo--read-u16 data offset))
         (mark-coverage-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 2)))
         (ligature-coverage-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 4)))
         (class-count (fontsloth-otf-typo--read-u16 data (+ offset 6)))
         (mark-array-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 8)))
         (ligature-array-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 10))))
    (list (cons 'offset-base offset-base)
          (cons 'format format)
          (cons 'mark-coverage-offset mark-coverage-offset)
          (cons 'ligature-coverage-offset ligature-coverage-offset)
          (cons 'class-count class-count)
          (cons 'mark-array-offset mark-array-offset)
          (cons 'ligature-array-offset ligature-array-offset)
          (cons 'mark-coverage
                (fontsloth-otf-typo--parse-gsub-coverage
                 data (+ offset-base mark-coverage-offset)))
          (cons 'ligature-coverage
                (fontsloth-otf-typo--parse-gsub-coverage
                 data (+ offset-base ligature-coverage-offset)))
          (cons 'mark-array
                (fontsloth-otf-typo--parse-mark-array
                 data (+ offset-base mark-array-offset)))
          (cons 'ligature-array
                (fontsloth-otf-typo--parse-ligature-array
                 data (+ offset-base ligature-array-offset) class-count)))))

(defun fontsloth-otf-typo--parse-mark-to-mark (data offset)
  "Parse a GPOS mark-to-mark format-1 subtable from DATA at OFFSET."
  (let* ((offset-base offset)
         (format (fontsloth-otf-typo--read-u16 data offset))
         (mark1-coverage-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 2)))
         (mark2-coverage-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 4)))
         (class-count (fontsloth-otf-typo--read-u16 data (+ offset 6)))
         (mark1-array-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 8)))
         (mark2-array-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 10))))
    (list (cons 'offset-base offset-base)
          (cons 'format format)
          (cons 'mark1-coverage-offset mark1-coverage-offset)
          (cons 'mark2-coverage-offset mark2-coverage-offset)
          (cons 'class-count class-count)
          (cons 'mark1-array-offset mark1-array-offset)
          (cons 'mark2-array-offset mark2-array-offset)
          (cons 'mark1-coverage
                (fontsloth-otf-typo--parse-gsub-coverage
                 data (+ offset-base mark1-coverage-offset)))
          (cons 'mark2-coverage
                (fontsloth-otf-typo--parse-gsub-coverage
                 data (+ offset-base mark2-coverage-offset)))
          (cons 'mark1-array
                (fontsloth-otf-typo--parse-mark-array
                 data (+ offset-base mark1-array-offset)))
          (cons 'mark2-array
                (fontsloth-otf-typo--parse-mark2-array
                 data (+ offset-base mark2-array-offset) class-count)))))

(defun fontsloth-otf-typo--parse-gpos-subtable (data offset lookup-type)
  "Parse a GPOS lookup subtable of LOOKUP-TYPE from DATA at OFFSET.
Context types 7 and 8 are left nil for
`fontsloth-otf-typo--parse-gpos-context-subtables' to fill in."
  (pcase lookup-type
    (1 (fontsloth-otf-typo--parse-single-pos data offset))
    (2 (fontsloth-otf-typo--parse-pair-pos data offset))
    (3 (fontsloth-otf-typo--parse-cursive-pos data offset))
    (4 (fontsloth-otf-typo--parse-mark-to-base data offset))
    (5 (fontsloth-otf-typo--parse-mark-to-ligature data offset))
    (6 (fontsloth-otf-typo--parse-mark-to-mark data offset))
    (9 (let* ((format (fontsloth-otf-typo--read-u16 data offset))
              (extension-lookup-type
               (fontsloth-otf-typo--read-u16 data (+ offset 2)))
              (extension-offset
               (fontsloth-otf-typo--read-u32 data (+ offset 4)))
              (extension-subtable-offset (+ offset extension-offset)))
         (list (cons 'offset-base offset)
               (cons 'format format)
               (cons 'extension-lookup-type extension-lookup-type)
               (cons 'extension-offset extension-offset)
               (cons 'extension-subtable-offset extension-subtable-offset)
               (cons 'extension-subtable
                     (fontsloth-otf-typo--parse-gpos-subtable
                      data extension-subtable-offset
                      extension-lookup-type)))))
    (_ nil)))

(defun fontsloth-otf-typo--parse-gpos-lookup-table (data offset)
  "Parse a GPOS Lookup table from DATA at OFFSET."
  (let* ((lookup-offset offset)
         (lookup-type (fontsloth-otf-typo--read-u16 data offset))
         (flag-word (fontsloth-otf-typo--read-u16 data (+ offset 2)))
         (flag (fontsloth-otf-typo--decode-lookup-flag flag-word))
         (range-count (fontsloth-otf-typo--read-u16 data (+ offset 4)))
         (range-offsets
          (fontsloth-otf-typo--read-u16-vector data (+ offset 6)
                                               range-count))
         (mark-filtering-set
          (when (alist-get 'use-mark-filtering-set flag)
            (fontsloth-otf-typo--read-u16
             data (+ offset 6 (* range-count 2)))))
         (subtables (make-vector range-count nil)))
    (dotimes (i range-count)
      (aset subtables i
            (fontsloth-otf-typo--parse-gpos-subtable
             data (+ offset (aref range-offsets i)) lookup-type)))
    (list (cons 'lookup-offset lookup-offset)
          (cons 'lookup-type lookup-type)
          (cons 'flag flag)
          (cons 'range-count range-count)
          (cons 'range-offsets range-offsets)
          (cons 'mark-filtering-set mark-filtering-set)
          (cons 'subtables subtables))))

(defun fontsloth-otf-typo--parse-gpos-lookup-list (data offset)
  "Parse a GPOS LookupList from DATA at OFFSET."
  (let* ((count (fontsloth-otf-typo--read-u16 data offset))
         (lookup-offsets (make-vector count nil))
         (lookups (make-vector count nil)))
    (dotimes (i count)
      (aset lookup-offsets i
            (list (cons 'offset
                        (fontsloth-otf-typo--read-u16
                         data (+ offset 2 (* i 2)))))))
    (dotimes (i count)
      (aset lookups i
            (fontsloth-otf-typo--parse-gpos-lookup-table
             data (+ offset (alist-get 'offset
                                       (aref lookup-offsets i))))))
    (list (cons 'lookup-list-offset offset)
          (cons 'count count)
          (cons 'lookup-offsets lookup-offsets)
          (cons 'lookups lookups))))

(defun fontsloth-otf-typo--unwrap-gpos-lookup (lookup)
  "Return LOOKUP with a type-9 extension subtable replaced by its contents.
An extension lookup only exists to reach further than 16 bits, so every
consumer wants the subtable type it wraps."
  (if (and lookup (= 9 (alist-get 'lookup-type lookup)))
      (let* ((subtables (append (alist-get 'subtables lookup) nil))
             (type (cl-loop for subtable in subtables
                            for extension = (alist-get 'extension-lookup-type
                                                       subtable)
                            when extension return extension))
             (wrapped (cl-loop for subtable in subtables
                               for body = (alist-get 'extension-subtable
                                                     subtable)
                               when body collect body)))
        (if (and type wrapped)
            (let ((copy (copy-sequence lookup)))
              (setf (alist-get 'lookup-type copy) type
                    (alist-get 'subtables copy) (vconcat wrapped))
              copy)
          lookup))
    lookup))

(defun fontsloth-otf-typo--parse-gpos-context-subtable (data offset type)
  "Parse a GPOS context subtable of TYPE from DATA at OFFSET.
Types 7 and 8 have the same layout as GSUB types 5 and 6, so the GSUB
readers parse them.  Only the lookup records point at positioning
lookups."
  (pcase type
    (7 (fontsloth-otf-typo--parse-gsub-context-subtable data offset))
    (8 (fontsloth-otf-typo--parse-gsub-chain-context-subtable data offset))
    (_ nil)))

(defun fontsloth-otf-typo--parse-gpos-context-subtables (gpos data)
  "Fill in GPOS type-7 and type-8 subtables in GPOS from DATA.
The GPOS lookup parser leaves context subtables empty, because their
nested rule sets are easier to read imperatively.  GPOS is mutated in
place.  Extension wrappers of type 7 or 8 are filled in too, so the
extension unwrapping that follows sees them."
  (when-let* ((lookup-list (alist-get 'lookup-list gpos))
              (lookups (alist-get 'lookups lookup-list)))
    (cl-loop for lookup across lookups
             for type = (alist-get 'lookup-type lookup)
             do (pcase type
                  ((or 7 8)
                   (let ((subtables (alist-get 'subtables lookup))
                         (base (alist-get 'lookup-offset lookup))
                         (offsets (alist-get 'range-offsets lookup)))
                     (dotimes (i (length subtables))
                       (aset subtables i
                             (fontsloth-otf-typo--parse-gpos-context-subtable
                              data (+ base (aref offsets i)) type)))))
                  (9
                   (dolist (extension (append (alist-get 'subtables lookup)
                                              nil))
                     (let ((wrapped (alist-get 'extension-lookup-type
                                               extension)))
                       (when (memq wrapped '(7 8))
                         (setf (alist-get 'extension-subtable extension)
                               (fontsloth-otf-typo--parse-gpos-context-subtable
                                data
                                (alist-get 'extension-subtable-offset
                                           extension)
                                wrapped)))))))))
  gpos)

(defun fontsloth-otf-typo--unwrap-gpos-extensions (gpos)
  "Return GPOS with every type-9 extension lookup unwrapped in place.
The lookup list keeps its order, so lookup indices still refer to the
same substitutions."
  (when-let* ((lookup-list (alist-get 'lookup-list gpos))
              (lookups (alist-get 'lookups lookup-list)))
    (setf (alist-get 'lookups lookup-list)
          (cl-map 'vector #'fontsloth-otf-typo--unwrap-gpos-lookup lookups)))
  gpos)

(defun fontsloth-otf-typo--parse-gpos (data)
  "Parse a GPOS table from DATA into the historical alist shape."
  (let* ((major-version (fontsloth-otf-typo--read-u16 data 0))
         (minor-version (fontsloth-otf-typo--read-u16 data 2))
         (script-list-offset (fontsloth-otf-typo--read-u16 data 4))
         (feature-list-offset (fontsloth-otf-typo--read-u16 data 6))
         (lookup-list-offset (fontsloth-otf-typo--read-u16 data 8))
         (variations-offset
          (when (<= 1 minor-version)
            (fontsloth-otf-typo--read-u32 data 10))))
    (list (cons 'table-offset 0)
          (cons 'major-version major-version)
          (cons 'minor-version minor-version)
          (cons 'script-list-offset script-list-offset)
          (cons 'feature-list-offset feature-list-offset)
          (cons 'lookup-list-offset lookup-list-offset)
          (cons 'variations-offset variations-offset)
          (cons 'script-list
                (fontsloth-otf-typo--parse-gsub-script-list
                 data script-list-offset))
          (cons 'feature-list
                (fontsloth-otf-typo--parse-gsub-feature-list
                 data feature-list-offset))
          (cons 'lookup-list
                (fontsloth-otf-typo--parse-gpos-lookup-list
                 data lookup-list-offset)))))

(defun fontsloth-otf-typo--parse-gsub-class-def (data offset)
  "Parse a GSUB class definition table from DATA at OFFSET."
  (let ((format (fontsloth-otf-typo--read-u16 data offset)))
    (pcase format
      (1
       (let* ((start (fontsloth-otf-typo--read-u16 data (+ offset 2)))
              (count (fontsloth-otf-typo--read-u16 data (+ offset 4))))
         (list (cons 'format 1)
               (cons 'start-glyph-id start)
               (cons 'glyph-count count)
               (cons 'class-value-array
                     (fontsloth-otf-typo--read-u16-vector
                      data (+ offset 6) count)))))
      (2
       (let* ((count (fontsloth-otf-typo--read-u16 data (+ offset 2)))
              (ranges (make-vector count nil)))
         (dotimes (i count)
           (let ((record (+ offset 4 (* i 6))))
             (aset ranges i
                   (list (cons 'start-glyph-id
                               (fontsloth-otf-typo--read-u16 data record))
                         (cons 'end-glyph-id
                               (fontsloth-otf-typo--read-u16
                                data (+ record 2)))
                         (cons 'index
                               (fontsloth-otf-typo--read-u16
                                data (+ record 4)))))))
         (list (cons 'format 2)
               (cons 'range-count count)
               (cons 'ranges ranges))))
      (_ nil))))

(defun fontsloth-otf-typo--parse-gsub-single-subtable (data offset)
  "Parse a GSUB type-1 SingleSubst subtable from DATA at OFFSET."
  (let ((format (fontsloth-otf-typo--read-u16 data offset)))
    (pcase format
      (1
       (let ((coverage-offset
              (fontsloth-otf-typo--read-u16 data (+ offset 2))))
         (list (cons 'format 1)
               (cons 'coverage-offset coverage-offset)
               (cons 'coverage
                     (fontsloth-otf-typo--parse-gsub-coverage
                      data (+ offset coverage-offset)))
               (cons 'delta-glyph-id
                     (fontsloth-otf-typo--read-s16 data (+ offset 4))))))
      (2
       (let* ((coverage-offset
               (fontsloth-otf-typo--read-u16 data (+ offset 2)))
              (count (fontsloth-otf-typo--read-u16 data (+ offset 4))))
         (list (cons 'format 2)
               (cons 'coverage-offset coverage-offset)
               (cons 'coverage
                     (fontsloth-otf-typo--parse-gsub-coverage
                      data (+ offset coverage-offset)))
               (cons 'glyph-count count)
               (cons 'substitute-glyph-ids
                     (fontsloth-otf-typo--read-u16-vector
                      data (+ offset 6) count)))))
      (_ nil))))

(defun fontsloth-otf-typo--parse-gsub-multiple-subtable (data offset)
  "Parse a GSUB type-2 MultipleSubst format-1 subtable from DATA at OFFSET."
  (let ((format (fontsloth-otf-typo--read-u16 data offset)))
    (when (= format 1)
      (let* ((coverage-offset
              (fontsloth-otf-typo--read-u16 data (+ offset 2)))
             (sequence-count
              (fontsloth-otf-typo--read-u16 data (+ offset 4)))
             (sequence-offsets (make-vector sequence-count 0))
             (sequences (make-vector sequence-count nil)))
        (dotimes (i sequence-count)
          (aset sequence-offsets i
                (fontsloth-otf-typo--read-u16 data (+ offset 6 (* i 2)))))
        (dotimes (i sequence-count)
          (let* ((sequence-offset (+ offset (aref sequence-offsets i)))
                 (glyph-count
                  (fontsloth-otf-typo--read-u16 data sequence-offset)))
            (aset sequences i
                  (list (cons 'glyph-count glyph-count)
                        (cons 'substitute-glyph-ids
                              (fontsloth-otf-typo--read-u16-vector
                               data (+ sequence-offset 2) glyph-count))))))
        (list (cons 'format format)
              (cons 'coverage-offset coverage-offset)
              (cons 'coverage
                    (fontsloth-otf-typo--parse-gsub-coverage
                     data (+ offset coverage-offset)))
              (cons 'sequence-count sequence-count)
              (cons 'sequence-offsets sequence-offsets)
              (cons 'sequences sequences))))))

(defun fontsloth-otf-typo--parse-gsub-alternate-subtable (data offset)
  "Parse a GSUB type-3 AlternateSubst format-1 subtable from DATA at OFFSET."
  (let ((format (fontsloth-otf-typo--read-u16 data offset)))
    (when (= format 1)
      (let* ((coverage-offset
              (fontsloth-otf-typo--read-u16 data (+ offset 2)))
             (set-count (fontsloth-otf-typo--read-u16 data (+ offset 4)))
             (set-offsets (make-vector set-count 0))
             (sets (make-vector set-count nil)))
        (dotimes (i set-count)
          (aset set-offsets i
                (fontsloth-otf-typo--read-u16 data (+ offset 6 (* i 2)))))
        (dotimes (i set-count)
          (let* ((set-offset (+ offset (aref set-offsets i)))
                 (glyph-count (fontsloth-otf-typo--read-u16 data set-offset)))
            (aset sets i
                  (list (cons 'glyph-count glyph-count)
                        (cons 'alternate-glyph-ids
                              (fontsloth-otf-typo--read-u16-vector
                               data (+ set-offset 2) glyph-count))))))
        (list (cons 'format format)
              (cons 'coverage-offset coverage-offset)
              (cons 'coverage
                    (fontsloth-otf-typo--parse-gsub-coverage
                     data (+ offset coverage-offset)))
              (cons 'alternate-set-count set-count)
              (cons 'alternate-set-offsets set-offsets)
              (cons 'alternate-sets sets))))))

(defun fontsloth-otf-typo--parse-gsub-lookup-records (data offset count)
  "Read COUNT substitution lookup records from DATA at OFFSET."
  (let ((records (make-vector count nil)))
    (dotimes (i count)
      (let ((record (+ offset (* i 4))))
        (aset records i
              (list (cons 'sequence-index
                          (fontsloth-otf-typo--read-u16 data record))
                    (cons 'lookup-list-index
                          (fontsloth-otf-typo--read-u16
                           data (+ record 2)))))))
    records))

(defun fontsloth-otf-typo--parse-gsub-chain-rule (data offset)
  "Parse one GSUB ChainSubRule or ChainSubClassRule from DATA at OFFSET."
  (let* ((backtrack-count
          (fontsloth-otf-typo--read-u16 data offset))
         (backtrack (fontsloth-otf-typo--read-u16-vector
                     data (+ offset 2) backtrack-count))
         (input-count
          (fontsloth-otf-typo--read-u16 data (+ offset 2
                                                 (* backtrack-count 2))))
         (input-offset (+ offset 4 (* backtrack-count 2)))
         (input (fontsloth-otf-typo--read-u16-vector
                 data input-offset (max 0 (1- input-count))))
         (lookahead-count
          (fontsloth-otf-typo--read-u16
           data (+ input-offset (* (max 0 (1- input-count)) 2))))
         (lookahead-offset
          (+ input-offset 2 (* (max 0 (1- input-count)) 2)))
         (lookahead (fontsloth-otf-typo--read-u16-vector
                     data lookahead-offset lookahead-count))
         (subst-count
          (fontsloth-otf-typo--read-u16
           data (+ lookahead-offset (* lookahead-count 2))))
         (subst-offset (+ lookahead-offset 2 (* lookahead-count 2))))
    (list (cons 'backtrack-glyph-count backtrack-count)
          (cons 'backtrack-sequence backtrack)
          (cons 'input-glyph-count input-count)
          (cons 'input-sequence input)
          (cons 'lookahead-glyph-count lookahead-count)
          (cons 'lookahead-sequence lookahead)
          (cons 'subst-count subst-count)
          (cons 'subst-lookup-records
                (fontsloth-otf-typo--parse-gsub-lookup-records
                 data subst-offset subst-count)))))

(defun fontsloth-otf-typo--gsub-offset-valid-p (data relative offset)
  "Return non-nil when RELATIVE offset OFFSET is usable in DATA.
A zero or out-of-range relative offset is treated as an absent table,
which matches HarfBuzz and fontTools tolerance for pruned subtables."
  (and (> relative 0)
       (< offset (length data))))

(defun fontsloth-otf-typo--parse-gsub-chain-rule-set (data offset)
  "Parse one GSUB ChainSubRuleSet or ChainSubClassSet from DATA at OFFSET."
  (let* ((count (fontsloth-otf-typo--read-u16 data offset))
         (offsets (fontsloth-otf-typo--read-u16-vector
                   data (+ offset 2) count))
         (rules (make-vector count nil)))
    (dotimes (i count)
      (let ((relative (aref offsets i)))
        (aset rules i
              (when (fontsloth-otf-typo--gsub-offset-valid-p
                     data relative (+ offset relative))
                (fontsloth-otf-typo--parse-gsub-chain-rule
                 data (+ offset relative))))))
    (list (cons 'rule-count count)
          (cons 'rule-offsets offsets)
          (cons 'rules rules))))

(defun fontsloth-otf-typo--parse-gsub-chain-format1 (data offset)
  "Parse a GSUB type-6 ChainContextSubst format-1 subtable.
DATA is the GSUB table and OFFSET is the subtable offset."
  (let* ((coverage-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 2)))
         (set-count (fontsloth-otf-typo--read-u16 data (+ offset 4)))
         (set-offsets (fontsloth-otf-typo--read-u16-vector
                       data (+ offset 6) set-count))
         (sets (make-vector set-count nil)))
    (dotimes (i set-count)
      (let ((relative (aref set-offsets i)))
        (aset sets i
              (when (fontsloth-otf-typo--gsub-offset-valid-p
                     data relative (+ offset relative))
                (fontsloth-otf-typo--parse-gsub-chain-rule-set
                 data (+ offset relative))))))
    (list (cons 'format 1)
          (cons 'coverage-offset coverage-offset)
          (cons 'coverage
                (fontsloth-otf-typo--parse-gsub-coverage
                 data (+ offset coverage-offset)))
          (cons 'chain-sub-rule-set-count set-count)
          (cons 'chain-sub-rule-set-offsets set-offsets)
          (cons 'chain-sub-rule-sets sets))))

(defun fontsloth-otf-typo--parse-gsub-chain-format2 (data offset)
  "Parse a GSUB type-6 ChainContextSubst format-2 subtable.
DATA is the GSUB table and OFFSET is the subtable offset."
  (let* ((coverage-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 2)))
         (backtrack-class-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 4)))
         (input-class-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 6)))
         (lookahead-class-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 8)))
         (set-count (fontsloth-otf-typo--read-u16 data (+ offset 10)))
         (set-offsets (fontsloth-otf-typo--read-u16-vector
                       data (+ offset 12) set-count))
         (sets (make-vector set-count nil)))
    (dotimes (i set-count)
      (let ((relative (aref set-offsets i)))
        (aset sets i
              (when (fontsloth-otf-typo--gsub-offset-valid-p
                     data relative (+ offset relative))
                (fontsloth-otf-typo--parse-gsub-chain-rule-set
                 data (+ offset relative))))))
    (list (cons 'format 2)
          (cons 'coverage-offset coverage-offset)
          (cons 'coverage
                (fontsloth-otf-typo--parse-gsub-coverage
                 data (+ offset coverage-offset)))
          (cons 'backtrack-class-def
                (when (> backtrack-class-offset 0)
                  (fontsloth-otf-typo--parse-gsub-class-def
                   data (+ offset backtrack-class-offset))))
          (cons 'input-class-def
                (when (> input-class-offset 0)
                  (fontsloth-otf-typo--parse-gsub-class-def
                   data (+ offset input-class-offset))))
          (cons 'lookahead-class-def
                (when (> lookahead-class-offset 0)
                  (fontsloth-otf-typo--parse-gsub-class-def
                   data (+ offset lookahead-class-offset))))
          (cons 'chain-sub-class-set-count set-count)
          (cons 'chain-sub-class-set-offsets set-offsets)
          (cons 'chain-sub-class-sets sets))))

(defun fontsloth-otf-typo--parse-gsub-chain-format3 (data offset)
  "Parse a GSUB type-6 ChainContextSubst format-3 subtable.
DATA is the GSUB table and OFFSET is the subtable offset."
  (let* ((backtrack-count
          (fontsloth-otf-typo--read-u16 data (+ offset 2)))
         (backtrack-offsets
          (fontsloth-otf-typo--read-u16-vector
           data (+ offset 4) backtrack-count))
         (input-offset (+ offset 4 (* backtrack-count 2)))
         (input-count
          (fontsloth-otf-typo--read-u16 data input-offset))
         (input-offsets
          (fontsloth-otf-typo--read-u16-vector
           data (+ input-offset 2) input-count))
         (lookahead-offset (+ input-offset 2 (* input-count 2)))
         (lookahead-count
          (fontsloth-otf-typo--read-u16 data lookahead-offset))
         (lookahead-offsets
          (fontsloth-otf-typo--read-u16-vector
           data (+ lookahead-offset 2) lookahead-count))
         (subst-offset (+ lookahead-offset 2 (* lookahead-count 2)))
         (subst-count (fontsloth-otf-typo--read-u16 data subst-offset))
         (coverages
          (lambda (offsets)
            (let ((result (make-vector (length offsets) nil)))
              (dotimes (i (length offsets))
                (aset result i
                      (fontsloth-otf-typo--parse-gsub-coverage
                       data (+ offset (aref offsets i)))))
              result))))
    (list (cons 'format 3)
          (cons 'backtrack-glyph-count backtrack-count)
          (cons 'backtrack-coverages (funcall coverages backtrack-offsets))
          (cons 'input-glyph-count input-count)
          (cons 'input-coverages (funcall coverages input-offsets))
          (cons 'lookahead-glyph-count lookahead-count)
          (cons 'lookahead-coverages (funcall coverages lookahead-offsets))
          (cons 'subst-count subst-count)
          (cons 'subst-lookup-records
                (fontsloth-otf-typo--parse-gsub-lookup-records
                 data (+ subst-offset 2) subst-count)))))

(defun fontsloth-otf-typo--parse-gsub-chain-context-subtable (data offset)
  "Parse a GSUB type-6 ChainContextSubst subtable from DATA at OFFSET."
  (pcase (fontsloth-otf-typo--read-u16 data offset)
    (1 (fontsloth-otf-typo--parse-gsub-chain-format1 data offset))
    (2 (fontsloth-otf-typo--parse-gsub-chain-format2 data offset))
    (3 (fontsloth-otf-typo--parse-gsub-chain-format3 data offset))
    (_ nil)))

(defun fontsloth-otf-typo--read-tag (data offset)
  "Read a four-byte tag from DATA at OFFSET as a string."
  (let ((tag (substring data offset (+ offset 4))))
    (if (stringp tag)
        tag
      (apply #'unibyte-string (append tag nil)))))

(defun fontsloth-otf-typo--decode-lookup-flag (word)
  "Return the alist representation of GPOS/GSUB lookup flag WORD."
  `((right-to-left . ,(= 1 (logand 1 word)))
    (ignore-base-glyphs . ,(= 2 (logand 2 word)))
    (ignore-ligatures . ,(= 4 (logand 4 word)))
    (ignore-marks . ,(= 8 (logand 8 word)))
    (use-mark-filtering-set . ,(= 16 (logand 16 word)))
    (mark-attachment-type . ,(ash (logand #xff00 word) -8))))

(defun fontsloth-otf-typo--parse-gsub-lang-sys (data offset)
  "Parse a GSUB LangSys table from DATA at OFFSET."
  (let ((feature-count (fontsloth-otf-typo--read-u16 data (+ offset 4)))
        (features (make-vector
                   (fontsloth-otf-typo--read-u16 data (+ offset 4)) 0)))
    (dotimes (i (length features))
      (aset features i
            (fontsloth-otf-typo--read-u16 data (+ offset 6 (* i 2)))))
    (list (cons 'lookup-order (fontsloth-otf-typo--read-u16 data offset))
          (cons 'req-feature-idx
                (fontsloth-otf-typo--read-u16 data (+ offset 2)))
          (cons 'feature-count feature-count)
          (cons 'feature-indices features))))

(defun fontsloth-otf-typo--parse-gsub-script-list (data offset)
  "Parse a GSUB ScriptList from DATA at OFFSET."
  (let* ((count (fontsloth-otf-typo--read-u16 data offset))
         (script-offsets (make-vector count nil))
         (scripts (make-vector count nil)))
    (dotimes (i count)
      (let ((record (+ offset 2 (* i 6))))
        (aset script-offsets i
              (list (cons 'tag (fontsloth-otf-typo--read-tag data record))
                    (cons 'offset
                          (fontsloth-otf-typo--read-u16 data (+ record 4)))))))
    (dotimes (i count)
      (let* ((script-offset (+ offset (alist-get 'offset
                                                 (aref script-offsets i))))
             (default-offset
              (fontsloth-otf-typo--read-u16 data script-offset))
             (lang-count
              (fontsloth-otf-typo--read-u16 data (+ script-offset 2))))
        (aset scripts i
              (list (cons 'tag (alist-get 'tag (aref script-offsets i)))
                    (cons 'default-lang-sys-offset default-offset)
                    (cons 'lang-sys-count lang-count)
                    (cons 'default-lang-sys
                          (when (> default-offset 0)
                            (fontsloth-otf-typo--parse-gsub-lang-sys
                             data (+ script-offset default-offset))))))))
    (list (cons 'script-list-offset offset)
          (cons 'count count)
          (cons 'script-offsets script-offsets)
          (cons 'scripts scripts))))

(defun fontsloth-otf-typo--parse-gsub-feature-list (data offset)
  "Parse a GSUB FeatureList from DATA at OFFSET."
  (let* ((count (fontsloth-otf-typo--read-u16 data offset))
         (feature-offsets (make-vector count nil))
         (features (make-vector count nil)))
    (dotimes (i count)
      (let ((record (+ offset 2 (* i 6))))
        (aset feature-offsets i
              (list (cons 'tag (fontsloth-otf-typo--read-tag data record))
                    (cons 'offset
                          (fontsloth-otf-typo--read-u16 data (+ record 4)))))))
    (dotimes (i count)
      (let* ((feature-offset (+ offset (alist-get 'offset
                                                  (aref feature-offsets i))))
             (lookup-count
              (fontsloth-otf-typo--read-u16 data (+ feature-offset 2)))
             (lookup-indices (make-vector lookup-count 0)))
        (dotimes (j lookup-count)
          (aset lookup-indices j
                (fontsloth-otf-typo--read-u16
                 data (+ feature-offset 4 (* j 2)))))
        (aset features i
              (list (cons 'tag (alist-get 'tag (aref feature-offsets i)))
                    (cons 'thing
                          (fontsloth-otf-typo--read-u16 data feature-offset))
                    (cons 'lookup-count lookup-count)
                    (cons 'lookup-indices lookup-indices)))))
    (list (cons 'feature-list-offset offset)
          (cons 'count count)
          (cons 'feature-offsets feature-offsets)
          (cons 'features features))))

(defun fontsloth-otf-typo--parse-gsub-coverage (data offset)
  "Parse a GSUB Coverage table from DATA at OFFSET."
  (let ((format (fontsloth-otf-typo--read-u16 data offset)))
    (pcase format
      (1
       (let* ((count (fontsloth-otf-typo--read-u16 data (+ offset 2)))
              (glyphs (make-vector count 0)))
         (dotimes (i count)
           (aset glyphs i
                 (fontsloth-otf-typo--read-u16 data (+ offset 4 (* i 2)))))
         (list (cons 'format 1)
               (cons 'glyph-count count)
               (cons 'glyphs glyphs))))
      (2
       (let* ((count (fontsloth-otf-typo--read-u16 data (+ offset 2)))
              (ranges (make-vector count nil)))
         (dotimes (i count)
           (let ((record (+ offset 4 (* i 6))))
             (aset ranges i
                   (list (cons 'start-glyph-id
                               (fontsloth-otf-typo--read-u16 data record))
                         (cons 'end-glyph-id
                               (fontsloth-otf-typo--read-u16
                                data (+ record 2)))
                         (cons 'index
                               (fontsloth-otf-typo--read-u16
                                data (+ record 4)))))))
         (list (cons 'format 2)
               (cons 'range-count count)
               (cons 'ranges ranges))))
      (_ nil))))

(defun fontsloth-otf-typo--parse-gsub-ligature-subtable (data offset)
  "Parse a GSUB type-4 LigatureSubst format-1 subtable from DATA at OFFSET."
  (let ((format (fontsloth-otf-typo--read-u16 data offset)))
    (when (= format 1)
      (let* ((coverage-offset
              (fontsloth-otf-typo--read-u16 data (+ offset 2)))
             (set-count
              (fontsloth-otf-typo--read-u16 data (+ offset 4)))
             (set-offsets (make-vector set-count 0))
             (sets (make-vector set-count nil)))
        (dotimes (i set-count)
          (aset set-offsets i
                (fontsloth-otf-typo--read-u16 data (+ offset 6 (* i 2)))))
        (dotimes (i set-count)
          (let* ((set-offset (+ offset (aref set-offsets i)))
                 (ligature-count
                  (fontsloth-otf-typo--read-u16 data set-offset))
                 (ligature-offsets (make-vector ligature-count 0))
                 (ligatures (make-vector ligature-count nil)))
            (dotimes (j ligature-count)
              (aset ligature-offsets j
                    (fontsloth-otf-typo--read-u16
                     data (+ set-offset 2 (* j 2)))))
            (dotimes (j ligature-count)
              (let* ((ligature-offset
                      (+ set-offset (aref ligature-offsets j)))
                     (glyph (fontsloth-otf-typo--read-u16 data ligature-offset))
                     (component-count
                      (fontsloth-otf-typo--read-u16
                       data (+ ligature-offset 2)))
                     (component-ids
                      (make-vector (max 0 (1- component-count)) 0)))
                (dotimes (k (length component-ids))
                  (aset component-ids k
                        (fontsloth-otf-typo--read-u16
                         data (+ ligature-offset 4 (* k 2)))))
                (aset ligatures j
                      (list (cons 'ligature-glyph glyph)
                            (cons 'component-count component-count)
                            (cons 'component-glyph-ids component-ids)))))
            (aset sets i
                  (list (cons 'ligature-count ligature-count)
                        (cons 'ligature-offsets ligature-offsets)
                        (cons 'ligatures ligatures)))))
        (list (cons 'format format)
              (cons 'coverage-offset coverage-offset)
              (cons 'coverage
                    (fontsloth-otf-typo--parse-gsub-coverage
                     data (+ offset coverage-offset)))
              (cons 'ligature-set-count set-count)
              (cons 'ligature-set-offsets set-offsets)
              (cons 'ligature-sets sets))))))

(defun fontsloth-otf-typo--parse-gsub-context-rule (data offset)
  "Parse one GSUB SubRule or SubClassRule from DATA at OFFSET."
  (let* ((glyph-count (fontsloth-otf-typo--read-u16 data offset))
         (subst-count (fontsloth-otf-typo--read-u16 data (+ offset 2)))
         (input (fontsloth-otf-typo--read-u16-vector
                 data (+ offset 4) (max 0 (1- glyph-count))))
         (records-offset (+ offset 4 (* (max 0 (1- glyph-count)) 2))))
    (list (cons 'glyph-count glyph-count)
          (cons 'input-sequence input)
          (cons 'subst-count subst-count)
          (cons 'subst-lookup-records
                (fontsloth-otf-typo--parse-gsub-lookup-records
                 data records-offset subst-count)))))

(defun fontsloth-otf-typo--parse-gsub-context-rule-set (data offset)
  "Parse one GSUB SubRuleSet or SubClassSet from DATA at OFFSET."
  (let* ((count (fontsloth-otf-typo--read-u16 data offset))
         (offsets (fontsloth-otf-typo--read-u16-vector
                   data (+ offset 2) count))
         (rules (make-vector count nil)))
    (dotimes (i count)
      (let ((relative (aref offsets i)))
        (aset rules i
              (when (fontsloth-otf-typo--gsub-offset-valid-p
                     data relative (+ offset relative))
                (fontsloth-otf-typo--parse-gsub-context-rule
                 data (+ offset relative))))))
    (list (cons 'rule-count count)
          (cons 'rule-offsets offsets)
          (cons 'rules rules))))

(defun fontsloth-otf-typo--parse-gsub-context-format1 (data offset)
  "Parse a GSUB type-5 ContextSubst format-1 subtable.
DATA is the GSUB table and OFFSET is the subtable offset."
  (let* ((coverage-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 2)))
         (set-count (fontsloth-otf-typo--read-u16 data (+ offset 4)))
         (set-offsets (fontsloth-otf-typo--read-u16-vector
                       data (+ offset 6) set-count))
         (sets (make-vector set-count nil)))
    (dotimes (i set-count)
      (let ((relative (aref set-offsets i)))
        (aset sets i
              (when (fontsloth-otf-typo--gsub-offset-valid-p
                     data relative (+ offset relative))
                (fontsloth-otf-typo--parse-gsub-context-rule-set
                 data (+ offset relative))))))
    (list (cons 'format 1)
          (cons 'coverage-offset coverage-offset)
          (cons 'coverage
                (fontsloth-otf-typo--parse-gsub-coverage
                 data (+ offset coverage-offset)))
          (cons 'sub-rule-set-count set-count)
          (cons 'sub-rule-set-offsets set-offsets)
          (cons 'sub-rule-sets sets))))

(defun fontsloth-otf-typo--parse-gsub-context-format2 (data offset)
  "Parse a GSUB type-5 ContextSubst format-2 subtable.
DATA is the GSUB table and OFFSET is the subtable offset."
  (let* ((coverage-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 2)))
         (class-def-offset
          (fontsloth-otf-typo--read-u16 data (+ offset 4)))
         (set-count (fontsloth-otf-typo--read-u16 data (+ offset 6)))
         (set-offsets (fontsloth-otf-typo--read-u16-vector
                       data (+ offset 8) set-count))
         (sets (make-vector set-count nil)))
    (dotimes (i set-count)
      (let ((relative (aref set-offsets i)))
        (aset sets i
              (when (fontsloth-otf-typo--gsub-offset-valid-p
                     data relative (+ offset relative))
                (fontsloth-otf-typo--parse-gsub-context-rule-set
                 data (+ offset relative))))))
    (list (cons 'format 2)
          (cons 'coverage-offset coverage-offset)
          (cons 'coverage
                (fontsloth-otf-typo--parse-gsub-coverage
                 data (+ offset coverage-offset)))
          (cons 'class-def
                (when (> class-def-offset 0)
                  (fontsloth-otf-typo--parse-gsub-class-def
                   data (+ offset class-def-offset))))
          (cons 'sub-class-set-count set-count)
          (cons 'sub-class-set-offsets set-offsets)
          (cons 'sub-class-sets sets))))

(defun fontsloth-otf-typo--parse-gsub-context-format3 (data offset)
  "Parse a GSUB type-5 ContextSubst format-3 subtable.
DATA is the GSUB table and OFFSET is the subtable offset."
  (let* ((glyph-count (fontsloth-otf-typo--read-u16 data (+ offset 2)))
         (subst-count (fontsloth-otf-typo--read-u16 data (+ offset 4)))
         (coverage-offsets (fontsloth-otf-typo--read-u16-vector
                            data (+ offset 6) glyph-count))
         (coverages (make-vector glyph-count nil)))
    (dotimes (i glyph-count)
      (aset coverages i
            (fontsloth-otf-typo--parse-gsub-coverage
             data (+ offset (aref coverage-offsets i)))))
    (list (cons 'format 3)
          (cons 'glyph-count glyph-count)
          (cons 'coverage-offsets coverage-offsets)
          (cons 'input-coverages coverages)
          (cons 'subst-count subst-count)
          (cons 'subst-lookup-records
                (fontsloth-otf-typo--parse-gsub-lookup-records
                 data (+ offset 6 (* glyph-count 2)) subst-count)))))

(defun fontsloth-otf-typo--parse-gsub-context-subtable (data offset)
  "Parse a GSUB type-5 ContextSubst subtable from DATA at OFFSET."
  (pcase (fontsloth-otf-typo--read-u16 data offset)
    (1 (fontsloth-otf-typo--parse-gsub-context-format1 data offset))
    (2 (fontsloth-otf-typo--parse-gsub-context-format2 data offset))
    (3 (fontsloth-otf-typo--parse-gsub-context-format3 data offset))
    (_ nil)))

(defun fontsloth-otf-typo--parse-gsub-reverse-chain-subtable (data offset)
  "Parse a GSUB type-8 ReverseChainSingleSubst format-1 subtable.
DATA is the GSUB table and OFFSET is the subtable offset."
  (when (= 1 (fontsloth-otf-typo--read-u16 data offset))
    (let* ((coverage-offset
            (fontsloth-otf-typo--read-u16 data (+ offset 2)))
           (backtrack-count
            (fontsloth-otf-typo--read-u16 data (+ offset 4)))
           (backtrack-offsets
            (fontsloth-otf-typo--read-u16-vector
             data (+ offset 6) backtrack-count))
           (lookahead-offset (+ offset 6 (* backtrack-count 2)))
           (lookahead-count
            (fontsloth-otf-typo--read-u16 data lookahead-offset))
           (lookahead-offsets
            (fontsloth-otf-typo--read-u16-vector
             data (+ lookahead-offset 2) lookahead-count))
           (glyph-count-offset (+ lookahead-offset 2
                                  (* lookahead-count 2)))
           (glyph-count
            (fontsloth-otf-typo--read-u16 data glyph-count-offset))
           (substitutes
            (fontsloth-otf-typo--read-u16-vector
             data (+ glyph-count-offset 2) glyph-count))
           (backtrack-coverages (make-vector backtrack-count nil))
           (lookahead-coverages (make-vector lookahead-count nil)))
      (dotimes (i backtrack-count)
        (aset backtrack-coverages i
              (fontsloth-otf-typo--parse-gsub-coverage
               data (+ offset (aref backtrack-offsets i)))))
      (dotimes (i lookahead-count)
        (aset lookahead-coverages i
              (fontsloth-otf-typo--parse-gsub-coverage
               data (+ offset (aref lookahead-offsets i)))))
      (list (cons 'format 1)
            (cons 'coverage-offset coverage-offset)
            (cons 'coverage
                  (fontsloth-otf-typo--parse-gsub-coverage
                   data (+ offset coverage-offset)))
            (cons 'backtrack-glyph-count backtrack-count)
            (cons 'backtrack-coverages backtrack-coverages)
            (cons 'lookahead-glyph-count lookahead-count)
            (cons 'lookahead-coverages lookahead-coverages)
            (cons 'glyph-count glyph-count)
            (cons 'substitute-glyph-ids substitutes)))))

(defun fontsloth-otf-typo--parse-gsub-extension-subtable (data offset)
  "Parse a GSUB type-7 ExtensionSubst subtable from DATA at OFFSET."
  (when (= 1 (fontsloth-otf-typo--read-u16 data offset))
    (let ((lookup-type (fontsloth-otf-typo--read-u16 data (+ offset 2)))
          (extension-offset
           (fontsloth-otf-typo--read-u32 data (+ offset 4))))
      (list (cons 'format 1)
            (cons 'extension-lookup-type lookup-type)
            (cons 'extension-offset extension-offset)
            (cons 'extension-subtable
                  (pcase lookup-type
                    (1 (fontsloth-otf-typo--parse-gsub-single-subtable
                        data (+ offset extension-offset)))
                    (2 (fontsloth-otf-typo--parse-gsub-multiple-subtable
                        data (+ offset extension-offset)))
                    (3 (fontsloth-otf-typo--parse-gsub-alternate-subtable
                        data (+ offset extension-offset)))
                    (4 (fontsloth-otf-typo--parse-gsub-ligature-subtable
                        data (+ offset extension-offset)))
                    (5 (fontsloth-otf-typo--parse-gsub-context-subtable
                        data (+ offset extension-offset)))
                    (6 (fontsloth-otf-typo--parse-gsub-chain-context-subtable
                        data (+ offset extension-offset)))
                    (8 (fontsloth-otf-typo--parse-gsub-reverse-chain-subtable
                        data (+ offset extension-offset)))
                    (_ nil)))))))

(defun fontsloth-otf-typo--parse-gsub-lookup-list (data offset)
  "Parse a GSUB LookupList from DATA at OFFSET."
  (let* ((count (fontsloth-otf-typo--read-u16 data offset))
         (lookup-offsets (make-vector count nil))
         (lookups (make-vector count nil)))
    (dotimes (i count)
      (let ((entry (+ offset 2 (* i 2))))
        (aset lookup-offsets i
              (list (cons 'offset
                          (fontsloth-otf-typo--read-u16 data entry))))))
    (dotimes (i count)
      (let* ((lookup-offset (+ offset (alist-get 'offset
                                                 (aref lookup-offsets i))))
             (lookup-type
              (fontsloth-otf-typo--read-u16 data lookup-offset))
             (flag (fontsloth-otf-typo--read-u16 data (+ lookup-offset 2)))
             (range-count
              (fontsloth-otf-typo--read-u16 data (+ lookup-offset 4)))
             (range-offsets (make-vector range-count 0))
             (mark-filtering-set-offset
              (+ lookup-offset 6 (* range-count 2)))
             (mark-filtering-set
              (when (and (= 16 (logand 16 flag))
                         (< mark-filtering-set-offset (length data)))
                (fontsloth-otf-typo--read-u16 data mark-filtering-set-offset))))
        (dotimes (j range-count)
          (aset range-offsets j
                (fontsloth-otf-typo--read-u16
                 data (+ lookup-offset 6 (* j 2)))))
        (let ((subtables (make-vector range-count nil)))
          (dotimes (j range-count)
            (aset subtables j
                  (pcase lookup-type
                    (1 (fontsloth-otf-typo--parse-gsub-single-subtable
                        data (+ lookup-offset (aref range-offsets j))))
                    (2 (fontsloth-otf-typo--parse-gsub-multiple-subtable
                        data (+ lookup-offset (aref range-offsets j))))
                    (3 (fontsloth-otf-typo--parse-gsub-alternate-subtable
                        data (+ lookup-offset (aref range-offsets j))))
                    (4 (fontsloth-otf-typo--parse-gsub-ligature-subtable
                        data (+ lookup-offset (aref range-offsets j))))
                    (5 (fontsloth-otf-typo--parse-gsub-context-subtable
                        data (+ lookup-offset (aref range-offsets j))))
                    (6 (fontsloth-otf-typo--parse-gsub-chain-context-subtable
                        data (+ lookup-offset (aref range-offsets j))))
                    (7 (fontsloth-otf-typo--parse-gsub-extension-subtable
                        data (+ lookup-offset (aref range-offsets j))))
                    (8 (fontsloth-otf-typo--parse-gsub-reverse-chain-subtable
                        data (+ lookup-offset (aref range-offsets j))))
                    (_ nil))))
          (aset lookups i
                (list (cons 'lookup-offset lookup-offset)
                      (cons 'lookup-type lookup-type)
                      (cons 'flag (fontsloth-otf-typo--decode-lookup-flag flag))
                      (cons 'mark-filtering-set mark-filtering-set)
                      (cons 'range-count range-count)
                      (cons 'range-offsets range-offsets)
                      (cons 'subtables subtables))))))
    (list (cons 'lookup-list-offset offset)
          (cons 'count count)
          (cons 'lookup-offsets lookup-offsets)
          (cons 'lookups lookups))))

(defun fontsloth-otf-typo--parse-gsub (data)
  "Parse a GSUB table from DATA into the same alist shape as the old spec."
  (let* ((major-version (fontsloth-otf-typo--read-u16 data 0))
         (minor-version (fontsloth-otf-typo--read-u16 data 2))
         (script-list-offset (fontsloth-otf-typo--read-u16 data 4))
         (feature-list-offset (fontsloth-otf-typo--read-u16 data 6))
         (lookup-list-offset (fontsloth-otf-typo--read-u16 data 8))
         (variations-offset
          (when (<= 1 minor-version)
            (fontsloth-otf-typo--read-u32 data 10))))
    (list (cons 'table-offset 0)
          (cons 'major-version major-version)
          (cons 'minor-version minor-version)
          (cons 'script-list-offset script-list-offset)
          (cons 'feature-list-offset feature-list-offset)
          (cons 'lookup-list-offset lookup-list-offset)
          (cons 'variations-offset variations-offset)
          (cons 'script-list
                (fontsloth-otf-typo--parse-gsub-script-list
                 data script-list-offset))
          (cons 'feature-list
                (fontsloth-otf-typo--parse-gsub-feature-list
                 data feature-list-offset))
          (cons 'lookup-list
                (fontsloth-otf-typo--parse-gsub-lookup-list
                 data lookup-list-offset)))))

(declare-function fontsloth-otf--get-table-value "fontsloth-otf" (key tag &optional font))

(defun fontsloth-otf-typo-get-script-table (table script &optional font)
  "Find TABLE's script entry for SCRIPT.
TABLE is a tag such as \"GPOS\" or \"GSUB\".
If SCRIPT is nil it will be the default script.  When the font does not
register SCRIPT, fall back to \"DFLT\", then \"dflt\", then \"latn\", as
HarfBuzz's `hb_ot_layout_table_select_script' does.  A font may leave the
script it was built for out of a table and still expect the default
lookups to apply.
FONT an optional `fontsloth-otf-font'; defaults to the current context."
  (when-let* ((script (or script "DFLT"))
              (script-list (fontsloth-otf--get-table-value
                            'script-list table font))
              (scripts (alist-get 'scripts script-list)))
    (cl-loop for candidate in (delete-dups (list script "DFLT" "dflt" "latn"))
             for entry = (seq-find
                          (lambda (l) (equal candidate (alist-get 'tag l)))
                          scripts)
             when entry return entry)))

(defun fontsloth-otf-typo-get-lang-sys-table
    (table script lang &optional font)
  "Find TABLE's language-system table for SCRIPT and LANG.
TABLE is a tag such as \"GPOS\" or \"GSUB\".
If SCRIPT is nil it will be the default script.
If LANG is nil it will be the default lang sys.
FONT an optional `fontsloth-otf-font'; defaults to the current context."
  (when-let* ((script (fontsloth-otf-typo-get-script-table table script font))
              (lang (or lang "DFLT")))
    (if (equal "DFLT" lang)
        (alist-get 'default-lang-sys script)
      (when-let* ((langs (alist-get 'langs script)))
        (seq-find (lambda (l) (equal lang (alist-get 'tag l))) langs)))))

(defun fontsloth-otf-typo-get-feature-table
    (table script lang feature &optional font)
  "Find TABLE's feature table for SCRIPT, LANG, and FEATURE.
TABLE is a tag such as \"GPOS\" or \"GSUB\".
If SCRIPT is nil it will be the default script.
If LANG is nil it will be the default lang sys.
FONT an optional `fontsloth-otf-font'; defaults to the current context."
  (when-let* ((lang-sys (fontsloth-otf-typo-get-lang-sys-table
                         table script lang font))
              (feature-indices (alist-get 'feature-indices lang-sys))
              (feature-list (fontsloth-otf--get-table-value
                             'feature-list table font))
              (features (alist-get 'features feature-list))
              (feature-idx (seq-find (lambda (i)
                                       (when-let* ((f (elt features i)))
                                         (equal feature (alist-get 'tag f))))
                                     feature-indices)))
    (elt features feature-idx)))

(defun fontsloth-otf-typo-get-lookup-tables
    (table script lang feature type &optional font)
  "Find TABLE's FEATURE lookup tables of TYPE.
TABLE is a tag such as \"GPOS\" or \"GSUB\".
If SCRIPT is nil it will be the default script.
If LANG is nil it will be the default lang sys.
FONT an optional `fontsloth-otf-font'; defaults to the current context."
  (when-let* ((feature (fontsloth-otf-typo-get-feature-table
                        table script lang feature font))
              (lookup-indices (alist-get 'lookup-indices feature))
              (lookup-list (fontsloth-otf--get-table-value
                            'lookup-list table font))
              (lookups (alist-get 'lookups lookup-list)))
    (cl-loop for i in (seq-filter (lambda (i)
                                    (when-let* ((l (elt lookups i)))
                                      (equal type (alist-get 'lookup-type l))))
                                  lookup-indices)
             collect (elt lookups i))))

(defun fontsloth-otf-typo-gpos-get-script-table (script &optional font)
  "Given SCRIPT try to find the corresponding GPOS script table.
If SCRIPT is nil it will be the default script.
FONT an optional `fontsloth-otf-font'; defaults to the current context."
  (fontsloth-otf-typo-get-script-table "GPOS" script font))

(defun fontsloth-otf-typo-gpos-get-lang-sys-table (script lang &optional font)
  "Given SCRIPT and LANG try to find the corresponding GPOS lang sys table.
If SCRIPT is nil it will be the default script.
If LANG is nil it will be the default lang sys.
FONT an optional `fontsloth-otf-font'; defaults to the current context."
  (fontsloth-otf-typo-get-lang-sys-table "GPOS" script lang font))

(defun fontsloth-otf-typo-gpos-get-feature-table (script lang feature &optional font)
  "Given SCRIPT, LANG, and FEATURE try to find a GPOS feature table.
If SCRIPT is nil it will be the default script.
If LANG is nil it will be the default lang sys.
FONT an optional `fontsloth-otf-font'; defaults to the current context."
  (fontsloth-otf-typo-get-feature-table "GPOS" script lang feature font))

(defun fontsloth-otf-typo-gpos-get-lookup-tables
    (script lang feature type &optional font)
  "Given SCRIPT and LANG find all FEATURE's GPOS lookup tables of TYPE.
If SCRIPT is nil it will be the default script.
If LANG is nil it will be the default lang sys.
FONT an optional `fontsloth-otf-font'; defaults to the current context."
  (fontsloth-otf-typo-get-lookup-tables
   "GPOS" script lang feature type font))

(defun fontsloth-otf-typo-gsub-get-script-table (script &optional font)
  "Return GSUB's script entry for SCRIPT.
FONT an optional `fontsloth-otf-font'; defaults to the current context."
  (fontsloth-otf-typo-get-script-table "GSUB" script font))

(defun fontsloth-otf-typo-gsub-get-lang-sys-table (script lang &optional font)
  "Return GSUB's language-system table for SCRIPT and LANG.
FONT an optional `fontsloth-otf-font'; defaults to the current context."
  (fontsloth-otf-typo-get-lang-sys-table "GSUB" script lang font))

(defun fontsloth-otf-typo-gsub-get-feature-table
    (script lang feature &optional font)
  "Return GSUB's feature table for SCRIPT, LANG, and FEATURE.
FONT an optional `fontsloth-otf-font'; defaults to the current context."
  (fontsloth-otf-typo-get-feature-table "GSUB" script lang feature font))

(defun fontsloth-otf-typo-gsub-get-lookup-tables
    (script lang feature type &optional font)
  "Return GSUB's FEATURE lookup tables of TYPE for SCRIPT and LANG.
FONT an optional `fontsloth-otf-font'; defaults to the current context."
  (fontsloth-otf-typo-get-lookup-tables
   "GSUB" script lang feature type font))

(defun fontsloth-otf-typo-gsub-default-lookup-order
    (script lang &optional font)
  "Return GSUB lookup indices in the default LangSys feature order.
SCRIPT and LANG select the language system.  FONT defaults to the
current context."
  (when-let* ((lang-sys (fontsloth-otf-typo-gsub-get-lang-sys-table
                         script lang font))
              (feature-indices (alist-get 'feature-indices lang-sys))
              (feature-list (fontsloth-otf--get-table-value
                             'feature-list "GSUB" font))
              (features (alist-get 'features feature-list)))
    (let (order)
      (dolist (feature-index (append feature-indices nil))
        (let ((feature (and (< feature-index (length features))
                            (aref features feature-index))))
          (when feature
            (setq order
                  (append order
                          (append (alist-get 'lookup-indices feature)
                                  nil))))))
      (delete-dups order))))

(defun fontsloth-otf-typo-gsub-ligature-lookups (&optional script lang font)
  "Return GSUB type-4 ligature lookups for liga and rlig.
SCRIPT and LANG select the language system.  FONT defaults to the
current context."
  (cl-remove-duplicates
   (append
    (fontsloth-otf-typo-gsub-get-lookup-tables
     script lang "liga" 4 font)
    (fontsloth-otf-typo-gsub-get-lookup-tables
     script lang "rlig" 4 font))
   :test #'eq))

(defun fontsloth-otf-typo-gsub-contextual-lookups (&optional script lang font)
  "Return GSUB type-1 and type-6 lookups for ccmp and calt.
SCRIPT and LANG select the language system.  FONT defaults to the
current context."
  (cl-remove-duplicates
   (append
    (fontsloth-otf-typo-gsub-get-lookup-tables script lang "ccmp" 1 font)
    (fontsloth-otf-typo-gsub-get-lookup-tables script lang "ccmp" 6 font)
    (fontsloth-otf-typo-gsub-get-lookup-tables script lang "calt" 1 font)
    (fontsloth-otf-typo-gsub-get-lookup-tables script lang "calt" 6 font))
   :test #'eq))

(defsubst fontsloth-otf-typo-gpos-kerning-tables (script lang &optional font)
  "Find all GPOS \"kern\" feature lookup tables for SCRIPT and LANG.
If SCRIPT is nil it will be the default script.
If LANG is nil it will be the default lang sys.
FONT an optional `fontsloth-otf-font'; defaults to the current context."
  ;; TODO: enumerate the lookup type enumeration
  (fontsloth-otf-typo-gpos-get-lookup-tables script lang "kern" 2 font))

(defun fontsloth-otf-typo--bin-search (arr value)
  "Binary search (presumably ascendingly sorted) array ARR for VALUE.
Return nil if value is not found."
  (cl-loop with imin = 0
           with imax = (1- (length arr))
           for imid = (ash (+ imin imax) -1)
           then (progn (if (< val value)
                           (setq imin (1+ imid))
                         (setq imax (1- imid)))
                       (ash (+ imin imax) -1))
           while (<= imin imax)
           for val = (elt arr imid)
           when (= val value) return imid))

(defun fontsloth-otf-typo--range-search (ranges value)
  "Search GPOS RANGES for VALUE and return a matching range or nil."
  (cl-loop with imin = 0
           with imax = (1- (length ranges))
           for imid = (ash (+ imin imax) -1)
           then (progn (if (< start value)
                           (setq imin (1+ imid))
                         (setq imax (1- imid)))
                       (ash (+ imin imax) -1))
           while (<= imin imax)
           for range = (elt ranges imid)
           for start = (alist-get 'start-glyph-id range)
           when (= start value) return range
           finally return (when (< 0 imin)
                            (let ((range (elt ranges (1- imin))))
                              (when (<= value (alist-get 'end-glyph-id range))
                                range)))))

(defun fontsloth-otf-typo-gpos-get-coverage-index (coverage glyph-id)
  "Given a GPOS COVERAGE table try to find a coverage index/range for GLYPH-ID.
Return nil if not found."
  (cl-case (alist-get 'format coverage)
    (1 (fontsloth-otf-typo--bin-search (alist-get 'glyphs coverage) glyph-id))
    (2 (when-let* ((range
                   (fontsloth-otf-typo--range-search
                    (alist-get 'ranges coverage) glyph-id)))
         (- (+ (alist-get 'index range) glyph-id)
            (alist-get 'start-glyph-id range))))))

(defun fontsloth-otf-typo-gpos-get-glyph-class (class-def glyph-id)
  "Given a GPOS CLASS-DEF table try to find a class for GLYPH-ID.
Return class 0 if not found."
  (or (cl-case (alist-get 'format class-def)
        (1 (let ((start-glyph-id (alist-get 'start-glyph-id class-def)))
             (when (and (<= start-glyph-id glyph-id)
                        (< glyph-id (+ (alist-get 'glyph-count class-def)
                                       start-glyph-id)))
               (elt (alist-get 'class-value-array class-def)
                    (- glyph-id start-glyph-id)))))
        (2 (when-let* ((range
                       (fontsloth-otf-typo--range-search
                        (alist-get 'ranges class-def) glyph-id)))
             (alist-get 'index range))))
      0))

(defun fontsloth-otf-typo-gpos-hkern (left-glyph-id right-glyph-id
                                      &optional font)
  "Try to kern a pair LEFT-GLYPH-ID/RIGHT-GLYPH-ID using default lang kerning.
Return a x-advance adjustment or 0.
FONT an optional `fontsloth-otf-font'; defaults to the current context.

A matched pair whose x-advance is 0 is skipped rather than returned:
GPOS lookups are cumulative, and the kern map builder keeps the first
non-zero adjustment, so zero adjustments must not mask later lookups."
  (or (when-let* ((kerning (fontsloth-otf-typo-gpos-kerning-tables
                            nil "DFLT" font)))
        (seq-some
         (lambda (k)
           (cl-loop
            for st across (alist-get 'subtables k)
            for coverage = (alist-get 'coverage st)
            for coverage-index = (fontsloth-otf-typo-gpos-get-coverage-index
                                  coverage left-glyph-id)
            for value =
            (when coverage-index
              (cl-case (alist-get 'pair-pos-format st)
                (1 (let* ((pair-sets (alist-get 'pair-sets st))
                          (pair-set (elt pair-sets coverage-index))
                          (pairs (alist-get 'pair-values pair-set)))
                     (cl-loop for pair across pairs when
                              (= right-glyph-id
                                 (alist-get 'second-glyph-id pair))
                              return (or (map-nested-elt
                                          pair
                                          '(value-1 x-advance)) 0))))
                (2 (let* ((class1 (fontsloth-otf-typo-gpos-get-glyph-class
                                   (alist-get 'class-def-1 st)
                                   left-glyph-id))
                          (class2 (fontsloth-otf-typo-gpos-get-glyph-class
                                   (alist-get 'class-def-2 st)
                                   right-glyph-id))
                          (class-records (alist-get 'class-records st))
                          (pair (elt (elt class-records class1) class2)))
                     (or (map-nested-elt
                          pair
                          '(value-1 x-advance)) 0)))))
            when (and value (/= 0 value)) return value))
         kerning))
      0))

(defun fontsloth-otf-typo--gpos-map-pair-kerns (mappings left-is subtable)
  "Given left of pair LEFT-IS map from SUBTABLE pair-sets into MAPPINGS."
  (let* ((pair-sets (alist-get 'pair-sets subtable)))
    (cl-loop
     for (left . idx) in left-is do
     (let* ((pair-set (elt pair-sets idx))
            (pairs (alist-get 'pair-values pair-set)))
       (cl-loop
        for p across pairs do
        (let* ((right (alist-get 'second-glyph-id p))
               (id (logior (ash left 16) right))
               (v (map-nested-elt p '(value-1 x-advance))))
          (when (and v (/= 0 v))
            (unless (map-contains-key mappings id)
              (puthash id v mappings)))))))))

(defun fontsloth-otf-typo--gpos-class-def-glyphs (class-def)
  "Return a hash mapping class numbers to the glyph ids in CLASS-DEF.
CLASS-DEF is a parsed ClassDef table in format 1 or 2.  Glyphs it does
not mention are class 0 and are not returned."
  (let ((glyphs (make-hash-table :test 'eq)))
    (cl-case (alist-get 'format class-def)
      (1 (cl-loop for value across (alist-get 'class-value-array class-def)
                  for glyph-id from (alist-get 'start-glyph-id class-def)
                  do (push glyph-id (gethash value glyphs))))
      (2 (cl-loop for range across (alist-get 'ranges class-def)
                  for class = (alist-get 'index range)
                  do (cl-loop for glyph-id from (alist-get 'start-glyph-id range)
                              to (alist-get 'end-glyph-id range)
                              do (push glyph-id (gethash class glyphs))))))
    glyphs))

(defun fontsloth-otf-typo--gpos-map-class-kerns (mappings left-is subtable)
  "Given left of pair LEFT-IS map from SUBTABLE class 2 as right into MAPPINGS.
LEFT-IS is an alist of glyph id to coverage index.  A class with no
record contributes no pairs, so a class number past the class records
is skipped rather than signalled."
  (let* ((class-records (alist-get 'class-records subtable))
         (class-def-1 (alist-get 'class-def-1 subtable))
         (rights (fontsloth-otf-typo--gpos-class-def-glyphs
                  (alist-get 'class-def-2 subtable))))
    (cl-loop
     for (left . _) in left-is
     for c1 = (fontsloth-otf-typo-gpos-get-glyph-class class-def-1 left)
     when (< c1 (length class-records))
     do (let ((c2s (elt class-records c1)))
          (maphash
           (lambda (c2 c2-glyphs)
             (when (< c2 (length c2s))
               (let ((v (map-nested-elt (elt c2s c2) '(value-1 x-advance))))
                 (when (and v (/= 0 v))
                   (dolist (right c2-glyphs)
                     (let ((id (logior (ash left 16) right)))
                       (unless (map-contains-key mappings id)
                         (puthash id v mappings))))))))
           rights)))))

(defun fontsloth-otf-typo--n-choose-k (n k)
  "Just an N choose K calc."
  (if (= 0 k) 1
    (/ (* n (fontsloth-otf-typo--n-choose-k (1- n) (1- k))) k)))

(declare-function fontsloth-otf-num-glyphs "fontsloth-otf")

(defvar fontsloth-otf-typo--max-expected-kern-pairs 1800000
  "Try to choose a reasonable number for most expected pair pos pairs.")

(defun fontsloth-otf-typo-gpos-build-kern-mappings (&optional font)
  "Try to index all active default lang kerning pairs into a flat map.
FONT an optional `fontsloth-otf-font'; defaults to the current context.
This is very expensive, but the result can be cached along with the font."
  ;; TODO: improve efficiency
  ;; the slowest portion is map-class-kerns
  ;; it may help to index glyph class defs
  ;; (and possibly then reverse index the covered glyphs by class)
  ;; map-pair-kerns should be O(num-pairs) which is the best given the task
  ;; map-class-kerns binary searches each left for its class
  (when-let* ((kerning (fontsloth-otf-typo-gpos-kerning-tables
                        nil "DFLT" font))
              (num-glyphs (fontsloth-otf-num-glyphs font))
              (size-estimate (min (fontsloth-otf-typo--n-choose-k num-glyphs 2)
                                  fontsloth-otf-typo--max-expected-kern-pairs))
              (mappings (make-hash-table :test 'eq :size size-estimate)))
    (dolist (k kerning)
      (cl-loop for st across (alist-get 'subtables k)
               for coverage = (alist-get 'coverage st)
               for left-is =
               (cl-case (alist-get 'format coverage)
                 (1 (let ((glyphs (alist-get 'glyphs coverage)))
                      (cl-loop for gid across glyphs
                               for i from 0  collect `(,gid . ,i))))
                 (2 (let ((ranges (alist-get 'ranges coverage)))
                      (cl-loop for r across ranges append
                               (let ((sid (alist-get 'start-glyph-id r))
                                     (eid (alist-get 'end-glyph-id r))
                                     (idx (alist-get 'index r)))
                                 (cl-loop for gid from sid to eid collect
                                          `(,gid . ,(- (+ idx gid) sid))))))))
               do
               (cl-case (alist-get 'pair-pos-format st)
                 (1 (fontsloth-otf-typo--gpos-map-pair-kerns
                     mappings left-is st))
                 (2 (fontsloth-otf-typo--gpos-map-class-kerns
                     mappings left-is st)))))
    ;; Zero adjustments are skipped while building (see
    ;; `fontsloth-otf-typo-gpos-hkern'), so a zero-valued pair from an
    ;; earlier lookup does not mask a later non-zero one.
    (fontsloth:info* fontsloth-log
                     "GPOS PairPos map size %s"
                     (hash-table-count mappings))
    (let* ((new-size (truncate (/ (map-length mappings) .8)))
           (result (make-hash-table :test 'eq :size new-size)))
      (cl-loop for k being the hash-keys of mappings do
               (puthash k (gethash k mappings) result))
      result)))

(provide 'fontsloth-otf-typo)
;;; fontsloth-otf-typo.el ends here
