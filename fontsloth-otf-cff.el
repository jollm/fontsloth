;;; fontsloth-otf-cff.el --- Outlining glyphs using cff -*- lexical-binding: t -*-

;; Copyright (C) 2021 Jo Gay <jo.gay@mailfence.com>

;; Author: Jo Gay <jo.gay@mailfence.com>
;; Version: 0.23.0
;; Homepage: https://github.com/jollm/fontsloth
;; Keywords: data, font, glyph, glyf, ttf, otf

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

;; Part of fontsloth

;; fontsloth-otf-cff (this file): Glyph outline implementation that relies on
;; the Adobe OTF CFF 1/2 table

;;; Code:

(require 'cl-lib)
(require 'map)

(require 'fontsloth-bbox)
(require 'fontsloth-otf-)
(require 'fontsloth-otf-cff-dict)
(require 'fontsloth-otf-var)

;; Standard encoding defined in Adobe Technical Note #5176 Appendix B
(defconst fontsloth-otf-cff--standard-encoding
  [0   0   0   0   0   0   0   0   0   0   0   0   0   0   0   0
   0   0   0   0   0   0   0   0   0   0   0   0   0   0   0   0
   1   2   3   4   5   6   7   8   9  10  11  12  13  14  15  16
   17  18  19  20  21  22  23  24  25  26  27  28  29  30  31  32
   33  34  35  36  37  38  39  40  41  42  43  44  45  46  47  48
   49  50  51  52  53  54  55  56  57  58  59  60  61  62  63  64
   65  66  67  68  69  70  71  72  73  74  75  76  77  78  79  80
   81  82  83  84  85  86  87  88  89  90  91  92  93  94  95   0
   0   0   0   0   0   0   0   0   0   0   0   0   0   0   0   0
   0   0   0   0   0   0   0   0   0   0   0   0   0   0   0   0
   0  96  97  98  99 100 101 102 103 104 105 106 107 108 109 110
   0 111 112 113 114   0 115 116 117 118 119 120 121 122   0 123
   0 124 125 126 127 128 129 130 131   0 132 133   0 134 135 136
   137   0   0   0   0   0   0   0   0   0   0   0   0   0   0   0
   0 138   0 139   0   0   0   0 140 141 142 143   0   0   0   0
   0 144   0   0   0 145   0   0 146 147 148 149   0   0   0   0]
  "Standard encoding defined in Adobe Technical Note #5176 Appendix B.")

;; Expert Subset Encoding conversion defined in Adobe Technical Note #5176
;; Appendix C.
(defconst fontsloth-otf-cff--expert-encoding
  [0    1    229  230  231  232  233  234  235  236  237  238   13   14   15
   99   239  240  241  242  243  244  245  246  247  248   27   28  249  250
   251  252  253  254  255  256  257  258  259  260  261  262  263  264  265
   266  109  110  267  268  269  270  271  272  273  274  275  276  277  278
   279  280  281  282  283  284  285  286  287  288  289  290  291  292  293
   294  295  296  297  298  299  300  301  302  303  304  305  306  307  308
   309  310  311  312  313  314  315  316  317  318  158  155  163  319  320
   321  322  323  324  325  326  150  164  169  327  328  329  330  331  332
   333  334  335  336  337  338  339  340  341  342  343  344  345  346  347
   348  349  350  351  352  353  354  355  356  357  358  359  360  361  362
   363  364  365  366  367  368  369  370  371  372  373  374  375  376  377
   378]
  "Expert Subset Encoding conversion.
Defined in Adobe Technical Note #5176 Appendix C.")

;;; limits according to Adobe Technical Note #5177 Appendix B
(defconst fontsloth-otf-cff-stack-limit 10)
(defconst fontsloth-otf-cff-max-args-stack-len 48)
(defconst fontsloth-otf-cff-cff2-max-args-stack-len 513)

;;; operator constants Adobe Technical Note #5177
(defconst fontsloth-otf-cff-horizontal-stem 1)
(defconst fontsloth-otf-cff-vertical-stem 3)
(defconst fontsloth-otf-cff-vertical-move-to 4)
(defconst fontsloth-otf-cff-line-to 5)
(defconst fontsloth-otf-cff-horizontal-line-to 6)
(defconst fontsloth-otf-cff-vertical-line-to 7)
(defconst fontsloth-otf-cff-curve-to 8)
(defconst fontsloth-otf-cff-call-local-subr 10)
(defconst fontsloth-otf-cff-return 11)
(defconst fontsloth-otf-cff-endchar 14)
(defconst fontsloth-otf-cff-vsindex 15)
(defconst fontsloth-otf-cff-blend 16)
(defconst fontsloth-otf-cff-horizontal-stem-hint-mask 18)
(defconst fontsloth-otf-cff-hint-mask 19)
(defconst fontsloth-otf-cff-counter-mask 20)
(defconst fontsloth-otf-cff-move-to 21)
(defconst fontsloth-otf-cff-horizontal-move-to 22)
(defconst fontsloth-otf-cff-vertical-stem-hint-mask 23)
(defconst fontsloth-otf-cff-curve-line 24)
(defconst fontsloth-otf-cff-line-curve 25)
(defconst fontsloth-otf-cff-vv-curve-to 26)
(defconst fontsloth-otf-cff-hh-curve-to 27)
(defconst fontsloth-otf-cff-short-int 28)
(defconst fontsloth-otf-cff-call-global-subr 29)
(defconst fontsloth-otf-cff-vh-curve-to 30)
(defconst fontsloth-otf-cff-hv-curve-to 31)
(defconst fontsloth-otf-cff-hflex 34)
(defconst fontsloth-otf-cff-flex 35)
(defconst fontsloth-otf-cff-hflex1 36)
(defconst fontsloth-otf-cff-flex1 37)
(defconst fontsloth-otf-cff-fixed-16-16 255)

;; top dict operators Adobe Technical Note #5176
(defconst fontsloth-otf-cff-top-dict-charset-offset 15)
(defconst fontsloth-otf-cff-top-dict-char-strings-offset 17)
(defconst fontsloth-otf-cff-top-dict-private-dict-size-and-offset 18)
(defconst fontsloth-otf-cff-top-dict-variation-store-offset 24)
(defconst fontsloth-otf-cff-top-dict-ros 1230)
(defconst fontsloth-otf-cff1-top-dict-fd-array 1236)
(defconst fontsloth-otf-cff2-top-dict-font-dict-index-offset 1236)
(defconst fontsloth-otf-cff-top-dict-fd-select 1237)

;; charsets Adobe Technical Note #5176, Table 22
(defconst fontsloth-otf-cff-charset-iso-adobe 0)
(defconst fontsloth-otf-cff-charset-expert 1)
(defconst fontsloth-otf-cff-charset-expert-subset 2)

;; Enumerates some operators defined in the Adobe Technical Note #5176, Table
;; 23 Private DICT Operators
(defconst fontsloth-otf-cff-private-dict-local-subrs-offset 19)

(cl-defun fontsloth-otf-cff-charset-sid->gid (charset sid)
  "Try to find a glyph-id for the given SID in CHARSET."
  (when (= 0 sid) (cl-return 0))
  (pcase charset
    ((or (pred (eq fontsloth-otf-cff-charset-iso-adobe))
         (pred (eq fontsloth-otf-cff-charset-expert))
         (pred (eq fontsloth-otf-cff-charset-expert-subset))) nil)
    ;; TODO: bin search
    (`(1 ,charset) (cl-loop for glyph-id = 1 then (+ glyph-id left 1)
                            for (first . left) in charset
                            for last = (+ first left)
                            if (and (>= sid first) (>= last sid))
                            return (+ glyph-id (- sid first))))))

(defun fontsloth-otf-cff--as-sint (bitlen n)
  "Interpret N as a signed int with BITLEN."
  (let* ((max (ash 1 (1- bitlen)))
         (wrap (+ max max)))
    (if (>= n max)
        (- n wrap)
      n)))

(cl-defstruct
    (fontsloth-otf-cff-reader
     (:constructor fontsloth-otf-cff--reader-create))
  "A simple index cursor over a byte string or vector."
  (data nil)
  (index 0))

(defun fontsloth-otf-cff-reader (data)
  "Return DATA as a `fontsloth-otf-cff-reader'.
If DATA is already a reader, return it unchanged."
  (if (fontsloth-otf-cff-reader-p data)
      data
    (fontsloth-otf-cff--reader-create :data data :index 0)))

(defsubst fontsloth-otf-cff-reader-empty-p (reader)
  "Return t if READER has no bytes left."
  (>= (fontsloth-otf-cff-reader-index reader)
      (length (fontsloth-otf-cff-reader-data reader))))

(defsubst fontsloth-otf-cff-reader-pop (reader)
  "Return the next byte from READER and advance it."
  (let ((index (fontsloth-otf-cff-reader-index reader)))
    (prog1 (aref (fontsloth-otf-cff-reader-data reader) index)
      (setf (fontsloth-otf-cff-reader-index reader) (1+ index)))))

(defun fontsloth-otf-cff--stream-uint (s size)
  "Consume an unsigned int of SIZE bytes from S."
  (when (< 0 size)
    `(,(cl-loop for b from (1- size) downto 0 while (<= 0 b)
                   for ash = (ash b 3) then (- ash 8)
                   for part = (fontsloth-otf-cff-reader-pop s)
                   for val = (if (numberp part) (ash part ash)
                               (error "Premature end of stream"))
                   sum val) ,s)))

(defun fontsloth-otf-cff--read-uint (data offset size)
  "Read an unsigned integer of SIZE bytes from DATA at OFFSET."
  (let ((value 0))
    (dotimes (i size)
      (setq value (+ (ash value 8) (aref data (+ offset i)))))
    value))

(defun fontsloth-otf-cff--parse-index (data offset)
  "Parse a CFF INDEX from DATA at OFFSET.
Returns the historical alist shape with `offsets' as a vector."
  (let* ((index-start offset)
         (count (+ (ash (aref data offset) 8)
                   (aref data (1+ offset)))))
    (if (= count 0)
        (list (cons 'index-start index-start)
              (cons 'count 0)
              (cons 'offset-size 0)
              (cons 'offset-array-start (+ offset 2))
              (cons 'offsets-len 0)
              (cons 'offsets [1]))
      (let* ((offset-size (aref data (+ offset 2)))
             (offset-array-start (+ offset 3))
             (offsets-len (* (1+ count) offset-size))
             (offsets (make-vector (1+ count) 0)))
        (dotimes (i (1+ count))
          (aset offsets i
                (fontsloth-otf-cff--read-uint
                 data (+ offset-array-start (* i offset-size))
                 offset-size)))
        (list (cons 'index-start index-start)
              (cons 'count count)
              (cons 'offset-size offset-size)
              (cons 'offset-array-start offset-array-start)
              (cons 'offsets-len offsets-len)
              (cons 'offsets offsets))))))

(defun fontsloth-otf-cff--index-data-start (index)
  "Return the data start position of a parsed CFF INDEX."
  (+ (alist-get 'offset-array-start index)
     (alist-get 'offsets-len index)))

(defun fontsloth-otf-cff--parse-name-dict (data offset)
  "Parse a CFF Name or String INDEX from DATA at OFFSET."
  (let* ((index (fontsloth-otf-cff--parse-index data offset))
         (data-start (fontsloth-otf-cff--index-data-start index))
         (count (alist-get 'count index))
         (offsets (alist-get 'offsets index))
         (names (make-vector count nil)))
    (dotimes (i count)
      (aset names i
            (substring data
                       (+ data-start (aref offsets i) -1)
                       (+ data-start (aref offsets (1+ i)) -1))))
    (list (cons 'index index)
          (cons 'names names)
          (cons 'names-end (+ data-start (aref offsets count) -1)))))

(defun fontsloth-otf-cff--parse-top-dict-data (data offset)
  "Parse the CFF Top DICT INDEX from DATA at OFFSET."
  (let* ((index (fontsloth-otf-cff--parse-index data offset))
         (data-start (fontsloth-otf-cff--index-data-start index))
         (count (alist-get 'count index))
         (offsets (alist-get 'offsets index))
         (dicts (make-vector count nil)))
    (dotimes (i count)
      (let* ((length (- (aref offsets (1+ i)) (aref offsets i)))
             (start (+ data-start (aref offsets i) -1))
             (bytes (make-vector length 0)))
        (dotimes (j length)
          (aset bytes j (aref data (+ start j))))
        (aset dicts i bytes)))
    (list (cons 'index index)
          (cons 'data dicts)
          (cons 'top-dict-end (+ data-start (aref offsets count) -1)))))

(defun fontsloth-otf-cff--parse-char-strings (data offset)
  "Parse a CFF CharStrings or Global Subr INDEX from DATA at OFFSET.
Each character string is kept as a substring of DATA."
  (let* ((index (fontsloth-otf-cff--parse-index data offset))
         (data-start (fontsloth-otf-cff--index-data-start index))
         (count (alist-get 'count index))
         (offsets (alist-get 'offsets index))
         (strings (make-vector count nil)))
    (dotimes (i count)
      (aset strings i
            (substring data
                       (+ data-start (aref offsets i) -1)
                       (+ data-start (aref offsets (1+ i)) -1))))
    (list (cons 'index index)
          (cons 'data strings)
          (cons 'char-strings-end (+ data-start (aref offsets count) -1)))))

(defun fontsloth-otf-cff1--parse-top-dict (data)
  "Try to parse a CFF 1 top dict from DATA."
  (let* ((data (elt data 0))
         (max-operands 48)
         (operands-buffer (make-vector max-operands 0))
         (parser (fontsloth-otf-cff-dict-parser-create
                  :data data :operands operands-buffer)))
    (cl-loop for op = (fontsloth-otf-cff-dict-parser-next parser)
             while op collect
             (progn
               (fontsloth:debug* fontsloth-log "Top dict: found op %s" op)
               (pcase op
                 ((pred (eq fontsloth-otf-cff-top-dict-charset-offset))
                  `(charset-offset
                    . ,(fontsloth-otf-cff-dict-parse-offset parser)))
                 ((pred (eq fontsloth-otf-cff-top-dict-char-strings-offset))
                  `(char-strings-offset
                    . ,(fontsloth-otf-cff-dict-parse-offset parser)))
                 ((pred (eq fontsloth-otf-cff-top-dict-private-dict-size-and-offset))
                  `(private-dict-range
                    . ,(fontsloth-otf-cff-dict-parse-range parser)))
                 ((pred (eq fontsloth-otf-cff-top-dict-ros))
                  '(has-ros . t))
                 ((pred (eq fontsloth-otf-cff1-top-dict-fd-array))
                  '(fd-array-offset
                    . ,(fontsloth-otf-cff-dict-parse-offset parser)))
                 ((pred (eq fontsloth-otf-cff-top-dict-fd-select))
                  '(fd-select-offset
                    . ,(fontsloth-otf-cff-dict-parse-offset parser)))
                 (_ nil))))))

(defun fontsloth-otf-cff2--parse-top-dict (data)
  "Try to parse a CFF 2 top dict from DATA."
  (let* ((max-operands 513)
         (operands-buffer (make-vector max-operands 0))
         (parser (fontsloth-otf-cff-dict-parser-create
                  :data data :operands operands-buffer)))
    (cl-loop for op = (fontsloth-otf-cff-dict-parser-next parser)
             while op collect
             (progn
               (fontsloth:debug* fontsloth-log "Top dict: found op %s" op)
               (pcase op
                 ((pred (eq fontsloth-otf-cff-top-dict-char-strings-offset))
                  `(char-strings-offset
                    . ,(fontsloth-otf-cff-dict-parse-offset parser)))
                 ((pred (eq fontsloth-otf-cff2-top-dict-font-dict-index-offset))
                  `(font-dict-index-offset
                    . ,(fontsloth-otf-cff-dict-parse-offset parser)))
                 ((pred (eq fontsloth-otf-cff-top-dict-fd-select))
                  `(fd-select-offset
                    . ,(fontsloth-otf-cff-dict-parse-offset parser)))
                 ((pred (eq fontsloth-otf-cff-top-dict-variation-store-offset))
                  `(font-dict-variation-store-offset
                    . ,(fontsloth-otf-cff-dict-parse-offset parser)))
                 (_ nil))))))

(defun fontsloth-otf-cff1--parse-private-dict (data)
  "Parse a CFF 1 private dict from DATA."
  (let* ((max-operands 48)
         (operands-buffer (make-vector max-operands 0))
         (parser (fontsloth-otf-cff-dict-parser-create
                  :data data :operands operands-buffer)))
    (cl-loop for op = (fontsloth-otf-cff-dict-parser-next parser)
             while op collect
             (progn
               (fontsloth:debug* fontsloth-log "Private dict: found op %s" op)
               (pcase op
                 ((pred (eq fontsloth-otf-cff-private-dict-local-subrs-offset))
                  `(local-subrs-offset
                    . ,(fontsloth-otf-cff-dict-parse-offset parser)))
                 (_ nil))))))

(defun fontsloth-otf-cff-parse-charset (num-glyphs data offset)
  "Given NUM-GLYPHS, DATA, and OFFSET, parse a CFF charset."
  (unless (> 2 num-glyphs)
    (let ((format (aref data offset)))
      (cl-case format
        (1 `(1
             ;; TODO: rewrite as a stream
             ,(cl-loop with count = 0
                       with total-left = (1- num-glyphs)
                       for i from (1+ offset) by 3
                       while (< 0 total-left) collect
                       (let ((sid (fontsloth-otf-cff-dict--read-num 2 data i))
                             (left (aref data (+ 2 i))))
                         (setq total-left (- total-left (1+ left)))
                         (cl-incf count)
                         `(,sid . ,left)))))))))

(declare-function fontsloth-otf-cff2--parse-top-dict "fontsloth-otf-cff2" (data))

(defun fontsloth-otf-cff--parse (data offset)
  "Parse a CFF1/2 table from DATA at OFFSET into the historical alist shape.
DATA is the complete font bytes and OFFSET is the absolute table start."
  (let* ((table-start offset)
         (major-version (aref data offset))
         (minor-version (aref data (+ offset 1)))
         (header-size (aref data (+ offset 2))))
    (append
     (list (cons 'table-start table-start)
           (cons 'major-version major-version)
           (cons 'minor-version minor-version)
           (cons 'header-size header-size))
     (pcase major-version
       (1
        (let* ((abs-offset (aref data (+ offset 3)))
               (name-dict (fontsloth-otf-cff--parse-name-dict
                           data (+ offset header-size)))
               (top-dict-data (fontsloth-otf-cff--parse-top-dict-data
                               data (alist-get 'names-end name-dict)))
               (top-dict (fontsloth-otf-cff1--parse-top-dict
                          (alist-get 'data top-dict-data)))
               (strings (fontsloth-otf-cff--parse-name-dict
                         data (alist-get 'top-dict-end top-dict-data)))
               (global-subrs (fontsloth-otf-cff--parse-char-strings
                               data (alist-get 'names-end strings)))
               (char-strings-offset
                (+ table-start (alist-get 'char-strings-offset top-dict)))
               (char-strings (fontsloth-otf-cff--parse-char-strings
                              data char-strings-offset))
               (num-glyphs (alist-get 'count (alist-get 'index char-strings)))
               (charset (pcase (alist-get 'charset-offset top-dict)
                          ((pred (eq fontsloth-otf-cff-charset-iso-adobe))
                           fontsloth-otf-cff-charset-iso-adobe)
                          ((pred (eq fontsloth-otf-cff-charset-expert))
                           fontsloth-otf-cff-charset-expert)
                          ((pred (eq fontsloth-otf-cff-charset-expert-subset))
                           fontsloth-otf-cff-charset-expert-subset)
                          ((pred null) fontsloth-otf-cff-charset-iso-adobe)
                          (charset-offset
                           (fontsloth-otf-cff-parse-charset
                            num-glyphs data (+ table-start charset-offset)))))
               (private-dict-range
                (when-let* ((range (alist-get 'private-dict-range top-dict)))
                  (seq-map (lambda (i) (+ table-start i)) range)))
               (private-dict
                (when private-dict-range
                  (pcase-let* ((`(,start ,end) private-dict-range)
                                (length (- end start))
                                (dict-data (make-vector length 0)))
                    (dotimes (i length)
                      (aset dict-data i (aref data (+ start i))))
                    (fontsloth-otf-cff1--parse-private-dict dict-data))))
               (local-subrs-offset
                (when (and private-dict
                           (alist-get 'local-subrs-offset private-dict))
                  (+ (car private-dict-range)
                     (alist-get 'local-subrs-offset private-dict))))
               (local-subrs
                (when local-subrs-offset
                  (fontsloth-otf-cff--parse-char-strings
                   data local-subrs-offset))))
          (list (cons 'abs-offset abs-offset)
                (cons 'name-dict name-dict)
                (cons 'top-dict-data top-dict-data)
                (cons 'top-dict top-dict)
                (cons 'strings strings)
                (cons 'global-subrs global-subrs)
                (cons 'char-strings-offset char-strings-offset)
                (cons 'char-strings char-strings)
                (cons 'num-glyphs num-glyphs)
                (cons 'charset charset)
                (cons 'private-dict-range private-dict-range)
                (cons 'private-dict private-dict)
                (cons 'local-subrs-offset local-subrs-offset)
                (cons 'local-subrs local-subrs))))
       (2
        (let* ((cursor (+ offset 3))
               (top-dict-length
                (+ (ash (aref data cursor) 8) (aref data (1+ cursor))))
               (dict-start (+ offset header-size))
               (top-dict-data (make-vector top-dict-length 0)))
          (dotimes (i top-dict-length)
            (aset top-dict-data i (aref data (+ dict-start i))))
          (list (cons 'top-dict-length top-dict-length)
                (cons 'top-dict-data top-dict-data)
                (cons 'top-dict
                      (fontsloth-otf-cff2--parse-top-dict
                       top-dict-data)))))
       (_ nil)))))

;;; TODO this type will be used also for cff2
(cl-defstruct
    (fontsloth-otf-cff-builder
     (:constructor fontsloth-otf-cff-builder-create)
     (:copier nil))
  (outliner nil)
  (bbox (fontsloth-bbox-create) :type 'fontsloth-bbox))

(declare-function fontsloth-otf-move-to "fontsloth-otf" (outliner x y))

(defun fontsloth-otf-cff-builder-move-to (builder x y)
  "Move outline BUILDER to X Y."
  (pcase-let (((cl-struct fontsloth-otf-cff-builder outliner bbox) builder))
    (fontsloth-bbox-extend-by bbox x y)
    (fontsloth-otf-move-to outliner x y)))

(declare-function fontsloth-otf-line-to "fontsloth-otf" (outliner x y))

(defun fontsloth-otf-cff-builder-line-to (builder x y)
  "Line outline BUILDER at X Y."
  (pcase-let (((cl-struct fontsloth-otf-cff-builder outliner bbox) builder))
    (fontsloth-bbox-extend-by bbox x y)
    (fontsloth-otf-line-to outliner x y)))

(declare-function fontsloth-otf-curve-to "fontsloth-otf"
                  (outliner x1 y1 x2 y2 x y))

(defun fontsloth-otf-cff-builder-curve-to (builder x1 y1 x2 y2 x y)
  "Curve outline BUILDER at X Y with controls X1 Y1 and X2 Y2."
  (pcase-let (((cl-struct fontsloth-otf-cff-builder outliner bbox) builder))
    (fontsloth-bbox-extend-by bbox x1 y1)
    (fontsloth-bbox-extend-by bbox x2 y2)
    (fontsloth-bbox-extend-by bbox x y)
    (fontsloth-otf-curve-to outliner x1 y1 x2 y2 x y)))

(declare-function fontsloth-otf-close-contour "fontsloth-otf" (outliner))

(defun fontsloth-otf-cff-builder-close (builder)
  "Close outline BUILDER contour."
  (pcase-let (((cl-struct fontsloth-otf-cff-builder outliner) builder))
    (fontsloth-otf-close-contour outliner)))

(cl-defstruct
    (fontsloth-otf-cff-parse-context
     (:constructor fontsloth-otf-cff-parse-context-create))
  (metadata nil)
  (width-parsed nil :type 'boolean)
  (stems-len 0 :type 'natnum)
  (has-endchar nil :type 'boolean)
  (has-seac nil :type 'boolean)
  (cff2 nil :type 'boolean)
  (vsindex 0 :type 'natnum)
  (coords nil)
  (variation-store nil)
  (glyph-id 0 :type 'natnum)
  (local-subrs nil))

(cl-defstruct (fontsloth-otf-cff-arguments-stack
               (:constructor fontsloth-otf-cff-arguments-stack-create))
  (data nil :type 'vector)
  (len 0 :type 'natnum)
  (max-len 0 :type 'natnum))

(defsubst fontsloth-otf-cff-arguments-stack-empty-p (s)
  "Return t if S is empty."
  (= 0 (fontsloth-otf-cff-arguments-stack-len s)))

(defun fontsloth-otf-cff-arguments-stack-push (s n)
  "Push N onto S."
  (when (= (fontsloth-otf-cff-arguments-stack-len s)
           (fontsloth-otf-cff-arguments-stack-max-len s))
    (error "Argument stack limit reached"))
  (cl-incf (fontsloth-otf-cff-arguments-stack-len s))
  (push n (fontsloth-otf-cff-arguments-stack-data s)))

(defun fontsloth-otf-cff-arguments-stack-pop (s)
  "Pop S."
  (cl-assert (not (fontsloth-otf-cff-arguments-stack-empty-p s)))
  (cl-decf (fontsloth-otf-cff-arguments-stack-len s))
  (pop (fontsloth-otf-cff-arguments-stack-data s)))

(defsubst fontsloth-otf-cff-arguments-stack-reverse (s)
  "Reverse this stack S."
  (unless (fontsloth-otf-cff-arguments-stack-empty-p s)
    (setf (fontsloth-otf-cff-arguments-stack-data s)
          (nreverse (fontsloth-otf-cff-arguments-stack-data s)))))

(defsubst fontsloth-otf-cff-arguments-stack-clear (s)
  "Clear this stack S."
  (setf (fontsloth-otf-cff-arguments-stack-data s) nil
        (fontsloth-otf-cff-arguments-stack-len s) 0))

(cl-defstruct (fontsloth-otf-cff-char-string-parser
               (:constructor fontsloth-otf-cff-char-string-parser-create))
  (stack nil :type 'fontsloth-otf-cff-arguments-stack)
  (builder nil :type 'fontsloth-otf-cff-builder)
  (x 0.0 :type 'float)
  (y 0.0 :type 'float)
  (has-move-to nil :type 'boolean)
  (1st-move-to t :type 'boolean))

(defsubst fontsloth-otf-cff--calc-subtroutine-bias (len)
  "Calculate the subroutine bias given LEN."
  (cond ((> 1240 len) 107)
        ((> 33900 len) 1131)
        (t 32768)))

(defsubst fontsloth-otf-cff--conv-subr-index (index bias)
  "Given subroutine BIAS convert subroutine INDEX."
  (truncate (+ index bias)))

(defun fontsloth-otf-cff--parse-move-to (p offset)
  "Parse postscript move-to with parser P in stack at OFFSET."
  (cl-flet ((stack-pop #'fontsloth-otf-cff-arguments-stack-pop)
            (stack-len #'fontsloth-otf-cff-arguments-stack-len)
            (parser-x #'fontsloth-otf-cff-char-string-parser-x)
            (parser-y #'fontsloth-otf-cff-char-string-parser-y))
    (let ((s (fontsloth-otf-cff-char-string-parser-stack p))
          (builder (fontsloth-otf-cff-char-string-parser-builder p)))
      (when (/= (+ 2 offset) (stack-len s))
        (error "Invalid arguments stack length %s" p))
      (fontsloth-otf-cff-arguments-stack-reverse s)
      (cl-loop repeat offset do (stack-pop s))
      (if (fontsloth-otf-cff-char-string-parser-1st-move-to p)
          (setf (fontsloth-otf-cff-char-string-parser-1st-move-to p) nil)
        (fontsloth-otf-cff-builder-close builder))
      (setf (fontsloth-otf-cff-char-string-parser-has-move-to p) t)
      (setf (fontsloth-otf-cff-char-string-parser-x p)
            (+ (parser-x p) (stack-pop s))
            (fontsloth-otf-cff-char-string-parser-y p)
            (+ (parser-y p) (stack-pop s)))
      (fontsloth-otf-cff-builder-move-to builder (parser-x p) (parser-y p)))))

(defun fontsloth-otf-cff--parse-horizontal-move-to (p offset)
  "Parse postscript horizontal-move-to with parser P in stack at OFFSET."
  (cl-flet ((stack-pop #'fontsloth-otf-cff-arguments-stack-pop)
            (stack-len #'fontsloth-otf-cff-arguments-stack-len)
            (parser-x #'fontsloth-otf-cff-char-string-parser-x)
            (parser-y #'fontsloth-otf-cff-char-string-parser-y))
    (let ((s (fontsloth-otf-cff-char-string-parser-stack p))
          (builder (fontsloth-otf-cff-char-string-parser-builder p)))
      (when (/= (1+ offset) (stack-len s))
        (error "Invalid arguments stack length %s" p))
      (fontsloth-otf-cff-arguments-stack-reverse s)
      (cl-loop repeat offset do (stack-pop s))
      (if (fontsloth-otf-cff-char-string-parser-1st-move-to p)
          (setf (fontsloth-otf-cff-char-string-parser-1st-move-to p) nil)
        (fontsloth-otf-cff-builder-close builder))
      (setf (fontsloth-otf-cff-char-string-parser-has-move-to p) t)
      (setf (fontsloth-otf-cff-char-string-parser-x p)
            (+ (parser-x p) (stack-pop s)))
      (fontsloth-otf-cff-builder-move-to builder (parser-x p) (parser-y p)))))

(defun fontsloth-otf-cff--parse-vertical-move-to (p offset)
  "Parse postscript vertical-move-to with parser P in stack at OFFSET."
  (cl-flet ((stack-pop #'fontsloth-otf-cff-arguments-stack-pop)
            (stack-len #'fontsloth-otf-cff-arguments-stack-len)
            (parser-x #'fontsloth-otf-cff-char-string-parser-x)
            (parser-y #'fontsloth-otf-cff-char-string-parser-y))
    (let ((s (fontsloth-otf-cff-char-string-parser-stack p))
          (builder (fontsloth-otf-cff-char-string-parser-builder p)))
      (when (/= (1+ offset) (stack-len s))
        (error "Invalid arguments stack length %s" p))
      (fontsloth-otf-cff-arguments-stack-reverse s)
      (cl-loop repeat offset do (stack-pop s))
      (if (fontsloth-otf-cff-char-string-parser-1st-move-to p)
          (setf (fontsloth-otf-cff-char-string-parser-1st-move-to p) nil)
        (fontsloth-otf-cff-builder-close builder))
      (setf (fontsloth-otf-cff-char-string-parser-has-move-to p) t)
      (setf (fontsloth-otf-cff-char-string-parser-y p)
            (+ (parser-y p) (stack-pop s)))
      (fontsloth-otf-cff-builder-move-to builder (parser-x p) (parser-y p)))))

(defun fontsloth-otf-cff--parse-line-to (p)
  "Parse postscript line-to with parser P."
  (unless (fontsloth-otf-cff-char-string-parser-has-move-to p)
    (error "Missing move-to %s" p))
  (cl-flet ((stack-pop #'fontsloth-otf-cff-arguments-stack-pop)
            (stack-len #'fontsloth-otf-cff-arguments-stack-len)
            (stack-empty-p #'fontsloth-otf-cff-arguments-stack-empty-p)
            (parser-x #'fontsloth-otf-cff-char-string-parser-x)
            (parser-y #'fontsloth-otf-cff-char-string-parser-y))
    (let ((s (fontsloth-otf-cff-char-string-parser-stack p))
          (builder (fontsloth-otf-cff-char-string-parser-builder p)))
      (when (cl-oddp (stack-len s))
        (error "Invalid arguments stack length %s" p))
      (fontsloth-otf-cff-arguments-stack-reverse s)
      (while (not (stack-empty-p s))
        (setf (fontsloth-otf-cff-char-string-parser-x p)
              (+ (parser-x p) (stack-pop s))
              (fontsloth-otf-cff-char-string-parser-y p)
              (+ (parser-y p) (stack-pop s)))
        (fontsloth-otf-cff-builder-line-to
         builder (parser-x p) (parser-y p))))))

(cl-defun fontsloth-otf-cff--parse-horizontal-line-to (p)
  "Parse postscript horizontal-line-to with parser P."
  (unless (fontsloth-otf-cff-char-string-parser-has-move-to p)
    (error "Missing move-to %s" p))
  (cl-flet ((stack-pop #'fontsloth-otf-cff-arguments-stack-pop)
            (stack-len #'fontsloth-otf-cff-arguments-stack-len)
            (stack-empty-p #'fontsloth-otf-cff-arguments-stack-empty-p)
            (parser-x #'fontsloth-otf-cff-char-string-parser-x)
            (parser-y #'fontsloth-otf-cff-char-string-parser-y))
    (let ((s (fontsloth-otf-cff-char-string-parser-stack p))
          (builder (fontsloth-otf-cff-char-string-parser-builder p)))
      (when (stack-empty-p s)
        (error "Invalid arguments stack length %s" p))
      (fontsloth-otf-cff-arguments-stack-reverse s)
      (while (not (stack-empty-p s))
        (setf (fontsloth-otf-cff-char-string-parser-x p)
              (+ (parser-x p) (stack-pop s)))
        (fontsloth-otf-cff-builder-line-to
         builder (parser-x p) (parser-y p))
        (when (stack-empty-p s)
          (cl-return-from fontsloth-otf-cff--parse-horizontal-line-to))
        (setf (fontsloth-otf-cff-char-string-parser-y p)
              (+ (parser-y p) (stack-pop s)))
        (fontsloth-otf-cff-builder-line-to
         builder (parser-x p) (parser-y p))))))

(cl-defun fontsloth-otf-cff--parse-vertical-line-to (p)
  "Parse postscript vertical-line-to with parser P."
  (unless (fontsloth-otf-cff-char-string-parser-has-move-to p)
    (error "Missing move-to %s" p))
  (cl-flet ((stack-pop #'fontsloth-otf-cff-arguments-stack-pop)
            (stack-len #'fontsloth-otf-cff-arguments-stack-len)
            (stack-empty-p #'fontsloth-otf-cff-arguments-stack-empty-p)
            (parser-x #'fontsloth-otf-cff-char-string-parser-x)
            (parser-y #'fontsloth-otf-cff-char-string-parser-y))
    (let ((s (fontsloth-otf-cff-char-string-parser-stack p))
          (builder (fontsloth-otf-cff-char-string-parser-builder p)))
      (when (stack-empty-p s)
        (error "Invalid arguments stack length %s" p))
      (fontsloth-otf-cff-arguments-stack-reverse s)
      (while (not (stack-empty-p s))
        (setf (fontsloth-otf-cff-char-string-parser-y p)
              (+ (parser-y p) (stack-pop s)))
        (fontsloth-otf-cff-builder-line-to
         builder (parser-x p) (parser-y p))
        (when (stack-empty-p s)
          (cl-return-from fontsloth-otf-cff--parse-vertical-line-to))
        (setf (fontsloth-otf-cff-char-string-parser-x p)
              (+ (parser-x p) (stack-pop s)))
        (fontsloth-otf-cff-builder-line-to
         builder (parser-x p) (parser-y p))))))

(defun fontsloth-otf-cff--parse-curve-to (p)
  "Parse postscript curve-to with parser P."
  (unless (fontsloth-otf-cff-char-string-parser-has-move-to p)
    (error "Missing move-to %s" p))
  (cl-flet ((stack-pop #'fontsloth-otf-cff-arguments-stack-pop)
            (stack-len #'fontsloth-otf-cff-arguments-stack-len)
            (stack-empty-p #'fontsloth-otf-cff-arguments-stack-empty-p)
            (parser-x #'fontsloth-otf-cff-char-string-parser-x)
            (parser-y #'fontsloth-otf-cff-char-string-parser-y))
    (let ((s (fontsloth-otf-cff-char-string-parser-stack p))
          (builder (fontsloth-otf-cff-char-string-parser-builder p)))
      (unless (= 0 (mod (stack-len s) 6))
        (error "Invalid arguments stack length %s" p))
      (fontsloth-otf-cff-arguments-stack-reverse s)
      (while (not (stack-empty-p s))
        (let* ((x1 (+ (parser-x p) (stack-pop s)))
               (y1 (+ (parser-y p) (stack-pop s)))
               (x2 (+ x1 (stack-pop s)))
               (y2 (+ y1 (stack-pop s))))
          (setf (fontsloth-otf-cff-char-string-parser-x p)
                (+ x2 (stack-pop s))
                (fontsloth-otf-cff-char-string-parser-y p)
                (+ y2 (stack-pop s)))
          (fontsloth-otf-cff-builder-curve-to
           builder x1 y1 x2 y2 (parser-x p) (parser-y p)))))))

(defun fontsloth-otf-cff--parse-curve-line (p)
  "Parse postscript curve-line with parser P."
  (unless (fontsloth-otf-cff-char-string-parser-has-move-to p)
    (error "Missing move-to %s" p))
  (cl-flet ((stack-pop #'fontsloth-otf-cff-arguments-stack-pop)
            (stack-len #'fontsloth-otf-cff-arguments-stack-len)
            (stack-empty-p #'fontsloth-otf-cff-arguments-stack-empty-p)
            (parser-x #'fontsloth-otf-cff-char-string-parser-x)
            (parser-y #'fontsloth-otf-cff-char-string-parser-y))
    (let ((s (fontsloth-otf-cff-char-string-parser-stack p))
          (builder (fontsloth-otf-cff-char-string-parser-builder p)))
      (when (or (> 8 (stack-len s)) (/= 0 (mod (- (stack-len s) 2) 6)))
        (error "Invalid arguments stack length %s" p))
      (fontsloth-otf-cff-arguments-stack-reverse s)
      (while (> (stack-len s) 2)
        (let* ((x1 (+ (parser-x p) (stack-pop s)))
               (y1 (+ (parser-y p) (stack-pop s)))
               (x2 (+ x1 (stack-pop s)))
               (y2 (+ y1 (stack-pop s))))
          (setf (fontsloth-otf-cff-char-string-parser-x p)
                (+ x2 (stack-pop s))
                (fontsloth-otf-cff-char-string-parser-y p)
                (+ y2 (stack-pop s)))
          (fontsloth-otf-cff-builder-curve-to
           builder x1 y1 x2 y2 (parser-x p) (parser-y p))))
      (setf (fontsloth-otf-cff-char-string-parser-x p)
            (+ (parser-x p) (stack-pop s))
            (fontsloth-otf-cff-char-string-parser-y p)
            (+ (parser-y p) (stack-pop s)))
      (fontsloth-otf-cff-builder-line-to builder (parser-x p) (parser-y p))
      (cl-assert (stack-empty-p s)))))

(defun fontsloth-otf-cff--parse-line-curve (p)
  "Parse postscript line-curve with parser P."
  (unless (fontsloth-otf-cff-char-string-parser-has-move-to p)
    (error "Missing move-to %s" p))
  (cl-flet ((stack-pop #'fontsloth-otf-cff-arguments-stack-pop)
            (stack-len #'fontsloth-otf-cff-arguments-stack-len)
            (stack-empty-p #'fontsloth-otf-cff-arguments-stack-empty-p)
            (parser-x #'fontsloth-otf-cff-char-string-parser-x)
            (parser-y #'fontsloth-otf-cff-char-string-parser-y))
    (let ((s (fontsloth-otf-cff-char-string-parser-stack p))
          (builder (fontsloth-otf-cff-char-string-parser-builder p)))
      (when (or (> 8 (stack-len s)) (cl-oddp (- (stack-len s) 6)))
        (error "Invalid arguments stack length %s" p))
      (fontsloth-otf-cff-arguments-stack-reverse s)
      (while (> (stack-len s) 6)
        (setf (fontsloth-otf-cff-char-string-parser-x p)
              (+ (parser-x p) (stack-pop s))
              (fontsloth-otf-cff-char-string-parser-y p)
              (+ (parser-y p) (stack-pop s)))
        (fontsloth-otf-cff-builder-line-to builder (parser-x p) (parser-y p)))
      (let* ((x1 (+ (parser-x p) (stack-pop s)))
             (y1 (+ (parser-y p) (stack-pop s)))
             (x2 (+ x1 (stack-pop s)))
             (y2 (+ y1 (stack-pop s))))
        (setf (fontsloth-otf-cff-char-string-parser-x p)
              (+ x2 (stack-pop s))
              (fontsloth-otf-cff-char-string-parser-y p)
              (+ y2 (stack-pop s)))
        (fontsloth-otf-cff-builder-curve-to
           builder x1 y1 x2 y2 (parser-x p) (parser-y p)))
      (cl-assert (stack-empty-p s)))))

(cl-defun fontsloth-otf-cff--parse-hh-curve-to (p)
  "Parse postscript hh-curve-to with parser P."
  (unless (fontsloth-otf-cff-char-string-parser-has-move-to p)
    (error "Missing move-to %s" p))
  (cl-flet ((stack-pop #'fontsloth-otf-cff-arguments-stack-pop)
            (stack-len #'fontsloth-otf-cff-arguments-stack-len)
            (stack-empty-p #'fontsloth-otf-cff-arguments-stack-empty-p)
            (parser-x #'fontsloth-otf-cff-char-string-parser-x)
            (parser-y #'fontsloth-otf-cff-char-string-parser-y))
    (let ((s (fontsloth-otf-cff-char-string-parser-stack p))
          (builder (fontsloth-otf-cff-char-string-parser-builder p)))
      (fontsloth-otf-cff-arguments-stack-reverse s)
      (when (cl-oddp (stack-len s))
        (setf (fontsloth-otf-cff-char-string-parser-y p)
              (+ (parser-y p) (stack-pop s))))
      (unless (= 0 (mod (stack-len s) 4))
        (error "Invalid arguments stack length %s" p))
      (while (not (stack-empty-p s))
        (let* ((x1 (+ (parser-x p) (stack-pop s)))
               (y1 (parser-y p))
               (x2 (+ x1 (stack-pop s)))
               (y2 (+ y1 (stack-pop s))))
          (setf (fontsloth-otf-cff-char-string-parser-x p)
                (+ x2 (stack-pop s))
                (fontsloth-otf-cff-char-string-parser-y p) y2)
          (fontsloth-otf-cff-builder-curve-to
           builder x1 y1 x2 y2 (parser-x p) (parser-y p))))
      (cl-assert (stack-empty-p s)))))

(cl-defun fontsloth-otf-cff--parse-vv-curve-to (p)
  "Parse postscript vv-curve-to with parser P."
  (unless (fontsloth-otf-cff-char-string-parser-has-move-to p)
    (error "Missing move-to %s" p))
  (cl-flet ((stack-pop #'fontsloth-otf-cff-arguments-stack-pop)
            (stack-len #'fontsloth-otf-cff-arguments-stack-len)
            (stack-empty-p #'fontsloth-otf-cff-arguments-stack-empty-p)
            (parser-x #'fontsloth-otf-cff-char-string-parser-x)
            (parser-y #'fontsloth-otf-cff-char-string-parser-y))
    (let ((s (fontsloth-otf-cff-char-string-parser-stack p))
          (builder (fontsloth-otf-cff-char-string-parser-builder p)))
      (fontsloth-otf-cff-arguments-stack-reverse s)
      (when (cl-oddp (stack-len s))
        (setf (fontsloth-otf-cff-char-string-parser-x p)
              (+ (parser-x p) (stack-pop s))))
      (unless (= 0 (mod (stack-len s) 4))
        (error "Invalid arguments stack length %s" p))
      (while (not (stack-empty-p s))
        (let* ((x1 (parser-x p))
               (y1 (+ (parser-y p) (stack-pop s)))
               (x2 (+ x1 (stack-pop s)))
               (y2 (+ y1 (stack-pop s))))
          (setf (fontsloth-otf-cff-char-string-parser-x p) x2
                (fontsloth-otf-cff-char-string-parser-y p)
                (+ y2 (stack-pop s)))
          (fontsloth-otf-cff-builder-curve-to
           builder x1 y1 x2 y2 (parser-x p) (parser-y p))))
      (cl-assert (stack-empty-p s)))))

(cl-defun fontsloth-otf-cff--parse-hv-curve-to (p)
  "Parse postscript hv-curve-to with parser P."
  (unless (fontsloth-otf-cff-char-string-parser-has-move-to p)
    (error "Missing move-to %s" p))
  (cl-flet ((stack-pop #'fontsloth-otf-cff-arguments-stack-pop)
            (stack-len #'fontsloth-otf-cff-arguments-stack-len)
            (stack-empty-p #'fontsloth-otf-cff-arguments-stack-empty-p)
            (parser-x #'fontsloth-otf-cff-char-string-parser-x)
            (parser-y #'fontsloth-otf-cff-char-string-parser-y))
    (let ((s (fontsloth-otf-cff-char-string-parser-stack p))
          (builder (fontsloth-otf-cff-char-string-parser-builder p)))
      (fontsloth-otf-cff-arguments-stack-reverse s)
      (while (not (stack-empty-p s))
        (when (> 4 (stack-len s))
          (error "Invalid arguments stack length %s" p))
        (let* ((x1 (+ (parser-x p) (stack-pop s)))
               (y1 (parser-y p))
               (x2 (+ x1 (stack-pop s)))
               (y2 (+ y1 (stack-pop s))))
          (setf (fontsloth-otf-cff-char-string-parser-y p)
                (+ y2 (stack-pop s))
                (fontsloth-otf-cff-char-string-parser-x p)
                (+ x2 (if (= 1 (stack-len s)) (stack-pop s) 0.0)))
          (fontsloth-otf-cff-builder-curve-to
           builder x1 y1 x2 y2 (parser-x p) (parser-y p))
          (when (stack-empty-p s)
            (cl-return-from fontsloth-otf-cff--parse-hv-curve-to))
          (when (> 4 (stack-len s))
            (error "Invalid arguments stack length %s" p))
          (let* ((x1 (parser-x p))
                 (y1 (+ (parser-y p) (stack-pop s)))
                 (x2 (+ x1 (stack-pop s)))
                 (y2 (+ y1 (stack-pop s))))
            (setf (fontsloth-otf-cff-char-string-parser-x p)
                  (+ x2 (stack-pop s))
                  (fontsloth-otf-cff-char-string-parser-y p)
                  (+ y2 (if (= 1 (stack-len s)) (stack-pop s) 0.0)))
            (fontsloth-otf-cff-builder-curve-to
             builder x1 y1 x2 y2 (parser-x p) (parser-y p)))))
      (cl-assert (stack-empty-p s)))))

(cl-defun fontsloth-otf-cff--parse-vh-curve-to (p)
  "Parse postscript vh-curve-to with parser P."
  (unless (fontsloth-otf-cff-char-string-parser-has-move-to p)
    (error "Missing move-to %s" p))
  (cl-flet ((stack-pop #'fontsloth-otf-cff-arguments-stack-pop)
            (stack-len #'fontsloth-otf-cff-arguments-stack-len)
            (stack-empty-p #'fontsloth-otf-cff-arguments-stack-empty-p)
            (parser-x #'fontsloth-otf-cff-char-string-parser-x)
            (parser-y #'fontsloth-otf-cff-char-string-parser-y))
    (let ((s (fontsloth-otf-cff-char-string-parser-stack p))
          (builder (fontsloth-otf-cff-char-string-parser-builder p)))
      (fontsloth-otf-cff-arguments-stack-reverse s)
      (while (not (stack-empty-p s))
        (when (> 4 (stack-len s))
          (error "Invalid arguments stack length %s" p))
        (let* ((x1 (parser-x p))
               (y1 (+ (parser-y p) (stack-pop s)))
               (x2 (+ x1 (stack-pop s)))
               (y2 (+ y1 (stack-pop s))))
          (setf (fontsloth-otf-cff-char-string-parser-x p)
                (+ x2 (stack-pop s))
                (fontsloth-otf-cff-char-string-parser-y p)
                (+ y2 (if (= 1 (stack-len s)) (stack-pop s) 0.0)))
          (fontsloth-otf-cff-builder-curve-to
           builder x1 y1 x2 y2 (parser-x p) (parser-y p))
          (when (stack-empty-p s)
            (cl-return-from fontsloth-otf-cff--parse-vh-curve-to))
          (when (> 4 (stack-len s))
            (error "Invalid arguments stack length %s" p))
          (let* ((x1 (+ (parser-x p) (stack-pop s)))
                 (y1 (parser-y p))
                 (x2 (+ x1 (stack-pop s)))
                 (y2 (+ y1 (stack-pop s))))
            (setf (fontsloth-otf-cff-char-string-parser-y p)
                  (+ y2 (stack-pop s))
                  (fontsloth-otf-cff-char-string-parser-x p)
                  (+ x2 (if (= 1 (stack-len s)) (stack-pop s) 0.0)))
            (fontsloth-otf-cff-builder-curve-to
             builder x1 y1 x2 y2 (parser-x p) (parser-y p)))))
      (cl-assert (stack-empty-p s)))))

(defun fontsloth-otf-cff--parse-flex (p)
  "Parse postscript flex with parser P."
  (unless (fontsloth-otf-cff-char-string-parser-has-move-to p)
    (error "Missing move-to %s" p))
  (cl-flet ((stack-pop #'fontsloth-otf-cff-arguments-stack-pop)
            (parser-x #'fontsloth-otf-cff-char-string-parser-x)
            (parser-y #'fontsloth-otf-cff-char-string-parser-y))
    (let ((s (fontsloth-otf-cff-char-string-parser-stack p))
          (builder (fontsloth-otf-cff-char-string-parser-builder p)))
      (unless (= 13 (fontsloth-otf-cff-arguments-stack-len s))
        (error "Invalid arguments stack length %s" p))
      (fontsloth-otf-cff-arguments-stack-reverse s)
      (let* ((dx1 (+ (parser-x p) (stack-pop s)))
             (dy1 (+ (parser-y p) (stack-pop s)))
             (dx2 (+ dx1 (stack-pop s)))
             (dy2 (+ dy1 (stack-pop s)))
             (dx3 (+ dx2 (stack-pop s)))
             (dy3 (+ dy2 (stack-pop s)))
             (dx4 (+ dx3 (stack-pop s)))
             (dy4 (+ dy3 (stack-pop s)))
             (dx5 (+ dx4 (stack-pop s)))
             (dy5 (+ dy4 (stack-pop s))))
        (setf (fontsloth-otf-cff-char-string-parser-x p)
              (+ dx5 (stack-pop s))
              (fontsloth-otf-cff-char-string-parser-y p)
              (+ dy5 (stack-pop s)))
        (fontsloth-otf-cff-builder-curve-to builder dx1 dy1 dx2 dy2 dx3 dy3)
        (fontsloth-otf-cff-builder-curve-to
         builder dx4 dy4 dx5 dy5 (parser-x p) (parser-y p))))))

(defun fontsloth-otf-cff--parse-flex1 (p)
  "Parse postscript flex1 with parser P."
  (unless (fontsloth-otf-cff-char-string-parser-has-move-to p)
    (error "Missing move-to %s" p))
  (cl-flet ((stack-pop #'fontsloth-otf-cff-arguments-stack-pop)
            (parser-x #'fontsloth-otf-cff-char-string-parser-x)
            (parser-y #'fontsloth-otf-cff-char-string-parser-y))
    (let ((s (fontsloth-otf-cff-char-string-parser-stack p))
          (builder (fontsloth-otf-cff-char-string-parser-builder p)))
      (unless (= 11 (fontsloth-otf-cff-arguments-stack-len s))
        (error "Invalid arguments stack length %s" p))
      (fontsloth-otf-cff-arguments-stack-reverse s)
      (let* ((dx1 (+ (parser-x p) (stack-pop s)))
             (dy1 (+ (parser-y p) (stack-pop s)))
             (dx2 (+ dx1 (stack-pop s)))
             (dy2 (+ dy1 (stack-pop s)))
             (dx3 (+ dx2 (stack-pop s)))
             (dy3 (+ dy2 (stack-pop s)))
             (dx4 (+ dx3 (stack-pop s)))
             (dy4 (+ dy3 (stack-pop s)))
             (dx5 (+ dx4 (stack-pop s)))
             (dy5 (+ dy4 (stack-pop s))))
        (if (> (abs (- dx5 (parser-x p)))
               (abs (- dy5 (parser-y p))))
            (setf (fontsloth-otf-cff-char-string-parser-x p)
                  (+ dx5 (stack-pop s)))
          (setf (fontsloth-otf-cff-char-string-parser-y p)
                (+ dy5 (stack-pop s))))
        (fontsloth-otf-cff-builder-curve-to builder dx1 dy1 dx2 dy2 dx3 dy3)
        (fontsloth-otf-cff-builder-curve-to
         builder dx4 dy4 dx5 dy5 (parser-x p) (parser-y p))))))

(defun fontsloth-otf-cff--parse-hflex (p)
  "Parse postscript hflex with parser P."
  (unless (fontsloth-otf-cff-char-string-parser-has-move-to p)
    (error "Missing move-to %s" p))
  (cl-flet ((stack-pop #'fontsloth-otf-cff-arguments-stack-pop)
            (parser-x #'fontsloth-otf-cff-char-string-parser-x)
            (parser-y #'fontsloth-otf-cff-char-string-parser-y))
    (let ((s (fontsloth-otf-cff-char-string-parser-stack p))
          (builder (fontsloth-otf-cff-char-string-parser-builder p)))
      (unless (= 7 (fontsloth-otf-cff-arguments-stack-len s))
        (error "Invalid arguments stack length %s" p))
      (fontsloth-otf-cff-arguments-stack-reverse s)
      (let* ((dx1 (+ (parser-x p) (stack-pop s)))
             (dy1 (parser-y p))
             (dx2 (+ dx1 (stack-pop s)))
             (dy2 (+ dy1 (stack-pop s)))
             (dx3 (+ dx2 (stack-pop s)))
             (dy3 dy2)
             (dx4 (+ dx3 (stack-pop s)))
             (dy4 dy2)
             (dx5 (+ dx4 (stack-pop s)))
             (dy5 (parser-y p)))
        (setf (fontsloth-otf-cff-char-string-parser-x p)
              (+ dx5 (stack-pop s)))
        (fontsloth-otf-cff-builder-curve-to builder dx1 dy1 dx2 dy2 dx3 dy3)
        (fontsloth-otf-cff-builder-curve-to
         builder dx4 dy4 dx5 dy5 (parser-x p) (parser-y p))))))

(defun fontsloth-otf-cff--parse-hflex1 (p)
  "Parse postscript hflex1 with parser P."
  (unless (fontsloth-otf-cff-char-string-parser-has-move-to p)
    (error "Missing move-to %s" p))
  (cl-flet ((stack-pop #'fontsloth-otf-cff-arguments-stack-pop)
            (parser-x #'fontsloth-otf-cff-char-string-parser-x)
            (parser-y #'fontsloth-otf-cff-char-string-parser-y))
    (let ((s (fontsloth-otf-cff-char-string-parser-stack p))
          (builder (fontsloth-otf-cff-char-string-parser-builder p)))
      (unless (= 9 (fontsloth-otf-cff-arguments-stack-len s))
        (error "Invalid arguments stack length %s" p))
      (fontsloth-otf-cff-arguments-stack-reverse s)
      (let* ((dx1 (+ (parser-x p) (stack-pop s)))
             (dy1 (+ (parser-y p) (stack-pop s)))
             (dx2 (+ dx1 (stack-pop s)))
             (dy2 (+ dy1 (stack-pop s)))
             (dx3 (+ dx2 (stack-pop s)))
             (dy3 dy2)
             (dx4 (+ dx3 (stack-pop s)))
             (dy4 dy2)
             (dx5 (+ dx4 (stack-pop s)))
             (dy5 (+ dy4 (stack-pop s))))
        (setf (fontsloth-otf-cff-char-string-parser-x p)
              (+ dx5 (stack-pop s)))
        (fontsloth-otf-cff-builder-curve-to builder dx1 dy1 dx2 dy2 dx3 dy3)
        (fontsloth-otf-cff-builder-curve-to
         builder dx4 dy4 dx5 dy5 (parser-x p) (parser-y p))))))

(defsubst fontsloth-otf-cff--parse-int1 (p op)
  "Parse postscript int1 OP with parser P."
  (let* ((n (- op 139)))
    (fontsloth:debug* fontsloth-log "Pushing int1 %s" n)
    (fontsloth-otf-cff-arguments-stack-push
     (fontsloth-otf-cff-char-string-parser-stack p)
     (* 1.0 n))))

(defsubst fontsloth-otf-cff--parse-int2 (p op s)
  "Parse postscript int2 OP with parser P and stream S."
  (let* ((b1 (fontsloth-otf-cff-reader-pop s))
         (n (+ (* 256 (- op 247)) b1 108)))
    (cl-assert (and (>= 1131 n) (<= 108 n)))
    (fontsloth:debug* fontsloth-log "Pushing int2 %s" n)
    (fontsloth-otf-cff-arguments-stack-push
     (fontsloth-otf-cff-char-string-parser-stack p)
     (* 1.0 n))
    s))

(defsubst fontsloth-otf-cff--parse-int3 (p op s)
  "Parse postscript int3 OP with parser P and stream S."
  (let* ((b1 (fontsloth-otf-cff-reader-pop s))
         (n (- (* -256 (- op 251)) b1 108)))
    (cl-assert (and (<= -1131 n) (>= -108 n)))
    (fontsloth:debug* fontsloth-log "Pushing int3 %s" n)
    (fontsloth-otf-cff-arguments-stack-push
     (fontsloth-otf-cff-char-string-parser-stack p)
     (* 1.0 n))
    s))

(defun fontsloth-otf-cff--parse-fixed (p s)
  "Parse postscript fixed with parser P and stream S."
  (pcase-let* ((`(,v ,s) (fontsloth-otf-cff--stream-uint s 4))
               (n (+ (/ v (ash 1 16))
                     (/ (* 1.0 (logand v #xffff)) #x10000))))
    (fontsloth:debug* fontsloth-log "Pushing fixed %s" n)
    (fontsloth-otf-cff-arguments-stack-push
     (fontsloth-otf-cff-char-string-parser-stack p) n)
    s))

(defun fontsloth-otf-cff-seac->glyphid (charset n)
  "Try to convert an encoded string id N to a glyph id in CHARSET."
  (let* ((sid (aref fontsloth-otf-cff--standard-encoding n)))
    (pcase charset
      ((pred (eq fontsloth-otf-cff-charset-iso-adobe)) (when (>= 228 n) sid))
      ((or (pred (eq fontsloth-otf-cff-charset-expert))
           (pred (eq fontsloth-otf-cff-charset-expert-subset))) nil)
      (_ (fontsloth-otf-cff-charset-sid->gid charset sid)))))

(defun fontsloth-otf-cff--char-string-endchar (ctx depth p)
  "Parse a postscript endchar with context CTX at DEPTH with parser P."
  (cl-flet ((seac->glyphid #'fontsloth-otf-cff-seac->glyphid)
            (stack-pop #'fontsloth-otf-cff-arguments-stack-pop)
            (-parse-char-string #'fontsloth-otf-cff--parse-char-string))
    (let* ((s (fontsloth-otf-cff-char-string-parser-stack p))
           (s-len (fontsloth-otf-cff-arguments-stack-len s))
           (width-parsed (fontsloth-otf-cff-parse-context-width-parsed ctx))
           (metadata (fontsloth-otf-cff-parse-context-metadata ctx))
           (char-strings (alist-get 'char-strings metadata))
           (charset (alist-get 'charset metadata)))
      (if (or (= 4 s-len) (and (not width-parsed) (= 5 s-len)))
          (let ((accent-char (seac->glyphid charset (stack-pop s)))
                (base-char (seac->glyphid charset (stack-pop s)))
                (dy (stack-pop s))
                (dx (stack-pop s)))
            (fontsloth:debug*
             fontsloth-log "Endchar with base and accent char")
            (unless width-parsed
              (stack-pop s)
              (setf (fontsloth-otf-cff-parse-context-width-parsed ctx) t))
            (setf (fontsloth-otf-cff-parse-context-has-seac ctx) t)
            (let ((base-char-string (fontsloth-otf-cff-reader (elt char-strings base-char))))
              (-parse-char-string ctx base-char-string (1+ depth) p)
              (setf (fontsloth-otf-cff-char-string-parser-x p) dx
                    (fontsloth-otf-cff-char-string-parser-y p) dy))
            (let ((accent-char-string
                   (fontsloth-otf-cff-reader (elt char-strings accent-char))))
              (-parse-char-string ctx accent-char-string (1+ depth) p)))
        (when (and (= 1 s-len) (not width-parsed))
          (stack-pop s)
          (setf (fontsloth-otf-cff-parse-context-width-parsed ctx) t)))
      (unless (fontsloth-otf-cff-char-string-parser-1st-move-to p)
        (setf (fontsloth-otf-cff-char-string-parser-1st-move-to p) t)
        (fontsloth-otf-cff-builder-close
         (fontsloth-otf-cff-char-string-parser-builder p)))
      (setf (fontsloth-otf-cff-parse-context-has-endchar ctx) t))))

(defun fontsloth-otf-cff--parse-vsindex (ctx p)
  "Consume the CFF2 vsindex operand from P and update CTX."
  (let ((stack (fontsloth-otf-cff-char-string-parser-stack p)))
    (unless (fontsloth-otf-cff-arguments-stack-empty-p stack)
      (let ((index (truncate
                    (fontsloth-otf-cff-arguments-stack-pop stack))))
        (setf (fontsloth-otf-cff-parse-context-vsindex ctx) index)))))

(defun fontsloth-otf-cff--parse-blend (ctx p)
  "Consume a CFF2 blend from P using CTX's variation store.
CTX the parse context
P the char-string parser"
  (let* ((s (fontsloth-otf-cff-char-string-parser-stack p))
         (n (truncate (fontsloth-otf-cff-arguments-stack-pop s)))
         (store (fontsloth-otf-cff-parse-context-variation-store ctx))
         (index (fontsloth-otf-cff-parse-context-vsindex ctx))
         (scalars (when store
                    (fontsloth-otf-var-region-scalars
                     store index
                     (fontsloth-otf-cff-parse-context-coords ctx))))
         (k (length scalars))
         (delta-rev (cl-loop repeat (* n k)
                             collect (fontsloth-otf-cff-arguments-stack-pop s)))
         (deltas (nreverse delta-rev))
         (base-rev (cl-loop repeat n
                            collect (fontsloth-otf-cff-arguments-stack-pop s)))
         (bases (nreverse base-rev)))
    (dotimes (i n)
      (let ((value (elt bases i)))
        (dotimes (j k)
          (cl-incf value (* (elt deltas (+ (* i k) j))
                            (elt scalars j))))
        (fontsloth-otf-cff-arguments-stack-push s value)))))

(defun fontsloth-otf-cff--parse-char-string (ctx char-string depth p)
  "Parse a postscript CHAR-STRING in CTX at DEPTH with parser P."
  (fontsloth:debug* fontsloth-log "Parse-char-string, depth %s" depth)
  (cl-loop
   until (fontsloth-otf-cff-reader-empty-p char-string)
   for op = (fontsloth-otf-cff-reader-pop char-string)
   with s = (fontsloth-otf-cff-char-string-parser-stack p)
   with metadata = (fontsloth-otf-cff-parse-context-metadata ctx)
   with width-parsed = (fontsloth-otf-cff-parse-context-width-parsed ctx) do
   (cl-block loop
     (fontsloth:debug* fontsloth-log "Checking op %s" op)
     (pcase op
       ((or 0 2 9 13 17) (error "Invalid operator %s" op))
       ((pred (eq fontsloth-otf-cff-vsindex))
        (if (fontsloth-otf-cff-parse-context-cff2 ctx)
            (fontsloth-otf-cff--parse-vsindex ctx p)
          (error "Invalid operator %s" op)))
       ((pred (eq fontsloth-otf-cff-blend))
        (if (fontsloth-otf-cff-parse-context-cff2 ctx)
            (fontsloth-otf-cff--parse-blend ctx p)
          (error "Invalid operator %s" op)))
       ((or (pred (eq fontsloth-otf-cff-horizontal-stem))
            (pred (eq fontsloth-otf-cff-vertical-stem))
            (pred (eq fontsloth-otf-cff-horizontal-stem-hint-mask))
            (pred (eq fontsloth-otf-cff-vertical-stem-hint-mask)))
        (fontsloth:debug* fontsloth-log "H/v-stem/hint-mask %s" op)
        (let* ((s-len (fontsloth-otf-cff-arguments-stack-len s))
               (len
                (if (and (cl-oddp s-len) (not width-parsed))
                    (progn
                      (setf (fontsloth-otf-cff-parse-context-width-parsed ctx) t)
                      (1- s-len))
                  s-len)))
          (setf (fontsloth-otf-cff-parse-context-stems-len ctx)
                (+ (ash len -1) (fontsloth-otf-cff-parse-context-stems-len ctx)))
          (fontsloth-otf-cff-arguments-stack-clear s)))
       ((pred (eq fontsloth-otf-cff-vertical-move-to))
        (fontsloth:debug* fontsloth-log "Vertical-move-to %s" op)
        (let ((s-len (fontsloth-otf-cff-arguments-stack-len s))
              (i 0))
          (when (and (= 2 s-len) (not width-parsed))
            (progn (setq i (1+ i))
                   (setf (fontsloth-otf-cff-parse-context-width-parsed ctx) t)))
          (fontsloth-otf-cff--parse-vertical-move-to p i)))
       ((pred (eq fontsloth-otf-cff-line-to))
        (fontsloth:debug* fontsloth-log "Line-to %s" op)
        (fontsloth-otf-cff--parse-line-to p))
       ((pred (eq fontsloth-otf-cff-horizontal-line-to))
        (fontsloth:debug* fontsloth-log "Horizontal-line-to %s" op)
        (fontsloth-otf-cff--parse-horizontal-line-to p))
       ((pred (eq fontsloth-otf-cff-vertical-line-to))
        (fontsloth:debug* fontsloth-log "Vertical-line-to %s" op)
        (fontsloth-otf-cff--parse-vertical-line-to p))
       ((pred (eq fontsloth-otf-cff-curve-to))
        (fontsloth:debug* fontsloth-log "Curve-to %s" op)
        (fontsloth-otf-cff--parse-curve-to p))
       ((pred (eq fontsloth-otf-cff-call-local-subr))
        (fontsloth:debug* fontsloth-log "Local-subr %s" op)
        (when (fontsloth-otf-cff-arguments-stack-empty-p s)
          (error "Invalid arguments stack length"))
        (when (= depth fontsloth-otf-cff-stack-limit)
          (error "Nesting limit reached"))
        ;; (unless (fontsloth-otf-cff-parse-context-local-subrs ctx)
        ;;   ;; TODO: parse cid subrs
        ;;   )
        (if-let* ((lsubrs
                     (fontsloth-otf-cff-parse-context-local-subrs
                      ctx))
                    (bias (fontsloth-otf-cff--calc-subtroutine-bias
                           (length lsubrs)))
                    (index (fontsloth-otf-cff--conv-subr-index
                            (fontsloth-otf-cff-arguments-stack-pop s) bias))
                    (char-string (fontsloth-otf-cff-reader (aref lsubrs index))))
            (fontsloth-otf-cff--parse-char-string ctx char-string (1+ depth) p)
          (error "No local subroutines"))
        (when (and (fontsloth-otf-cff-parse-context-has-endchar
                    ctx)
                   (not (fontsloth-otf-cff-parse-context-has-seac
                         ctx)))
          (unless (fontsloth-otf-cff-reader-empty-p char-string)
            (error "Data after endchar"))
          (cl-return-from loop)))
       ((pred (eq fontsloth-otf-cff-return))
        (fontsloth:debug* fontsloth-log "Return %s" op)
        (cl-return-from loop))
       ((pred (eq fontsloth-otf-cff-dict-parser-two-byte-op-mark))
        (fontsloth:debug* fontsloth-log "Two-byte op %s" op)
        (let ((op2 (fontsloth-otf-cff-reader-pop char-string)))
          (pcase op2
            ((pred (eq fontsloth-otf-cff-hflex))
             (fontsloth:debug* fontsloth-log "Hflex %s %s" op op2)
             (fontsloth-otf-cff--parse-hflex p))
            ((pred (eq fontsloth-otf-cff-flex))
             (fontsloth:debug* fontsloth-log "Flex %s %s" op op2)
             (fontsloth-otf-cff--parse-flex p))
            ((pred (eq fontsloth-otf-cff-hflex1))
             (fontsloth:debug* fontsloth-log "Hflex1 %s %s" op op2)
             (fontsloth-otf-cff--parse-hflex1 p))
            ((pred (eq fontsloth-otf-cff-flex1))
             (fontsloth:debug* fontsloth-log "Flex1 %s %s" op op2)
             (fontsloth-otf-cff--parse-flex1 p))
            (_ (error "Unsupported two byte operator %s %s" op op2)))))
       ((pred (eq fontsloth-otf-cff-endchar))
        (fontsloth:debug* fontsloth-log "End-char %s" op)
        (fontsloth-otf-cff--char-string-endchar ctx depth p)
        (unless (fontsloth-otf-cff-reader-empty-p char-string)
          (error "Data after endchar")))
       ((or (pred (eq fontsloth-otf-cff-hint-mask))
            (pred (eq fontsloth-otf-cff-counter-mask)))
        (fontsloth:debug* fontsloth-log "Hint/counter-mask %s" op)
        (let ((s-len (fontsloth-otf-cff-arguments-stack-len s))
              (stem-len (fontsloth-otf-cff-parse-context-stems-len ctx)))
          ;; currently ignore hint ops
          (fontsloth-otf-cff-arguments-stack-clear s)
          (when (and (cl-oddp s-len) (not width-parsed))
            (cl-decf s-len)
            (setf (fontsloth-otf-cff-parse-context-width-parsed ctx) t))
          (setf (fontsloth-otf-cff-parse-context-stems-len ctx)
                (+ stem-len (ash s-len -1)))
          (let* ((stem-len
                  (fontsloth-otf-cff-parse-context-stems-len ctx))
                 (s-advance (ash (+ 7 stem-len) -3)))
            (fontsloth:debug* fontsloth-log "Hint/counter-mask s-advance %s"
                              s-advance)
            (cl-loop repeat s-advance do (fontsloth-otf-cff-reader-pop char-string)))))
       ((pred (eq fontsloth-otf-cff-move-to))
        (fontsloth:debug* fontsloth-log "Move-to %s" op)
        (let ((i 0)
              (s-len (fontsloth-otf-cff-arguments-stack-len s)))
          (when (and (= 3 s-len) (not width-parsed))
            (cl-incf i)
            (setf (fontsloth-otf-cff-parse-context-width-parsed ctx) t))
          (fontsloth-otf-cff--parse-move-to p i)))
       ((pred (eq fontsloth-otf-cff-horizontal-move-to))
        (fontsloth:debug* fontsloth-log "Horizontal-move-to %s" op)
        (let ((i 0)
              (s-len (fontsloth-otf-cff-arguments-stack-len s)))
          (when (and (= 2 s-len) (not width-parsed))
            (cl-incf i)
            (setf (fontsloth-otf-cff-parse-context-width-parsed ctx) t))
          (fontsloth-otf-cff--parse-horizontal-move-to p i)))
       ((pred (eq fontsloth-otf-cff-curve-line))
        (fontsloth:debug* fontsloth-log "Curve-line %s" op)
        (fontsloth-otf-cff--parse-curve-line p))
       ((pred (eq fontsloth-otf-cff-line-curve))
        (fontsloth:debug* fontsloth-log "Line-curve %s" op)
        (fontsloth-otf-cff--parse-line-curve p))
       ((pred (eq fontsloth-otf-cff-vv-curve-to))
        (fontsloth:debug* fontsloth-log "Vv-curve-to %s" op)
        (fontsloth-otf-cff--parse-vv-curve-to p))
       ((pred (eq fontsloth-otf-cff-hh-curve-to))
        (fontsloth:debug* fontsloth-log "Hh-curve-to %s" op)
        (fontsloth-otf-cff--parse-hh-curve-to p))
       ((pred (eq fontsloth-otf-cff-short-int))
        (fontsloth:debug* fontsloth-log "Short-int %s" op)
        (pcase-let* ((`(,v ,st) (fontsloth-otf-cff--stream-uint char-string 2))
                     (n (fontsloth-otf-cff--as-sint 16 v)))
          (setq char-string st)
          (fontsloth:debug* fontsloth-log "Pushing short int %s" n)
          (fontsloth-otf-cff-arguments-stack-push
           (fontsloth-otf-cff-char-string-parser-stack p) (* 1.0 n))))
       ((pred (eq fontsloth-otf-cff-call-global-subr))
        (fontsloth:debug* fontsloth-log "Global-subr %s" op)
        (when (fontsloth-otf-cff-arguments-stack-empty-p s)
          (error "Invalid arguments stack length"))
        (when (= depth fontsloth-otf-cff-stack-limit)
          (error "Nesting limit reached"))
        (let* ((global-subrs (alist-get 'global-subrs metadata))
               (subr-bias (fontsloth-otf-cff--calc-subtroutine-bias
                           (map-nested-elt global-subrs '(index count))))
               (index (fontsloth-otf-cff--conv-subr-index
                       (fontsloth-otf-cff-arguments-stack-pop s) subr-bias))
               (char-string (fontsloth-otf-cff-reader (aref (alist-get 'data global-subrs) index))))
          (fontsloth-otf-cff--parse-char-string ctx char-string (1+ depth) p))
        (when (and (fontsloth-otf-cff-parse-context-has-endchar
                    ctx)
                   (not (fontsloth-otf-cff-parse-context-has-seac
                         ctx)))
          (unless (fontsloth-otf-cff-reader-empty-p char-string)
            (error "Data after endchar"))
          (cl-return-from loop)))
       ((pred (eq fontsloth-otf-cff-vh-curve-to))
        (fontsloth:debug* fontsloth-log "Vh-curve-to %s" op)
        (fontsloth-otf-cff--parse-vh-curve-to p))
       ((pred (eq fontsloth-otf-cff-hv-curve-to))
        (fontsloth:debug* fontsloth-log "Hv-curve-to %s" op)
        (fontsloth-otf-cff--parse-hv-curve-to p))
       ((and (pred (<= 32)) (pred (>= 246)))
        (fontsloth:debug* fontsloth-log "Int1 %s" op)
        (fontsloth-otf-cff--parse-int1 p op))
       ((and (pred (<= 247)) (pred (>= 250)))
        (fontsloth:debug* fontsloth-log "Int2 %s" op)
        (setq char-string (fontsloth-otf-cff--parse-int2 p op char-string)))
       ((and (pred (<= 251)) (pred (>= 254)))
        (fontsloth:debug* fontsloth-log "Int3 %s" op)
        (setq char-string (fontsloth-otf-cff--parse-int3 p op char-string)))
       ((pred (eq fontsloth-otf-cff-fixed-16-16))
        (fontsloth:debug* fontsloth-log "Fixed %s" op)
        (setq char-string (fontsloth-otf-cff--parse-fixed p char-string)))))))

(cl-defun fontsloth-otf-cff-parse-char-string
    (data metadata glyph-id outliner &key cff2 coords)
  "Interpret GLYPH-ID's postscript DATA with METADATA into OUTLINER.
CFF2 selects CFF2 semantics: no width, no required endchar, and the
final contour is closed at the end of the charstring."
  (let* ((data (fontsloth-otf-cff-reader data))
         (ctx (fontsloth-otf-cff-parse-context-create
               :metadata metadata
               :local-subrs (map-nested-elt metadata '(local-subrs data) nil)
               :glyph-id glyph-id
               :cff2 cff2
               :width-parsed (and cff2 t)
               :variation-store (alist-get 'variation-store metadata)
               :coords coords))
         (builder (fontsloth-otf-cff-builder-create :outliner outliner))
         (stack (fontsloth-otf-cff-arguments-stack-create
                 :data nil
                 :len 0
                 :max-len (if cff2
                              fontsloth-otf-cff-cff2-max-args-stack-len
                            fontsloth-otf-cff-max-args-stack-len)))
         (parser (fontsloth-otf-cff-char-string-parser-create
                  :stack stack
                  :builder builder)))
    (fontsloth-otf-cff--parse-char-string ctx data 0 parser)
    (unless (or cff2 (fontsloth-otf-cff-parse-context-has-endchar ctx))
      (error "Missing endchar for glyph-id %s" glyph-id))
    (when (and cff2 (not (fontsloth-otf-cff-parse-context-has-endchar ctx)))
      ;; CFF2 has no endchar, close the last contour at end of charstring
      (unless (fontsloth-otf-cff-char-string-parser-1st-move-to parser)
        (setf (fontsloth-otf-cff-char-string-parser-1st-move-to parser) t)
        (fontsloth-otf-cff-builder-close
         (fontsloth-otf-cff-char-string-parser-builder parser))))
    (let ((bbox (fontsloth-otf-cff-builder-bbox builder)))
      (when (equal bbox (fontsloth-bbox-create))
        (fontsloth:verbose* fontsloth-log "Zero bbox for glyph-id %s" glyph-id)))))

(defun fontsloth-otf-cff-outline (cff glyph-id outliner)
  "Outline GLYPH-ID given CFF table into OUTLINER."
  (fontsloth:verbose* fontsloth-log "Cff: outlining glyph %s" glyph-id)
  (when-let* ((char-strings (map-nested-elt cff '(char-strings data)))
              (char-string (aref char-strings glyph-id)))
    (fontsloth:debug* fontsloth-log "Outlining char-string %s" char-string)
    (fontsloth-otf-cff-parse-char-string char-string cff glyph-id outliner)))

(provide 'fontsloth-otf-cff)
;; Local Variables:
;; byte-compile-warnings: (not free-vars obsolete)
;; End:
;;; fontsloth-otf-cff.el ends here
