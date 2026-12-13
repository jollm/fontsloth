;;; fontsloth-shape-gpos-test.el --- Real-font GPOS goldens -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

;; This program is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the Free
;; Software Foundation, either version 3 of the License, or (at your option)
;; any later version.

;;; Commentary:

;; Compare fontsloth's real-font GPOS mark attachment offsets with hb-shape.
;; Skipped when hb-shape is unavailable.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'fontsloth-shape)
(require 'fontsloth-test-util)

(defun fontsloth-shape-gpos-test--hb-offsets (path text)
  "Return hb-shape's (GLYPH-ID DX DY) rows with non-zero offsets for TEXT."
  (with-temp-buffer
    (unless (eq 0 (call-process "hb-shape" nil t nil
                                "--no-glyph-names" "--output-format=json"
                                path text))
      (error "hb-shape failed for %S" text))
    (goto-char (point-min))
    (cl-loop for glyph in (json-parse-string (buffer-string)
                                             :object-type 'alist
                                             :array-type 'list)
             when (or (/= 0 (alist-get 'dx glyph))
                      (/= 0 (alist-get 'dy glyph)))
             collect (list (alist-get 'g glyph)
                           (alist-get 'dx glyph)
                           (alist-get 'dy glyph)))))

(ert-deftest fontsloth-shape-gpos-test-mark-to-base-anchor ()
  "Mark-to-base attachment matches hb-shape's anchor delta.
`مَ' (meem plus fatha) reports dx 101, dy -76 for the fatha, which is the
base anchor minus the mark anchor.  Asserting the value rather than its
presence is what catches a subtable whose coverage or anchor is read at
the wrong offset: those come back shifted, not absent."
  (skip-unless (executable-find "hb-shape"))
  (let ((path (fontsloth-test--fixture-font
               "NotoSansArabic-Regular-subset.otf")))
    (skip-unless (file-exists-p path))
    (let* ((font (fontsloth-load-font path :cache 'bypass))
           (text "مَ")
           (ours (cl-loop for glyph in (fontsloth-shape-glyphs font text nil nil nil)
                          when (or (/= 0 (fontsloth-shape-glyph-x-offset glyph))
                                   (/= 0 (fontsloth-shape-glyph-y-offset glyph)))
                          collect (list (fontsloth-shape-glyph-glyph-id glyph)
                                        (fontsloth-shape-glyph-x-offset glyph)
                                        (fontsloth-shape-glyph-y-offset glyph)))))
      (should (equal '((208 101 -76)) ours))
      (should (equal (fontsloth-shape-gpos-test--hb-offsets path text) ours)))))

(ert-deftest fontsloth-shape-gpos-test-mark-feature-override ()
  "FEATURE-TAGS can disable a default GPOS feature for shaping.
The fatha in `مَ' is positioned only by the `mark' feature, so removing
it must zero the offsets.  Re-enabling it must bring the anchor delta
back.  This guards the wiring from `feature-tags' into the GPOS tag set
rather than the tag resolution alone."
  (let ((path (fontsloth-test--fixture-font
               "NotoSansArabic-Regular-subset.otf")))
    (skip-unless (file-exists-p path))
    (let* ((font (fontsloth-load-font path :cache 'bypass))
           (text "مَ")
           (offsets (lambda (tags)
                      (cl-loop for glyph in (fontsloth-shape-glyphs
                                             font text nil nil tags)
                               when (or (/= 0 (fontsloth-shape-glyph-x-offset glyph))
                                        (/= 0 (fontsloth-shape-glyph-y-offset glyph)))
                               collect (list (fontsloth-shape-glyph-glyph-id glyph)
                                             (fontsloth-shape-glyph-x-offset glyph)
                                             (fontsloth-shape-glyph-y-offset glyph))))))
      (should (equal '((208 101 -76)) (funcall offsets nil)))
      (should-not (funcall offsets '(("mark" . nil))))
      (should (equal '((208 101 -76))
                     (funcall offsets '(("mark" . t))))))))

(defun fontsloth-shape-gpos-test--row-less-p (a b)
  "Order (GLYPH-ID DX DY) rows by glyph id, then by offset.
Rows with the same glyph id need the offset tiebreaker: the test compares
hb-shape's visual order with fontsloth's logical order, and an RTL run
can hold the same glyph twice."
  (or (< (car a) (car b))
      (and (= (car a) (car b))
           (or (< (cadr a) (cadr b))
               (and (= (cadr a) (cadr b))
                    (< (caddr a) (caddr b)))))))

(ert-deftest fontsloth-shape-gpos-test-arabic-modifier-mark-order ()
  "A Modifier_Combining_Mark is positioned ahead of the vowel it modifies.
`بَٔ' is beh plus fatha plus hamza above.  HarfBuzz normalizes the mark
run to hamza above then fatha, and the resulting anchors are what it
positions: glyph 208 dx 313 dy 56, glyph 176 dx 357 dy -220, and glyph
186 dx 410 dy -23.  Without the reorder the hamza stacks on the fatha,
so these offsets catch the reordering, which glyph ids and clusters
cannot see."
  (skip-unless (executable-find "hb-shape"))
  (let ((path (fontsloth-test--fixture-font
               "NotoSansArabic-Regular-subset.otf")))
    (skip-unless (file-exists-p path))
    (let* ((font (fontsloth-load-font path :cache 'bypass))
           (text "بَٔ")
           (hb (fontsloth-shape-gpos-test--hb-offsets path text))
           (ours (cl-loop for glyph in (fontsloth-shape-glyphs
                                        font text nil nil nil)
                          when (or (/= 0 (fontsloth-shape-glyph-x-offset
                                          glyph))
                                   (/= 0 (fontsloth-shape-glyph-y-offset
                                          glyph)))
                          collect (list (fontsloth-shape-glyph-glyph-id glyph)
                                        (fontsloth-shape-glyph-x-offset glyph)
                                        (fontsloth-shape-glyph-y-offset glyph)))))
      (should (equal '((176 357 -220) (186 410 -23) (208 313 56))
                     (cl-stable-sort ours
                                    #'fontsloth-shape-gpos-test--row-less-p)))
      (should (equal (cl-stable-sort hb #'fontsloth-shape-gpos-test--row-less-p)
                     (cl-stable-sort ours
                                    #'fontsloth-shape-gpos-test--row-less-p))))))

(ert-deftest fontsloth-shape-gpos-test-cursive-anchors ()
  "Cursive attachment offsets agree with hb-shape.
`بب' is a cursive pair: hb-shape reports dx 387, dy -23 for one beh and
dx 31, dy -3 for the other.  Both behs carry a dot positioned as a mark,
so the offsets also catch the mark-to-mark base choice: a mark must not
attach to a mark across the intervening base glyph, or the run's
advance lands in the offset."
  (skip-unless (executable-find "hb-shape"))
  (let ((path (fontsloth-test--fixture-font
               "NotoSansArabic-Regular-subset.otf")))
    (skip-unless (file-exists-p path))
    (let* ((font (fontsloth-load-font path :cache 'bypass))
           (text "بب")
           (hb (fontsloth-shape-gpos-test--hb-offsets path text))
           (ours (cl-loop for glyph in (fontsloth-shape-glyphs font text nil nil nil)
                          when (or (/= 0 (fontsloth-shape-glyph-x-offset glyph))
                                   (/= 0 (fontsloth-shape-glyph-y-offset glyph)))
                          collect (list (fontsloth-shape-glyph-glyph-id glyph)
                                        (fontsloth-shape-glyph-x-offset glyph)
                                        (fontsloth-shape-glyph-y-offset glyph)))))
      (should (equal (cl-stable-sort hb #'fontsloth-shape-gpos-test--row-less-p)
                     (cl-stable-sort ours #'fontsloth-shape-gpos-test--row-less-p))))))

(ert-deftest fontsloth-shape-gpos-test-mark-to-mark-anchor-parse ()
  "Mark2Array anchors are read at their real offsets.
The mkmk table of the Arabic fixture gives (-8 . 200) from the fatha to
the shadda and (-17 . 178) back, which is what fontTools computes from
Mark1Array and Mark2Array.  Asserting the parse separates the anchor read
from the attachment: our shaping-level mark-to-mark test fails because the
base is picked wrongly, not because these anchors are misread.
Mark2Array is also one of the seeked arrays parsed inside a `vec' loop, so
this is the regression guard for the `--offset-spec' rewind."
  (let ((path (fontsloth-test--fixture-font
               "NotoSansArabic-Regular-subset.otf")))
    (skip-unless (file-exists-p path))
    (let* ((font (fontsloth-load-font path :cache 'bypass))
           (data (fontsloth--font-data font))
           (fontsloth-shape--gdef (fontsloth-shape--gdef-tables data))
           (fatha (fontsloth-font-glyph-id font ?\u064E))
           (shadda (fontsloth-font-glyph-id font ?\u0651))
           (offsets (cl-loop for lookup in (fontsloth-shape--gpos-feature-lookups
                                            data "arab" nil '("mkmk"))
                             append (cl-loop for subtable in (append
                                                              (alist-get 'subtables lookup)
                                                              nil)
                                             append (cl-loop for pair in (list (cons fatha shadda)
                                                                               (cons shadda fatha))
                                                             for offset = (fontsloth-shape--mark-to-mark-offset
                                                                           subtable
                                                                           (car pair) (cdr pair))
                                                             when offset collect offset)))))
      (should (equal '((-17 . 178) (-8 . 200))
                     (sort (delete-dups offsets)
                           (lambda (a b)
                             (or (< (car a) (car b))
                                 (and (= (car a) (car b)) (< (cdr a) (cdr b)))))))))))

(ert-deftest fontsloth-shape-gpos-test-mark-to-mark-anchor ()
  "Mark-to-mark attachment agrees with hb-shape.
`بَّ' stacks a fatha and a shadda, so the second mark attaches to the
first and the Mark2Array anchors are read from a parsed array rather than
a single anchor.  HarfBuzz normalizes shadda ahead of its vowel, so the
shadda keeps the base anchor and the fatha stacks on it.  The expected
offsets are glyph 208 dx 307, dy 40 and glyph 205 dx 315, dy -160."
  (skip-unless (executable-find "hb-shape"))
  (let ((path (fontsloth-test--fixture-font
               "NotoSansArabic-Regular-subset.otf")))
    (skip-unless (file-exists-p path))
    (let* ((font (fontsloth-load-font path :cache 'bypass))
           (text "بَّ")
           (hb (fontsloth-shape-gpos-test--hb-offsets path text))
           (ours (cl-loop for glyph in (fontsloth-shape-glyphs font text nil nil nil)
                          when (or (/= 0 (fontsloth-shape-glyph-x-offset glyph))
                                   (/= 0 (fontsloth-shape-glyph-y-offset glyph)))
                          collect (list (fontsloth-shape-glyph-glyph-id glyph)
                                        (fontsloth-shape-glyph-x-offset glyph)
                                        (fontsloth-shape-glyph-y-offset glyph)))))
      (should (equal (cl-stable-sort hb (lambda (a b) (< (car a) (car b))))
                     (cl-stable-sort ours (lambda (a b) (< (car a) (car b)))))))))

(ert-deftest fontsloth-shape-gpos-test-myanmar-mark-offsets ()
  "GPOS resolves an Indic2 script tag, so Myanmar marks get positioned.
The fixture registers its mark lookups under `mym2'.  Asking GPOS for
`mymr' found no lookups at all, and because the shaping goldens compare
only glyph ids and clusters every offset stayed silently zero."
  (skip-unless (executable-find "hb-shape"))
  (let ((path (fontsloth-test--fixture-font
               "NotoSansMyanmar-Regular-subset.otf")))
    (skip-unless (file-exists-p path))
    (let ((font (fontsloth-load-font path :cache 'bypass))
          (data (fontsloth-otf-load-font-data path)))
      (should (fontsloth-shape--gpos-lookups data "mymr" nil))
      (dolist (text '("\u1019\u103C\u1014\u103A\u1019\u102C"
                      "\u1000\u102D\u102F"
                      "\u1004\u103A\u1039\u1000"))
        (let ((hb (fontsloth-shape-gpos-test--hb-offsets path text))
              (ours (cl-loop for glyph in (fontsloth-shape-glyphs
                                           font text nil nil nil)
                             when (or (/= 0 (fontsloth-shape-glyph-x-offset
                                             glyph))
                                      (/= 0 (fontsloth-shape-glyph-y-offset
                                             glyph)))
                             collect (list (fontsloth-shape-glyph-glyph-id glyph)
                                           (fontsloth-shape-glyph-x-offset glyph)
                                           (fontsloth-shape-glyph-y-offset glyph)))))
          (should hb)
          (should (equal (cl-stable-sort hb #'fontsloth-shape-gpos-test--row-less-p)
                         (cl-stable-sort
                          ours #'fontsloth-shape-gpos-test--row-less-p))))))))

(ert-deftest fontsloth-shape-gpos-test-multi-class-mark-offsets ()
  "A mark class above zero selects the right base anchor.
Syloti Nagri has two mark classes and Newa three, and each stack here
attaches a class-1 mark.  Reading the class-0 anchor, or indexing the
flat base array by base only, lands on a different anchor."
  (skip-unless (executable-find "hb-shape"))
  (dolist (case '(("NotoSansSylotiNagri-Regular-subset.otf"
                   "\uA807\uA806\uA808")
                  ("NotoSansNewa-Regular-subset.otf"
                   "\U0001140E\U00011442\U0001140F")))
    (let ((path (fontsloth-test--fixture-font (car case)))
          (text (cadr case)))
      (skip-unless (file-exists-p path))
      (let ((font (fontsloth-load-font path :cache 'bypass)))
        (let ((hb (fontsloth-shape-gpos-test--hb-offsets path text))
              (ours (cl-loop for glyph in (fontsloth-shape-glyphs
                                           font text nil nil nil)
                             when (or (/= 0 (fontsloth-shape-glyph-x-offset
                                             glyph))
                                      (/= 0 (fontsloth-shape-glyph-y-offset
                                             glyph)))
                             collect (list (fontsloth-shape-glyph-glyph-id glyph)
                                           (fontsloth-shape-glyph-x-offset glyph)
                                           (fontsloth-shape-glyph-y-offset glyph)))))
          (should hb)
          (should (equal (cl-stable-sort hb #'fontsloth-shape-gpos-test--row-less-p)
                         (cl-stable-sort
                          ours #'fontsloth-shape-gpos-test--row-less-p))))))))

(ert-deftest fontsloth-shape-gpos-test-mark-to-ligature-anchor ()
  "Mark-to-ligature attaches to the component HarfBuzz picks.
`ស្មៅ' puts a subscript mark on a two-component Khmer ligature.  The
ligature and the skipped subscript share a ligature id, and the
subscript records the component it fell in, so the mark lands on the
first component (dx -251) instead of the last one (dx 46)."
  (skip-unless (executable-find "hb-shape"))
  (let ((path (fontsloth-test--fixture-font
               "NotoSansKhmer-Regular-subset.otf")))
    (skip-unless (file-exists-p path))
    (let* ((font (fontsloth-load-font path :cache 'bypass))
           (text "\u179F\u17D2\u1798\u17C5")
           (hb (fontsloth-shape-gpos-test--hb-offsets path text))
           (ours (cl-loop for glyph in (fontsloth-shape-glyphs
                                        font text nil nil nil)
                          when (or (/= 0 (fontsloth-shape-glyph-x-offset glyph))
                                   (/= 0 (fontsloth-shape-glyph-y-offset glyph)))
                          collect (list (fontsloth-shape-glyph-glyph-id glyph)
                                        (fontsloth-shape-glyph-x-offset glyph)
                                        (fontsloth-shape-glyph-y-offset glyph)))))
      (should (equal '((159 -251 -26)) hb))
      (should (equal hb ours)))))

(ert-deftest fontsloth-shape-gpos-test-mark-positioning ()
  "Compare real-font mark attachment offsets with hb-shape."
  (skip-unless (executable-find "hb-shape"))
  (let ((path (fontsloth-test--fixture-font
               "NotoSansArabic-Regular-subset.otf")))
    (skip-unless (file-exists-p path))
    (let* ((font (fontsloth-load-font path :cache 'bypass))
           (text "بَ")
           (glyphs (fontsloth-shape-glyphs font text nil nil nil))
           (ours (cl-loop for glyph in glyphs
                          when (or (/= 0 (fontsloth-shape-glyph-x-offset glyph))
                                   (/= 0 (fontsloth-shape-glyph-y-offset glyph)))
                          collect (list (fontsloth-shape-glyph-glyph-id glyph)
                                        (fontsloth-shape-glyph-x-offset glyph)
                                        (fontsloth-shape-glyph-y-offset glyph)))))
      (should (equal (cl-stable-sort
                      (fontsloth-shape-gpos-test--hb-offsets path text)
                      (lambda (a b) (< (car a) (car b))))
                     (cl-stable-sort ours
                                     (lambda (a b) (< (car a) (car b)))))))))

(ert-deftest fontsloth-shape-gpos-test-kern-feature-tag ()
  "A \"kern\" feature override of nil turns GPOS kerning off."
  (let ((path (fontsloth-test--fixture-font "fontsloth-test-kern.ttf")))
    (skip-unless (file-exists-p path))
    (let* ((font (fontsloth-load-font path :cache 'bypass))
           (enabled (fontsloth-shape-glyphs font "AV" "latn" nil nil))
           (disabled (fontsloth-shape-glyphs
                      font "AV" "latn" nil '(("kern" . nil)))))
      (should (= -100 (fontsloth-shape-glyph-x-advance (car enabled))))
      (should (= 0 (fontsloth-shape-glyph-x-advance (car disabled)))))))

(defun fontsloth-shape-gpos-test--hb-rows (path text)
  "Return hb-shape's (GLYPH-ID DX DY) rows for TEXT."
  (with-temp-buffer
    (unless (eq 0 (call-process "hb-shape" nil t nil
                                "--no-glyph-names" "--output-format=json"
                                path text))
      (error "hb-shape failed for %S" text))
    (goto-char (point-min))
    (mapcar (lambda (glyph)
              (list (alist-get 'g glyph)
                    (alist-get 'dx glyph)
                    (alist-get 'dy glyph)))
            (json-parse-string (buffer-string)
                               :object-type 'alist
                               :array-type 'list))))

(ert-deftest fontsloth-shape-gpos-test-devanagari-mark-offsets ()
  "Mark offsets skip the advances between a base and its mark.
HarfBuzz subtracts those advances for left-to-right text, so a matra's
finished offset is not the raw anchor delta.  The conjunct, matra, and
reph cases here cover each path."
  (skip-unless (executable-find "hb-shape"))
  (let ((path (fontsloth-test--fixture-font
               "NotoSansDevanagari-Regular-subset.otf")))
    (skip-unless (file-exists-p path))
    (let ((font (fontsloth-load-font path :cache 'bypass)))
      (dolist (text '("नमस्ते" "हिन्दी" "र्क" "कर्म" "स्त्री" "कि"))
        (should (equal
                 (fontsloth-shape-gpos-test--hb-rows path text)
                 (mapcar (lambda (glyph)
                           (list (fontsloth-shape-glyph-glyph-id glyph)
                                 (fontsloth-shape-glyph-x-offset glyph)
                                 (fontsloth-shape-glyph-y-offset glyph)))
                         (fontsloth-shape-glyphs font text "deva" nil nil))))))))

(defun fontsloth-shape-gpos-test--hb-advances (path text)
  "Return hb-shape's (GLYPH-ID . ADVANCE) rows for TEXT."
  (with-temp-buffer
    (unless (eq 0 (call-process "hb-shape" nil t nil
                                "--no-glyph-names" "--output-format=json"
                                path text))
      (error "hb-shape failed for %S" text))
    (goto-char (point-min))
    (mapcar (lambda (glyph)
              (cons (alist-get 'g glyph) (alist-get 'ax glyph)))
            (json-parse-string (buffer-string)
                               :object-type 'alist
                               :array-type 'list))))

(ert-deftest fontsloth-shape-gpos-test-contextual-nested-adjustments ()
  "GPOS contextual lookups reach the lookups they nest.
Grantha's `dist' feature is a type-9 extension wrapping a type-8 chain
context, whose record calls single-pos lookups 0 and 1.  Neither lookup
is referenced by a feature, so only the contextual path applies them:
the base gains 685 units of advance and the matra moves dx -685."
  (skip-unless (executable-find "hb-shape"))
  (let ((path (fontsloth-test--fixture-font
               "NotoSansGrantha-Regular-subset.otf")))
    (skip-unless (file-exists-p path))
    (let* ((font (fontsloth-load-font path :cache 'bypass))
           (data (fontsloth--font-data font))
           (text "\U00011315\U0001133E")
           (glyphs (fontsloth-shape-glyphs font text nil nil nil)))
      (should (equal
               (fontsloth-shape-gpos-test--hb-offsets path text)
               (cl-loop for glyph in glyphs
                        when (or (/= 0 (fontsloth-shape-glyph-x-offset glyph))
                                 (/= 0 (fontsloth-shape-glyph-y-offset glyph)))
                        collect (list (fontsloth-shape-glyph-glyph-id glyph)
                                      (fontsloth-shape-glyph-x-offset glyph)
                                      (fontsloth-shape-glyph-y-offset glyph)))))
      (should (equal
               (fontsloth-shape-gpos-test--hb-advances path text)
               (cl-loop for glyph in glyphs
                        collect (cons (fontsloth-shape-glyph-glyph-id glyph)
                                      (+ (fontsloth-otf-glyph-hor-advance
                                          (fontsloth-shape-glyph-glyph-id glyph)
                                          data)
                                         (fontsloth-shape-glyph-x-advance
                                          glyph)))))))))

(ert-deftest fontsloth-shape-gpos-test-cursive-skips-marks ()
  "Cursive attachment reaches the previous glyph across ignored marks.
Nastaliq's `curs' lookup is flagged RightToLeft and IgnoreMarks, so a
mark between the two joined glyphs is stepped over.  The child's offset
then propagates into a mark attached to it, so both the offsets and the
advances have to agree with hb."
  (skip-unless (executable-find "hb-shape"))
  (let ((path (fontsloth-test--fixture-font
               "NotoNastaliqUrdu-Regular-subset.otf")))
    (skip-unless (file-exists-p path))
    (let* ((font (fontsloth-load-font path :cache 'bypass))
           (data (fontsloth--font-data font)))
      (dolist (text '("\u0645\u06CC\u06BA" "\u0628\u06C1\u062A"))
        (let ((glyphs (fontsloth-shape-glyphs font text nil nil nil)))
          (should (equal
                   (cl-stable-sort
                    (fontsloth-shape-gpos-test--hb-offsets path text)
                    #'fontsloth-shape-gpos-test--row-less-p)
                   (cl-stable-sort
                    (cl-loop for glyph in glyphs
                             when (or (/= 0 (fontsloth-shape-glyph-x-offset
                                              glyph))
                                      (/= 0 (fontsloth-shape-glyph-y-offset
                                             glyph)))
                             collect (list (fontsloth-shape-glyph-glyph-id
                                            glyph)
                                           (fontsloth-shape-glyph-x-offset
                                            glyph)
                                           (fontsloth-shape-glyph-y-offset
                                            glyph)))
                    #'fontsloth-shape-gpos-test--row-less-p)))
          (should (equal
                   (cl-stable-sort
                    (fontsloth-shape-gpos-test--hb-advances path text)
                    (lambda (a b)
                      (or (< (car a) (car b))
                          (and (= (car a) (car b)) (< (cdr a) (cdr b))))))
                   (cl-stable-sort
                    (cl-loop for glyph in glyphs
                             collect (cons (fontsloth-shape-glyph-glyph-id
                                            glyph)
                                           (+ (fontsloth-otf-glyph-hor-advance
                                               (fontsloth-shape-glyph-glyph-id
                                                glyph) data)
                                              (fontsloth-shape-glyph-x-advance
                                               glyph))))
                    (lambda (a b)
                      (or (< (car a) (car b))
                          (and (= (car a) (car b)) (< (cdr a) (cdr b)))))))))))))

(ert-deftest fontsloth-shape-gpos-test-script-default-fallback ()
  "A script absent from GPOS uses the DFLT lookups.
TaiViet's GPOS registers its mark lookup under DFLT, not `tavt'.  Without
the fallback the subscript mark stayed at offset zero while hb-shape
reports dx 18."
  (skip-unless (executable-find "hb-shape"))
  (let ((path (fontsloth-test--fixture-font
               "NotoSansTaiViet-Regular-subset.otf")))
    (skip-unless (file-exists-p path))
    (let* ((font (fontsloth-load-font path :cache 'bypass))
           (data (fontsloth--font-data font))
           (text "\uAA80\uAAB0")
           (glyphs (fontsloth-shape-glyphs font text nil nil nil)))
      (should (equal
               (fontsloth-shape-gpos-test--hb-offsets path text)
               (cl-loop for glyph in glyphs
                        when (or (/= 0 (fontsloth-shape-glyph-x-offset glyph))
                                 (/= 0 (fontsloth-shape-glyph-y-offset glyph)))
                        collect (list (fontsloth-shape-glyph-glyph-id glyph)
                                      (fontsloth-shape-glyph-x-offset glyph)
                                      (fontsloth-shape-glyph-y-offset glyph)))))
      (should (equal
               (fontsloth-shape-gpos-test--hb-advances path text)
               (cl-loop for glyph in glyphs
                        collect (cons (fontsloth-shape-glyph-glyph-id glyph)
                                      (+ (fontsloth-otf-glyph-hor-advance
                                          (fontsloth-shape-glyph-glyph-id glyph)
                                          data)
                                         (fontsloth-shape-glyph-x-advance
                                          glyph)))))))))

(ert-deftest fontsloth-shape-gpos-test-pair-format2-advances ()
  "Class-based (format 2) pair positioning adjusts the advance.
IBMPlexSerif reaches kerning through format-2 subtables.  `va' shortens
the v by 13 units.  Only format 1 had an advance assertion until now,
so a broken class-index read would leave no trace in the goldens."
  (skip-unless (executable-find "hb-shape"))
  (let ((path (fontsloth-test--fixture-font
               "IBMPlexSerif-Regular-subset.otf")))
    (skip-unless (file-exists-p path))
    (let* ((font (fontsloth-load-font path :cache 'bypass))
           (data (fontsloth--font-data font)))
      (dolist (text '("va" "vd" "Vc"))
        (should (equal
                 (fontsloth-shape-gpos-test--hb-advances path text)
                 (cl-loop for glyph in (fontsloth-shape-glyphs
                                        font text nil nil nil)
                          collect (cons (fontsloth-shape-glyph-glyph-id glyph)
                                        (+ (or (fontsloth-otf-glyph-hor-advance
                                                (fontsloth-shape-glyph-glyph-id
                                                 glyph) data)
                                               0)
                                           (fontsloth-shape-glyph-x-advance
                                            glyph)))))))
      (should (/= 0 (fontsloth-shape-glyph-x-advance
                     (car (fontsloth-shape-glyphs font "va" nil nil nil))))))))

(ert-deftest fontsloth-shape-gpos-test-pair-placement-offsets ()
  "Pair positioning applies placement values, not just advances.
Arabic `را' pairs reh with alef through a format-2 lookup whose value 1
carries x placement -25 and x advance -25.  Applying only the advance
left the reh's dx at zero."
  (skip-unless (executable-find "hb-shape"))
  (let ((path (fontsloth-test--fixture-font
               "NotoSansArabic-Regular-subset.otf")))
    (skip-unless (file-exists-p path))
    (let* ((font (fontsloth-load-font path :cache 'bypass))
           (data (fontsloth--font-data font))
           (row-less (lambda (a b)
                      (or (< (car a) (car b))
                          (and (= (car a) (car b))
                               (< (cadr a) (cadr b)))))))
      (dolist (text '("\u0631\u0627" "\u0631\u0627\u0628"))
        (let ((glyphs (fontsloth-shape-glyphs font text nil nil nil)))
          (should (equal
                   (cl-stable-sort
                    (fontsloth-shape-gpos-test--hb-offsets path text) row-less)
                   (cl-stable-sort
                    (cl-loop for glyph in glyphs
                             when (or (/= 0 (fontsloth-shape-glyph-x-offset
                                              glyph))
                                      (/= 0 (fontsloth-shape-glyph-y-offset
                                             glyph)))
                             collect (list (fontsloth-shape-glyph-glyph-id
                                            glyph)
                                           (fontsloth-shape-glyph-x-offset
                                            glyph)
                                           (fontsloth-shape-glyph-y-offset
                                            glyph)))
                    row-less)))
          (should (equal
                   (cl-stable-sort
                    (fontsloth-shape-gpos-test--hb-advances path text)
                    (lambda (a b)
                      (or (< (car a) (car b))
                          (and (= (car a) (car b)) (< (cdr a) (cdr b))))))
                   (cl-stable-sort
                    (cl-loop for glyph in glyphs
                             collect (cons (fontsloth-shape-glyph-glyph-id
                                            glyph)
                                           (+ (fontsloth-otf-glyph-hor-advance
                                               (fontsloth-shape-glyph-glyph-id
                                                glyph) data)
                                              (fontsloth-shape-glyph-x-advance
                                               glyph))))
                    (lambda (a b)
                      (or (< (car a) (car b))
                          (and (= (car a) (car b)) (< (cdr a) (cdr b))))))))))
      (should (= -25 (fontsloth-shape-glyph-x-offset
                      (car (fontsloth-shape-glyphs font "\u0631\u0627"
                                                   nil nil nil))))))))

(ert-deftest fontsloth-shape-gpos-test-extension-kern ()
  "Kerning reached through a type-9 extension lookup is applied.
The Ethiopic fixture has a single pair positioning lookup and wraps it in
an extension subtable, so the advances only match hb-shape once the
extension is unwrapped."
  (skip-unless (executable-find "hb-shape"))
  (let ((path (fontsloth-test--fixture-font
               "NotoSansEthiopic-ExtraLight-subset.otf")))
    (skip-unless (file-exists-p path))
    (let ((font (fontsloth-load-font path :cache 'bypass))
          (data (fontsloth-otf-load-font-data path)))
      (dolist (text '("ሙሇ" "ሙሆ"))
        (let ((expected (fontsloth-shape-gpos-test--hb-advances path text))
              (glyphs (fontsloth-shape-glyphs font text nil nil nil)))
          (should (= (length expected) (length glyphs)))
          (cl-loop for (id . advance) in expected
                   for glyph in glyphs
                   do (should (= id (fontsloth-shape-glyph-glyph-id glyph)))
                   do (should (= advance
                                 (+ (fontsloth-otf-glyph-hor-advance id data)
                                    (fontsloth-shape-glyph-x-advance
                                     glyph))))))))))

(provide 'fontsloth-shape-gpos-test)
;;; fontsloth-shape-gpos-test.el ends here
