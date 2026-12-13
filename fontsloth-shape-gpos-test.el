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
