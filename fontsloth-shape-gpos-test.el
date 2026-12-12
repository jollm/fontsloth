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

(provide 'fontsloth-shape-gpos-test)
;;; fontsloth-shape-gpos-test.el ends here
