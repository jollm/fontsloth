;;; fontsloth-shape-test.el --- Basic shaping tests -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

;;; Commentary:
;; Tests for the first-pass GSUB type-4 ligature shaper.

;;; Code:

(require 'ert)
(require 'fontsloth-shape)

(defun fontsloth-shape-test--glyph (glyph-id cluster)
  (fontsloth-shape-glyph-create :glyph-id glyph-id :cluster cluster))

(defun fontsloth-shape-test--lookup ()
  (let* ((coverage (list (cons 'format 1)
                         (cons 'glyph-count 1)
                         (cons 'glyphs (vector 1))))
         (ligature (list (cons 'ligature-glyph 9)
                         (cons 'component-count 2)
                         (cons 'component-glyph-ids (vector 2))))
         (set (list (cons 'ligature-count 1)
                    (cons 'ligatures (vector ligature))))
         (subtable (list (cons 'coverage coverage)
                         (cons 'ligature-sets (vector set)))))
    (list (cons 'lookup-type 4)
          (cons 'subtables (vector subtable)))))

(ert-deftest fontsloth-shape-test-ligature-substitution ()
  "Replace a two-glyph sequence and preserve its starting cluster."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 1)
                       (fontsloth-shape-test--glyph 3 2)))
         (output (fontsloth-shape-apply-ligature-lookup
                  glyphs (fontsloth-shape-test--lookup))))
    (should (= 2 (length output)))
    (should (= 9 (fontsloth-shape-glyph-glyph-id (nth 0 output))))
    (should (= 0 (fontsloth-shape-glyph-cluster (nth 0 output))))
    (should (fontsloth-shape-glyph-ligature? (nth 0 output)))
    (should (= 3 (fontsloth-shape-glyph-glyph-id (nth 1 output))))
    (should (= 2 (fontsloth-shape-glyph-cluster (nth 1 output))))))

(ert-deftest fontsloth-shape-test-no-ligature-match ()
  "Leave non-matching glyphs and non-type-4 lookups unchanged."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 4 1)))
         (output (fontsloth-shape-apply-ligature-lookup
                  glyphs (fontsloth-shape-test--lookup)))
         (unchanged (fontsloth-shape-apply-ligature-lookup
                     glyphs (list (cons 'lookup-type 2)))))
    (should (equal output glyphs))
    (should (eq unchanged glyphs))))

(ert-deftest fontsloth-shape-test-lookup-order ()
  "Apply lookups sequentially and keep the resulting cluster."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 1)))
         (output (fontsloth-shape-apply-lookups
                  glyphs (list (fontsloth-shape-test--lookup)))))
    (should (= 1 (length output)))
    (should (= 9 (fontsloth-shape-glyph-glyph-id (nth 0 output))))
    (should (= 0 (fontsloth-shape-glyph-cluster (nth 0 output))))))

(provide 'fontsloth-shape-test)
;;; fontsloth-shape-test.el ends here
