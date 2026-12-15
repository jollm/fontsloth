;;; fontsloth-otf-typo-test.el --- Fontsloth tests -*- lexical-binding: t -*-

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

;; fontsloth-otf-typo-test.el:
;; Tests for OTF advanced typography loading.
;;

;;; Code:

(require 'ert)
(require 'f)
(require 'fontsloth)
(require 'fontsloth-test-util)


(ert-deftest fontsloth-otf-typo-test-gpos-build-kern-mappings ()
  "Check that the kern index built from GPOS doesn't have any invalid entries.
The checks are done by using the method prescribed by GPOS to lookup
positioning data."
  ;; first load a font with both pair set and class def pair position data
  (let* ((path (fontsloth-test--fixture-font
                "IBMPlexSerif-Regular-subset.otf"))
         (font (fontsloth-otf-load-font-data path)))
    (skip-unless font)
    (let ((mappings (fontsloth-otf-typo-gpos-build-kern-mappings font)))
      (should (> (hash-table-count mappings) 0))
      (cl-loop for k in (map-keys mappings)
               for l = (ash (logand #xffff0000 k) -16)
               for r = (logand #x0000ffff k) do
               (should (= (gethash k mappings)
                          (fontsloth-otf-typo-gpos-hkern l r font)))))))

(ert-deftest fontsloth-otf-typo-test-gpos-zero-does-not-mask-later-kern ()
  "A zero-valued PairPos match must not mask a later non-zero lookup.
In the fixture, (&, delta) matches a class pair with adjustment 0 in an
earlier lookup and -5 in a later lookup.  The builder and the direct
lookup must both report -5."
  (let* ((path (fontsloth-test--fixture-font
                "IBMPlexSerif-Regular-subset.otf"))
         (font (fontsloth-otf-load-font-data path)))
    (skip-unless font)
    (let* ((left (fontsloth-otf-glyph-id-for-code-point ?& font))
           (right (fontsloth-otf-glyph-id-for-code-point ?δ font))
           (key (logior (ash left 16) right)))
      (should (= (fontsloth-otf-typo-gpos-hkern left right font) -5))
      (should (= (gethash key
                          (fontsloth-otf-typo-gpos-build-kern-mappings font))
                 -5)))))

(ert-deftest fontsloth-otf-typo-test-map-class-kerns-class-def-format-1 ()
  "Index class pairs when both class definitions use format 1.
DejaVu-style fonts store the class definitions as start glyph plus a
class array rather than as ranges, and the builder must handle them."
  (let* ((subtable
          (list (cons 'pair-pos-format 2)
                (cons 'class-def-1
                      (list (cons 'format 1)
                            (cons 'start-glyph-id 1)
                            (cons 'glyph-count 3)
                            (cons 'class-value-array (vector 1 0 7))))
                (cons 'class-def-2
                      (list (cons 'format 1)
                            (cons 'start-glyph-id 5)
                            (cons 'glyph-count 3)
                            (cons 'class-value-array (vector 1 2 2))))
                (cons 'class-records
                      (vector
                       ;; Class 0 left contributes no pairs.
                       (vector nil nil nil)
                       ;; Class 1 left: -50 against class 1, -70 against 2.
                       (vector nil
                               (list (cons 'value-1
                                           (list (cons 'x-advance -50))))
                               (list (cons 'value-1
                                           (list (cons 'x-advance -70)))))))))
         (mappings (make-hash-table :test 'eq))
         ;; Glyph 3 is class 7, past the class records, and must be skipped.
         (left-is '((1 . 0) (2 . 1) (3 . 2))))
    (fontsloth-otf-typo--gpos-map-class-kerns mappings left-is subtable)
    (should (= (gethash (logior (ash 1 16) 5) mappings) -50))
    (should (= (gethash (logior (ash 1 16) 6) mappings) -70))
    (should (= (gethash (logior (ash 1 16) 7) mappings) -70))
    (should-not (gethash (logior (ash 2 16) 5) mappings))
    (should-not (gethash (logior (ash 3 16) 5) mappings))
    (should (= 3 (hash-table-count mappings)))))

(ert-deftest fontsloth-otf-typo-test-map-class-kerns-skips-zero-values ()
  "A zero class pair is not indexed."
  (let* ((subtable
          (list (cons 'pair-pos-format 2)
                (cons 'class-def-1
                      (list (cons 'format 1)
                            (cons 'start-glyph-id 1)
                            (cons 'glyph-count 1)
                            (cons 'class-value-array (vector 1))))
                (cons 'class-def-2
                      (list (cons 'format 2)
                            (cons 'ranges
                                  (vector (list (cons 'start-glyph-id 5)
                                                (cons 'end-glyph-id 6)
                                                (cons 'index 1))))))
                (cons 'class-records
                      (vector (vector nil
                                      (list (cons 'value-1
                                                  (list (cons 'x-advance 0)))))))))
         (mappings (make-hash-table :test 'eq)))
    (fontsloth-otf-typo--gpos-map-class-kerns mappings '((1 . 0)) subtable)
    (should (= 0 (hash-table-count mappings)))))

(ert-deftest fontsloth-otf-typo-test-hkern-mappings-cached ()
  "The GPOS-built kern map is cached on the parsed tables."
  (let ((font (fontsloth-otf-load-font-data
               (fontsloth-test--fixture-font
                "IBMPlexSerif-Regular-subset.otf"))))
    (skip-unless font)
    (let ((first (fontsloth-otf-find-hkern-mappings font))
          (second (fontsloth-otf-find-hkern-mappings font)))
      (should (hash-table-p first))
      (should (> (hash-table-count first) 0))
      (should (eq first second)))))

(ert-deftest fontsloth-otf-typo-test-hkern-mappings-prefers-legacy-kern ()
  "A legacy kern table with pairs wins over the GPOS-built map."
  (let ((font (fontsloth-otf-load-font-data
               (fontsloth-test--fixture-font "fontsloth-test-kern.ttf"))))
    (skip-unless font)
    (let* ((tables (fontsloth-otf--font-tables font))
           (legacy (alist-get 'mappings (gethash "kern" tables))))
      (should (= 2 (hash-table-count legacy)))
      (should (eq (fontsloth-otf-find-hkern-mappings font) legacy))
      ;; GPOS is not indexed while the legacy table has pairs.
      (should-not (alist-get 'mappings (gethash "GPOS" tables))))))

(ert-deftest fontsloth-otf-typo-test-hkern-mappings-empty-legacy-falls-back ()
  "An unusable legacy kern table does not hide GPOS kerning."
  (let ((font (fontsloth-otf-load-font-data
               (fontsloth-test--fixture-font "fontsloth-test-kern.ttf"))))
    (skip-unless font)
    (let* ((tables (fontsloth-otf--font-tables font))
           (kern (gethash "kern" tables)))
      ;; Simulate a kern table whose subtables contributed no pairs.
      (setf (alist-get 'mappings kern) (make-hash-table :test 'eq))
      (let ((mappings (fontsloth-otf-find-hkern-mappings font)))
        (should (= 2 (hash-table-count mappings)))
        (should (= -100 (gethash (logior (ash 1 16) 2) mappings)))
        (should (eq mappings
                    (alist-get 'mappings (gethash "GPOS" tables))))))))

(ert-deftest fontsloth-otf-typo-test-script-without-default-lang-sys ()
  "Skip a script whose default language-system offset is zero."
  (let* ((bytes [0 1 ?c ?y ?r ?l 0 8 0 0 0 0])
         (list (fontsloth-otf-typo--parse-gsub-script-list bytes 0))
         (script (elt (alist-get 'scripts list) 0)))
    (should (equal (alist-get 'tag script) "cyrl"))
    (should-not (alist-get 'default-lang-sys script))))

(ert-deftest fontsloth-otf-typo-test-gsub-table ()
  "Parse the GSUB header, script/feature lists, and lookup list."
  (let* ((path (fontsloth-test--fixture-font
                "Cantarell-VF-subset.otf"))
         (font (fontsloth-otf-load-font-data path)))
    (skip-unless font)
    (let* ((gsub (gethash "GSUB" (fontsloth-otf--font-tables font)))
           (lookup-list (alist-get 'lookup-list gsub)))
      (should gsub)
      (should (= 1 (alist-get 'major-version gsub)))
      (should (consp (alist-get 'script-list gsub)))
      (should (consp (alist-get 'feature-list gsub)))
      (should (consp lookup-list))
      (should (vectorp (alist-get 'lookups lookup-list))))))

(ert-deftest fontsloth-otf-typo-test-gsub-lookup ()
  "Parse a synthetic GSUB lookup list with one lookup."
  (let* ((bytes (vconcat
                 ;; header: major, minor, script, feature, lookup offsets
                 (list 0 1 0 0 0 10 0 12 0 14)
                 ;; empty script list, empty feature list
                 (list 0 0 0 0)
                 ;; lookup list: one lookup offset 4
                 (list 0 1 0 4)
                 ;; lookup: type 4, flag 0, zero subtables
                 (list 0 4 0 0 0 0)))
         (gsub (fontsloth-otf-typo--parse-gsub bytes))
         (lookup-list (alist-get 'lookup-list gsub))
         (lookup (aref (alist-get 'lookups lookup-list) 0)))
    (should (= 1 (alist-get 'count lookup-list)))
    (should (= 4 (alist-get 'lookup-type lookup)))
    (should (= 0 (alist-get 'range-count lookup)))
    (should (vectorp (alist-get 'subtables lookup)))))

(ert-deftest fontsloth-otf-typo-test-gsub-ligature-lookup ()
  "Parse a GSUB type-4 ligature lookup and its subtable."
  (let* ((bytes (vconcat
                 ;; GSUB header: script@10, feature@12, lookup@14
                 (list 0 1 0 0 0 10 0 12 0 14)
                 ;; empty script list and feature list
                 (list 0 0 0 0)
                 ;; lookup list: one lookup at offset 4
                 (list 0 1 0 4)
                 ;; lookup: type 4, flag 0, one subtable at offset 8
                 (list 0 4 0 0 0 1 0 8)
                 ;; ligature subtable
                 (list 0 1        ; format 1
                       0 8        ; coverage offset
                       0 1        ; ligature set count
                       0 14)      ; ligature set offset
                 ;; coverage format 1: one glyph, id 100
                 (list 0 1 0 1 0 100)
                 ;; ligature set: one ligature at offset 4
                 (list 0 1 0 4)
                 ;; ligature: glyph 200, two components, second id 101
                 (list 0 200 0 2 0 101)))
         (gsub (fontsloth-otf-typo--parse-gsub bytes))
         (lookup (aref (alist-get 'lookups (alist-get 'lookup-list gsub)) 0))
         (subtable (aref (alist-get 'subtables lookup) 0))
         (coverage (alist-get 'coverage subtable))
         (set (aref (alist-get 'ligature-sets subtable) 0))
         (ligature (aref (alist-get 'ligatures set) 0)))
    (should (= 4 (alist-get 'lookup-type lookup)))
    (should (= 1 (alist-get 'format subtable)))
    (should (= 100 (aref (alist-get 'glyphs coverage) 0)))
    (should (= 1 (alist-get 'ligature-count set)))
    (should (= 200 (alist-get 'ligature-glyph ligature)))
    (should (= 2 (alist-get 'component-count ligature)))
    (should (= 101 (aref (alist-get 'component-glyph-ids ligature) 0)))))

(ert-deftest fontsloth-otf-typo-test-generic-selection ()
  "The generic selection helpers work for GPOS and GSUB table tags."
  (let* ((path (fontsloth-test--fixture-font
                "IBMPlexSerif-Regular-subset.otf"))
         (font (fontsloth-otf-load-font-data path)))
    (skip-unless font)
    (let ((script (fontsloth-otf-typo-get-script-table "GPOS" "DFLT" font)))
      (should script)
      (should (eq script
                  (fontsloth-otf-typo-gpos-get-script-table "DFLT" font))))
    (let ((lookups (fontsloth-otf-typo-get-lookup-tables
                    "GPOS" nil "DFLT" "kern" 2 font)))
      (should lookups)
      (should (equal lookups
                     (fontsloth-otf-typo-gpos-get-lookup-tables
                      nil "DFLT" "kern" 2 font)))))
  (let* ((path (fontsloth-test--fixture-font
                "Cantarell-VF-subset.otf"))
         (font (fontsloth-otf-load-font-data path)))
    (skip-unless font)
    (should (fontsloth-otf-typo-get-script-table "GSUB" "DFLT" font))))

(ert-deftest fontsloth-otf-typo-test-script-fallback ()
  "A script a font omits falls back to DFLT, dflt, or latn.
The TaiViet fixture registers GPOS only under DFLT and latn, so asking
for `tavt' must still find the mark lookup.  A font that registers the
requested script, or has both dflt and latn, keeps the closer match."
  (let ((path (fontsloth-test--fixture-font
               "NotoSansTaiViet-Regular-subset.otf")))
    (skip-unless (file-exists-p path))
    (let* ((font (fontsloth-otf-load-font-data path))
           (script (fontsloth-otf-typo-get-script-table "GPOS" "tavt" font)))
      (should script)
      (should (equal "DFLT" (alist-get 'tag script)))
      (let ((lookups (fontsloth-otf-typo-gpos-get-lookup-tables
                      "tavt" nil "mark" 4 font)))
        (should lookups)
        (should (= 4 (alist-get 'lookup-type (car lookups)))))))
  (let* ((tables (make-hash-table :test 'equal))
         (scripts (vector (list (cons 'tag "latn"))
                          (list (cons 'tag "dflt"))))
         (gpos (list (cons 'script-list
                           (list (cons 'scripts scripts))))))
    (puthash "GPOS" gpos tables)
    (let ((font (fontsloth-otf-font-create :tables tables)))
      ;; dflt is tried before latn.
      (should (equal "dflt"
                     (alist-get 'tag
                                (fontsloth-otf-typo-get-script-table
                                 "GPOS" "tavt" font)))))
    (aset scripts 0 (list (cons 'tag "tavt")))
    (let ((font (fontsloth-otf-font-create :tables tables)))
      ;; A script the font does register still wins.
      (should (equal "tavt"
                     (alist-get 'tag
                                (fontsloth-otf-typo-get-script-table
                                 "GPOS" "tavt" font)))))))

(ert-deftest fontsloth-otf-typo-test-gsub-selection ()
  "Select GSUB liga/rlig lookups and default lookup order."
  (let* ((liga-lookup (list (cons 'lookup-type 4)
                            (cons 'subtables (vector))))
         (kern-lookup (list (cons 'lookup-type 2)
                            (cons 'subtables (vector))))
         (lang-sys (list (cons 'feature-indices (vector 0 1 2))))
         (script (list (cons 'tag "DFLT")
                       (cons 'default-lang-sys lang-sys)))
         (feature-list
          (list (cons 'features
                      (vector
                       (list (cons 'tag "liga")
                             (cons 'lookup-indices (vector 0)))
                       (list (cons 'tag "rlig")
                             (cons 'lookup-indices (vector 0)))
                       (list (cons 'tag "kern")
                             (cons 'lookup-indices (vector 1)))))))
         (gsub (list
                (cons 'script-list
                      (list (cons 'scripts (vector script))))
                (cons 'feature-list feature-list)
                (cons 'lookup-list
                      (list (cons 'lookups
                                  (vector liga-lookup kern-lookup))))))
         (tables (make-hash-table :test 'equal))
         (font nil))
    (puthash "GSUB" gsub tables)
    (setq font (fontsloth-otf-font-create :tables tables))
    (should (fontsloth-otf-typo-gsub-get-script-table "DFLT" font))
    (should (fontsloth-otf-typo-gsub-get-feature-table
             nil nil "liga" font))
    (should (equal '(0 1)
                   (fontsloth-otf-typo-gsub-default-lookup-order
                    nil nil font)))
    (should (equal (list liga-lookup)
                   (fontsloth-otf-typo-gsub-ligature-lookups
                    nil nil font)))
    (should (equal (list liga-lookup)
                   (fontsloth-otf-typo-gsub-get-lookup-tables
                    nil nil "liga" 4 font)))))

(ert-deftest fontsloth-otf-typo-test-gsub-contextual-lookups ()
  "Select ccmp/calt type-1 and type-6 GSUB lookups."
  (let* ((ccmp-single (list (cons 'lookup-type 1)
                            (cons 'subtables (vector))))
         (calt-chain (list (cons 'lookup-type 6)
                           (cons 'subtables (vector))))
         (liga-lookup (list (cons 'lookup-type 4)
                            (cons 'subtables (vector))))
         (lang-sys (list (cons 'feature-indices (vector 0 1 2))))
         (script (list (cons 'tag "DFLT")
                       (cons 'default-lang-sys lang-sys)))
         (feature-list
          (list (cons 'features
                      (vector
                       (list (cons 'tag "ccmp")
                             (cons 'lookup-indices (vector 0)))
                       (list (cons 'tag "calt")
                             (cons 'lookup-indices (vector 1)))
                       (list (cons 'tag "liga")
                             (cons 'lookup-indices (vector 2)))))))
         (gsub (list
                (cons 'script-list
                      (list (cons 'scripts (vector script))))
                (cons 'feature-list feature-list)
                (cons 'lookup-list
                      (list (cons 'lookups
                                  (vector ccmp-single calt-chain
                                          liga-lookup))))))
         (tables (make-hash-table :test 'equal))
         (font nil))
    (puthash "GSUB" gsub tables)
    (setq font (fontsloth-otf-font-create :tables tables))
    (should (equal (list ccmp-single calt-chain)
                   (fontsloth-otf-typo-gsub-contextual-lookups
                    nil nil font)))
    ;; A script the font does not register falls back to DFLT.
    (should (equal (list ccmp-single calt-chain)
                   (fontsloth-otf-typo-gsub-contextual-lookups
                    "arab" "DFLT" font)))
    (should-not (memq liga-lookup
                      (fontsloth-otf-typo-gsub-contextual-lookups
                       nil nil font)))))

(ert-deftest fontsloth-otf-typo-test-gsub-single-substitution ()
  "Parse GSUB type-1 SingleSubst formats 1 and 2."
  (let* ((format1 (vconcat
                   (list 0 1 0 6 0 5) ; format, coverage offset, delta
                   (list 0 1 0 1 0 100))) ; coverage: glyph 100
         (format2 (vconcat
                   (list 0 2 0 8 0 1) ; format, coverage offset, count
                   (list 0 200)       ; substitute glyph
                   (list 0 1 0 1 0 100))) ; coverage
         (single1 (fontsloth-otf-typo--parse-gsub-single-subtable format1 0))
         (single2 (fontsloth-otf-typo--parse-gsub-single-subtable format2 0)))
    (should (= 1 (alist-get 'format single1)))
    (should (= 5 (alist-get 'delta-glyph-id single1)))
    (should (= 100 (aref (alist-get 'glyphs (alist-get 'coverage single1)) 0)))
    (should (= 2 (alist-get 'format single2)))
    (should (= 200 (aref (alist-get 'substitute-glyph-ids single2) 0)))))

(ert-deftest fontsloth-otf-typo-test-gsub-multiple-substitution ()
  "Parse a GSUB type-2 MultipleSubst format-1 subtable."
  (let* ((bytes (vconcat
                 (list 0 1 0 14 0 1 0 8) ; format, coverage, count, seq offset
                 (list 0 2 0 300 0 301)  ; sequence: glyph count, glyphs
                 (list 0 1 0 1 0 100)))  ; coverage at 14
         (multiple (fontsloth-otf-typo--parse-gsub-multiple-subtable bytes 0))
         (sequence (aref (alist-get 'sequences multiple) 0)))
    (should (= 1 (alist-get 'format multiple)))
    (should (= 100 (aref (alist-get 'glyphs (alist-get 'coverage multiple))
                         0)))
    (should (= 1 (alist-get 'sequence-count multiple)))
    (should (= 2 (alist-get 'glyph-count sequence)))
    (should (equal [300 301] (alist-get 'substitute-glyph-ids sequence)))
    (should-not (fontsloth-otf-typo--parse-gsub-multiple-subtable
                 (vconcat (list 0 2)) 0))))

(ert-deftest fontsloth-otf-typo-test-gsub-alternate-substitution ()
  "Parse a GSUB type-3 AlternateSubst format-1 subtable."
  (let* ((bytes (vconcat
                 (list 0 1 0 16 0 1 0 8)      ; format, coverage, count, set off
                 (list 0 3 0 400 0 401 0 402) ; alternate set at 8
                 (list 0 1 0 1 0 100)))       ; coverage at 16
         (alternate (fontsloth-otf-typo--parse-gsub-alternate-subtable bytes 0))
         (set (aref (alist-get 'alternate-sets alternate) 0)))
    (should (= 1 (alist-get 'format alternate)))
    (should (= 100 (aref (alist-get 'glyphs (alist-get 'coverage alternate))
                         0)))
    (should (= 1 (alist-get 'alternate-set-count alternate)))
    (should (= 3 (alist-get 'glyph-count set)))
    (should (equal [400 401 402] (alist-get 'alternate-glyph-ids set)))))

(ert-deftest fontsloth-otf-typo-test-gsub-lookup-list-dispatch ()
  "Dispatch types 2 and 3 subtables from the GSUB lookup list."
  (let* ((bytes (vconcat
                 (list 0 2)              ; lookup count
                 (list 0 6 0 34)         ; lookup offsets
                 (list 0 2 0 0 0 1 0 8)  ; lookup 1: type 2, one subtable at +8
                 (list 0 1 0 14 0 1 0 8) ; multiple subst, coverage at +14
                 (list 0 2 0 300 0 301)  ; sequence at +8
                 (list 0 1 0 1 0 100)    ; coverage
                 (list 0 3 0 0 0 1 0 8)  ; lookup 2: type 3, one subtable at +8
                 (list 0 1 0 14 0 1 0 8) ; alternate subst, coverage at +14
                 (list 0 2 0 400 0 401)  ; alternate set at +8
                 (list 0 1 0 1 0 100)))  ; coverage
         (lookup-list (fontsloth-otf-typo--parse-gsub-lookup-list bytes 0))
         (lookups (alist-get 'lookups lookup-list)))
    (should (= 2 (alist-get 'lookup-type (aref lookups 0))))
    (should (= 1 (alist-get 'format
                            (aref (alist-get 'subtables (aref lookups 0)) 0))))
    (should (equal [300 301]
                   (alist-get 'substitute-glyph-ids
                              (aref (alist-get 'sequences
                                               (aref (alist-get
                                                      'subtables (aref lookups 0))
                                                     0))
                                    0))))
    (should (= 3 (alist-get 'lookup-type (aref lookups 1))))
    (should (equal [400 401]
                   (alist-get 'alternate-glyph-ids
                              (aref (alist-get 'alternate-sets
                                               (aref (alist-get
                                                      'subtables (aref lookups 1))
                                                     0))
                                    0))))))

(ert-deftest fontsloth-otf-typo-test-gsub-chain-context ()
  "Parse GSUB type-6 ChainContextSubst formats 1, 2, and 3."
  (let* ((format1 (vconcat
                   (list 0 1 0 8 0 1 0 14) ; format, coverage, set count, set offset
                   (list 0 1 0 1 0 100)    ; coverage
                   (list 0 1 0 4)          ; rule set: one rule at offset 4
                   (list 0 0 0 1 0 0 0 1 0 0 0 5)))
         (format2 (vconcat
                   (list 0 2 0 14 0 0 0 0 0 0 0 1 0 20)
                   (list 0 1 0 1 0 100)    ; coverage
                   (list 0 1 0 4)          ; class rule set
                   (list 0 0 0 1 0 0 0 1 0 0 0 5)))
         (format3 (vconcat
                   (list 0 3 0 0 0 1 0 16 0 0 0 1 0 0 0 5)
                   (list 0 1 0 1 0 100)))
         (c1 (fontsloth-otf-typo--parse-gsub-chain-context-subtable format1 0))
         (c2 (fontsloth-otf-typo--parse-gsub-chain-context-subtable format2 0))
         (c3 (fontsloth-otf-typo--parse-gsub-chain-context-subtable format3 0))
         (r1 (aref (alist-get 'rules
                              (aref (alist-get 'chain-sub-rule-sets c1) 0))
                   0))
         (r2 (aref (alist-get 'rules
                              (aref (alist-get 'chain-sub-class-sets c2) 0))
                   0))
         (record (aref (alist-get 'subst-lookup-records c3) 0)))
    (should (= 1 (alist-get 'format c1)))
    (should (= 1 (alist-get 'input-glyph-count r1)))
    (should (= 5 (alist-get 'lookup-list-index
                            (aref (alist-get 'subst-lookup-records r1) 0))))
    (should (= 2 (alist-get 'format c2)))
    (should (= 5 (alist-get 'lookup-list-index
                            (aref (alist-get 'subst-lookup-records r2) 0))))
    (should (= 3 (alist-get 'format c3)))
    (should (= 100 (aref (alist-get 'glyphs
                                    (aref (alist-get 'input-coverages c3) 0))
                         0)))
    (should (= 5 (alist-get 'lookup-list-index record)))))

(ert-deftest fontsloth-otf-typo-test-gsub-context-substitution ()
  "Parse GSUB type-5 ContextSubst formats 1, 2, and 3."
  (let* ((format1 (vconcat
                   (list 0 1 0 8 0 1 0 14)  ; format, coverage, set count, set offset
                   (list 0 1 0 1 0 100)     ; coverage at 8
                   (list 0 1 0 4)           ; rule set at 14
                   (list 0 2 0 1 0 7 0 0 0 5))) ; rule at 18
         (format2 (vconcat
                   (list 0 2 0 10 0 16 0 1 0 24) ; format, coverage, class def, set
                   (list 0 1 0 1 0 100)          ; coverage at 10
                   (list 0 1 0 100 0 1 0 3)      ; class def at 16
                   (list 0 1 0 4)                ; rule set at 24
                   (list 0 2 0 1 0 4 0 0 0 5)))  ; rule at 28
         (format3 (vconcat
                   (list 0 3 0 1 0 1 0 12 0 0 0 2) ; format, glyph count, records
                   (list 0 1 0 1 0 100)))          ; coverage at 12
         (c1 (fontsloth-otf-typo--parse-gsub-context-subtable format1 0))
         (c2 (fontsloth-otf-typo--parse-gsub-context-subtable format2 0))
         (c3 (fontsloth-otf-typo--parse-gsub-context-subtable format3 0))
         (r1 (aref (alist-get 'rules
                              (aref (alist-get 'sub-rule-sets c1) 0))
                   0))
         (r2 (aref (alist-get 'rules
                              (aref (alist-get 'sub-class-sets c2) 0))
                   0)))
    (should (= 1 (alist-get 'format c1)))
    (should (= 100 (aref (alist-get 'glyphs (alist-get 'coverage c1)) 0)))
    (should (= 2 (alist-get 'glyph-count r1)))
    (should (= 7 (aref (alist-get 'input-sequence r1) 0)))
    (should (= 5 (alist-get 'lookup-list-index
                            (aref (alist-get 'subst-lookup-records r1) 0))))
    (should (= 2 (alist-get 'format c2)))
    (should (= 100 (alist-get 'start-glyph-id (alist-get 'class-def c2))))
    (should (= 4 (aref (alist-get 'input-sequence r2) 0)))
    (should (= 5 (alist-get 'lookup-list-index
                            (aref (alist-get 'subst-lookup-records r2) 0))))
    (should (= 3 (alist-get 'format c3)))
    (should (= 100 (aref (alist-get 'glyphs
                                    (aref (alist-get 'input-coverages c3) 0))
                         0)))
    (should (= 2 (alist-get 'lookup-list-index
                            (aref (alist-get 'subst-lookup-records c3) 0))))))

(ert-deftest fontsloth-otf-typo-test-gsub-reverse-chain ()
  "Parse a GSUB type-8 ReverseChainSingleSubst subtable."
  (let* ((bytes (vconcat
                 (list 0 1 0 16 0 1 0 22 0 1 0 28 0 1 0 200)
                 (list 0 1 0 1 0 100)  ; coverage at 16
                 (list 0 1 0 1 0 50)   ; backtrack at 22
                 (list 0 1 0 1 0 60))) ; lookahead at 28
         (subtable
          (fontsloth-otf-typo--parse-gsub-reverse-chain-subtable bytes 0)))
    (should (= 1 (alist-get 'format subtable)))
    (should (= 100 (aref (alist-get 'glyphs
                                    (alist-get 'coverage subtable))
                         0)))
    (should (= 50 (aref (alist-get 'glyphs
                                   (aref (alist-get 'backtrack-coverages
                                                    subtable)
                                         0))
                        0)))
    (should (= 60 (aref (alist-get 'glyphs
                                   (aref (alist-get 'lookahead-coverages
                                                    subtable)
                                         0))
                        0)))
    (should (= 1 (alist-get 'glyph-count subtable)))
    (should (= 200 (aref (alist-get 'substitute-glyph-ids subtable) 0)))))

(ert-deftest fontsloth-otf-typo-test-gsub-context-lookup-list ()
  "Parse type-5 and type-8 lookups from the GSUB lookup list."
  (let* ((bytes (vconcat
                 (list 0 2)             ; lookup count
                 (list 0 6 0 32)        ; lookup offsets
                 (list 0 5 0 0 0 1 0 8) ; lookup 0: type 5 at 6
                 (list 0 3 0 1 0 1 0 12 0 0 0 0) ; format 3 at 14
                 (list 0 1 0 1 0 100)   ; coverage at 26
                 (list 0 8 0 0 0 1 0 8) ; lookup 1: type 8 at 32
                 (list 0 1 0 16 0 1 0 22 0 1 0 28 0 1 0 200) ; type 8 at 40
                 (list 0 1 0 1 0 100)   ; coverage at 56
                 (list 0 1 0 1 0 50)    ; backtrack at 62
                 (list 0 1 0 1 0 60)))  ; lookahead at 68
         (lookup-list (fontsloth-otf-typo--parse-gsub-lookup-list bytes 0))
         (lookups (alist-get 'lookups lookup-list)))
    (should (= 5 (alist-get 'lookup-type (aref lookups 0))))
    (should (= 3 (alist-get 'format
                            (aref (alist-get 'subtables (aref lookups 0)) 0))))
    (should (= 8 (alist-get 'lookup-type (aref lookups 1))))
    (should (= 1 (alist-get 'format
                            (aref (alist-get 'subtables (aref lookups 1)) 0))))
    (should (= 200 (aref (alist-get 'substitute-glyph-ids
                                    (aref (alist-get 'subtables
                                                     (aref lookups 1))
                                          0))
                         0)))))

(ert-deftest fontsloth-otf-typo-test-gsub-extension-reverse-chain ()
  "Parse a type-7 extension subtable wrapping a type-8 subtable."
  (let* ((bytes (vconcat
                 (list 0 1 0 8 0 0 0 8) ; format, ext type, ext offset
                 (list 0 1 0 16 0 1 0 22 0 1 0 28 0 1 0 200)
                 (list 0 1 0 1 0 100)
                 (list 0 1 0 1 0 50)
                 (list 0 1 0 1 0 60)))
         (extension (fontsloth-otf-typo--parse-gsub-extension-subtable
                     bytes 0))
         (wrapped (alist-get 'extension-subtable extension)))
    (should (= 8 (alist-get 'extension-lookup-type extension)))
    (should (= 1 (alist-get 'format wrapped)))
    (should (= 200 (aref (alist-get 'substitute-glyph-ids wrapped) 0)))))

(ert-deftest fontsloth-otf-typo-test-gsub-chain-pruned-offsets ()
  "Treat zero or out-of-range chain rule-set and rule offsets as absent."
  (let* ((format2 (vconcat
                   (list 0 2 0 16 0 0 0 0 0 0 0 2 0 0 0 0) ; pruned sets
                   (list 0 1 0 1 0 100)))                  ; coverage at 16
         (subtable
          (fontsloth-otf-typo--parse-gsub-chain-context-subtable format2 0))
         (rule-set (fontsloth-otf-typo--parse-gsub-chain-rule-set
                    (vconcat (list 0 1 0 0)) 0)))
    (should (= 2 (alist-get 'chain-sub-class-set-count subtable)))
    (should (equal [nil nil]
                   (alist-get 'chain-sub-class-sets subtable)))
    (should (= 1 (alist-get 'rule-count rule-set)))
    (should (equal [nil] (alist-get 'rules rule-set)))))

(ert-deftest fontsloth-otf-typo-test-gsub-extension ()
  "Parse a GSUB type-7 extension subtable wrapping a type-1 subtable."
  (let* ((bytes (vconcat
                 (list 0 1 0 1 0 0 0 8) ; format, ext type, ext offset
                 (list 0 2 0 8 0 1 0 200) ; type-1 format 2
                 (list 0 1 0 1 0 100))) ; coverage
         (extension (fontsloth-otf-typo--parse-gsub-extension-subtable
                     bytes 0))
         (single (alist-get 'extension-subtable extension)))
    (should (= 1 (alist-get 'format extension)))
    (should (= 1 (alist-get 'extension-lookup-type extension)))
    (should (= 2 (alist-get 'format single)))
    (should (= 200 (aref (alist-get 'substitute-glyph-ids single) 0)))))

(ert-deftest fontsloth-otf-typo-test-lookup-flag-mark-filtering ()
  "Decode the mark filtering and attachment bits of a lookup flag."
  (let ((flag (fontsloth-otf-typo--decode-lookup-flag #x0110)))
    (should (eq t (alist-get 'use-mark-filtering-set flag)))
    (should (= 1 (alist-get 'mark-attachment-type flag)))
    (should-not (alist-get 'ignore-marks flag))))

(ert-deftest fontsloth-otf-typo-test-gsub-lookup-mark-filtering-set ()
  "Parse a lookup's markFilteringSet field when its flag requests one."
  (let* ((bytes (vconcat
                 (list 0 1)             ; lookup count
                 (list 0 4)             ; lookup offset
                 (list 0 1)             ; type 1
                 (list 0 16)            ; flag: use mark filtering set
                 (list 0 1)             ; subtable count
                 (list 0 10)            ; subtable offset
                 (list 0 3)             ; mark filtering set
                 (list 0 1 0 6 0 5)     ; single subst format 1
                 (list 0 1 0 1 0 100))) ; coverage
         (lookup-list (fontsloth-otf-typo--parse-gsub-lookup-list bytes 0))
         (lookup (aref (alist-get 'lookups lookup-list) 0))
         (subtable (aref (alist-get 'subtables lookup) 0)))
    (should (= 1 (alist-get 'lookup-type lookup)))
    (should (= 3 (alist-get 'mark-filtering-set lookup)))
    (should (eq t (alist-get 'use-mark-filtering-set
                             (alist-get 'flag lookup))))
    (should (= 1 (alist-get 'format subtable)))
    (should (= 100 (aref (alist-get 'glyphs
                                    (alist-get 'coverage subtable))
                         0)))))

(ert-deftest fontsloth-otf-typo-test-gdef-mark-glyph-sets ()
  "Parse GDEF glyph classes and MarkGlyphSetsDef coverage tables."
  (let ((arabic (fontsloth-test--fixture-font
                 "NotoSansArabic-Regular-subset.otf"))
        (plex (fontsloth-test--fixture-font
               "IBMPlexSerif-Regular-subset.otf")))
    (skip-unless (and (file-exists-p arabic) (file-exists-p plex)))
    (let* ((font (fontsloth-load-font arabic :cache 'bypass))
           (data (fontsloth--font-data font))
           (class-def (fontsloth-otf--get-table-value
                       'glyph-class-def "GDEF" data))
           (mark-sets (fontsloth-otf--get-table-value
                       'mark-glyph-sets-def "GDEF" data))
           (coverages (alist-get 'coverages mark-sets)))
      (should (= 2 (fontsloth-otf--get-table-value
                    'minor-version "GDEF" data)))
      (should (= 2 (alist-get 'format class-def)))
      (should (> (length (alist-get 'ranges class-def)) 0))
      (should (= 1 (alist-get 'format mark-sets)))
      (should (= 9 (alist-get 'count mark-sets)))
      (should (= 9 (length coverages)))
      (should (> (length (alist-get 'glyphs (aref coverages 0))) 0)))
    (let* ((font (fontsloth-load-font plex :cache 'bypass))
           (data (fontsloth--font-data font)))
      (should (= 0 (fontsloth-otf--get-table-value
                    'minor-version "GDEF" data)))
      (should (fontsloth-otf--get-table-value 'glyph-class-def "GDEF" data))
      (should-not (fontsloth-otf--get-table-value
                   'mark-glyph-sets-def "GDEF" data)))))

(ert-deftest fontsloth-otf-typo-test-gpos-mark-array-anchors ()
  "Resolve anchors in a GPOS mark array."
  (let* ((bytes (concat (unibyte-string 0 1   ; mark count
                                        0 1   ; mark record: class
                                        0 6)  ; mark record: anchor offset
                        (unibyte-string 0 1   ; anchor format 1
                                        0 100 ; x
                                        0 200))) ; y
         (result (fontsloth-otf-typo--parse-mark-array bytes 0))
         (anchors (alist-get 'anchors result)))
    (should (= 1 (alist-get 'mark-count result)))
    (should (= 1 (alist-get 'mark-class
                            (aref (alist-get 'mark-records result) 0))))
    (should (= 100 (alist-get 'x-coord (aref anchors 0))))
    (should (= 200 (alist-get 'y-coord (aref anchors 0))))))

(ert-deftest fontsloth-otf-typo-test-gpos-base-array-anchors ()
  "Resolve classCount x baseCount anchors in a GPOS base array."
  (let* ((bytes (concat (unibyte-string 0 2) ; base count
                        (unibyte-string 0 10 0 16 0 22 0 28) ; offsets
                        (unibyte-string 0 1 0 100 0 200)
                        (unibyte-string 0 1 0 110 0 210)
                        (unibyte-string 0 1 0 120 0 220)
                        (unibyte-string 0 1 0 130 0 230)))
         (result (fontsloth-otf-typo--parse-base-array bytes 0 2))
         (anchors (alist-get 'anchors result)))
    (should (= 2 (alist-get 'base-count result)))
    (should (= 4 (length anchors)))
    (should (= 100 (alist-get 'x-coord (aref anchors 0))))
    (should (= 210 (alist-get 'y-coord (aref anchors 1))))
    (should (= 130 (alist-get 'x-coord (aref anchors 3))))))

(ert-deftest fontsloth-otf-typo-test-gpos-anchor-formats ()
  "Anchor formats 1, 2, and 3 read exactly their own optional fields.
Format 2 has an anchor point.  Format 3 has device offsets *instead of*
it.  Reading a point from format 3 shifts both device offsets by two
bytes and the next table field lands in the wrong place."
  (let ((format1 (fontsloth-otf-typo--parse-anchor
         (unibyte-string 0 1 0 100 0 200) 0))
        (format2 (fontsloth-otf-typo--parse-anchor
         (unibyte-string 0 2 0 100 0 200 0 7) 0))
        (format3 (fontsloth-otf-typo--parse-anchor
                  (unibyte-string
                   0 3 0 100 0 200      ; format 3, x, y
                   0 10 0 18            ; device offsets
                   0 10 0 10 0 3 5 0   ; x device: ppem 10, 8-bit delta 5
                   0 10 0 10 0 3 255 0) ; y device: ppem 10, 8-bit delta -1
                  0)))
    (should (= 100 (alist-get 'x-coord format1)))
    (should (= 200 (alist-get 'y-coord format1)))
    (should-not (alist-get 'anchor-point format1))
    (should-not (alist-get 'x-device-offset format1))
    (should (= 7 (alist-get 'anchor-point format2)))
    (should-not (alist-get 'x-device-offset format2))
    (should-not (alist-get 'anchor-point format3))
    (should (= 10 (alist-get 'x-device-offset format3)))
    (should (= 18 (alist-get 'y-device-offset format3)))
    (should (= 5 (fontsloth-otf-typo-device-pixel-delta
                  (alist-get 'x-device format3) 10)))
    (should (= -1 (fontsloth-otf-typo-device-pixel-delta
                   (alist-get 'y-device format3) 10)))))

(ert-deftest fontsloth-otf-typo-test-gpos-device-tables ()
  "Extract signed pixel deltas from hinting device tables.
Format 1 packs eight 2-bit values per word and format 2 four 4-bit
values.  Both sign-extend their deltas."
  (let* ((format1 (fontsloth-otf-typo--parse-device
         (unibyte-string 0 10 0 17 0 1 30 107) 0))
         (format2 (fontsloth-otf-typo--parse-device
         (unibyte-string 0 10 0 13 0 2 31 120) 0)))
    (should (= 0 (fontsloth-otf-typo-device-pixel-delta format1 10)))
    (should (= 1 (fontsloth-otf-typo-device-pixel-delta format1 11)))
    (should (= -1 (fontsloth-otf-typo-device-pixel-delta format1 12)))
    (should (= -2 (fontsloth-otf-typo-device-pixel-delta format1 13)))
    (should (= 1 (fontsloth-otf-typo-device-pixel-delta format1 14)))
    (should (= -2 (fontsloth-otf-typo-device-pixel-delta format1 15)))
    (should (= -2 (fontsloth-otf-typo-device-pixel-delta format1 16)))
    (should (= -1 (fontsloth-otf-typo-device-pixel-delta format1 17)))
    (should-not (fontsloth-otf-typo-device-pixel-delta format1 9))
    (should (= 1 (fontsloth-otf-typo-device-pixel-delta format2 10)))
    (should (= -1 (fontsloth-otf-typo-device-pixel-delta format2 11)))
    (should (= 7 (fontsloth-otf-typo-device-pixel-delta format2 12)))
    (should (= -8 (fontsloth-otf-typo-device-pixel-delta format2 13)))))

(ert-deftest fontsloth-otf-typo-test-gpos-value-record-devices ()
  "A value record resolves its device offsets against the subtable base."
  (let* ((bytes (unibyte-string 0 100 0 4 ; x placement, device offset
                                0 10 0 10 0 3 5 0)) ; device
         (value (fontsloth-otf-typo--parse-value-record bytes 0 (+ 1 16) 0))
         (device (alist-get 'x-placement-device value)))
    (should (= 100 (alist-get 'x-placement value)))
    (should (= 4 (alist-get 'x-placement-device-offset value)))
    (should device)
    (should (= 5 (fontsloth-otf-typo-device-pixel-delta device 10)))))

(ert-deftest fontsloth-otf-typo-test-gdef-item-var-store ()
  "GDEF 1.3's ItemVariationStore is parsed from its offset.
The store is what a GPOS variation-index device reads."
  (let* ((ivs (unibyte-string
               0 1                     ; format
               0 0 0 12                ; region list offset
               0 1                     ; variation data count
               0 0 0 22                ; variation data offset
               ;; region list: one axis, one region at the default peak
               0 1 0 1 0 0 64 0 64 0
               ;; item variation data: one item, one word delta
               0 1 0 1 0 1 0 0 0 50))
         (gdef-bytes (vconcat
                      (unibyte-string 0 1 0 3 ; version 1.3
                                      0 0 0 0 0 0 ; class/attach/caret offsets
                                      0 0 0 0    ; mark attach, sets
                                      0 0 0 18)  ; item var store offset
                      ivs))
         (gdef (fontsloth-otf-typo--parse-gdef-item-var-store
                (bindat-unpack fontsloth-otf-typo-gdef-spec gdef-bytes 0)
                gdef-bytes))
         (store (alist-get 'item-var-store gdef)))
    (should store)
    (should (= 50.0 (fontsloth-otf-var-item-delta store 0 0 (vector 1.0))))))

(ert-deftest fontsloth-otf-typo-test-gpos-value-record-formats ()
  "Value records read only the fields their format selects.
The device-table offsets are kept so the fields after them stay aligned.
They are otherwise unused."
  (let ((all (fontsloth-otf-typo--parse-value-record
         (unibyte-string 0 1 0 2 0 3 0 4 0 5 0 6 0 7 0 8)
         0 255))
        (advance (fontsloth-otf-typo--parse-value-record (unibyte-string 0 40) 0 4))
        (none (fontsloth-otf-typo--parse-value-record (unibyte-string) 0 0)))
    (should (= 1 (alist-get 'x-placement all)))
    (should (= 2 (alist-get 'y-placement all)))
    (should (= 3 (alist-get 'x-advance all)))
    (should (= 4 (alist-get 'y-advance all)))
    (should (= 5 (alist-get 'x-placement-device-offset all)))
    (should (= 6 (alist-get 'y-placement-device-offset all)))
    (should (= 7 (alist-get 'x-advance-device-offset all)))
    (should (= 8 (alist-get 'y-advance-device-offset all)))
    ;; Without a subtable base the offsets are read but no device is
    ;; resolved.
    (should-not (alist-get 'x-placement-device all))
    (should-not (alist-get 'y-advance-device all))
    (should (= 40 (alist-get 'x-advance advance)))
    (should-not (alist-get 'x-placement advance))
    (should-not none)))

(ert-deftest fontsloth-otf-typo-test-gpos-null-anchors ()
  "A zero anchor offset resolves to nil, not to the array header.
Khmer uses this: a base can have an anchor for mark class 0 and none
for class 1.  Reading the header as an anchor fabricated an offset and
pulled the mark onto it."
  (let* ((base-bytes (concat (unibyte-string 0 2) ; base count
                             (unibyte-string 0 10 0 16 0 22 0 0) ; offsets
                             (unibyte-string 0 1 0 100 0 200)
                             (unibyte-string 0 1 0 110 0 210)
                             (unibyte-string 0 1 0 120 0 220)))
         (base-anchors (alist-get
                        'anchors
                        (fontsloth-otf-typo--parse-base-array base-bytes 0 2))))
    (should (= 4 (length base-anchors)))
    (should (= 100 (alist-get 'x-coord (aref base-anchors 0))))
    (should (= 120 (alist-get 'x-coord (aref base-anchors 2))))
    (should-not (aref base-anchors 3)))
  (let* ((mark2-bytes (concat (unibyte-string 0 2) ; mark2 count
                              (unibyte-string 0 10 0 16 0 22 0 0) ; offsets
                              (unibyte-string 0 1 0 100 0 200)
                              (unibyte-string 0 1 0 110 0 210)
                              (unibyte-string 0 1 0 120 0 220)))
         (mark2-anchors (alist-get
                         'anchors
                         (fontsloth-otf-typo--parse-mark2-array mark2-bytes 0 2))))
    (should (= 4 (length mark2-anchors)))
    (should (= 100 (alist-get 'x-coord (aref mark2-anchors 0))))
    (should (= 120 (alist-get 'x-coord (aref mark2-anchors 2))))
    (should-not (aref mark2-anchors 3))))


(ert-deftest fontsloth-otf-typo-test-gpos-mark-to-ligature ()
  "Parse a GPOS mark-to-ligature format-1 subtable."
  (let* ((bytes (concat (unibyte-string 0 1 0 12 0 18 0 2 0 24 0 36)
                        (unibyte-string 0 1 0 1 0 50)
                        (unibyte-string 0 1 0 1 0 60)
                        (unibyte-string 0 1 0 1 0 6)
                        (unibyte-string 0 1 0 10 0 20)
                        (unibyte-string 0 1 0 4)
                        (unibyte-string 0 2 0 10 0 16 0 22 0 28)
                        (unibyte-string 0 1 0 100 0 200)
                        (unibyte-string 0 1 0 110 0 210)
                        (unibyte-string 0 1 0 120 0 220)
                        (unibyte-string 0 1 0 130 0 230)))
         (result (fontsloth-otf-typo--parse-mark-to-ligature bytes 0))
         (ligature-array (alist-get 'ligature-array result))
         (attach (aref (alist-get 'attachments ligature-array) 0))
         (anchors (alist-get 'anchors attach)))
    (should (= 1 (alist-get 'format result)))
    (should (= 2 (alist-get 'class-count result)))
    (should (= 50 (aref (alist-get 'glyphs
                                   (alist-get 'mark-coverage result))
                        0)))
    (should (= 60 (aref (alist-get 'glyphs
                                   (alist-get 'ligature-coverage result))
                        0)))
    (should (= 1 (alist-get 'ligature-count ligature-array)))
    (should (= 2 (alist-get 'component-count attach)))
    (should (= 4 (length anchors)))
    (should (= 100 (alist-get 'x-coord (aref anchors 0))))
    (should (= 130 (alist-get 'x-coord (aref anchors 3))))))

(ert-deftest fontsloth-otf-typo-test-gpos-mark-to-mark ()
  "Parse a GPOS mark-to-mark format-1 subtable."
  (let* ((bytes (concat (unibyte-string 0 1 0 12 0 18 0 2 0 24 0 36)
                        (unibyte-string 0 1 0 1 0 50)
                        (unibyte-string 0 1 0 1 0 60)
                        (unibyte-string 0 1 0 1 0 6)
                        (unibyte-string 0 1 0 10 0 20)
                        (unibyte-string 0 2 0 10 0 16 0 22 0 28)
                        (unibyte-string 0 1 0 100 0 200)
                        (unibyte-string 0 1 0 110 0 210)
                        (unibyte-string 0 1 0 120 0 220)
                        (unibyte-string 0 1 0 130 0 230)))
         (result (fontsloth-otf-typo--parse-mark-to-mark bytes 0))
         (mark2-array (alist-get 'mark2-array result))
         (anchors (alist-get 'anchors mark2-array)))
    (should (= 1 (alist-get 'format result)))
    (should (= 2 (alist-get 'class-count result)))
    (should (= 50 (aref (alist-get 'glyphs
                                   (alist-get 'mark1-coverage result))
                        0)))
    (should (= 60 (aref (alist-get 'glyphs
                                   (alist-get 'mark2-coverage result))
                        0)))
    (should (= 2 (alist-get 'mark2-count mark2-array)))
    (should (= 4 (length anchors)))
    (should (= 100 (alist-get 'x-coord (aref anchors 0))))
    (should (= 130 (alist-get 'x-coord (aref anchors 3))))))

(ert-deftest fontsloth-otf-typo-test-gpos-extension-unwrapped ()
  "GPOS type-9 extension lookups are replaced by what they wrap.
The Ethiopic fixture wraps its only pair positioning lookup in an
extension subtable, the way fonts reach past 16-bit offsets."
  (let ((font (fontsloth-otf-load-font-data
               (fontsloth-test--fixture-font
                "NotoSansEthiopic-ExtraLight-subset.otf"))))
    (skip-unless font)
    (let* ((lookups (append (alist-get 'lookups
                                       (fontsloth-otf--get-table-value
                                        'lookup-list "GPOS" font))
                            nil))
           (types (mapcar (lambda (lookup)
                            (alist-get 'lookup-type lookup))
                          lookups)))
      (should-not (memq 9 types))
      (should (memq 2 types))
      (let ((kern (cl-loop for lookup in lookups
                           when (= 2 (alist-get 'lookup-type lookup))
                           return lookup)))
        (should kern)
        (should (alist-get 'pair-pos-format
                           (aref (alist-get 'subtables kern) 0)))))))

(ert-deftest fontsloth-otf-typo-test-gpos-context-subtables ()
  "GPOS type-7 and type-8 subtables are parsed.
Grantha wraps a class-based chain context in a type-9 extension, and the
Nastaliq fixture stores coverage-based ones.  Their lookup records point
at positioning lookups, so losing them silently disables the contextual
adjustments."
  (let ((path (fontsloth-test--fixture-font
               "NotoSansGrantha-Regular-subset.otf")))
    (skip-unless (file-exists-p path))
    (let* ((data (fontsloth-otf-load-font-data path))
           (lookups (alist-get 'lookups
                               (fontsloth-otf--get-table-value
                                'lookup-list "GPOS" data)))
           (context
            (cl-loop for lookup across lookups
                     when (= 8 (alist-get 'lookup-type lookup))
                     return lookup))
           (subtable (and context (aref (alist-get 'subtables context) 0)))
           (rule (and subtable
                      (cl-loop for set across (alist-get 'chain-sub-class-sets
                                                         subtable)
                               thereis (cl-loop for rule across
                                                (alist-get 'rules set)
                                                return rule)))))
      (should context)
      (should (= 2 (alist-get 'format subtable)))
      (should (alist-get 'chain-sub-class-sets subtable))
      (should (alist-get 'subst-lookup-records rule))
      (should (= 2 (length (alist-get 'subst-lookup-records rule))))))
  (let ((path (fontsloth-test--fixture-font
               "NotoNastaliqUrdu-Regular-subset.otf")))
    (skip-unless (file-exists-p path))
    (let* ((data (fontsloth-otf-load-font-data path))
           (lookups (alist-get 'lookups
                               (fontsloth-otf--get-table-value
                                'lookup-list "GPOS" data)))
           (subtable
            (cl-loop for lookup across lookups
                     when (= 8 (alist-get 'lookup-type lookup))
                     return (aref (alist-get 'subtables lookup) 0))))
      (should (= 3 (alist-get 'format subtable)))
      (should (vectorp (alist-get 'input-coverages subtable)))
      (should (alist-get 'subst-lookup-records subtable)))))

(ert-deftest fontsloth-otf-typo-test-gpos-single-pos ()
  "Parse GPOS single adjustment subtables in formats 1 and 2."
  (let* ((format1 (unibyte-string
                   0 1 0 8 0 4      ; format, coverage offset, value format
                   0 40             ; x placement
                   0 1 0 1 0 5))    ; coverage: one glyph, 5
         (format2 (unibyte-string
                   0 2 0 12 0 4 0 2 ; format, coverage, value format, count
                   0 40 0 50        ; two value records
                   0 1 0 1 0 5))    ; coverage at offset 10
         (one (fontsloth-otf-typo--parse-single-pos format1 0))
         (two (fontsloth-otf-typo--parse-single-pos format2 0)))
    (should (= 1 (alist-get 'single-pos-format one)))
    (should (= 40 (alist-get 'x-advance (alist-get 'value one))))
    (should (= 5 (aref (alist-get 'glyphs (alist-get 'coverage one)) 0)))
    (should (= 2 (alist-get 'single-pos-format two)))
    (should (= 2 (alist-get 'value-count two)))
    (should (= 50 (alist-get 'x-advance
                             (aref (alist-get 'values two) 1))))
    (should (= 5 (aref (alist-get 'glyphs (alist-get 'coverage two)) 0)))))

(ert-deftest fontsloth-otf-typo-test-gpos-cursive-pos ()
  "Parse cursive entry/exit anchors without corrupting a later record.
Two records catch a nested anchor parse that leaves the cursor on the
anchor instead of restoring it before the next record."
  (let* ((bytes (unibyte-string
                 0 1 0 26 0 2          ; format 1, coverage, 2 records
                 0 14 0 20             ; record 0: entry, exit
                 0 14 0 20             ; record 1: entry, exit
                 0 1 0 10 0 20         ; entry anchor: x 10, y 20
                 0 1 0 30 0 40         ; exit anchor: x 30, y 40
                 0 1 0 2 0 3 0 7))     ; coverage: glyphs 3, 7
         (result (fontsloth-otf-typo--parse-cursive-pos bytes 0))
         (records (alist-get 'entry-exit-records result)))
    (should (= 2 (alist-get 'entry-exit-count result)))
    (should (= 10 (alist-get 'x-coord
                             (alist-get 'entry-anchor (aref records 1)))))
    (should (= 40 (alist-get 'y-coord
                             (alist-get 'exit-anchor (aref records 1)))))
    (should (= 7 (aref (alist-get 'glyphs
                                  (alist-get 'coverage result))
                       1)))))

(ert-deftest fontsloth-otf-typo-test-gpos-pair-pos-formats ()
  "Parse PairPos formats 1 (explicit pairs) and 2 (class pairs)."
  (let* ((format1 (unibyte-string
                   0 1 0 18 0 4 0 0 ; format, coverage, vf1, vf2
                   0 1 0 12         ; one pair set at offset 12
                   0 1 0 9 255 226  ; one pair: glyph 9, x advance -30
                   0 1 0 1 0 5))    ; coverage: glyph 5
         (format2 (unibyte-string
                   0 2 0 44 0 4 0 0 ; format, coverage, vf1, vf2
                   0 24 0 34        ; class def 1 and 2 offsets
                   0 2 0 2          ; 2 x 2 classes
                   0 0 0 0 0 0 255 206 ; value records, last is -50
                   0 1 0 1 0 2 0 1 0 0 ; class def 1: glyphs 1,2 -> 1,0
                   0 1 0 5 0 2 0 1 0 0 ; class def 2: glyphs 5,6 -> 1,0
                   0 1 0 2 0 1 0 2)) ; coverage: glyphs 1, 2
         (one (fontsloth-otf-typo--parse-pair-pos format1 0))
         (two (fontsloth-otf-typo--parse-pair-pos format2 0))
         (pair (aref (alist-get 'pair-values
                                (aref (alist-get 'pair-sets one) 0))
                     0))
         (classes (alist-get 'class-records two)))
    (should (= 1 (alist-get 'pair-pos-format one)))
    (should (= 9 (alist-get 'second-glyph-id pair)))
    (should (= -30 (alist-get 'x-advance (alist-get 'value-1 pair))))
    (should (= 2 (alist-get 'pair-pos-format two)))
    (should (= 2 (alist-get 'glyph-count (alist-get 'class-def-1 two))))
    (should (= -50 (alist-get 'x-advance
                              (alist-get 'value-1 (aref (aref classes 1) 1)))))))

(ert-deftest fontsloth-otf-typo-test-gpos-mark-to-base ()
  "Parse a GPOS mark-to-base format-1 subtable."
  (let* ((bytes (unibyte-string
                 0 1 0 34 0 40 0 1 0 12 0 24 ; format and offsets
                 0 1 0 0 0 6                 ; mark array: 1 record
                 0 1 0 100 0 200             ; mark anchor
                 0 1 0 4                     ; base array: 1 base, offset 4
                 0 1 0 110 0 210             ; base anchor
                 0 1 0 1 0 50                ; mark coverage: glyph 50
                 0 1 0 1 0 60))              ; base coverage: glyph 60
         (result (fontsloth-otf-typo--parse-mark-to-base bytes 0)))
    (should (= 1 (alist-get 'format result)))
    (should (= 1 (alist-get 'class-count result)))
    (should (= 50 (aref (alist-get 'glyphs
                                   (alist-get 'mark-coverage result))
                        0)))
    (should (= 200 (alist-get 'y-coord
                              (aref (alist-get 'anchors
                                               (alist-get 'mark-array result))
                                    0))))
    (should (= 110 (alist-get 'x-coord
                              (aref (alist-get 'anchors
                                               (alist-get 'base-array result))
                                    0))))))

(ert-deftest fontsloth-otf-typo-test-gpos-script-and-feature-list ()
  "Parse GPOS script and feature lists with tags and offsets."
  (let* ((bytes (unibyte-string
                 0 1 0 0 0 10 0 30 0 44 ; GPOS header
                 ;; script list at 10: one DFLT script at +8
                 0 1 ?D ?F ?L ?T 0 8
                 ;; script at 18: default lang sys at +4
                 0 4 0 0
                 ;; lang sys at 22: requeried feature 0
                 0 0 255 255 0 1 0 0
                 ;; feature list at 30: one kern feature at +8
                 0 1 ?k ?e ?r ?n 0 8
                 ;; feature at 38: params 0, one lookup 0
                 0 0 0 1 0 0
                 ;; lookup list at 44: empty
                 0 0))
         (gpos (fontsloth-otf-typo--parse-gpos bytes))
         (script (aref (alist-get 'scripts
                                  (alist-get 'script-list gpos))
                       0))
         (feature (aref (alist-get 'features
                                   (alist-get 'feature-list gpos))
                        0)))
    (should (equal "DFLT" (alist-get 'tag script)))
    (should (equal "kern" (alist-get 'tag feature)))
    (should (equal [0] (alist-get 'feature-indices
                                  (alist-get 'default-lang-sys script))))
    (should (equal [0] (alist-get 'lookup-indices feature)))))

(provide 'fontsloth-otf-typo-test)
;;; fontsloth-otf-typo-test.el ends here
