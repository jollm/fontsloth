;;; fontsloth-otf-typo-test.el --- Fontsloth tests -*- lexical-binding: t -*-

;; Copyright (C) 2021 Jo Gay <jo.gay@mailfence.com>

;; Author: Jo Gay <jo.gay@mailfence.com>
;; Version: 0.22.0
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

(ert-deftest fontsloth-otf-typo-test-script-without-default-lang-sys ()
  "Skip a script whose default language-system offset is zero."
  (let* ((bytes [0 1 ?c ?y ?r ?l 0 8 0 0 0 0])
         (list (bindat-unpack
                (fontsloth-otf-typo--offset-spec
                 0 fontsloth-otf-typo--script-list-spec)
                bytes))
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

(provide 'fontsloth-otf-typo-test)
;;; fontsloth-otf-typo-test.el ends here
