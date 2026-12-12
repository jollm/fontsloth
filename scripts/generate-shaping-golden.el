;;; generate-shaping-golden.el --- Regenerate hb-shape goldens -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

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

;;; Commentary:

;; Regenerate test/data/shaping-golden.el from the checked-in fixtures:
;;   emacs --batch -L . -l scripts/generate-shaping-golden.el
;;
;; Requires the HarfBuzz `hb-shape' tool on PATH.  The generated file records
;; HarfBuzz's glyph ids and clusters for each case, and whether fontsloth
;; currently matches (:pass) or not (:expected-fail).  Run this only when the
;; fixtures, the case list, or the intended shaping algorithm change, and
;; include the regenerated file in the same commit.
;;
;; `:expected-fail' cases document known gaps; flip their status to `:pass'
;; (by regenerating) once the implementation catches up.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'fontsloth)
(require 'fontsloth-shape)
(require 'fontsloth-test-util)

(defconst generate-shaping-golden--cases
  '((:label "latin-hello"
     :font "IBMPlexSerif-Regular-subset.otf"
     :text "Hello")
    (:label "latin-multi-byte"
     :font "IBMPlexSerif-Regular-subset.otf"
     :text "aéa")
    (:label "latin-empty"
     :font "IBMPlexSerif-Regular-subset.otf"
     :text "")
    (:label "latin-punctuation"
     :font "IBMPlexSerif-Regular-subset.otf"
     :text "()")
    (:label "latin-space"
     :font "IBMPlexSerif-Regular-subset.otf"
     :text "a b")
    (:label "latin-liga-disabled"
     :font "IBMPlexSerif-Regular-subset.otf"
     :text "ffi"
     :feature-tags (("liga" . nil))
     :hb-features "-liga")
    (:label "cantarell-fi"
     :font "Cantarell-VF-subset.otf"
     :text "fi")
    (:label "source-sans-hello"
     :font "SourceSansVariable-Roman-subset.ttf"
     :text "Hello")
    (:label "firacode-ligature-eqeq"
     :font "FiraCode-Regular-subset.ttf"
     :text "==")
    (:label "firacode-ligature-fatarrow"
     :font "FiraCode-Regular-subset.ttf"
     :text "=>")
    (:label "firacode-ligature-neq"
     :font "FiraCode-Regular-subset.ttf"
     :text "!=")
    (:label "firacode-ligature-triple-eq"
     :font "FiraCode-Regular-subset.ttf"
     :text "===")
    (:label "firacode-no-ligature"
     :font "FiraCode-Regular-subset.ttf"
     :text "-")
    (:label "firacode-colon-colon"
     :font "FiraCode-Regular-subset.ttf"
     :text "::")
    (:label "firacode-ligature-disabled"
     :font "FiraCode-Regular-subset.ttf"
     :text "=="
     :feature-tags (("calt" . nil))
     :hb-features "-calt")
    (:label "firacode-alternate-aalt-1"
     :font "FiraCode-Regular-subset.ttf"
     :text "a"
     :feature-tags (("aalt" . 1))
     :hb-features "aalt=1")
    (:label "firacode-alternate-aalt-2"
     :font "FiraCode-Regular-subset.ttf"
     :text "a"
     :feature-tags (("aalt" . 2))
     :hb-features "aalt=2")
    (:label "firacode-alternate-aalt-0"
     :font "FiraCode-Regular-subset.ttf"
     :text "a"
     :feature-tags (("aalt" . 0))
     :hb-features "aalt=0")
    (:label "arabic-isolated"
     :font "NotoSansArabic-Regular-subset.otf"
     :text "ا")
    (:label "arabic-joining"
     :font "NotoSansArabic-Regular-subset.otf"
     :text "بب")
    (:label "arabic-lam-alef"
     :font "NotoSansArabic-Regular-subset.otf"
     :text "لا")
    (:label "arabic-mark"
     :font "NotoSansArabic-Regular-subset.otf"
     :text "مَ")
    (:label "arabic-word"
     :font "NotoSansArabic-Regular-subset.otf"
     :text "سلام")
    (:label "combining-mark-cluster"
     :font "IBMPlexSerif-Regular-subset.otf"
     :text "e\u0301x")
    (:label "devanagari-conjunct-akhn"
     :font "NotoSansDevanagari-Regular-subset.otf"
     :text "क्ष")
    (:label "devanagari-conjunct-ra"
     :font "NotoSansDevanagari-Regular-subset.otf"
     :text "क्र")
    (:label "devanagari-cluster"
     :font "NotoSansDevanagari-Regular-subset.otf"
     :text "स्त्री")
    (:label "devanagari-word"
     :font "NotoSansDevanagari-Regular-subset.otf"
     :text "नमस्ते")
    (:label "devanagari-prebase-matra"
     :font "NotoSansDevanagari-Regular-subset.otf"
     :text "कि")
    (:label "devanagari-matras"
     :font "NotoSansDevanagari-Regular-subset.otf"
     :text "हिन्दी")
    (:label "devanagari-reph"
     :font "NotoSansDevanagari-Regular-subset.otf"
     :text "र्क")
    (:label "devanagari-reph-word"
     :font "NotoSansDevanagari-Regular-subset.otf"
     :text "कर्म")
    (:label "devanagari-dotted-circle"
     :font "NotoSansDevanagari-Regular-subset.otf"
     :text "ि")
    (:label "devanagari-dotted-circle-cluster"
     :font "NotoSansDevanagari-Regular-subset.otf"
     :text "ि्")
    (:label "tamil-two-part-vowel"
     :font "NotoSansTamil-Regular-subset.otf"
     :text "கொ")
    (:label "tamil-two-part-vowel-au"
     :font "NotoSansTamil-Regular-subset.otf"
     :text "கௌ")
    (:label "malayalam-two-part-vowel"
     :font "NotoSansMalayalam-Regular-subset.otf"
     :text "കൊ")
    (:label "malayalam-pref"
     :font "NotoSansMalayalam-Regular-subset.otf"
     :text "ക്ര")
    (:label "malayalam-pref-matra"
     :font "NotoSansMalayalam-Regular-subset.otf"
     :text "ക്രൊ")
    (:label "devanagari-halant-only"
     :font "NotoSansDevanagari-Regular-subset.otf"
     :text "क्")
    (:label "malayalam-halant-only"
     :font "NotoSansMalayalam-Regular-subset.otf"
     :text "ക്")
    (:label "bengali-init"
     :font "NotoSansBengali-Regular-subset.otf"
     :text "কে")
    (:label "bengali-init-second-syllable"
     :font "NotoSansBengali-Regular-subset.otf"
     :text "ককে")
    (:label "bengali-init-two-words"
     :font "NotoSansBengali-Regular-subset.otf"
     :text "কে কে")
    (:label "bengali-init-conjunct"
     :font "NotoSansBengali-Regular-subset.otf"
     :text "ক্ষে")
    (:label "latin-composed"
     :font "NotoSans-Regular-subset.otf"
     :text "aéa")
    (:label "latin-decomposed-input"
     :font "NotoSans-Regular-subset.otf"
     :text "é")
    (:label "latin-no-composition"
     :font "NotoSans-Regular-subset.otf"
     :text "q́")
    (:label "nastaliq-word"
     :font "NotoNastaliqUrdu-Regular-subset.otf"
     :text "سلام")
    (:label "nastaliq-lam-alef-word"
     :font "NotoNastaliqUrdu-Regular-subset.otf"
     :text "السلام")
    (:label "nastaliq-heh-goal"
     :font "NotoNastaliqUrdu-Regular-subset.otf"
     :text "بہت")
    (:label "nastaliq-connector-chain"
     :font "NotoNastaliqUrdu-Regular-subset.otf"
     :text "ببب")
    (:label "nastaliq-kaf-word"
     :font "NotoNastaliqUrdu-Regular-subset.otf"
     :text "کتاب")
    (:label "nastaliq-noonghunna"
     :font "NotoNastaliqUrdu-Regular-subset.otf"
     :text "میں")
    (:label "nastaliq-two-words"
     :font "NotoNastaliqUrdu-Regular-subset.otf"
     :text "میں نے")
    (:label "khmer-pref-reorder"
     :font "NotoSansKhmer-Regular-subset.otf"
     :text "ក្រ")
    (:label "khmer-pref-vowel"
     :font "NotoSansKhmer-Regular-subset.otf"
     :text "ស្រី")
    (:label "khmer-blwf-subscript"
     :font "NotoSansKhmer-Regular-subset.otf"
     :text "ខ្មែរ")
    (:label "khmer-two-syllables"
     :font "NotoSansKhmer-Regular-subset.otf"
     :text "ក្សត្រ")
    (:label "khmer-two-part-vowel-oo"
     :font "NotoSansKhmer-Regular-subset.otf"
     :text "កោ")
    (:label "khmer-two-part-vowel-oe"
     :font "NotoSansKhmer-Regular-subset.otf"
     :text "កើ")
    (:label "khmer-word"
     :font "NotoSansKhmer-Regular-subset.otf"
     :text "ភាសា")
    (:label "khmer-word-subscript"
     :font "NotoSansKhmer-Regular-subset.otf"
     :text "ខ្ញុំ")
    (:label "khmer-word-final"
     :font "NotoSansKhmer-Regular-subset.otf"
     :text "ទឹក")
    (:label "khmer-isolated"
     :font "NotoSansKhmer-Regular-subset.otf"
     :text "ជា")
    (:label "khmer-psts-over-subscript"
     :font "NotoSansKhmer-Regular-subset.otf"
     :text "ស្មៅ")
    (:label "khmer-phrase"
     :font "NotoSansKhmer-Regular-subset.otf"
     :text "ខ្ញុំឈ្មោះ")
    (:label "myanmar-word"
     :font "NotoSansMyanmar-Regular-subset.otf"
     :text "မြန်မာ")
    (:label "myanmar-medial-ra"
     :font "NotoSansMyanmar-Regular-subset.otf"
     :text "ကြ")
    (:label "myanmar-medial-ra-vowel"
     :font "NotoSansMyanmar-Regular-subset.otf"
     :text "ပြော")
    (:label "myanmar-kinzi"
     :font "NotoSansMyanmar-Regular-subset.otf"
     :text "င်္က")
    (:label "myanmar-kinzi-word"
     :font "NotoSansMyanmar-Regular-subset.otf"
     :text "မင်္ဂလာပါ")
    (:label "myanmar-kinzi-medial"
     :font "NotoSansMyanmar-Regular-subset.otf"
     :text "သင်္ချာ")
    (:label "myanmar-medials"
     :font "NotoSansMyanmar-Regular-subset.otf"
     :text "ကျောင်း")
    (:label "myanmar-medial-ya-wa"
     :font "NotoSansMyanmar-Regular-subset.otf"
     :text "ကျွန်တော်")
    (:label "myanmar-vowel"
     :font "NotoSansMyanmar-Regular-subset.otf"
     :text "ကို")
    (:label "myanmar-medial-ra-vowel-e"
     :font "NotoSansMyanmar-Regular-subset.otf"
     :text "ကျွေး")
    (:label "adlam-word"
     :font "NotoSansAdlam-Regular-subset.otf"
     :text "𞤀𞤤𞤢𞤥")
    (:label "adlam-medial-forms"
     :font "NotoSansAdlam-Regular-subset.otf"
     :text "𞤤𞤢𞤥")
    (:label "adlam-isolated"
     :font "NotoSansAdlam-Regular-subset.otf"
     :text "𞤀")
    (:label "adlam-kombu"
     :font "NotoSansAdlam-Regular-subset.otf"
     :text "𞤲𞥋𞤣𞤭")
    (:label "adlam-kombu-between"
     :font "NotoSansAdlam-Regular-subset.otf"
     :text "𞤀𞥋𞤀")
    (:label "adlam-vowels"
     :font "NotoSansAdlam-Regular-subset.otf"
     :text "𞤥𞤮𞥅𞤬𞤵")
    (:label "adlam-fina"
     :font "NotoSansAdlam-Regular-subset.otf"
     :text "𞤂𞤢")
    (:label "adlam-two-words"
     :font "NotoSansAdlam-Regular-subset.otf"
     :text "𞤃𞤢𞤤𞤢𞤥 𞤀𞤣𞤤𞤢𞤥"))
  "Shaping cases compared against hb-shape.
Each case is a plist with :label, :font, :text, and optionally
:feature-tags (fontsloth overrides), :hb-features, and :hb-direction.")

(defun generate-shaping-golden--hb-shape (path text direction features)
  "Return (GLYPH-ID . CLUSTER) pairs for TEXT from hb-shape.
PATH is the font file.  DIRECTION and FEATURES are hb-shape options or
nil."
  (with-temp-buffer
    (let ((args (append (list "--no-glyph-names" "--output-format=json")
                        (when direction
                          (list (format "--direction=%s" direction)))
                        (when features
                          (list (format "--features=%s" features)))
                        (list path text))))
      (unless (eq 0 (apply #'call-process "hb-shape" nil t nil args))
        (error "hb-shape failed for %S" text))
      (goto-char (point-min))
      (if (eobp)
          nil
        (mapcar (lambda (glyph)
                  (cons (alist-get 'g glyph) (alist-get 'cl glyph)))
                (json-parse-string (buffer-string)
                                   :object-type 'alist
                                   :array-type 'list))))))

(defun generate-shaping-golden--fontsloth (path text feature-tags)
  "Return (GLYPH-ID . CLUSTER) pairs for TEXT from fontsloth.
PATH is the font file.  FEATURE-TAGS is a feature alist or nil."
  (let ((font (fontsloth-load-font path :cache 'bypass)))
    (mapcar (lambda (glyph)
              (cons (fontsloth-shape-glyph-glyph-id glyph)
                    (fontsloth-shape-glyph-cluster glyph)))
            (fontsloth-shape-glyphs font text nil nil feature-tags))))

(defun generate-shaping-golden--rtl-p (pairs)
  "Return non-nil when PAIRS are in visual RTL order."
  (and (> (length pairs) 1)
       (> (cdr (car pairs)) (cdr (cadr pairs)))))

(defun generate-shaping-golden--normalize (pairs reverse-groups)
  "Order PAIRS by cluster, reversing same-cluster groups when asked."
  (let ((sorted (cl-stable-sort (copy-sequence pairs)
                                (lambda (a b) (< (cdr a) (cdr b)))))
        result)
    (while sorted
      (let ((cluster (cdr (car sorted)))
            group)
        (while (and sorted (eql cluster (cdr (car sorted))))
          (push (pop sorted) group))
        (setq result (append result
                             (if reverse-groups group (nreverse group))))))
    result))

(defun generate-shaping-golden--entries ()
  "Return the golden entries for all cases."
  (cl-loop
   for case in generate-shaping-golden--cases
   for label = (plist-get case :label)
   for name = (plist-get case :font)
   for path = (fontsloth-test--fixture-font name)
   do (unless (file-exists-p path)
        (error "Missing fixture %s for case %s" name label))
   for hb = (generate-shaping-golden--hb-shape
             path (plist-get case :text)
             (plist-get case :hb-direction)
             (plist-get case :hb-features))
   for text = (plist-get case :text)
   for rtl = (or (equal (plist-get case :hb-direction) "rtl")
                 (member (fontsloth-shape-text-script text)
                         fontsloth-shape-rtl-scripts))
   for ours = (generate-shaping-golden--fontsloth
               path text
               (plist-get case :feature-tags))
   collect (list :label label
                 :font name
                 :text (plist-get case :text)
                 :feature-tags (plist-get case :feature-tags)
                 :hb-direction (plist-get case :hb-direction)
                 :hb-features (plist-get case :hb-features)
                 :rtl rtl
                 :status (if (equal
                              (generate-shaping-golden--normalize hb nil)
                              (generate-shaping-golden--normalize ours rtl))
                             :pass :expected-fail)
                 :hb-glyph-ids (mapcar #'car hb)
                 :hb-clusters (mapcar #'cdr hb))))

(defun generate-shaping-golden--write ()
  "Write test/data/shaping-golden.el."
  (make-directory "test/data" t)
  (with-temp-file "test/data/shaping-golden.el"
    (insert ";;; shaping-golden.el --- Generated hb-shape goldens -*- lexical-binding: t -*-\n\n")
    (insert ";;; Generated by scripts/generate-shaping-golden.el.  Do not edit by hand.\n")
    (insert ";;; Each case records hb-shape's glyph ids and clusters.  :pass cases must\n")
    (insert ";;; match fontsloth; :expected-fail cases must currently differ.\n\n")
    (let ((print-escape-multibyte t))
      (insert "(defconst fontsloth-shape-hb-test--goldens\n  '")
      (prin1 (generate-shaping-golden--entries) (current-buffer))
      (insert ")\n\n(provide 'shaping-golden)\n"))))

(generate-shaping-golden--write)

(provide 'generate-shaping-golden)
;;; generate-shaping-golden.el ends here
