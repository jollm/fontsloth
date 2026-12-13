;;; fontsloth-shape.el --- Basic OpenType shaping -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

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

;;; Commentary:

;; An OpenType shaper.  It applies GSUB single, multiple, alternate,
;; ligature, contextual, chain-contextual, and reverse-chain lookups, then
;; GPOS single, pair, cursive, mark, and contextual lookups.  Script
;; itemization, Arabic joining, Indic and USE feature stages and
;; reordering, Arabic mark reordering, ligature ids and components, and
;; mark attachment are all handled here.

;;; Code:

(require 'cl-lib)
(require 'ucs-normalize)

(require 'fontsloth)
(require 'fontsloth-otf-typo)
(require 'fontsloth-shape-tables)

(cl-defstruct (fontsloth-shape-glyph
               (:constructor fontsloth-shape-glyph-create)
               (:copier nil))
  "One shaped glyph."
  (glyph-id 0 :type 'fixed)
  (cluster 0 :type 'fixed
           :documentation "Logical index of the first source character.")
  (source 0 :type 'fixed
          :documentation "Index of the source character this glyph came from.")
  (form nil :type 'string
        :documentation "Indic feature that shaped this glyph, e.g. \"pref\".")
  (inserted? nil :type 'boolean
             :documentation "Non-nil for a glyph the shaper inserted, e.g. a dotted circle.")
  (ligature? nil :type 'boolean)
  (joining nil :type 'symbol
           :documentation "Arabic joining form this glyph came from.")
  (x-offset 0 :type 'number
            :documentation "GPOS mark attachment x offset, in font units.")
  (y-offset 0 :type 'number
            :documentation "GPOS mark attachment y offset, in font units.")
  (components nil :type 'vector
              :documentation "Source cluster of each ligature component.")
  (ligature-id 0 :type 'integer
               :documentation "Ligature provenance id, 0 when unattached.
Ligatures and the marks that were ligated into them share an id, the way
HarfBuzz's lig_id does.  GPOS uses it to pick a ligature component.")
  (ligature-components 0 :type 'integer
                       :documentation "Component count when a ligature base.
Zero for an ordinary glyph and for a mark, whose component is below.")
  (ligature-component 0 :type 'integer
                       :documentation "1-based component this mark belongs to.
Zero for a ligature base and for an ordinary glyph.")
  (multiplied? nil :type 'boolean
               :documentation "Non-nil when a multiple substitution expanded the glyph.
HarfBuzz's MULTIPLIED glyph property.  GPOS attaches a mark to the first
piece of such a sequence, not to a later one.")
  (x-advance 0 :type 'number
             :documentation "GPOS pair kerning adjustment, in font units."))

(defvar fontsloth-shape--ligature-id-counter 0
  "Next ligature id to hand out while shaping one run.
`fontsloth-shape-glyphs' binds this to zero.  Ids only need to be unique
within a run: their job is to tell whether two glyphs came from the same
ligation, not to identify a ligature across runs.")

(defun fontsloth-shape--next-ligature-id ()
  "Return a fresh ligature id for the run being shaped."
  (setq fontsloth-shape--ligature-id-counter
        (1+ fontsloth-shape--ligature-id-counter)))

(defun fontsloth-shape--glyph-lig-comp (glyph)
  "Return GLYPH's 1-based ligature component, or 0.
A ligature base itself has no component, matching HarfBuzz's lig_comp."
  (if (> (fontsloth-shape-glyph-ligature-components glyph) 0)
      0
    (fontsloth-shape-glyph-ligature-component glyph)))

(defun fontsloth-shape--glyph-lig-num-comps (glyph)
  "Return the number of components GLYPH stands for.
One unless GLYPH is a ligature base, matching HarfBuzz's lig_num_comps."
  (let ((components (fontsloth-shape-glyph-ligature-components glyph)))
    (if (> components 0) components 1)))

(defun fontsloth-shape--glyph-lig-num-comps-in-ligation (glyph)
  "Return the components GLYPH contributes when it joins a ligature.
A glyph expanded by a multiple substitution contributes one component
for its first piece and none for the later pieces, so those pieces belong
to the first piece's component.  HarfBuzz's
`_hb_glyph_info_get_lig_num_comps_in_ligation'."
  (if (and (fontsloth-shape-glyph-multiplied? glyph)
           (> (fontsloth-shape--glyph-lig-comp glyph) 0))
      0
    (fontsloth-shape--glyph-lig-num-comps glyph)))

(defun fontsloth-shape--glyph-ligature-component-index (ligature mark)
  "Return the 0-based component of LIGATURE that MARK attaches to.
HarfBuzz picks the mark's own component when the mark shares the
ligature's id.  Otherwise it falls back to the last component."
  (let ((lig-id (fontsloth-shape-glyph-ligature-id ligature))
        (mark-id (fontsloth-shape-glyph-ligature-id mark))
        (mark-comp (fontsloth-shape--glyph-lig-comp mark))
        (count (fontsloth-shape--glyph-lig-num-comps ligature)))
    (if (and (> lig-id 0) (= lig-id mark-id) (> mark-comp 0))
        (1- (min count mark-comp))
      (1- count))))

(defconst fontsloth-shape-default-feature-tags '("ccmp" "calt" "liga" "rlig")
  "GSUB feature tags enabled when no override is given.")

(defconst fontsloth-shape-arabic-feature-tags
  '("ccmp" "locl" "isol" "fina" "medi" "init" "rlig" "calt" "liga")
  "GSUB feature tags enabled by default for Arabic script.")

(defconst fontsloth-shape-indic-scripts
  '("deva" "dev2" "beng" "bng2" "guru" "gur2" "gujr" "gjr2"
    "orya" "ory2" "taml" "tml2" "telu" "tel2" "knda" "knd2" "mlym" "mlm2"
    "sinh")
  "OpenType script tags shaped with the Indic feature stages.
Fonts may register either the classic tag (\"deva\") or the Indic2 tag
\\(\"dev2\").  HarfBuzz prefers the Indic2 entry when the font has one.")

(defconst fontsloth-shape-indic-feature-stages
  '(("locl" "ccmp" "calt" "liga" "rlig")
    ("nukt" "akhn")
    ("rphf" "rkrf" "pref" "blwf" "abvf" "half" "pstf" "vatu" "cjct")
    ("init" "pres" "abvs" "blws" "psts" "haln"))
  "GSUB feature tags for Indic scripts, grouped by application stage.
HarfBuzz pauses between these groups: first the localisation and
composition set, then the features that build conjuncts, half forms and
below-base forms, and last the per-syllable presentation set that runs
after reordering.  The stage boundaries matter because a later feature
must not be applied by an earlier lookup's index.  Gating uses the
syllable analysis in `fontsloth-shape--indic-syllables' to decide which
glyphs each feature applies to.")

(defconst fontsloth-shape-use-scripts
  '("khmr" "mymr" "adlm"
    "tibt" "java" "bali" "batk" "bugi" "lepc" "saur" "talu" "gran"
    "soyo" "zanb" "cakm" "tavt" "sylo" "tale" "newa")
  "OpenType script tags shaped with the Universal Shaping Engine stages.
HarfBuzz routes these scripts through its USE shaper, whose syllable
model and feature order differ from the Indic one.  A script belongs
here once its cases are validated against HarfBuzz, because the staged
path changes its output.  A script whose letters join belongs in
`fontsloth-shape-joining-scripts' as well, so `init', `medi', `fina', and
`isol' are gated per glyph the way HarfBuzz's USE shaper gates them.")

(defconst fontsloth-shape-joining-scripts
  '("arab" "adlm")
  "Script tags whose letters join cursively.
HarfBuzz runs its Arabic joining analysis for these, including inside a
USE run, so `init', `medi', `fina', and `isol' apply per joining form
rather than to every glyph.")

(defconst fontsloth-shape-use-feature-stages
  '(("locl" "ccmp" "nukt" "akhn")
    ("rphf")
    ("pref")
    ("rkrf" "abvf" "blwf" "half" "pstf" "vatu" "cjct")
    ("isol" "init" "medi" "fina")
    ("abvs" "blws" "haln" "pres" "psts"
     "rlig" "calt" "clig" "liga" "rclt"))
  "GSUB feature tags for USE scripts, grouped by the pauses HarfBuzz takes.
HarfBuzz's USE shaper applies these groups in order, with a pause between
each: glyph pre-processing, the reordering features (`rphf' then `pref',
separately, each followed by a pause), the orthographic group that builds
conjuncts and subjoined forms, the topographical features that depend on
the syllable's joining form, and finally the presentation features
together with the generic ligature and contextual set.

Within a group the order is by lookup index, not by the order here:
HarfBuzz collects a stage's lookups from every feature in it and sorts
them (`lookups.qsort' in hb-ot-map.cc), so a shared lookup runs once at
its index position.

This group applies to the whole run, gated per glyph by the joining
form when the script joins (`fontsloth-shape-joining-scripts').  That is
what HarfBuzz does for a joining USE script: its USE shaper builds an
Arabic plan and returns early from `setup_topographical_masks'
\\(hb-ot-shaper-use.cc).  A non-joining USE script whose font registers
these features would need those per-syllable masks instead.")

(defconst fontsloth-shape-use-feature-tags
  (delete-dups (apply #'append fontsloth-shape-use-feature-stages))
  "GSUB feature tags enabled by default for USE scripts.
The application order comes from `fontsloth-shape-use-feature-stages'.")

(defconst fontsloth-shape--use-decompositions
  '((#x17BE #x17C1) (#x17BF #x17C1) (#x17C0 #x17C1)
    (#x17C4 #x17C1) (#x17C5 #x17C1))
  "Two-part USE vowel signs and the pre-base part they split into.
Khmer stores these as one code point, but the USE shaper splits off a
pre-base E-part so it can lead the syllable.  The sign itself stays as the
right part and the `psts' feature fuses it with the base.")

(defconst fontsloth-shape--use-reordering-consonants
  '(("khmr" . (#x179A)))
  "Letters that lead their syllable after a stacker.
A USE syllable whose stacker (coeng, virama) is followed by one of these
letters is reordered before any substitution runs, so the `pref' feature
fuses the pair into the pre-base form in place.  Khmer COENG + RA is the
case this covers.")

(defconst fontsloth-shape-indic2-script-tags
  '(("deva" . "dev2") ("beng" . "bng2") ("guru" . "gur2") ("gujr" . "gjr2")
    ("orya" . "ory2") ("taml" . "tml2") ("telu" . "tel2")
    ("knda" . "knd2") ("mlym" . "mlm2") ("mymr" . "mym2"))
  "Classic Indic script tags mapped to their Indic2 equivalents.")

(defun fontsloth-shape--layout-script-tag (table script data)
  "Return the tag SCRIPT should be looked up under in DATA's TABLE.
Indic fonts may register the Indic2 tags instead of, or next to, the
classic ones, and the two entries can carry different feature sets.
HarfBuzz prefers the Indic2 entry when the font has one."
  (if-let* ((v2 (cdr (assoc script fontsloth-shape-indic2-script-tags)))
            (lang-sys (fontsloth-otf-typo-get-lang-sys-table
                       table v2 nil data)))
      v2
    script))

(defconst fontsloth-shape-indic-feature-tags
  (delete-dups (apply #'append fontsloth-shape-indic-feature-stages))
  "GSUB feature tags enabled by default for Indic scripts.
The application order comes from `fontsloth-shape-indic-feature-stages'.")

(defun fontsloth-shape-default-feature-tags-for-script (script)
  "Return the default GSUB feature tags for SCRIPT."
  (let ((spec (fontsloth-shape--complex-shaper script)))
    (cond (spec (symbol-value (plist-get spec :feature-tags)))
          ((equal script "arab") fontsloth-shape-arabic-feature-tags)
          (t fontsloth-shape-default-feature-tags))))

(defvar fontsloth-shape--nested-depth 0
  "Current nesting depth of contextual substitution application.")

(defconst fontsloth-shape-indic-form-features
  '("rphf" "rkrf" "pref" "blwf" "abvf" "half" "pstf" "vatu" "cjct" "akhn")
  "Indic features whose substitutions define a glyph's form.
A glyph shaped by one of these keeps the tag, so reordering can tell a
reph (\"rphf\") from a pre-base reordering consonant (\"pref\").")

(defvar fontsloth-shape--current-form nil
  "Form feature of the lookup being applied, or nil.")

(defconst fontsloth-shape--dotted-circle ?\u25CC
  "Character HarfBuzz inserts for a syllable that has no base.")

(defvar fontsloth-shape--gdef nil
  "GDEF tables for the font being shaped, or nil.")

(defun fontsloth-shape--gdef-tables (data)
  "Return DATA's GDEF tables as an alist, or nil."
  (when (fontsloth-otf--get-table-value 'major-version "GDEF" data)
    (list (cons 'glyph-class-def
                (fontsloth-otf--get-table-value
                 'glyph-class-def "GDEF" data))
          (cons 'mark-attach-class-def
                (fontsloth-otf--get-table-value
                 'mark-attach-class-def "GDEF" data))
          (cons 'mark-glyph-sets-def
                (fontsloth-otf--get-table-value
                 'mark-glyph-sets-def "GDEF" data))
          (cons 'item-var-store
                (fontsloth-otf--get-table-value
                 'item-var-store "GDEF" data)))))

(defun fontsloth-shape--glyph-class (glyph-id)
  "Return GLYPH-ID's GDEF glyph class, or 0."
  (let ((class-def (alist-get 'glyph-class-def fontsloth-shape--gdef)))
    (if class-def
        (fontsloth-otf-typo-gpos-get-glyph-class class-def glyph-id)
      0)))

(defun fontsloth-shape--mark-attach-class (glyph-id)
  "Return GLYPH-ID's GDEF mark attachment class, or 0."
  (let ((class-def (alist-get 'mark-attach-class-def fontsloth-shape--gdef)))
    (if class-def
        (fontsloth-otf-typo-gpos-get-glyph-class class-def glyph-id)
      0)))

(defun fontsloth-shape--mark-set-member-p (set-index glyph-id)
  "Return non-nil when GLYPH-ID belongs to mark glyph set SET-INDEX."
  (when (integerp set-index)
    (let* ((sets (alist-get 'mark-glyph-sets-def fontsloth-shape--gdef))
           (coverages (alist-get 'coverages sets)))
      (when (and coverages (< set-index (length coverages)))
        (fontsloth-shape--coverage-index (aref coverages set-index)
                                         glyph-id)))))

(defun fontsloth-shape--mark-allowed-p (glyph-id lookup)
  "Return non-nil when LOOKUP's flags allow substituting mark GLYPH-ID."
  (let ((flag (alist-get 'flag lookup)))
    (cond
     ((alist-get 'use-mark-filtering-set flag)
      (fontsloth-shape--mark-set-member-p
       (alist-get 'mark-filtering-set lookup) glyph-id))
     ((> (or (alist-get 'mark-attachment-type flag) 0) 0)
      (= (fontsloth-shape--mark-attach-class glyph-id)
         (alist-get 'mark-attachment-type flag)))
     (t t))))

(defun fontsloth-shape--ignored-p (glyph lookup)
  "Return non-nil when LOOKUP's flags ignore GLYPH."
  (and glyph lookup
       (let ((flag (alist-get 'flag lookup))
             (class (fontsloth-shape--glyph-class
                     (fontsloth-shape-glyph-glyph-id glyph))))
         (pcase class
           (1 (and (alist-get 'ignore-base-glyphs flag) t))
           (2 (and (alist-get 'ignore-ligatures flag) t))
           (3 (or (and (alist-get 'ignore-marks flag) t)
                  (not (fontsloth-shape--mark-allowed-p
                        (fontsloth-shape-glyph-glyph-id glyph) lookup))))
           (_ nil)))))

(defun fontsloth-shape--lookup-skip (lookup)
  "Return a predicate that is non-nil for glyphs LOOKUP's flags ignore."
  (lambda (glyph) (fontsloth-shape--ignored-p glyph lookup)))

(defun fontsloth-shape--feature-joining-form (lookup)
  "Return the joining form LOOKUP's feature applies to, or nil."
  (pcase (alist-get 'feature-tag lookup)
    ("init" :initial)
    ("medi" :medial)
    ("fina" :final)
    ("isol" :isolated)
    (_ nil)))

(defvar fontsloth-shape--joining-forms? t
  "Non-nil when the run is shaped with Arabic joining forms.
`init', `medi', `fina', and `isol' gate glyphs by joining form in Arabic
runs, but `init' is also the Indic word-initial feature, so the gate is
off for other scripts.")

(defun fontsloth-shape--joining-ignored-p (glyph lookup)
  "Return non-nil when GLYPH's joining form excludes LOOKUP's feature."
  (when fontsloth-shape--joining-forms?
    (let ((form (fontsloth-shape--feature-joining-form lookup)))
      (and form (not (eq form (fontsloth-shape-glyph-joining glyph)))))))

(defun fontsloth-shape--next-position (glyphs position skip)
  "Return the first position at or after POSITION in GLYPHS that SKIP allows."
  (while (and (< position (length glyphs))
              (funcall skip (nth position glyphs)))
    (setq position (1+ position)))
  position)

(defun fontsloth-shape--previous-position (glyphs position skip)
  "Return the first position at or before POSITION in GLYPHS that SKIP allows."
  (while (and (>= position 0)
              (funcall skip (nth position glyphs)))
    (setq position (1- position)))
  position)

(defun fontsloth-shape--feature-value-enabled-p (value)
  "Return VALUE's feature number, or nil when VALUE disables the tag.
VALUE is the cdr of a FEATURE-TAGS entry: t means 1, a positive integer
is used as given, and nil or 0 disables the tag."
  (cond ((eq value t) 1)
        ((and (integerp value) (> value 0)) value)
        (t nil)))

(defun fontsloth-shape-feature-value (tag feature-tags &optional defaults)
  "Return TAG's enabled feature value from FEATURE-TAGS, or nil.
A value of t means 1, a positive integer is used as given, and nil or
0 disables the tag.  Tags without an entry take value 1 when listed in
DEFAULTS, which defaults to `fontsloth-shape-default-feature-tags'."
  (let ((entry (assoc tag feature-tags))
        (defaults (or defaults fontsloth-shape-default-feature-tags)))
    (if entry
        (fontsloth-shape--feature-value-enabled-p (cdr entry))
      (and (member tag defaults) 1))))

(defun fontsloth-shape--enabled-tags (defaults feature-tags)
  "Return the tags enabled by FEATURE-TAGS on top of DEFAULTS.
FEATURE-TAGS is the (TAG . VALUE) alist accepted by
`fontsloth-shape-glyphs'.  An entry with a positive value adds its tag
to DEFAULTS and one with nil or 0 removes it.  Tags without an entry
keep their default membership, so a nil FEATURE-TAGS returns DEFAULTS
unchanged."
  (let ((tags (copy-sequence defaults)))
    (dolist (entry feature-tags tags)
      (let ((tag (car entry)))
        (if (fontsloth-shape--feature-value-enabled-p (cdr entry))
            (cl-pushnew tag tags :test #'equal)
          (setq tags (delete tag tags)))))))

(defun fontsloth-shape-feature-enabled-p (tag feature-tags)
  "Return non-nil when TAG is enabled by FEATURE-TAGS.
FEATURE-TAGS is an alist of (TAG . VALUE) overrides.  Tags without an
entry fall back to `fontsloth-shape-default-feature-tags'."
  (and (fontsloth-shape-feature-value tag feature-tags) t))

(defun fontsloth-shape--lookups (data script lang feature-tags
                                      &optional feature-subset)
  "Return GSUB lookups enabled by FEATURE-TAGS for SCRIPT and LANG.
DATA is a font or load result.  Lookups are returned in lookup-index
order, which is the GSUB application order.  Each lookup carries the
`feature-value' that enabled it, so alternate substitutions can select
an alternate by feature value.  FEATURE-SUBSET, when non-nil, restricts
collection to those feature tags."
  ;; The default tags come from the script the caller named, not from the
  ;; layout tag the font registers: a USE script maps to its Indic2-style
  ;; tag (mymr to mym2), which is not in `fontsloth-shape-use-scripts'.
  (let ((defaults (fontsloth-shape-default-feature-tags-for-script script))
        (script (fontsloth-shape--layout-script-tag "GSUB" script data)))
    (when-let* ((lang-sys (fontsloth-otf-typo-gsub-get-lang-sys-table
                           script lang data))
                (feature-indices (alist-get 'feature-indices lang-sys))
                (feature-list (fontsloth-otf--get-table-value
                               'feature-list "GSUB" data))
                (features (alist-get 'features feature-list))
                (lookups (alist-get 'lookups
                                    (fontsloth-otf--get-table-value
                                     'lookup-list "GSUB" data))))
      (let (entries)
        (cl-loop for feature-index in (append feature-indices nil)
                 for feature = (and (< feature-index (length features))
                                    (aref features feature-index))
                 for tag = (and feature (alist-get 'tag feature))
                 for value = (and tag
                                  (or (null feature-subset)
                                      (member tag feature-subset))
                                  (fontsloth-shape-feature-value
                                   tag feature-tags defaults))
                 when value
                 do (dolist (lookup-index
                             (append (alist-get 'lookup-indices feature) nil))
                      (unless (assq lookup-index entries)
                        (push (list lookup-index value tag) entries))))
        (cl-loop for (lookup-index value tag)
                 in (sort entries (lambda (a b) (< (car a) (car b))))
                 for lookup = (and (< lookup-index (length lookups))
                                   (aref lookups lookup-index))
                 when lookup collect (append (list (cons 'feature-value value)
                                                   (cons 'feature-tag tag))
                                             lookup))))))

(defconst fontsloth-shape-complex-shapers
  '((:family indic
     :scripts fontsloth-shape-indic-scripts
     :stages fontsloth-shape-indic-feature-stages
     :feature-tags fontsloth-shape-indic-feature-tags
     :gated t
     :steps ((2 fontsloth-shape--reorder-left-matras)
             (2 fontsloth-shape--reorder-pref)
             (3 fontsloth-shape--merge-indic-mark-clusters)
             (3 fontsloth-shape--reorder-reph)))
    (:family use
     :scripts fontsloth-shape-use-scripts
     :stages fontsloth-shape-use-feature-stages
     :feature-tags fontsloth-shape-use-feature-tags
     :gated nil
     :steps ((3 fontsloth-shape--reorder-use-rephas)
             (3 fontsloth-shape--reorder-use)
             (5 fontsloth-shape--merge-indic-mark-clusters))))
  "Complex shapers as data, one entry per family of scripts.
Each entry names the scripts it shapes, the symbol whose value is its
feature-stage list, the symbol whose value is its default feature tags,
whether its stages are position-gated (see
`fontsloth-shape-indic-feature-positions'), and the reordering steps to
run at stage boundaries.  A step is (STAGE-INDEX FUNCTION): FUNCTION
runs after that stage with the arguments (GLYPHS TEXT SYLLABLE-OF
SCRIPT), which keeps each script family's rules in its own functions
while one driver walks the stages.

The stage boundaries are the pauses HarfBuzz takes.  Indic reorders
pre-base matras and `pref' forms between the conjunct and presentation
groups and moves a reph at the end.  USE reorders the whole syllable
\\(`reorder_use') after the orthographic unit group.")

(defun fontsloth-shape--complex-shaper (script)
  "Return the `fontsloth-shape-complex-shapers' entry for SCRIPT, or nil."
  (cl-find-if (lambda (spec)
                (member script (symbol-value (plist-get spec :scripts))))
              fontsloth-shape-complex-shapers))

(defun fontsloth-shape--lookup-stages (data script lang feature-tags)
  "Return GSUB lookups for SCRIPT and LANG as application stages.
DATA is the font or parser data and FEATURE-TAGS the tag overrides.
Each stage is a list of lookups in lookup-index order, and the stages
must be applied in sequence.  A complex script returns one stage per
feature group of its `fontsloth-shape-complex-shapers' entry, including
empty ones, so the reordering steps know which group they sit between.
Every other script returns one stage holding all the enabled features."
  (if-let* ((spec (fontsloth-shape--complex-shaper script))
            (stages (symbol-value (plist-get spec :stages))))
      (mapcar (lambda (tags)
                (fontsloth-shape--lookups data script lang feature-tags tags))
              stages)
    (list (fontsloth-shape--lookups data script lang feature-tags))))

(defun fontsloth-shape-apply-lookup-stages (glyphs stages &optional lookup-list)
  "Apply GSUB lookup STAGES to GLYPHS in order.
LOOKUP-LIST resolves the substitution records of contextual lookups."
  (let ((result glyphs))
    (dolist (stage stages result)
      (setq result (fontsloth-shape-apply-lookups result stage lookup-list)))))

(defun fontsloth-shape--coverage-index (coverage glyph-id)
  "Return COVERAGE's index for GLYPH-ID, or nil."
  (fontsloth-otf-typo-gpos-get-coverage-index coverage glyph-id))

(defun fontsloth-shape--glyph-id-at (glyphs index)
  "Return the glyph id of GLYPHS at INDEX, or nil."
  (when (and (>= index 0) (< index (length glyphs)))
    (fontsloth-shape-glyph-glyph-id (nth index glyphs))))

(defun fontsloth-shape--single-substitute (glyph-id subtables)
  "Return the substitute glyph id for GLYPH-ID from SUBTABLES, or nil."
  (cl-loop for subtable across subtables
           for coverage-index =
           (fontsloth-shape--coverage-index (alist-get 'coverage subtable)
                                            glyph-id)
           when coverage-index
           return (pcase (alist-get 'format subtable)
                    (1 (+ glyph-id (alist-get 'delta-glyph-id subtable)))
                    (2 (when-let* ((substitutes
                                    (alist-get 'substitute-glyph-ids subtable))
                                   ((< coverage-index (length substitutes))))
                         (aref substitutes coverage-index)))
                    (_ nil))))

(defun fontsloth-shape--multiple-substitute (glyph-id subtables)
  "Return substitute glyph ids for GLYPH-ID from SUBTABLES, or nil.
The result is a vector; an empty vector means the glyph is deleted."
  (cl-loop for subtable across subtables
           for coverage-index =
           (fontsloth-shape--coverage-index (alist-get 'coverage subtable)
                                            glyph-id)
           when coverage-index
           return (let ((sequences (alist-get 'sequences subtable)))
                    (when (< coverage-index (length sequences))
                      (alist-get 'substitute-glyph-ids
                                 (aref sequences coverage-index))))))

(defun fontsloth-shape--alternate-substitute (glyph-id subtables index)
  "Return SUBTABLES' INDEX-th alternate glyph id for GLYPH-ID, or nil."
  (cl-loop for subtable across subtables
           for coverage-index =
           (fontsloth-shape--coverage-index (alist-get 'coverage subtable)
                                            glyph-id)
           when coverage-index
           return (let ((sets (alist-get 'alternate-sets subtable)))
                    (when (< coverage-index (length sets))
                      (let ((alternates (alist-get 'alternate-glyph-ids
                                                   (aref sets coverage-index))))
                        (and (and (>= index 0)
                                  (< index (length alternates)))
                             (aref alternates index)))))))

(defun fontsloth-shape--copy-glyph-with-id (glyph glyph-id)
  "Return GLYPH with its glyph id replaced by GLYPH-ID."
  (fontsloth-shape-glyph-create
   :glyph-id glyph-id
   :cluster (fontsloth-shape-glyph-cluster glyph)
   :source (fontsloth-shape-glyph-source glyph)
   :form (or fontsloth-shape--current-form
             (fontsloth-shape-glyph-form glyph))
   :ligature? (fontsloth-shape-glyph-ligature? glyph)
   :ligature-id (fontsloth-shape-glyph-ligature-id glyph)
   :ligature-components (fontsloth-shape-glyph-ligature-components glyph)
   :ligature-component (fontsloth-shape-glyph-ligature-component glyph)
   :multiplied? (fontsloth-shape-glyph-multiplied? glyph)
   :joining (fontsloth-shape-glyph-joining glyph)
   :x-offset (fontsloth-shape-glyph-x-offset glyph)
   :y-offset (fontsloth-shape-glyph-y-offset glyph)
   :components (fontsloth-shape-glyph-components glyph)
   :x-advance (fontsloth-shape-glyph-x-advance glyph)))

(defun fontsloth-shape--apply-single-substitute (glyph substitute)
  "Return GLYPH with its glyph id replaced by SUBSTITUTE."
  (fontsloth-shape-glyph-create
   :glyph-id substitute
   :cluster (fontsloth-shape-glyph-cluster glyph)
   :source (fontsloth-shape-glyph-source glyph)
   :form (or fontsloth-shape--current-form
             (fontsloth-shape-glyph-form glyph))
   :ligature? (fontsloth-shape-glyph-ligature? glyph)
   :ligature-id (fontsloth-shape-glyph-ligature-id glyph)
   :ligature-components (fontsloth-shape-glyph-ligature-components glyph)
   :ligature-component (fontsloth-shape-glyph-ligature-component glyph)
   :multiplied? (fontsloth-shape-glyph-multiplied? glyph)
   :joining (fontsloth-shape-glyph-joining glyph)
   :x-offset (fontsloth-shape-glyph-x-offset glyph)
   :y-offset (fontsloth-shape-glyph-y-offset glyph)
   :components (fontsloth-shape-glyph-components glyph)
   :x-advance (fontsloth-shape-glyph-x-advance glyph)))

(defun fontsloth-shape--multiplied-glyph (glyph substitute component)
  "Return GLYPH's SUBSTITUTE as output COMPONENT of a multiple substitution.
COMPONENT is 0-based.  The result carries HarfBuzz's MULTIPLIED flag.
When GLYPH has no ligature id its outputs become components 0, 1, 2, ...
of a fresh sequence with no ligature id.  When it already belongs to a
ligature its ligature properties are left alone.  Glyph classes stay
derived from the substituted glyph id, so an expanded ligature's outputs
are not forced to base class the way HarfBuzz's glyph properties are."
  (let ((output (fontsloth-shape--copy-glyph-with-id glyph substitute)))
    (setf (fontsloth-shape-glyph-multiplied? output) t)
    (when (zerop (fontsloth-shape-glyph-ligature-id glyph))
      (setf (fontsloth-shape-glyph-ligature-id output) 0
            (fontsloth-shape-glyph-ligature-components output) 0
            (fontsloth-shape-glyph-ligature-component output) component))
    output))

(defun fontsloth-shape--glyph-with-position (glyph &rest overrides)
  "Return GLYPH with positional fields in OVERRIDES replaced.
OVERRIDES is a plist of :x-offset, :y-offset, and :x-advance.  A value
of zero replaces the field.  A missing key keeps GLYPH's own value."
  (fontsloth-shape-glyph-create
   :glyph-id (fontsloth-shape-glyph-glyph-id glyph)
   :cluster (fontsloth-shape-glyph-cluster glyph)
   :source (fontsloth-shape-glyph-source glyph)
   :form (fontsloth-shape-glyph-form glyph)
   :inserted? (fontsloth-shape-glyph-inserted? glyph)
   :ligature? (fontsloth-shape-glyph-ligature? glyph)
   :ligature-id (fontsloth-shape-glyph-ligature-id glyph)
   :ligature-components (fontsloth-shape-glyph-ligature-components glyph)
   :ligature-component (fontsloth-shape-glyph-ligature-component glyph)
   :multiplied? (fontsloth-shape-glyph-multiplied? glyph)
   :joining (fontsloth-shape-glyph-joining glyph)
   :components (fontsloth-shape-glyph-components glyph)
   :x-offset (if (plist-member overrides :x-offset)
                 (plist-get overrides :x-offset)
               (fontsloth-shape-glyph-x-offset glyph))
   :y-offset (if (plist-member overrides :y-offset)
                 (plist-get overrides :y-offset)
               (fontsloth-shape-glyph-y-offset glyph))
   :x-advance (if (plist-member overrides :x-advance)
                  (plist-get overrides :x-advance)
                (fontsloth-shape-glyph-x-advance glyph))))

(defun fontsloth-shape--apply-value-record (glyph value)
  "Return GLYPH with VALUE's placement and advance adjustments added.
VALUE is a parsed GPOS value record, or nil.  Y advances are ignored
because shaped runs are horizontal."
  (if (null value)
      glyph
    (fontsloth-shape--glyph-with-position
     glyph
     :x-offset (+ (fontsloth-shape-glyph-x-offset glyph)
                  (fontsloth-shape--value-field
                   value 'x-placement 'x-placement-device))
     :y-offset (+ (fontsloth-shape-glyph-y-offset glyph)
                  (fontsloth-shape--value-field
                   value 'y-placement 'y-placement-device))
     :x-advance (+ (fontsloth-shape-glyph-x-advance glyph)
                   (fontsloth-shape--value-field
                    value 'x-advance 'x-advance-device)))))

(defvar fontsloth-shape--variation-coords nil
  "Normalized variation coordinates for the run being shaped.
A vector in fvar axis order, or nil when the font has no dimensions.")

(defvar fontsloth-shape--device-ppem nil
  "Pixels per em for hinting device tables, or nil.
`fontsloth-shape-glyphs' binds this from its optional PPEM argument.  A
nil value leaves hinting device deltas out of the font-unit result.")

(defvar fontsloth-shape--units-per-em 1000
  "Units per em for the font being shaped, used to scale device deltas.")

(defun fontsloth-shape--device-delta (device)
  "Return DEVICE's delta in font units for the run being shaped, or nil.
A variation-index device reads the GDEF ItemVariationStore at the run's
coordinates.  A hinting device contributes only when the run has a
pixels-per-em, scaled from pixels into font units."
  (when device
    (if (= #x8000 (alist-get 'delta-format device))
        (when-let* ((store (alist-get 'item-var-store fontsloth-shape--gdef)))
          (fontsloth-otf-var-item-delta
           store
           (alist-get 'start-size device)
           (alist-get 'end-size device)
           fontsloth-shape--variation-coords))
      (when fontsloth-shape--device-ppem
        (when-let* ((pixels (fontsloth-otf-typo-device-pixel-delta
                             device fontsloth-shape--device-ppem)))
          (truncate (/ (* pixels fontsloth-shape--units-per-em)
                       fontsloth-shape--device-ppem)))))))

(defun fontsloth-shape--value-field (value key device-key)
  "Return VALUE's KEY coordinate plus its DEVICE-KEY device delta."
  (+ (or (alist-get key value) 0)
     (or (fontsloth-shape--device-delta (alist-get device-key value)) 0)))

(defun fontsloth-shape--anchor-x (anchor)
  "Return ANCHOR's x coordinate plus its x device delta."
  (+ (alist-get 'x-coord anchor)
     (or (fontsloth-shape--device-delta (alist-get 'x-device anchor)) 0)))

(defun fontsloth-shape--anchor-y (anchor)
  "Return ANCHOR's y coordinate plus its y device delta."
  (+ (alist-get 'y-coord anchor)
     (or (fontsloth-shape--device-delta (alist-get 'y-device anchor)) 0)))

(defun fontsloth-shape-apply-single-lookup (glyphs lookup)
  "Apply GSUB type-1 LOOKUP to GLYPHS and return the shaped glyph list."
  (if (or (null glyphs) (/= 1 (alist-get 'lookup-type lookup)))
      glyphs
    (let ((subtables (alist-get 'subtables lookup))
          (skip (fontsloth-shape--lookup-skip lookup))
          (result nil)
          (index -1))
      (dolist (glyph glyphs)
        (cl-incf index)
        (let ((substitute
               (and (fontsloth-shape--gated-p index)
                    (not (funcall skip glyph))
                    (not (fontsloth-shape--joining-ignored-p glyph lookup))
                    (fontsloth-shape--single-substitute
                     (fontsloth-shape-glyph-glyph-id glyph) subtables))))
          (push (if substitute
                    (fontsloth-shape--apply-single-substitute glyph substitute)
                  glyph)
                result)))
      (nreverse result))))

(defun fontsloth-shape-apply-multiple-lookup (glyphs lookup)
  "Apply GSUB type-2 LOOKUP to GLYPHS and return the shaped glyph list."
  (if (or (null glyphs) (/= 2 (alist-get 'lookup-type lookup)))
      glyphs
    (let ((subtables (alist-get 'subtables lookup))
          (skip (fontsloth-shape--lookup-skip lookup))
          (result nil)
          (index -1))
      (dolist (glyph glyphs)
        (cl-incf index)
        (let ((substitutes
               (and (fontsloth-shape--gated-p index)
                    (not (funcall skip glyph))
                    (not (fontsloth-shape--joining-ignored-p glyph lookup))
                    (fontsloth-shape--multiple-substitute
                     (fontsloth-shape-glyph-glyph-id glyph) subtables))))
          (if substitutes
              (if (= 1 (length substitutes))
                  ;; One output is an ordinary replacement, not a
                  ;; multiplied sequence.
                  (push (fontsloth-shape--copy-glyph-with-id
                         glyph (aref substitutes 0))
                        result)
                (cl-loop for substitute across substitutes
                         for component from 0
                         do (push (fontsloth-shape--multiplied-glyph
                                   glyph substitute component)
                                  result)))
            (push glyph result))))
      (nreverse result))))

(defun fontsloth-shape-apply-alternate-lookup (glyphs lookup)
  "Apply GSUB type-3 LOOKUP to GLYPHS and return the shaped glyph list.
The alternate is selected by the lookup's feature value: 1 picks the
first alternate, 2 the second, and so on.  A value outside the set
leaves the glyph unchanged."
  (if (or (null glyphs) (/= 3 (alist-get 'lookup-type lookup)))
      glyphs
    (let ((subtables (alist-get 'subtables lookup))
          (value (or (alist-get 'feature-value lookup) 1))
          (skip (fontsloth-shape--lookup-skip lookup))
          (result nil)
          (index -1))
      (dolist (glyph glyphs)
        (cl-incf index)
        (let ((substitute
               (and (fontsloth-shape--gated-p index)
                    (>= value 1)
                    (not (funcall skip glyph))
                    (not (fontsloth-shape--joining-ignored-p glyph lookup))
                    (fontsloth-shape--alternate-substitute
                     (fontsloth-shape-glyph-glyph-id glyph) subtables
                     (1- value)))))
          (push (if substitute
                    (fontsloth-shape--copy-glyph-with-id glyph substitute)
                  glyph)
                result)))
      (nreverse result))))

(defun fontsloth-shape--match-backtrack (glyphs index ids &optional skip)
  "Return non-nil when IDS match GLYPHS before INDEX, nearest first.
SKIP, when non-nil, is a predicate for ignored glyphs that are passed over."
  (let ((position (1- index)))
    (cl-loop for glyph-id across ids
             do (setq position
                      (if skip
                          (fontsloth-shape--previous-position
                           glyphs position skip)
                        position))
             always (eql glyph-id (fontsloth-shape--glyph-id-at
                                   glyphs position))
             do (setq position (1- position)))))

(defun fontsloth-shape--forward-end (glyphs index ids skip)
  "Return the position after IDS match GLYPHS from INDEX, or nil."
  (let ((position index))
    (cl-loop for glyph-id across ids
             do (setq position
                      (if skip
                          (fontsloth-shape--next-position glyphs position skip)
                        position))
             when (not (eql glyph-id (fontsloth-shape--glyph-id-at
                                      glyphs position)))
             return nil
             do (setq position (1+ position))
             finally return position)))

(defun fontsloth-shape--match-forward (glyphs index ids &optional skip)
  "Return non-nil when IDS match GLYPHS starting at INDEX."
  (and (fontsloth-shape--forward-end glyphs index ids skip) t))

(defun fontsloth-shape--class-at (class-def glyphs index)
  "Return the CLASS-DEF class of GLYPHS at INDEX, or nil."
  (when-let* ((glyph-id (fontsloth-shape--glyph-id-at glyphs index)))
    (fontsloth-otf-typo-gpos-get-glyph-class class-def glyph-id)))

(defun fontsloth-shape--match-class-backtrack (glyphs index classes class-def
                                                     &optional skip)
  "Return non-nil when CLASSES match GLYPHS before INDEX, nearest first."
  (let ((position (1- index)))
    (cl-loop for class across classes
             do (setq position
                      (if skip
                          (fontsloth-shape--previous-position
                           glyphs position skip)
                        position))
             always (eql class (fontsloth-shape--class-at
                                class-def glyphs position))
             do (setq position (1- position)))))

(defun fontsloth-shape--class-forward-end (glyphs index classes class-def skip)
  "Return the position after CLASSES match GLYPHS from INDEX, or nil."
  (let ((position index))
    (cl-loop for class across classes
             do (setq position
                      (if skip
                          (fontsloth-shape--next-position glyphs position skip)
                        position))
             when (not (eql class (fontsloth-shape--class-at
                                   class-def glyphs position)))
             return nil
             do (setq position (1+ position))
             finally return position)))

(defun fontsloth-shape--match-class-forward (glyphs index classes class-def
                                                   &optional skip)
  "Return non-nil when CLASSES match GLYPHS starting at INDEX."
  (and (fontsloth-shape--class-forward-end glyphs index classes class-def
                                           skip)
       t))

(defun fontsloth-shape--match-coverage-at (coverage glyphs index)
  "Return COVERAGE's index for GLYPHS at INDEX, or nil."
  (when-let* ((glyph-id (fontsloth-shape--glyph-id-at glyphs index)))
    (fontsloth-shape--coverage-index coverage glyph-id)))

(defun fontsloth-shape--match-coverage-backtrack (coverages glyphs index skip)
  "Return non-nil when COVERAGES match GLYPHS before INDEX, nearest first.
SKIP is the predicate for glyphs the lookup ignores."
  (let ((position (1- index)))
    (cl-loop for coverage across coverages
             do (setq position
                      (if skip
                          (fontsloth-shape--previous-position
                           glyphs position skip)
                        position))
             always (fontsloth-shape--match-coverage-at coverage glyphs position)
             do (setq position (1- position)))))

(defun fontsloth-shape--coverage-forward-end (coverages glyphs index skip)
  "Return the position after COVERAGES match GLYPHS from INDEX, or nil.
SKIP is the predicate for glyphs the lookup ignores."
  (let ((position index))
    (cl-loop for coverage across coverages
             do (setq position
                      (if skip
                          (fontsloth-shape--next-position glyphs position skip)
                        position))
             when (not (fontsloth-shape--match-coverage-at
                        coverage glyphs position))
             return nil
             do (setq position (1+ position))
             finally return position)))

(defun fontsloth-shape--match-coverage-forward (coverages glyphs index skip)
  "Return non-nil when COVERAGES match GLYPHS starting at INDEX.
SKIP is the predicate for glyphs the lookup ignores."
  (and (fontsloth-shape--coverage-forward-end coverages glyphs index skip) t))

(defun fontsloth-shape--match-chain-rule (glyphs index rule &optional skip)
  "Return RULE when it matches GLYPHS at INDEX, or nil."
  (let ((backtrack (alist-get 'backtrack-sequence rule))
        (input (alist-get 'input-sequence rule))
        (lookahead (alist-get 'lookahead-sequence rule))
        input-end)
    (when (and (fontsloth-shape--match-backtrack glyphs index backtrack skip)
               (setq input-end
                     (fontsloth-shape--forward-end glyphs (1+ index)
                                                   input skip))
               (fontsloth-shape--match-forward glyphs input-end lookahead skip))
      rule)))

(defun fontsloth-shape--match-chain-class-rule (glyphs index rule subtable
                                                      &optional skip)
  "Return RULE when it matches GLYPHS at INDEX, comparing classes."
  (let ((backtrack (alist-get 'backtrack-sequence rule))
        (input (alist-get 'input-sequence rule))
        (lookahead (alist-get 'lookahead-sequence rule))
        input-end)
    (when (and (fontsloth-shape--match-class-backtrack
                glyphs index backtrack
                (alist-get 'backtrack-class-def subtable) skip)
               (setq input-end
                     (fontsloth-shape--class-forward-end
                      glyphs (1+ index) input
                      (alist-get 'input-class-def subtable) skip))
               (fontsloth-shape--match-class-forward
                glyphs input-end lookahead
                (alist-get 'lookahead-class-def subtable) skip))
      rule)))

(defun fontsloth-shape--match-chain-format1 (glyphs index subtable &optional skip)
  "Return the matching format-1 chain rule for SUBTABLE at INDEX in GLYPHS.
SKIP is the predicate for glyphs the lookup ignores.  Return nil when
nothing matches."
  (when-let* ((coverage-index
               (fontsloth-shape--match-coverage-at
                (alist-get 'coverage subtable) glyphs index))
              (sets (alist-get 'chain-sub-rule-sets subtable))
              ((< coverage-index (length sets))))
    (cl-loop for rule across (alist-get 'rules (aref sets coverage-index))
             when (fontsloth-shape--match-chain-rule glyphs index rule skip)
             return rule)))

(defun fontsloth-shape--match-chain-format2 (glyphs index subtable &optional skip)
  "Return the matching format-2 chain class rule for SUBTABLE at INDEX in GLYPHS.
SKIP is the predicate for glyphs the lookup ignores.  Coverage selects
whether the first glyph can start the input, but the ChainSubClassSet is
indexed by that glyph's input class value, not by its coverage index."
  (when (fontsloth-shape--match-coverage-at
         (alist-get 'coverage subtable) glyphs index)
    (let* ((class (fontsloth-shape--class-at
                   (alist-get 'input-class-def subtable) glyphs index))
           (sets (alist-get 'chain-sub-class-sets subtable)))
      (when (and class (< class (length sets)))
        (cl-loop for rule across (alist-get 'rules (aref sets class))
                 when (fontsloth-shape--match-chain-class-rule
                       glyphs index rule subtable skip)
                 return rule)))))

(defun fontsloth-shape--match-chain-format3 (glyphs index subtable &optional skip)
  "Return SUBTABLE when its coverages match GLYPHS at INDEX, or nil."
  (let ((backtrack (alist-get 'backtrack-coverages subtable))
        (input (alist-get 'input-coverages subtable))
        (lookahead (alist-get 'lookahead-coverages subtable))
        input-end)
    (when (and (fontsloth-shape--match-coverage-backtrack
                backtrack glyphs index skip)
               (setq input-end
                     (fontsloth-shape--coverage-forward-end
                      input glyphs index skip))
               (fontsloth-shape--match-coverage-forward
                lookahead glyphs input-end skip))
      subtable)))

(defun fontsloth-shape--match-chain-subtable (glyphs index subtable
                                                    &optional skip)
  "Return the match for SUBTABLE at INDEX in GLYPHS, or nil.
The match is the rule or subtable carrying the substitution records."
  (pcase (alist-get 'format subtable)
    (1 (fontsloth-shape--match-chain-format1 glyphs index subtable skip))
    (2 (fontsloth-shape--match-chain-format2 glyphs index subtable skip))
    (3 (fontsloth-shape--match-chain-format3 glyphs index subtable skip))
    (_ nil)))

(defun fontsloth-shape--normalized-lookup (lookup)
  "Return LOOKUP with type-7 extension subtables unwrapped.
Extension lookups are applied as the subtable type they wrap."
  (if (and lookup (= 7 (alist-get 'lookup-type lookup)))
      (let* ((subtables (alist-get 'subtables lookup))
             (type (cl-loop for subtable across subtables
                            for type = (alist-get 'extension-lookup-type
                                                  subtable)
                            when type return type))
             (wrapped (delq nil
                            (mapcar (lambda (subtable)
                                      (alist-get 'extension-subtable subtable))
                                    (append subtables nil)))))
        (list (cons 'lookup-type (or type 7))
              (cons 'subtables (vconcat wrapped))
              (cons 'feature-value (alist-get 'feature-value lookup))
              (cons 'feature-tag (alist-get 'feature-tag lookup))))
    lookup))

(defun fontsloth-shape--lookup-glyph-at (glyphs index)
  "Return GLYPHS' glyph at INDEX, or nil."
  (and (>= index 0) (< index (length glyphs))
       (nth index glyphs)))

(defun fontsloth-shape--match-ligature-at (glyphs index lookup)
  "Return (LIGATURE-GLYPH-ID . MATCHED-POSITIONS) matching LOOKUP at INDEX.
GLYPHS is the list of glyphs in which to look.  Returns nil if none is found."
  (let ((skip (fontsloth-shape--lookup-skip lookup)))
    (cl-loop for subtable across (alist-get 'subtables lookup)
             for match = (fontsloth-shape--apply-subtable
                          glyphs index subtable skip)
             when match return match)))

(defun fontsloth-shape--apply-lookup-at (glyphs index lookup
                                               &optional lookup-list
                                               feature-value)
  "Apply LOOKUP at INDEX in GLYPHS.
LOOKUP-LIST resolves nested contextual records.  FEATURE-VALUE selects
the alternate for type-3 lookups and defaults to the lookup's own
`feature-value'.
Return (GLYPHS . REMOVED) when the substitution applies, where REMOVED
is the number of glyphs it deleted, or nil when nothing matched.
Single substitutions replace one glyph.  Ligature substitutions consume
the glyphs that follow INDEX."
  (let* ((lookup (fontsloth-shape--normalized-lookup lookup))
         (type (and lookup (alist-get 'lookup-type lookup)))
         (glyph (fontsloth-shape--lookup-glyph-at glyphs index)))
    (when (and glyph
               (not (fontsloth-shape--ignored-p glyph lookup)))
      (pcase type
        (1
         (let ((substitute
                (fontsloth-shape--single-substitute
                 (fontsloth-shape-glyph-glyph-id glyph)
                 (alist-get 'subtables lookup))))
           (when substitute
             (let ((result (copy-sequence glyphs)))
               (setcar (nthcdr index result)
                       (fontsloth-shape--apply-single-substitute
                        glyph substitute))
               (cons result 0)))))
        (2
         (let ((substitutes
                (fontsloth-shape--multiple-substitute
                 (fontsloth-shape-glyph-glyph-id glyph)
                 (alist-get 'subtables lookup))))
           (when substitutes
             (let ((replacement
                    (cl-loop for substitute across substitutes
                             collect (fontsloth-shape--copy-glyph-with-id
                                      glyph substitute))))
               (cons (append (cl-subseq glyphs 0 index)
                             replacement
                             (nthcdr (1+ index) glyphs))
                     (- 1 (length substitutes)))))))
        (3
         (let* ((value (or feature-value
                           (alist-get 'feature-value lookup)
                           1))
                (substitute
                 (and (>= value 1)
                      (fontsloth-shape--alternate-substitute
                       (fontsloth-shape-glyph-glyph-id glyph)
                       (alist-get 'subtables lookup)
                       (1- value)))))
           (when substitute
             (let ((result (copy-sequence glyphs)))
               (setcar (nthcdr index result)
                       (fontsloth-shape--copy-glyph-with-id glyph substitute))
               (cons result 0)))))
        (4
         (when-let* ((match (fontsloth-shape--match-ligature-at
                             glyphs index lookup)))
           (let* ((chunk-end (fontsloth-shape--ligature-glyphs
                              glyphs index (car match) (cdr match)))
                  (chunk (car chunk-end))
                  (end (cdr chunk-end)))
             (cons (append (cl-subseq glyphs 0 index)
                           chunk
                           (nthcdr end glyphs))
                   (- (- end index) (length chunk))))))
        (5
         (when (and lookup-list
                    (< fontsloth-shape--nested-depth 8))
           (when-let* ((match (fontsloth-shape--match-context-lookup-at
                               glyphs index lookup
                               (fontsloth-shape--lookup-skip lookup))))
             (let ((fontsloth-shape--nested-depth
                    (1+ fontsloth-shape--nested-depth)))
               (let* ((applied (fontsloth-shape--apply-chain-records
                                glyphs index
                                (alist-get 'subst-lookup-records match)
                                lookup-list feature-value
                                (fontsloth-shape--lookup-skip lookup)))
                      (result (car applied)))
                 (cons result (- (length glyphs) (length result))))))))
        (8
         (when-let* ((match (fontsloth-shape--match-reverse-chain-at
                             glyphs index lookup))
                     (substitutes
                      (alist-get 'substitute-glyph-ids (car match)))
                     ((< (cdr match) (length substitutes))))
           (let ((result (copy-sequence glyphs)))
             (setcar (nthcdr index result)
                     (fontsloth-shape--copy-glyph-with-id
                      glyph (aref substitutes (cdr match))))
             (cons result 0))))
        (_ nil)))))

(defun fontsloth-shape--apply-chain-records (glyphs index records lookup-list
                                                   &optional feature-value skip)
  "Apply RECORDS to GLYPHS at INDEX, resolving lookups in LOOKUP-LIST.
FEATURE-VALUE selects alternates in nested type-3 substitutions.  SKIP
is the predicate that decides which glyphs the lookup ignores, so the
record positions step over them exactly as the input sequence match
did.  Nested substitutions can delete glyphs: later records are
shifted to their surviving positions, and records whose target glyph
was consumed are skipped."
  (let* ((records (append records nil))
         (count (max 1 (1+ (or (cl-loop for record in records
                                        maximize
                                        (alist-get 'sequence-index record))
                                0))))
         (positions (make-vector count nil))
         (end nil)
         (position index))
    ;; Number the input glyphs the way the match stepped over the
    ;; glyphs SKIP ignores.
    (dotimes (i count)
      (aset positions i position)
      (setq position (if skip
                         (fontsloth-shape--next-position
                          glyphs (1+ position) skip)
                       (1+ position))))
    (setq end position)
    (dolist (record records)
      (let ((sequence-index (alist-get 'sequence-index record))
            (lookup-index (alist-get 'lookup-list-index record)))
        (when (and lookup-list
                   (< lookup-index (length lookup-list))
                   (< sequence-index (length positions)))
          (let ((position (aref positions sequence-index)))
            (when position
              (let ((applied (fontsloth-shape--apply-lookup-at
                              glyphs position
                              (aref lookup-list lookup-index)
                              lookup-list
                              feature-value)))
                (when applied
                  (setq glyphs (car applied))
                  (let ((removed (cdr applied)))
                    (unless (= 0 removed)
                      ;; Positive REMOVED deletes glyphs after POSITION;
                      ;; negative REMOVED inserts new ones.
                      (dotimes (i (length positions))
                        (let ((current (aref positions i)))
                          (when current
                            (cond
                             ((and (> removed 0)
                                   (> current position)
                                   (<= current (+ position removed)))
                              (aset positions i nil))
                             ((> current position)
                              (aset positions i (- current removed)))))))
                      (when (> end position)
                        (setq end (if (<= end (+ position removed))
                                      position
                                    (- end removed)))))))))))))
    ;; The scan resumes past the matched input, including any glyphs a
    ;; record's substitution expanded it into, so a lookup cannot
    ;; re-apply to its own output.
    (cons glyphs (max 1 (- end index)))))

(defun fontsloth-shape-apply-chain-context-lookup
    (glyphs lookup &optional lookup-list)
  "Apply GSUB type-6 LOOKUP to GLYPHS and return the shaped glyph list.
LOOKUP-LIST is the GSUB lookup vector used to resolve the substitution
records in matched rules."
  (if (or (null glyphs) (/= 6 (alist-get 'lookup-type lookup)))
      glyphs
    (let ((subtables (alist-get 'subtables lookup))
          (feature-value (alist-get 'feature-value lookup))
          (skip (fontsloth-shape--lookup-skip lookup))
          (index 0)
          (result glyphs))
      (while (< index (length result))
        (if (or (not (fontsloth-shape--gated-p index))
                (funcall skip (nth index result))
                (fontsloth-shape--joining-ignored-p
                 (nth index result) lookup))
            (setq index (1+ index))
          (let ((match nil))
            (cl-loop for subtable across subtables
                     while (null match) do
                     (setq match (fontsloth-shape--match-chain-subtable
                                  result index subtable skip)))
            (if match
                (let ((applied (fontsloth-shape--apply-chain-records
                                result index
                                (alist-get 'subst-lookup-records match)
                                lookup-list
                                feature-value skip)))
                  (setq result (car applied)
                        index (+ index (cdr applied))))
              (setq index (1+ index))))))
      result)))

(defun fontsloth-shape--match-context-rule (glyphs index rule &optional skip)
  "Return RULE when its input sequence matches GLYPHS at INDEX, or nil."
  (when (fontsloth-shape--forward-end
         glyphs (1+ index) (alist-get 'input-sequence rule) skip)
    rule))

(defun fontsloth-shape--match-context-class-rule (glyphs index rule subtable
                                                        &optional skip)
  "Return RULE when its input classes match GLYPHS at INDEX, or nil."
  (when (fontsloth-shape--class-forward-end
         glyphs (1+ index) (alist-get 'input-sequence rule)
         (alist-get 'class-def subtable) skip)
    rule))

(defun fontsloth-shape--match-context-format1 (glyphs index subtable
                                                     &optional skip)
  "Return the matching format-1 context rule for GLYPHS at INDEX, or nil.
SUBTABLE is the parsed subtable and SKIP is the predicate for glyphs
the lookup ignores."
  (when-let* ((coverage-index
               (fontsloth-shape--match-coverage-at
                (alist-get 'coverage subtable) glyphs index))
              (sets (alist-get 'sub-rule-sets subtable))
              ((< coverage-index (length sets))))
    (cl-loop for rule across (alist-get 'rules (aref sets coverage-index))
             when (fontsloth-shape--match-context-rule
                   glyphs index rule skip)
             return rule)))

(defun fontsloth-shape--match-context-format2 (glyphs index subtable
                                                     &optional skip)
  "Return the matching format-2 context class rule for GLYPHS at INDEX.
SUBTABLE's coverage gates the first glyph, and that glyph's class value
selects the rule set.  SKIP is the predicate for glyphs the lookup
ignores."
  (when (fontsloth-shape--match-coverage-at
         (alist-get 'coverage subtable) glyphs index)
    (let* ((class (fontsloth-shape--class-at
                   (alist-get 'class-def subtable) glyphs index))
           (sets (alist-get 'sub-class-sets subtable)))
      (when (and class (< class (length sets)))
        (cl-loop for rule across (alist-get 'rules (aref sets class))
                 when (fontsloth-shape--match-context-class-rule
                       glyphs index rule subtable skip)
                 return rule)))))

(defun fontsloth-shape--match-context-format3 (glyphs index subtable
                                                     &optional skip)
  "Return SUBTABLE when its input coverages match GLYPHS at INDEX, or nil."
  (when (fontsloth-shape--coverage-forward-end
         (alist-get 'input-coverages subtable) glyphs index skip)
    subtable))

(defun fontsloth-shape--match-context-subtable (glyphs index subtable
                                                      &optional skip)
  "Return the match for type-5 SUBTABLE at INDEX in GLYPHS, or nil."
  (pcase (alist-get 'format subtable)
    (1 (fontsloth-shape--match-context-format1 glyphs index subtable skip))
    (2 (fontsloth-shape--match-context-format2 glyphs index subtable skip))
    (3 (fontsloth-shape--match-context-format3 glyphs index subtable skip))
    (_ nil)))

(defun fontsloth-shape--match-context-lookup-at (glyphs index lookup
                                                       &optional skip)
  "Return LOOKUP's matching context subtable at INDEX in GLYPHS, or nil.
SKIP is the predicate for glyphs the lookup ignores."
  (cl-loop for subtable across (alist-get 'subtables lookup)
           for match = (fontsloth-shape--match-context-subtable
                        glyphs index subtable skip)
           when match return match))

(defun fontsloth-shape-apply-context-lookup (glyphs lookup &optional lookup-list)
  "Apply GSUB type-5 LOOKUP to GLYPHS and return the shaped glyph list."
  (if (or (null glyphs) (/= 5 (alist-get 'lookup-type lookup)))
      glyphs
    (let ((subtables (alist-get 'subtables lookup))
          (feature-value (alist-get 'feature-value lookup))
          (skip (fontsloth-shape--lookup-skip lookup))
          (index 0)
          (result glyphs))
      (while (< index (length result))
        (if (or (not (fontsloth-shape--gated-p index))
                (funcall skip (nth index result))
                (fontsloth-shape--joining-ignored-p
                 (nth index result) lookup))
            (setq index (1+ index))
          (let ((match nil))
            (cl-loop for subtable across subtables
                     while (null match) do
                     (setq match (fontsloth-shape--match-context-subtable
                                  result index subtable skip)))
            (if match
                (let ((applied (fontsloth-shape--apply-chain-records
                                result index
                                (alist-get 'subst-lookup-records match)
                                lookup-list feature-value skip)))
                  (setq result (car applied)
                        index (+ index (cdr applied))))
              (setq index (1+ index))))))
      result)))

(defun fontsloth-shape--reverse-chain-match (glyphs index subtable
                                                   &optional skip)
  "Return (SUBTABLE . COVERAGE-INDEX) when SUBTABLE matches GLYPHS at INDEX."
  (when-let* ((coverage-index
               (fontsloth-shape--match-coverage-at
                (alist-get 'coverage subtable) glyphs index)))
    (let ((backtrack (alist-get 'backtrack-coverages subtable))
          (lookahead (alist-get 'lookahead-coverages subtable)))
      (when (and (fontsloth-shape--match-coverage-backtrack
                  backtrack glyphs index skip)
                 (fontsloth-shape--match-coverage-forward
                  lookahead glyphs (1+ index) skip))
        (cons subtable coverage-index)))))

(defun fontsloth-shape--match-reverse-chain-at (glyphs index lookup
                                                      &optional skip)
  "Return LOOKUP's matching reverse-chain record at INDEX in GLYPHS, or nil.
SKIP is the predicate for glyphs the lookup ignores."
  (cl-loop for subtable across (alist-get 'subtables lookup)
           for match = (fontsloth-shape--reverse-chain-match
                        glyphs index subtable skip)
           when match return match))

(defun fontsloth-shape-apply-reverse-chain-lookup (glyphs lookup)
  "Apply GSUB type-8 LOOKUP to GLYPHS and return the shaped glyph list.
Reverse chaining substitutions run from the end of the sequence."
  (if (or (null glyphs) (/= 8 (alist-get 'lookup-type lookup)))
      glyphs
    (let ((result (copy-sequence glyphs))
          (skip (fontsloth-shape--lookup-skip lookup)))
      (cl-loop for index from (1- (length result)) downto 0 do
               (unless (or (not (fontsloth-shape--gated-p index))
                           (funcall skip (nth index result))
                           (fontsloth-shape--joining-ignored-p
                            (nth index result) lookup))
                 (when-let* ((match (fontsloth-shape--match-reverse-chain-at
                                     result index lookup skip))
                             (substitutes
                              (alist-get 'substitute-glyph-ids (car match)))
                             ((< (cdr match) (length substitutes))))
                   (let ((glyph (nth index result)))
                     (setcar (nthcdr index result)
                             (fontsloth-shape--copy-glyph-with-id
                              glyph (aref substitutes (cdr match))))))))
      result)))

(defun fontsloth-shape--match-ligature (glyphs index ligature &optional skip)
  "Return (LIGATURE . POSITIONS) when LIGATURE matches GLYPHS at INDEX.
POSITIONS are the component glyph positions after INDEX.  Glyphs SKIP
ignores are stepped over the way HarfBuzz's ligature matcher steps over
them.  Those glyphs stay in the buffer after the ligature."
  (let ((components (alist-get 'component-glyph-ids ligature))
        (position (1+ index))
        (component-index 0)
        (matched t)
        positions)
    (while (and matched (< component-index (length components)))
      (when skip
        (setq position (fontsloth-shape--next-position glyphs position skip)))
      (let ((glyph (nth position glyphs)))
        (if (and glyph
                 (= (aref components component-index)
                    (fontsloth-shape-glyph-glyph-id glyph)))
            (progn
              (push position positions)
              (setq position (1+ position)
                    component-index (1+ component-index)))
          (setq matched nil))))
    (when matched
      (cons ligature (nreverse positions)))))

(defun fontsloth-shape--apply-subtable (glyphs index subtable &optional skip)
  "Try to match one SUBTABLE at INDEX in GLYPHS.
Return (LIGATURE-GLYPH-ID . MATCHED-POSITIONS) or nil, where
MATCHED-POSITIONS are the component positions after INDEX.  SKIP is the
predicate for the glyphs the lookup ignores."
  (let ((coverage (alist-get 'coverage subtable))
        (current (nth index glyphs)))
    (when current
      (let* ((glyph-id (fontsloth-shape-glyph-glyph-id current))
             (coverage-index
              (fontsloth-shape--coverage-index coverage glyph-id))
             (sets (alist-get 'ligature-sets subtable)))
        (when (and coverage-index
                   (< coverage-index (length sets)))
          (let ((set (aref sets coverage-index)))
            (cl-loop for ligature across (alist-get 'ligatures set)
                     for match = (fontsloth-shape--match-ligature
                                  glyphs index ligature skip)
                     when match
                     return (cons (alist-get 'ligature-glyph ligature)
                                  (cdr match))
                     finally return nil)))))))

(defun fontsloth-shape--ligature-glyphs (glyphs index ligature-id positions)
  "Return (CHUNK . END) replacing the match at INDEX in GLYPHS with a ligature.
LIGATURE-ID is the ligature glyph and POSITIONS the matched component
positions after INDEX.  CHUNK is the ligature followed by the glyphs the
match stepped over, which keep their order and join its cluster, and END
is the position just past the last component.

The ligature and the skipped glyphs get a shared ligature id, and a
skipped glyph gets the component it fell in, as HarfBuzz tracks them in
`ligate_input'.  GPOS mark-to-ligature uses that pairing to pick a
component.  Without it a mark on a ligature always lands on the last one.

A ligature of a base plus marks, or of marks alone, gets no fresh id:
HarfBuzz treats the first as a base and the second as a mark ligature so
that following marks can still attach to them."
  (let* ((first (nth index glyphs))
         (matched (cons index positions))
         (last (car (last matched)))
         (class-of (lambda (position)
                     (fontsloth-shape--glyph-class
                      (fontsloth-shape-glyph-glyph-id (nth position glyphs)))))
         (rest-marks? (cl-every (lambda (position) (= 3 (funcall class-of position)))
                                positions))
         (is-base-ligature (and (= 1 (funcall class-of index)) rest-marks?))
         (is-mark-ligature (and (= 3 (funcall class-of index)) rest-marks?))
         (is-ligature (not (or is-base-ligature is-mark-ligature)))
         (fresh-id (and is-ligature (fontsloth-shape--next-ligature-id)))
         (component-count (cl-loop for position in matched
                                   sum (if (eql position index)
                                           (fontsloth-shape--glyph-lig-num-comps
                                            (nth position glyphs))
                                         (fontsloth-shape--glyph-lig-num-comps-in-ligation
                                          (nth position glyphs)))))
         (last-lig-id (fontsloth-shape-glyph-ligature-id first))
         (last-components (fontsloth-shape--glyph-lig-num-comps first))
         (components-so-far last-components)
         (updates (make-hash-table :test 'eq))
         (previous index)
         (cluster (cl-loop for glyph in (cons first
                                              (cl-loop for position
                                                       from (1+ index) below last
                                                       unless (memq position positions)
                                                       collect (nth position glyphs)))
                           minimize (fontsloth-shape-glyph-cluster glyph))))
    (dolist (position positions)
      (when is-ligature
        (cl-loop for skipped from (1+ previous) below position
                 do (let* ((glyph (nth skipped glyphs))
                           (this-component
                            (fontsloth-shape--glyph-lig-comp glyph))
                           (this-component (if (zerop this-component)
                                               last-components
                                             this-component)))
                      (puthash skipped
                               (cons fresh-id
                                     (+ (- components-so-far last-components)
                                        (min this-component last-components)))
                               updates))))
      (setq last-lig-id (fontsloth-shape-glyph-ligature-id (nth position glyphs))
            last-components (fontsloth-shape--glyph-lig-num-comps-in-ligation
                             (nth position glyphs))
            components-so-far (+ components-so-far last-components)
            previous position))
    ;; Marks that followed a ligature component keep pointing at the new
    ;; ligature, renumbered for its component positions.
    (when (and (not is-mark-ligature) (> last-lig-id 0))
      (cl-loop for position from (1+ last) below (length glyphs)
               for glyph = (nth position glyphs)
               while (and (= last-lig-id
                             (fontsloth-shape-glyph-ligature-id glyph))
                          (> (fontsloth-shape--glyph-lig-comp glyph) 0))
               do (let* ((this-component (fontsloth-shape--glyph-lig-comp glyph))
                         (new-component
                          (+ (- components-so-far last-components)
                             (min this-component last-components))))
                    (puthash position (cons fresh-id new-component) updates))))
    (let ((ligature
           (fontsloth-shape-glyph-create
            :glyph-id ligature-id
            :cluster cluster
            :source (fontsloth-shape-glyph-source first)
            :form fontsloth-shape--current-form
            :ligature? t
            :ligature-id (if is-ligature
                             fresh-id
                           (fontsloth-shape-glyph-ligature-id first))
            :ligature-components (if is-ligature
                                     component-count
                                   (fontsloth-shape-glyph-ligature-components
                                    first))
            :ligature-component (if is-ligature
                                    0
                                  (fontsloth-shape-glyph-ligature-component
                                   first))
            :components
            (vconcat
             (mapcar (lambda (position)
                       (fontsloth-shape-glyph-cluster (nth position glyphs)))
                     matched))))
          (skipped nil))
      (cl-loop for position from (1+ index) below last
               unless (memq position positions)
               do (let ((glyph (nth position glyphs)))
                    (setf (fontsloth-shape-glyph-cluster glyph) cluster)
                    (when-let* ((update (gethash position updates)))
                      (setf (fontsloth-shape-glyph-ligature-id glyph) (car update)
                            (fontsloth-shape-glyph-ligature-component glyph)
                            (cdr update)
                            (fontsloth-shape-glyph-ligature-components glyph) 0))
                    (push glyph skipped)))
      (cons (cons ligature (nreverse skipped))
            (1+ last)))))

(defun fontsloth-shape-apply-ligature-lookup (glyphs lookup)
  "Apply GSUB LOOKUP to GLYPHS and return the shaped glyph list."
  (if (or (null glyphs) (/= 4 (alist-get 'lookup-type lookup)))
      glyphs
    (let ((subtables (alist-get 'subtables lookup))
          (skip (fontsloth-shape--lookup-skip lookup))
          (result nil)
          (index 0)
          (length (length glyphs)))
      (while (< index length)
        (if (or (not (fontsloth-shape--gated-p index))
                (funcall skip (nth index glyphs)))
            (progn
              (push (nth index glyphs) result)
              (setq index (1+ index)))
          (let ((match nil))
            (cl-loop for subtable across subtables
                     while (null match) do
                     (setq match (fontsloth-shape--apply-subtable
                                  glyphs index subtable skip)))
            (if match
                (let* ((chunk-end (fontsloth-shape--ligature-glyphs
                                   glyphs index (car match) (cdr match)))
                       (chunk (car chunk-end)))
                  (dolist (glyph chunk)
                    (push glyph result))
                  (setq index (cdr chunk-end)))
              (push (nth index glyphs) result)
              (setq index (1+ index))))))
      (nreverse result))))

(defun fontsloth-shape-apply-lookup (glyphs lookup &optional lookup-list)
  "Apply one GSUB LOOKUP to GLYPHS.
LOOKUP-LIST resolves the substitution records of contextual lookups.
Type-7 extension lookups dispatch as the subtable type they wrap."
  (let* ((tag (alist-get 'feature-tag lookup))
         (fontsloth-shape--current-form
          (and (member tag fontsloth-shape-indic-form-features) tag))
         (lookup (fontsloth-shape--normalized-lookup lookup))
         (type (and lookup (alist-get 'lookup-type lookup))))
    (pcase type
      (1 (fontsloth-shape-apply-single-lookup glyphs lookup))
      (2 (fontsloth-shape-apply-multiple-lookup glyphs lookup))
      (3 (fontsloth-shape-apply-alternate-lookup glyphs lookup))
      (4 (fontsloth-shape-apply-ligature-lookup glyphs lookup))
      (5 (fontsloth-shape-apply-context-lookup
          glyphs lookup lookup-list))
      (6 (fontsloth-shape-apply-chain-context-lookup
          glyphs lookup lookup-list))
      (8 (fontsloth-shape-apply-reverse-chain-lookup glyphs lookup))
      (_ glyphs))))

(defun fontsloth-shape-apply-lookups (glyphs lookups &optional lookup-list)
  "Apply GSUB LOOKUPS in order to GLYPHS.
LOOKUP-LIST resolves the substitution records of contextual lookups."
  (let ((result glyphs))
    (dolist (lookup lookups result)
      (setq result (fontsloth-shape-apply-lookup
                    result lookup lookup-list)))))

(defun fontsloth-shape--gpos-lookups (data script lang)
  "Return GPOS mark-attachment lookups for SCRIPT and LANG in DATA.
DATA is the font or parser data.  Collects the `mark', `mkmk', `abvm'
and `blwm' features: the first two are the generic mark features, and
the last two are the above-base and below-base mark positioning features
that Indic fonts use for matras."
  (fontsloth-shape--gpos-feature-lookups
   data script lang '("mark" "mkmk" "abvm" "blwm")))

(defun fontsloth-shape--mark-to-mark-offset (subtable mark1-id mark2-id)
  "Return (DX . DY) attaching MARK1-ID to MARK2-ID, or nil.
SUBTABLE is a parsed MarkMarkPos subtable."
  (let* ((class-count (alist-get 'class-count subtable))
         (mark1-index (fontsloth-shape--coverage-index
                       (alist-get 'mark1-coverage subtable) mark1-id))
         (mark2-index (fontsloth-shape--coverage-index
                       (alist-get 'mark2-coverage subtable) mark2-id))
         (records (alist-get 'mark-records (alist-get 'mark1-array subtable)))
         (mark1-anchors (alist-get 'anchors (alist-get 'mark1-array subtable)))
         (mark2-anchors (alist-get 'anchors (alist-get 'mark2-array subtable))))
    (when (and mark1-index mark2-index
               (< mark1-index (length records))
               (< mark1-index (length mark1-anchors)))
      (let* ((class (alist-get 'mark-class (aref records mark1-index)))
             (mark1-anchor (aref mark1-anchors mark1-index))
             (mark2-anchor-index (+ (* mark2-index class-count) class))
             (mark2-anchor (and (< mark2-anchor-index (length mark2-anchors))
                                (aref mark2-anchors mark2-anchor-index))))
        (when (and mark1-anchor mark2-anchor (< class class-count))
          (cons (- (fontsloth-shape--anchor-x mark2-anchor)
                   (fontsloth-shape--anchor-x mark1-anchor))
                (- (fontsloth-shape--anchor-y mark2-anchor)
                   (fontsloth-shape--anchor-y mark1-anchor))))))))

(defun fontsloth-shape--mark-to-ligature-offset (subtable mark-id ligature-id
                                                          component-index)
  "Return (DX . DY) attaching MARK-ID to LIGATURE-ID, or nil.
SUBTABLE is a parsed MarkLigPos subtable.  COMPONENT-INDEX selects the
ligature component anchor."
  (let* ((class-count (alist-get 'class-count subtable))
         (mark-index (fontsloth-shape--coverage-index
                      (alist-get 'mark-coverage subtable) mark-id))
         (ligature-index (fontsloth-shape--coverage-index
                          (alist-get 'ligature-coverage subtable) ligature-id))
         (attachments (alist-get 'attachments
                                 (alist-get 'ligature-array subtable)))
         (attach (and ligature-index
                      (< ligature-index (length attachments))
                      (aref attachments ligature-index)))
         (records (alist-get 'mark-records (alist-get 'mark-array subtable)))
         (mark-anchors (alist-get 'anchors (alist-get 'mark-array subtable))))
    (when (and attach mark-index (< mark-index (length records))
               (< mark-index (length mark-anchors)))
      (let* ((class (alist-get 'mark-class (aref records mark-index)))
             (mark-anchor (aref mark-anchors mark-index))
             (component (min (max 0 (or component-index 0))
                             (1- (alist-get 'component-count attach))))
             (anchors (alist-get 'anchors attach))
             (anchor-index (+ (* component class-count) class))
             (base-anchor (and (< anchor-index (length anchors))
                               (aref anchors anchor-index))))
        (when (and mark-anchor base-anchor (< class class-count))
          (cons (- (fontsloth-shape--anchor-x base-anchor)
                   (fontsloth-shape--anchor-x mark-anchor))
                (- (fontsloth-shape--anchor-y base-anchor)
                   (fontsloth-shape--anchor-y mark-anchor))))))))

(defun fontsloth-shape--gpos-feature-lookups (data script lang tags)
  "Return enabled GPOS lookups for the features in TAGS, in lookup order.
DATA is the font or parser data, and SCRIPT and LANG select the language
system.  TAGS is a list of feature tags.  A lookup shared by several of
them is returned once, at its lookup index.  SCRIPT is mapped to the tag
the font registers, the way the GSUB collector maps it: an Indic2 font
such as the Myanmar fixture stores its marks under `mym2', and asking
GPOS for `mymr' would silently find no lookups at all."
  (let ((script (fontsloth-shape--layout-script-tag "GPOS" script data)))
    (when-let* ((lang-sys (fontsloth-otf-typo-gpos-get-lang-sys-table
                           script lang data))
                (feature-indices (alist-get 'feature-indices lang-sys))
                (feature-list (fontsloth-otf--get-table-value
                               'feature-list "GPOS" data))
                (features (alist-get 'features feature-list))
                (lookups (alist-get 'lookups
                                    (fontsloth-otf--get-table-value
                                     'lookup-list "GPOS" data))))
      (let (indices)
        (cl-loop for feature-index in (append feature-indices nil)
                 for feature = (and (< feature-index (length features))
                                    (aref features feature-index))
                 for tag = (and feature (alist-get 'tag feature))
                 when (member tag tags)
                 do (setq indices
                          (append indices
                                  (append (alist-get 'lookup-indices feature)
                                          nil))))
        (cl-loop for lookup-index in (sort (delete-dups indices) #'<)
                 for lookup = (and (< lookup-index (length lookups))
                                   (aref lookups lookup-index))
                 when lookup collect lookup)))))

(defconst fontsloth-shape-default-gpos-feature-tags
  '("mark" "mkmk" "abvm" "blwm" "curs")
  "GPOS feature tags enabled when no override is given.
`kern' and `dist' join them unless FEATURE-TAGS disables \"kern\".
FEATURE-TAGS may add further tags, for example `cpsp', `palt', `halt',
`vkrn', or `stch', or remove any of these.  See
`fontsloth-shape--gpos-feature-tags'.")

(defun fontsloth-shape--gpos-feature-tags (feature-tags)
  "Return the GPOS feature tags enabled by FEATURE-TAGS.
Starts from `fontsloth-shape-default-gpos-feature-tags', adding `kern'
and `dist' unless FEATURE-TAGS disables \"kern\", then applies the user
overrides: a positive value adds a tag and nil or 0 removes it.  The
override alist is shared with GSUB, so a tag enabled or disabled for one
table applies to the other too, the way HarfBuzz's user features do.
Tags the font does not register contribute no lookups."
  (fontsloth-shape--enabled-tags
   (append fontsloth-shape-default-gpos-feature-tags
           (when (fontsloth-shape-feature-value
                  "kern" feature-tags '("kern"))
             '("kern" "dist")))
   feature-tags))

(defun fontsloth-shape--gpos-kern-lookups (data script lang)
  "Return GPOS lookups for the kern feature of SCRIPT and LANG in DATA."
  (fontsloth-shape--gpos-feature-lookups data script lang '("kern")))

(defun fontsloth-shape--pair-adjustment (lookup glyph1 glyph2)
  "Return (VALUE1 . VALUE2) placement records for GLYPH1/GLYPH2, or nil.
LOOKUP is a type-2 pair positioning lookup.  Each value record carries
x/y placement and x advance, all of which HarfBuzz applies to the pair."
  (cl-loop for subtable across (alist-get 'subtables lookup)
           for adjustment =
           (let ((index (fontsloth-shape--coverage-index
                         (alist-get 'coverage subtable) glyph1)))
             (when index
               (pcase (alist-get 'pair-pos-format subtable)
                 (1
                  (let* ((sets (alist-get 'pair-sets subtable))
                         (set (and (< index (length sets))
                                   (aref sets index))))
                    (when set
                      (cl-loop for pair across (alist-get 'pair-values set)
                               when (= glyph2 (alist-get 'second-glyph-id pair))
                               return (cons (alist-get 'value-1 pair)
                                            (alist-get 'value-2 pair))))))
                 (2
                  (let* ((class1 (fontsloth-otf-typo-gpos-get-glyph-class
                                  (alist-get 'class-def-1 subtable) glyph1))
                         (class2 (fontsloth-otf-typo-gpos-get-glyph-class
                                  (alist-get 'class-def-2 subtable) glyph2))
                         (records (alist-get 'class-records subtable)))
                    (when (and (< class1 (length records))
                               (< class2 (length (aref records class1))))
                      (let ((record (aref (aref records class1) class2)))
                        (cons (alist-get 'value-1 record)
                              (alist-get 'value-2 record)))))))))
           when adjustment return adjustment))

(defun fontsloth-shape-apply-kern (glyphs lookups)
  "Apply GPOS kern LOOKUPS to adjacent glyph pairs in GLYPHS.
Both value records apply: placements move the glyph and x advances
change its advance, the fields HarfBuzz applies for a type-2 lookup."
  (let ((result (copy-sequence glyphs)))
    (dotimes (index (1- (length result)))
      (dolist (lookup lookups)
        (when (= 2 (alist-get 'lookup-type lookup))
          (when-let* ((adjustment
                       (fontsloth-shape--pair-adjustment
                        lookup
                        (fontsloth-shape-glyph-glyph-id (nth index result))
                        (fontsloth-shape-glyph-glyph-id
                         (nth (1+ index) result)))))
            (setcar (nthcdr index result)
                    (fontsloth-shape--apply-value-record
                     (nth index result) (car adjustment)))
            (setcar (nthcdr (1+ index) result)
                    (fontsloth-shape--apply-value-record
                     (nth (1+ index) result) (cdr adjustment)))))))
    result))

(defun fontsloth-shape--accept-multiplied-p (glyphs index)
  "Return non-nil when GLYPHS at INDEX may take a mark-to-base attachment.
A glyph expanded by a multiple substitution accepts the mark only at its
first piece, unless the previous glyph is a mark, is not multiplied, or
belongs to a different ligature or a non-consecutive component.
HarfBuzz's MarkBasePosFormat1::accept."
  (let ((glyph (nth index glyphs)))
    (or (not (fontsloth-shape-glyph-multiplied? glyph))
        (zerop (fontsloth-shape--glyph-lig-comp glyph))
        (zerop index)
        (let ((previous (nth (1- index) glyphs)))
          (or (= 3 (fontsloth-shape--glyph-class
                    (fontsloth-shape-glyph-glyph-id previous)))
              (not (fontsloth-shape-glyph-multiplied? previous))
              (/= (fontsloth-shape-glyph-ligature-id glyph)
                  (fontsloth-shape-glyph-ligature-id previous))
              (/= (fontsloth-shape--glyph-lig-comp glyph)
                  (1+ (fontsloth-shape--glyph-lig-comp previous))))))))

(defun fontsloth-shape--accept-multiplied-ligature-p (glyph)
  "Return non-nil when GLYPH may take a mark-to-ligature attachment.
Only the first piece of a multiplied sequence accepts the mark, matching
HarfBuzz's MarkLigPosFormat1::accept."
  (or (not (fontsloth-shape-glyph-multiplied? glyph))
      (zerop (fontsloth-shape--glyph-lig-comp glyph))))

(defun fontsloth-shape--previous-base (glyphs index &optional accept covered)
  "Return the index of the non-mark glyph before mark INDEX in GLYPHS, or nil.
ACCEPT, when non-nil, is called with a candidate index and returns
non-nil when the glyph may take the attachment.  COVERED, when non-nil,
is called with a candidate index and returns non-nil when the subtable
covers the glyph.  HarfBuzz skips a candidate that fails ACCEPT only when
the subtable does not cover it, so a covered glyph still stops the
search."
  (cl-loop for j from (1- index) downto 0
           for glyph = (nth j glyphs)
           unless (= 3 (fontsloth-shape--glyph-class
                        (fontsloth-shape-glyph-glyph-id glyph)))
           when (or (null accept)
                    (funcall accept j)
                    (and covered (funcall covered j)))
           return j))

(defun fontsloth-shape--apply-mark-to-base-at (glyphs index lookup)
  "Attach the mark at INDEX in GLYPHS to its base using LOOKUP's type-4 subtables.
Return the index of the base glyph the mark attached to.  Each subtable
searches backwards for its own base, since HarfBuzz applies subtables
one at a time and only a subtable's coverage decides whether a
multiplied piece can stop the search."
  (when (= 4 (alist-get 'lookup-type lookup))
    (let* ((glyph (nth index glyphs))
           (mark-id (fontsloth-shape-glyph-glyph-id glyph)))
      (cl-loop for subtable across (alist-get 'subtables lookup)
               for coverage = (alist-get 'base-coverage subtable)
               for base-index =
               (and subtable
                    (fontsloth-shape--previous-base
                     glyphs index
                     (lambda (position)
                       (fontsloth-shape--accept-multiplied-p glyphs position))
                     (lambda (position)
                       (fontsloth-shape--coverage-index
                        coverage
                        (fontsloth-shape-glyph-glyph-id
                         (nth position glyphs))))))
               for base-id = (and base-index
                                  (fontsloth-shape-glyph-glyph-id
                                   (nth base-index glyphs)))
               for offset = (and subtable base-id
                                 (fontsloth-shape--mark-to-base-offset
                                  subtable mark-id base-id))
               when offset
               do (setcar (nthcdr index glyphs)
                          (fontsloth-shape-glyph-create
                           :glyph-id mark-id
                           :cluster (fontsloth-shape-glyph-cluster glyph)
                           :source (fontsloth-shape-glyph-source glyph)
                           :form (fontsloth-shape-glyph-form glyph)
                           :ligature? (fontsloth-shape-glyph-ligature? glyph)
                           :ligature-id (fontsloth-shape-glyph-ligature-id glyph)
                           :ligature-components (fontsloth-shape-glyph-ligature-components glyph)
                           :ligature-component (fontsloth-shape-glyph-ligature-component glyph)
                           :multiplied? (fontsloth-shape-glyph-multiplied? glyph)
                           :joining (fontsloth-shape-glyph-joining glyph)
                           :x-offset (car offset)
                           :y-offset (cdr offset)))
               and return base-index))))

(defun fontsloth-shape--previous-mark (glyphs index)
  "Return the index of the mark glyph directly before INDEX in GLYPHS, or nil.
HarfBuzz's mark-to-mark lookup only steps back as far as the glyph
immediately before the mark, so a mark attaches to the mark next to it,
never to one across an intervening base or ligature."
  (when (> index 0)
    (let ((j (1- index)))
      (when (= 3 (fontsloth-shape--glyph-class
                  (fontsloth-shape-glyph-glyph-id (nth j glyphs))))
        j))))

(defun fontsloth-shape--apply-mark-to-mark-at (glyphs index lookup)
  "Attach the mark at INDEX in GLYPHS to the preceding mark using LOOKUP."
  (when (= 6 (alist-get 'lookup-type lookup))
    (let* ((glyph (nth index glyphs))
           (mark1-id (fontsloth-shape-glyph-glyph-id glyph))
           (mark2-index (fontsloth-shape--previous-mark glyphs index))
           (mark2-id (and mark2-index
                          (fontsloth-shape-glyph-glyph-id
                           (nth mark2-index glyphs)))))
      (cl-loop for subtable across (alist-get 'subtables lookup)
               for offset = (and subtable mark2-id
                                 (fontsloth-shape--mark-to-mark-offset
                                  subtable mark1-id mark2-id))
               when offset
               do (setcar (nthcdr index glyphs)
                          (fontsloth-shape-glyph-create
                           :glyph-id mark1-id
                           :cluster (fontsloth-shape-glyph-cluster glyph)
                           :source (fontsloth-shape-glyph-source glyph)
                           :form (fontsloth-shape-glyph-form glyph)
                           :ligature? (fontsloth-shape-glyph-ligature? glyph)
                           :ligature-id (fontsloth-shape-glyph-ligature-id glyph)
                           :ligature-components (fontsloth-shape-glyph-ligature-components glyph)
                           :ligature-component (fontsloth-shape-glyph-ligature-component glyph)
                           :multiplied? (fontsloth-shape-glyph-multiplied? glyph)
                           :joining (fontsloth-shape-glyph-joining glyph)
                           :x-offset (car offset)
                           :y-offset (cdr offset)))
               and return mark2-index))))

(defun fontsloth-shape--apply-mark-to-ligature-at (glyphs index lookup)
  "Attach the mark at INDEX in GLYPHS to the preceding ligature using LOOKUP.
Each subtable searches backwards for its own ligature.  A piece of a
multiplied sequence takes the mark only when it is the first piece or
its subtable covers it, matching HarfBuzz's MarkLigPosFormat1 search."
  (when (= 5 (alist-get 'lookup-type lookup))
    (let* ((glyph (nth index glyphs))
           (mark-id (fontsloth-shape-glyph-glyph-id glyph))
           (cluster (fontsloth-shape-glyph-cluster glyph)))
      (cl-loop for subtable across (alist-get 'subtables lookup)
               for coverage = (alist-get 'ligature-coverage subtable)
               for ligature-index =
               (and subtable
                    (fontsloth-shape--previous-base
                     glyphs index
                     (lambda (position)
                       (fontsloth-shape--accept-multiplied-ligature-p
                        (nth position glyphs)))
                     (lambda (position)
                       (fontsloth-shape--coverage-index
                        coverage
                        (fontsloth-shape-glyph-glyph-id
                         (nth position glyphs))))))
               for ligature = (and ligature-index (nth ligature-index glyphs))
               for ligature-id = (and ligature
                                      (fontsloth-shape-glyph-glyph-id ligature))
               for component-index =
               (and ligature
                    (fontsloth-shape--glyph-ligature-component-index
                     ligature glyph))
               for offset = (and ligature
                                 (fontsloth-shape--mark-to-ligature-offset
                                  subtable mark-id ligature-id
                                  component-index))
               when (and ligature offset
                         (= 2 (fontsloth-shape--glyph-class ligature-id)))
               do (setcar (nthcdr index glyphs)
                          (fontsloth-shape-glyph-create
                           :glyph-id mark-id
                           :cluster cluster
                           :source (fontsloth-shape-glyph-source glyph)
                           :form (fontsloth-shape-glyph-form glyph)
                           :ligature? (fontsloth-shape-glyph-ligature? glyph)
                           :ligature-id (fontsloth-shape-glyph-ligature-id glyph)
                           :ligature-components (fontsloth-shape-glyph-ligature-components glyph)
                           :ligature-component (fontsloth-shape-glyph-ligature-component glyph)
                           :multiplied? (fontsloth-shape-glyph-multiplied? glyph)
                           :joining (fontsloth-shape-glyph-joining glyph)
                           :x-offset (car offset)
                           :y-offset (cdr offset)))
               and return ligature-index))))

(defconst fontsloth-shape-rtl-scripts
  '("arab" "hebr" "syrc" "thaa" "nko " "adlm" "rohg" "mand" "samr" "mend"
    "phnx" "armi" "avst" "cprt" "khar" "phli" "prti" "sarb" "orkh" "phlp"
    "hung" "nbat" "palm" "hatr" "mani" "merc" "mero" "narb" "sogd" "sogo"
    "ugar" "yezi" "ougr" "chrs" "elym" "hira")
  "Right-to-left script tags.
Only used when finishing mark attachment offsets, which accumulate in the
opposite direction from left-to-right text.")

(defun fontsloth-shape--glyph-advance (glyph data)
  "Return GLYPH's horizontal advance in font units.
DATA supplies the font metrics.  The glyph's own advance adjustment is
added on top, so pair kerning is part of the advance."
  (+ (or (fontsloth-otf-glyph-hor-advance
          (fontsloth-shape-glyph-glyph-id glyph) data)
         0)
     (fontsloth-shape-glyph-x-advance glyph)))

(defun fontsloth-shape--propagate-mark-offsets (glyphs chains data rtl?)
  "Finish mark attachment offsets in GLYPHS.
CHAINS maps an attached mark's index to the glyph it attaches to.  Like
HarfBuzz, the base's own offset is accumulated into the mark and the
advances between the base and the mark are skipped: left-to-right text
subtracts them and right-to-left text adds them.  DATA supplies the
advances and RTL? is non-nil for right-to-left text."
  (dotimes (index (length glyphs))
    (let ((base (aref chains index)))
      (when (and base (< base index))
        (let* ((glyph (nth index glyphs))
               (base-glyph (nth base glyphs))
               (advance
                (cl-loop for k from (if rtl? (1+ base) base)
                         below (if rtl? (1+ index) index)
                         sum (fontsloth-shape--glyph-advance
                              (nth k glyphs) data))))
          (setf (fontsloth-shape-glyph-x-offset glyph)
                (+ (fontsloth-shape-glyph-x-offset glyph)
                   (fontsloth-shape-glyph-x-offset base-glyph)
                   (if rtl? advance (- advance)))
                (fontsloth-shape-glyph-y-offset glyph)
                (+ (fontsloth-shape-glyph-y-offset glyph)
                   (fontsloth-shape-glyph-y-offset base-glyph))))))))

(defun fontsloth-shape--single-pos-value (subtable glyph-id)
  "Return SUBTABLE's value record for GLYPH-ID, or nil."
  (let ((index (fontsloth-shape--coverage-index
                (alist-get 'coverage subtable) glyph-id)))
    (when index
      (pcase (alist-get 'single-pos-format subtable)
        (1 (alist-get 'value subtable))
        (2 (let ((values (alist-get 'values subtable)))
             (and (< index (length values))
                  (aref values index))))))))

(defun fontsloth-shape-apply-single-pos (glyphs lookups)
  "Apply GPOS single adjustment LOOKUPS to GLYPHS.
A placement value moves the glyph and an advance value changes its
advance, the fields HarfBuzz applies for a type-1 lookup."
  (let ((result (copy-sequence glyphs)))
    (dotimes (index (length result))
      (dolist (lookup lookups)
        (when (= 1 (alist-get 'lookup-type lookup))
          (let* ((glyph (nth index result))
                 (value
                  (cl-loop for subtable across (alist-get 'subtables lookup)
                           for value =
                           (and subtable
                                (fontsloth-shape--single-pos-value
                                 subtable
                                 (fontsloth-shape-glyph-glyph-id glyph)))
                           when value return value)))
            (when value
              (setcar (nthcdr index result)
                      (fontsloth-shape-glyph-create
                       :glyph-id (fontsloth-shape-glyph-glyph-id glyph)
                       :cluster (fontsloth-shape-glyph-cluster glyph)
                       :source (fontsloth-shape-glyph-source glyph)
                       :form (fontsloth-shape-glyph-form glyph)
                       :inserted? (fontsloth-shape-glyph-inserted? glyph)
                       :ligature? (fontsloth-shape-glyph-ligature? glyph)
                       :ligature-id (fontsloth-shape-glyph-ligature-id glyph)
                       :ligature-components (fontsloth-shape-glyph-ligature-components glyph)
                       :ligature-component (fontsloth-shape-glyph-ligature-component glyph)
                       :multiplied? (fontsloth-shape-glyph-multiplied? glyph)
                       :joining (fontsloth-shape-glyph-joining glyph)
                       :x-offset (+ (fontsloth-shape-glyph-x-offset glyph)
                                    (or (alist-get 'x-placement value) 0))
                       :y-offset (+ (fontsloth-shape-glyph-y-offset glyph)
                                    (or (alist-get 'y-placement value) 0))
                       :components (fontsloth-shape-glyph-components glyph)
                       :x-advance (+ (fontsloth-shape-glyph-x-advance glyph)
                                     (or (alist-get 'x-advance value) 0)))))))))
    result))

(defun fontsloth-shape--cursive-anchors (subtable glyph-id)
  "Return (ENTRY . EXIT) anchors for GLYPH-ID in SUBTABLE, or nil.
Either side is nil when the glyph has no anchor there."
  (let ((index (fontsloth-shape--coverage-index
                (alist-get 'coverage subtable) glyph-id)))
    (when index
      (let ((records (alist-get 'entry-exit-records subtable)))
        (when (< index (length records))
          (let ((record (aref records index)))
            (cons (alist-get 'entry-anchor record)
                  (alist-get 'exit-anchor record))))))))

(defun fontsloth-shape--cursive-pair (lookups glyph next)
  "Return (EXIT . ENTRY) anchors joining GLYPH to NEXT, or nil.
LOOKUPS is a list of positioning lookups.  The first type-3 lookup with
a usable anchor pair wins."
  (cl-loop for lookup in lookups
           when (= 3 (alist-get 'lookup-type lookup))
           thereis
           (cl-loop
            for subtable across (alist-get 'subtables lookup)
               for anchors = (and subtable
                                  (fontsloth-shape--cursive-anchors
                                   subtable
                                   (fontsloth-shape-glyph-glyph-id glyph)))
               for next-anchors = (and anchors (cdr anchors)
                                       (fontsloth-shape--cursive-anchors
                                        subtable
                                        (fontsloth-shape-glyph-glyph-id next)))
               when (and (cdr anchors) (car next-anchors))
               return (cons (cdr anchors) (car next-anchors)))))

(defun fontsloth-shape--with-adjustments (glyph x-advance y-offset)
  "Return GLYPH with X-ADVANCE and Y-OFFSET added."
  (fontsloth-shape-glyph-create
   :glyph-id (fontsloth-shape-glyph-glyph-id glyph)
   :cluster (fontsloth-shape-glyph-cluster glyph)
   :source (fontsloth-shape-glyph-source glyph)
   :form (fontsloth-shape-glyph-form glyph)
   :inserted? (fontsloth-shape-glyph-inserted? glyph)
   :ligature? (fontsloth-shape-glyph-ligature? glyph)
   :ligature-id (fontsloth-shape-glyph-ligature-id glyph)
   :ligature-components (fontsloth-shape-glyph-ligature-components glyph)
   :ligature-component (fontsloth-shape-glyph-ligature-component glyph)
   :multiplied? (fontsloth-shape-glyph-multiplied? glyph)
   :joining (fontsloth-shape-glyph-joining glyph)
   :x-offset (fontsloth-shape-glyph-x-offset glyph)
   :y-offset (+ (fontsloth-shape-glyph-y-offset glyph) y-offset)
   :components (fontsloth-shape-glyph-components glyph)
   :x-advance (+ (fontsloth-shape-glyph-x-advance glyph) x-advance)))

(defvar fontsloth-shape--gpos-nested-depth 0
  "Current nesting depth of contextual positioning application.")

(defvar fontsloth-shape--gpos-chains nil
  "Attachment chains being filled by `fontsloth-shape-apply-gpos'.
Dynamic so a nested mark lookup invoked by a contextual lookup records
its attachment just like a top-level one.")

(defvar fontsloth-shape--gpos-cursive-chains nil
  "Cursive attachment chains being filled by `fontsloth-shape-apply-gpos'.
Each entry maps a child glyph to the glyph it attaches to, the way
HarfBuzz's cursive `attach_chain' does.  Cursive offsets propagate along
these before mark offsets are finished.")

(defun fontsloth-shape-apply-cursive (glyphs lookups data)
  "Apply GPOS cursive attachment LOOKUPS to GLYPHS.
Each glyph with an exit anchor joins the next glyph with an entry anchor
that the lookup's flags do not ignore, and the child's vertical offset
follows, which is how HarfBuzz applies the `curs' feature.  DATA
supplies the horizontal advances the adjustment replaces."
  (let* ((result (copy-sequence glyphs))
         (cursive-chains (make-vector (length glyphs) nil))
         (fontsloth-shape--gpos-cursive-chains cursive-chains))
    (dolist (lookup lookups)
      (dotimes (index (length result))
        (fontsloth-shape--apply-cursive-at result index lookup data)))
    (fontsloth-shape--propagate-cursive-offsets result cursive-chains)
    result))

(defun fontsloth-shape-apply-mark-attachment (glyphs lookups &optional data rtl?)
  "Attach mark glyphs in GLYPHS with GPOS LOOKUPS.
DATA supplies the glyph advances used to finish the offsets.  When it is
nil the raw anchor offsets are left as they are.  RTL? selects
HarfBuzz's offset accumulation direction for right-to-left text."
  (let ((result (copy-sequence glyphs))
        (chains (make-vector (length glyphs) nil)))
    (dotimes (index (length result))
      (dolist (lookup lookups)
        (let ((base (pcase (alist-get 'lookup-type lookup)
                      (4 (fontsloth-shape--apply-mark-to-base-at
                          result index lookup))
                      (5 (fontsloth-shape--apply-mark-to-ligature-at
                          result index lookup))
                      (6 (fontsloth-shape--apply-mark-to-mark-at
                          result index lookup)))))
          (when base
            (aset chains index base)))))
    (when data
      (fontsloth-shape--propagate-mark-offsets result chains data rtl?))
    result))

(defun fontsloth-shape--gpos-record-attachment (index base)
  "Record that glyph INDEX attached to BASE in the current GPOS pass."
  (when (and base fontsloth-shape--gpos-chains)
    (aset fontsloth-shape--gpos-chains index base)))

(defun fontsloth-shape--apply-single-pos-at (glyphs index lookup)
  "Apply single adjustment LOOKUP to GLYPHS at INDEX.
Return non-nil when a value record applied."
  (let* ((glyph (nth index glyphs))
         (value
          (cl-loop for subtable across (alist-get 'subtables lookup)
                   for value =
                   (and subtable
                        (fontsloth-shape--single-pos-value
                         subtable
                         (fontsloth-shape-glyph-glyph-id glyph)))
                   when value return value)))
    (when value
      (setcar (nthcdr index glyphs)
              (fontsloth-shape--apply-value-record glyph value))
      t)))

(defun fontsloth-shape--apply-pair-pos-at (glyphs index lookup)
  "Apply pair adjustment LOOKUP to GLYPHS at INDEX.
The second glyph is the next one LOOKUP's flags do not ignore.  Return
non-nil when the pair matched."
  (let* ((glyph (nth index glyphs))
         (second-index (fontsloth-shape--next-position
                        glyphs (1+ index) (fontsloth-shape--lookup-skip lookup)))
         (next (and (< second-index (length glyphs))
                    (nth second-index glyphs)))
         (adjustment
          (and next
               (fontsloth-shape--pair-adjustment
                lookup
                (fontsloth-shape-glyph-glyph-id glyph)
                (fontsloth-shape-glyph-glyph-id next)))))
    (when adjustment
      (when (car adjustment)
        (setcar (nthcdr index glyphs)
                (fontsloth-shape--apply-value-record glyph (car adjustment))))
      (when (cdr adjustment)
        (setcar (nthcdr second-index glyphs)
                (fontsloth-shape--apply-value-record
                 next (cdr adjustment))))
      t)))

(defun fontsloth-shape--base-advance (glyph data)
  "Return GLYPH's advance in the font, before positioning adjustments.
DATA supplies the font metrics.  The x-advance slot always holds the
adjustment added to the font advance, so subtracting it recovers the
base advance."
  (- (fontsloth-shape--glyph-advance glyph data)
     (fontsloth-shape-glyph-x-advance glyph)))

(defun fontsloth-shape--apply-cursive-at (glyphs index lookup data)
  "Apply cursive attachment LOOKUP to GLYPHS at INDEX using DATA.
INDEX is the glyph being visited.  The previous glyph the lookup's flags
do not ignore supplies the exit anchor.  This follows HarfBuzz's
`CursivePosFormat1': the lookup's right-to-left flag chooses the child,
and the advance/offset split is the one HarfBuzz produces, so marks
attached to either glyph inherit the same offsets."
  (when (> index 0)
    (let* ((skip (fontsloth-shape--lookup-skip lookup))
           (previous-index (fontsloth-shape--previous-position
                            glyphs (1- index) skip))
           (previous (and (>= previous-index 0)
                          (nth previous-index glyphs)))
           (glyph (nth index glyphs))
           (pair (and previous
                      (fontsloth-shape--cursive-pair
                       (list lookup) previous glyph))))
      (when pair
        (let* ((exit (car pair))
               (entry (cdr pair))
               (exit-x (fontsloth-shape--anchor-x exit))
               (exit-y (fontsloth-shape--anchor-y exit))
               (entry-x (fontsloth-shape--anchor-x entry))
               (entry-y (fontsloth-shape--anchor-y entry))
               (rtl? (and (alist-get 'right-to-left
                                     (alist-get 'flag lookup))
                          t))
               (previous-offset (fontsloth-shape-glyph-x-offset previous))
               (current-offset (fontsloth-shape-glyph-x-offset glyph))
               child parent)
          (if rtl?
              (progn
                (let ((d (+ exit-x previous-offset)))
                  (setcar (nthcdr previous-index glyphs)
                          (fontsloth-shape--glyph-with-position
                           previous
                           :x-advance (- (fontsloth-shape-glyph-x-advance
                                          previous)
                                         d)
                           :x-offset (- previous-offset d))))
                (setcar (nthcdr index glyphs)
                        (fontsloth-shape--glyph-with-position
                         glyph
                         :x-advance (- (+ entry-x current-offset)
                                       (fontsloth-shape--base-advance
                                        glyph data))))
                (setq child previous-index
                      parent index))
            (setcar (nthcdr previous-index glyphs)
                    (fontsloth-shape--glyph-with-position
                     previous
                     :x-advance (- (+ exit-x previous-offset)
                                   (fontsloth-shape--base-advance
                                    previous data))))
            (let ((d (+ entry-x current-offset)))
              (setcar (nthcdr index glyphs)
                      (fontsloth-shape--glyph-with-position
                       glyph
                       :x-advance (- (fontsloth-shape-glyph-x-advance glyph) d)
                       :x-offset (- current-offset d))))
            (setq child index
                  parent previous-index))
          ;; Cross-direction: the child carries the vertical offset.
          (setcar (nthcdr child glyphs)
                  (fontsloth-shape--glyph-with-position
                   (nth child glyphs)
                   :y-offset (if rtl?
                                 (- entry-y exit-y)
                               (- exit-y entry-y))))
          (when fontsloth-shape--gpos-cursive-chains
            (aset fontsloth-shape--gpos-cursive-chains child parent)
            ;; If the parent was attached to the child, separate them.
            (when (eql (aref fontsloth-shape--gpos-cursive-chains parent)
                       child)
              (aset fontsloth-shape--gpos-cursive-chains parent nil)
              (setcar (nthcdr parent glyphs)
                      (fontsloth-shape--glyph-with-position
                       (nth parent glyphs) :y-offset 0))))
          t)))))

(defun fontsloth-shape--propagate-cursive-offsets (glyphs chains)
  "Add each cursive child's parent offset in GLYPHS.
CHAINS maps a child index to the glyph it attaches to.  Offsets travel
from parent to child, as HarfBuzz's attachment propagation does."
  (let ((done (make-vector (length glyphs) nil)))
    (cl-labels ((resolve (index)
                  (unless (aref done index)
                    (aset done index t)
                    (when-let* ((in-range? (< index (length chains)))
                                (parent (aref chains index)))
                      (resolve parent)
                      (let ((child (nth index glyphs))
                            (parent-glyph (nth parent glyphs)))
                        (setcar (nthcdr index glyphs)
                                (fontsloth-shape--glyph-with-position
                                 child
                                 :y-offset (+ (fontsloth-shape-glyph-y-offset
                                               child)
                                              (fontsloth-shape-glyph-y-offset
                                               parent-glyph)))))))))
      (dotimes (index (length glyphs))
        (resolve index)))))


(defun fontsloth-shape--match-gpos-context-at (glyphs index lookup)
  "Return LOOKUP's matching context subtable at INDEX in GLYPHS, or nil."
  (let ((skip (fontsloth-shape--lookup-skip lookup))
        (type (alist-get 'lookup-type lookup)))
    (cl-loop for subtable across (alist-get 'subtables lookup)
             for match =
             (if (= 8 type)
                 (fontsloth-shape--match-chain-subtable
                  glyphs index subtable skip)
               (fontsloth-shape--match-context-subtable
                glyphs index subtable skip))
             when match return match)))

(defun fontsloth-shape--apply-gpos-records (glyphs index records lookup-list
                                                   data skip)
  "Apply positioning RECORDS to GLYPHS at INDEX in LOOKUP-LIST.
SKIP maps record sequence positions over glyphs the lookup ignores.
Positioning never changes the glyph count, so record positions stay put."
  (let* ((records (append records nil))
         (count (max 1 (1+ (or (cl-loop for record in records
                                        maximize
                                        (alist-get 'sequence-index record))
                                0))))
         (positions (make-vector count nil))
         (position index))
    (dotimes (i count)
      (aset positions i position)
      (setq position (if skip
                         (fontsloth-shape--next-position
                          glyphs (1+ position) skip)
                       (1+ position))))
    (dolist (record records)
      (let ((sequence-index (alist-get 'sequence-index record))
            (lookup-index (alist-get 'lookup-list-index record)))
        (when (and lookup-list
                   (< lookup-index (length lookup-list))
                   (< sequence-index (length positions)))
          (let ((position (aref positions sequence-index)))
            (when position
              (fontsloth-shape--apply-gpos-lookup-at
               glyphs position (aref lookup-list lookup-index)
               lookup-list data))))))
    t))

(defun fontsloth-shape--apply-gpos-lookup-at (glyphs index lookup lookup-list
                                                     data)
  "Apply positioning LOOKUP at INDEX in GLYPHS.
LOOKUP-LIST resolves the records of a contextual lookup.  DATA supplies
the glyph advances cursive attachment needs.  Return non-nil when the
lookup applied."
  (when (and lookup (>= index 0) (< index (length glyphs)))
    (let ((glyph (nth index glyphs)))
      (unless (fontsloth-shape--ignored-p glyph lookup)
        (pcase (alist-get 'lookup-type lookup)
          (1 (fontsloth-shape--apply-single-pos-at glyphs index lookup))
          (2 (fontsloth-shape--apply-pair-pos-at glyphs index lookup))
          (3 (fontsloth-shape--apply-cursive-at glyphs index lookup data))
          (4 (when-let* ((base (fontsloth-shape--apply-mark-to-base-at
                                glyphs index lookup)))
               (fontsloth-shape--gpos-record-attachment index base)
               t))
          (5 (when-let* ((base (fontsloth-shape--apply-mark-to-ligature-at
                                glyphs index lookup)))
               (fontsloth-shape--gpos-record-attachment index base)
               t))
          (6 (when-let* ((base (fontsloth-shape--apply-mark-to-mark-at
                                glyphs index lookup)))
               (fontsloth-shape--gpos-record-attachment index base)
               t))
          ((or 7 8)
           (when-let* ((match (fontsloth-shape--match-gpos-context-at
                               glyphs index lookup))
                       ((< fontsloth-shape--gpos-nested-depth 8)))
             (let ((fontsloth-shape--gpos-nested-depth
                    (1+ fontsloth-shape--gpos-nested-depth)))
               (fontsloth-shape--apply-gpos-records
                glyphs index (alist-get 'subst-lookup-records match)
                lookup-list data (fontsloth-shape--lookup-skip lookup)))))
          (_ nil))))))

(defun fontsloth-shape-apply-gpos (glyphs lookups lookup-list data rtl?)
  "Apply GPOS LOOKUPS to GLYPHS in lookup order.
LOOKUP-LIST is the font's full GPOS lookup vector, which contextual
lookup records index into.  DATA supplies advances for cursive
attachment and mark propagation.  RTL? selects the propagation
direction.  Mark offsets are finished after every lookup has run, as
HarfBuzz does."
  (let* ((result (copy-sequence glyphs))
         (chains (make-vector (length glyphs) nil))
         (cursive-chains (make-vector (length glyphs) nil))
         (fontsloth-shape--gpos-chains chains)
         (fontsloth-shape--gpos-cursive-chains cursive-chains))
    (dolist (lookup lookups)
      (dotimes (index (length result))
        (fontsloth-shape--apply-gpos-lookup-at
         result index lookup lookup-list data)))
    (fontsloth-shape--propagate-cursive-offsets result cursive-chains)
    (when data
      (fontsloth-shape--propagate-mark-offsets result chains data rtl?))
    result))

(defun fontsloth-shape--clusters (text)
  "Return a vector of cluster starts for TEXT.
Combining marks (Mn, Mc, and Me) share the cluster of the preceding
character, matching HarfBuzz's default cluster level."
  (let* ((n (length text))
         (clusters (make-vector n 0)))
    (dotimes (i n)
      (let* ((character (aref text i))
             (mark? (memq (get-char-code-property character 'general-category)
                          '(Mn Mc Me))))
        (aset clusters i
              (if (and mark? (> i 0))
                  (aref clusters (1- i))
                i))))
    clusters))

(defconst fontsloth-shape--syllabic-category-ranges
  (vconcat fontsloth-shape-indic-syllabic-categories)
  "`fontsloth-shape-indic-syllabic-categories' as a vector.
The vector makes the bisection below cheap.  The generated table stays a
list so it stays readable and diff-friendly.")

(defconst fontsloth-shape--positional-category-ranges
  (vconcat fontsloth-shape-indic-positional-categories)
  "`fontsloth-shape-indic-positional-categories' as a vector.")

(defun fontsloth-shape--range-category (ranges character)
  "Return the category CHARACTER falls in within RANGES, or nil.
RANGES is a vector of (LOW HIGH CATEGORY) triples in ascending,
non-overlapping order, so the lookup bisects: O(log n) code point
comparisons per call, with no consing."
  (let ((low 0)
        (high (1- (length ranges)))
        (category nil))
    (while (and (null category) (<= low high))
      (let ((range (aref ranges (/ (+ low high) 2))))
        (cond ((< character (nth 0 range))
               (setq high (1- (/ (+ low high) 2))))
              ((> character (nth 1 range))
               (setq low (1+ (/ (+ low high) 2))))
              (t (setq category (nth 2 range))))))
    category))

(defun fontsloth-shape--indic-syllabic-category (character)
  "Return CHARACTER's Indic_Syllabic_Category, or nil."
  (fontsloth-shape--range-category fontsloth-shape--syllabic-category-ranges
                                   character))

(defun fontsloth-shape--indic-positional-category (character)
  "Return CHARACTER's Indic_Positional_Category, or nil."
  (fontsloth-shape--range-category fontsloth-shape--positional-category-ranges
                                   character))

(defun fontsloth-shape--pre-base-p (character)
  "Return non-nil when CHARACTER renders before its base.
Indic_Positional_Category spells that as a name containing \"Left\":
Left, Left_And_Right, Top_And_Left, Bottom_And_Left,
Top_And_Bottom_And_Left, and Visual_Order_Left.  This replaces the
per-script matra list the shaper used to carry.

A two-part sign whose category is Left_And_Right is not pre-base itself:
the shaper splits it into the part that leads and the part that stays
after the base, so the sign as stored does not move.  The keys of
`fontsloth-shape--use-decompositions' are exactly those signs."
  (let ((category (fontsloth-shape--indic-positional-category character)))
    (and category
         (not (assq character fontsloth-shape--use-decompositions))
         (string-match-p "Left" (symbol-name category)))))

(defun fontsloth-shape--indic-halant-p (character)
  "Return non-nil when CHARACTER is a stacker: a halant, virama, or coeng.
Indic_Syllabic_Category has the two stacker categories, which separates
them from a killer such as MYANMAR SIGN ASAT (Pure_Killer) that only
kills a vowel.  Name matching cannot do that: Khmer spells its stacker
COENG and Tibetan spells its halanta without the word VIRAMA."
    (memq (fontsloth-shape--indic-syllabic-category character)
          '(Virama Invisible_Stacker)))

(defun fontsloth-shape--indic-mark-character-p (character)
  "Return non-nil when CHARACTER is a combining mark or a joiner."
  (or (memq (get-char-code-property character 'general-category)
            '(Mn Mc Me))
      (memq character '(#x200C #x200D))))

(defun fontsloth-shape--canonical-decomposition (character)
  "Return CHARACTER's canonical decomposition, or nil.
Compatibility decompositions are ignored, matching HarfBuzz, which only
splits characters on their canonical decomposition."
  (let ((decomposition (get-char-code-property character 'decomposition)))
    (when (and (listp decomposition)
               (cl-every #'characterp decomposition))
      decomposition)))

(defun fontsloth-shape--decompose-p (font character)
  "Return non-nil when CHARACTER should be split before shaping with FONT.
HarfBuzz splits a character on its canonical decomposition when FONT
cannot map it, and always for two-part Indic vowel signs whose parts are
spacing marks, because the split is what carries the reordering."
  (let ((parts (fontsloth-shape--canonical-decomposition character)))
    (and parts
         (or (null (fontsloth-font-glyph-id font character))
             (cl-some (lambda (part)
                        (memq (get-char-code-property part 'general-category)
                              '(Mc Me)))
                      (cdr parts))))))

(defun fontsloth-shape--decompose-character (font character)
  "Return the parts to shape for CHARACTER with FONT.
HarfBuzz keeps a character whole unless FONT cannot map it and maps
every part of its canonical decomposition, so a composed character the
font lacks is still shaped from parts that exist."
  (let ((parts (fontsloth-shape--canonical-decomposition character)))
    (if (and parts
             (null (fontsloth-font-glyph-id font character))
             (cl-every (lambda (part) (fontsloth-font-glyph-id font part))
                       parts))
        parts
      (list character))))

(defun fontsloth-shape--composed-character (font starter mark)
  "Return STARTER and MARK composed into one character for FONT, or nil.
Composition needs FONT to map the composed character, which is what
HarfBuzz requires before it merges a base and its mark."
  (let ((composed (ucs-normalize-NFC-string (string starter mark))))
    (when (and (= 1 (length composed))
               (fontsloth-font-glyph-id font (aref composed 0)))
      (aref composed 0))))

(defconst fontsloth-shape--modified-combining-classes
  (let ((classes (make-vector 256 0)))
    (dotimes (class 256)
      (aset classes class class))
    ;; HarfBuzz's `_hb_modified_combining_class': only these classes
    ;; differ from their Unicode value.
    (dolist (pair '((10 . 22) (11 . 15) (12 . 16) (13 . 17) (14 . 23)
                    (15 . 18) (16 . 19) (17 . 20) (18 . 21) (19 . 14)
                    (20 . 24) (21 . 12) (22 . 25) (23 . 13) (24 . 10)
                    (25 . 11) (26 . 26)
                    (27 . 28) (28 . 29) (29 . 30) (30 . 31) (31 . 32)
                    (32 . 33) (33 . 27)
                    (84 . 4) (91 . 5) (103 . 3)
                    (130 . 132) (132 . 131)))
      (aset classes (car pair) (cdr pair)))
    classes)
  "HarfBuzz's modified combining class table, indexed by Unicode class.
Hebrew classes 10-26 are permuted into the SBL Hebrew order, Arabic
classes 27-33 move shadda (33) ahead of the vowels, Telugu 84 and 91
become 4 and 5, Thai 103 becomes 3, and Tibetan 130 and 132 swap through
131.  Every other class maps to itself.")

(defconst fontsloth-shape--arabic-modifier-combining-marks
  '(#x0654 #x0655 #x0658 #x06DC #x06E3 #x06E7 #x06E8
    #x08CA #x08CB #x08CD #x08CE #x08CF #x08D3 #x08F3
    #x10EF4 #x10EF6 #x10EF9)
  "Unicode Modifier_Combining_Marks HarfBuzz moves to a mark run's front.
HarfBuzz's Arabic shaper moves these ahead of the other marks so they are
positioned before the vowel they modify.")

(defun fontsloth-shape--modified-combining-class (character)
  "Return CHARACTER's combining class as HarfBuzz adjusts it.
HarfBuzz reorders Hebrew, Arabic, Telugu, Thai, and Tibetan marks through
`fontsloth-shape--modified-combining-classes', and special-cases three
characters: SAKOT and PADMA sort after the vowel marks, while TSA-PHRU
sorts before U+0F74."
  (pcase character
    (#x1A60 254)
    (#x0FC6 254)
    (#x0F39 127)
    (_ (aref fontsloth-shape--modified-combining-classes
             (or (get-char-code-property character
                                         'canonical-combining-class)
                 0)))))

(defun fontsloth-shape--reorder-arabic-modifier-marks (items)
  "Return the mark run ITEMS with its Modifier_Combining_Marks first.
ITEMS is a list of (CHARACTER . SOURCE) conses whose modified combining
classes are non-zero and already sorted.  HarfBuzz moves the modifier
combining marks of the ccc-220 group and then those of the ccc-230 group
to the front of the run, so a hamza above precedes the vowel it combines
with.  Only a mark run that starts with such a mark is moved, matching
`reorder_marks_arabic' in HarfBuzz's Arabic shaper.  The moved marks are
not renumbered (HarfBuzz gives them classes 25 and 26) because nothing
later in this pipeline consults the class order."
  (let ((run (vconcat items))
        (start 0)
        (index 0))
    (dolist (class '(220 230))
      (while (and (< index (length run))
                  (< (fontsloth-shape--modified-combining-class
                      (car (aref run index)))
                     class))
        (setq index (1+ index)))
      (when (and (< index (length run))
                 (= (fontsloth-shape--modified-combining-class
                     (car (aref run index)))
                    class))
        (let ((end index))
          (while (and (< end (length run))
                      (= (fontsloth-shape--modified-combining-class
                          (car (aref run end)))
                         class)
                      (memq (car (aref run end))
                            fontsloth-shape--arabic-modifier-combining-marks))
            (setq end (1+ end)))
          (unless (= index end)
            (let ((moved (cl-subseq run index end)))
              (setq run (vconcat (cl-subseq run 0 start)
                                 moved
                                 (cl-subseq run start index)
                                 (cl-subseq run end)))
              (setq start (+ start (length moved))
                    index end))))))
    (append run nil)))

(defun fontsloth-shape--reorder-combining-marks (items &optional script)
  "Return ITEMS with each run of combining marks stably sorted.
ITEMS is a list of (CHARACTER . SOURCE) conses in logical order.  A run
is the sequence of characters with a non-zero modified combining class.
HarfBuzz's normalizer sorts every run for every script, and for SCRIPT
`arab' the Arabic shaper then moves its Modifier_Combining_Marks to the
run's start.  SOURCE moves with its character."
  (let (result run)
    (cl-flet ((flush ()
                (when run
                  (let ((sorted
                         (mapcar #'cdr
                                 (cl-stable-sort (reverse run) #'<
                                                 :key #'car))))
                    (dolist (item (if (equal script "arab")
                                      (fontsloth-shape--reorder-arabic-modifier-marks
                                       sorted)
                                    sorted))
                      (push item result)))
                  (setq run nil))))
      (dolist (item items)
        (let ((class (fontsloth-shape--modified-combining-class (car item))))
          (if (> class 0)
              (push (cons class item) run)
            (flush)
            (push item result))))
      (flush))
    (nreverse result)))

(defun fontsloth-shape--normalized-text (font text &optional script)
  "Return (TEXT . SOURCE-OF) with canonical normalization for FONT.
A character the font cannot map is split into the parts of its canonical
decomposition when the font maps all of them, and a base plus a following
mark are composed back when the font maps the composed character, which
is what HarfBuzz's composed-diacritics normalization does.  Mark runs
are reordered for every script the way HarfBuzz normalizes them, before
composition.  SOURCE-OF maps each index of the result to the original
text."
  (let (characters sources)
    (dotimes (index (length text))
      (dolist (part (fontsloth-shape--decompose-character font (aref text index)))
        (push part characters)
        (push index sources)))
    (let* ((pairs (cl-mapcar #'cons (nreverse characters) (nreverse sources)))
           (pairs (fontsloth-shape--reorder-combining-marks pairs script))
           (result nil)
           (result-sources nil)
           (remaining (mapcar #'car pairs))
           (remaining-sources (mapcar #'cdr pairs)))
      (while remaining
        (let* ((character (car remaining))
               (source (car remaining-sources))
               (previous (car result))
               (composed (and previous
                              (not (fontsloth-shape--indic-mark-character-p
                                    previous))
                              (fontsloth-shape--indic-mark-character-p
                               character)
                              (fontsloth-shape--composed-character
                               font previous character))))
          (if composed
              (setcar result composed)
            (push character result)
            (push source result-sources)))
        (setq remaining (cdr remaining)
              remaining-sources (cdr remaining-sources)))
      (cons (apply #'string (nreverse result))
            (vconcat (nreverse result-sources))))))

(defun fontsloth-shape--use-decomposition (font character)
  "Return the parts CHARACTER should be shaped from with FONT in a USE run.
A two-part vowel sign splits into its pre-base part and the sign itself
when FONT maps both, which is what HarfBuzz's USE shaper requires before
it splits one."
  (when-let* ((left (cadr (assq character fontsloth-shape--use-decompositions)))
              ((fontsloth-font-glyph-id font left))
              ((fontsloth-font-glyph-id font character)))
    (list left character)))

(defun fontsloth-shape--decomposed-text (font text &optional script)
  "Return (TEXT . SOURCE-OF) splitting the characters FONT should split.
Two-part Indic vowel signs are single code points that render as a left
and a right glyph, so they are split into their canonical parts.  A
character the font cannot map is split as well.  USE scripts split their
two-part vowel signs the way the USE shaper does.  See
`fontsloth-shape--use-decompositions'.  Mark runs are then reordered for
SCRIPT the way HarfBuzz's normalizer sorts them.  SOURCE-OF maps each
index of the result back to the original text, which keeps clusters
pointing at the source."
  (let ((use? (and (member script fontsloth-shape-use-scripts) t))
        characters source-of)
    (dotimes (character-index (length text))
      (let* ((character (aref text character-index))
             (parts (if use?
                        (fontsloth-shape--use-decomposition font character)
                      (and (fontsloth-shape--decompose-p font character)
                           (fontsloth-shape--canonical-decomposition
                            character)))))
        (dolist (part (or parts (list character)))
          (push part characters)
          (push character-index source-of))))
    (let ((pairs (fontsloth-shape--reorder-combining-marks
                  (cl-mapcar #'cons (nreverse characters)
                             (nreverse source-of))
                  script)))
      (cons (apply #'string (mapcar #'car pairs))
            (vconcat (mapcar #'cdr pairs))))))

(defun fontsloth-shape--indic-syllables (text)
  "Return the syllable ranges of TEXT as a list of (START . END).
A syllable starts at any character and continues through combining
marks, joiners, and any character that follows a halant.  This is the
coarse segmentation HarfBuzz's Indic shaper starts from.  It is enough to
scope reordering.  Dotted circles are inserted separately by
`fontsloth-shape--insert-dotted-circles'."
  (let ((n (length text))
        (index 0)
        syllables)
    (while (< index n)
      (let ((start index)
            halant)
        (setq index (1+ index))
        (let ((continue t))
          (while (and continue (< index n))
            (let ((character (aref text index)))
              (cond
               ((memq character '(#x200C #x200D))
                (setq index (1+ index)))
               ((fontsloth-shape--indic-mark-character-p character)
                (setq halant (fontsloth-shape--indic-halant-p character)
                      index (1+ index)))
               (halant
                (setq halant nil
                      index (1+ index)))
               (t (setq continue nil))))))
        (push (cons start index) syllables)))
    (nreverse syllables)))

(defun fontsloth-shape--syllable-start-vector (text syllables)
  "Return a vector mapping each TEXT index to its syllable start.
SYLLABLES is the list of syllable ranges."
  (let ((starts (make-vector (length text) nil)))
    (dolist (syllable syllables)
      (cl-loop for index from (car syllable) below (cdr syllable)
               do (aset starts index (car syllable))))
    starts))

(defun fontsloth-shape--syllable-base (text syllable)
  "Return the source index of SYLLABLE's base character in TEXT.
The base is the last consonant that a halant does not follow.  When every
consonant is followed by one, as in a syllable-final consonant plus
halant, the last consonant is the base.  A syllable without consonants
falls back to its first character."
  (let ((end (cdr syllable))
        (base nil)
        (last nil))
    (cl-loop for index from (car syllable) below end
             for character = (aref text index)
             do (when (eq (get-char-code-property character 'general-category)
                          'Lo)
                  (setq last index)
                  (unless (and (< (1+ index) end)
                               (fontsloth-shape--indic-halant-p
                                (aref text (1+ index))))
                    (setq base index))))
    (or base last (car syllable))))

(defun fontsloth-shape--syllable-bases (text syllables)
  "Return a hash mapping each syllable start to its base source index.
TEXT is the shaped text and SYLLABLES its ranges."
  (let ((bases (make-hash-table :test 'eq)))
    (dolist (syllable syllables)
      (puthash (car syllable)
               (fontsloth-shape--syllable-base text syllable)
               bases))
    bases))

(defconst fontsloth-shape-indic-feature-positions
  '(("half" . before-base) ("init" . word-start))
  "Indic features that only apply at one position in a syllable.
`half` forms only belong to consonants before the base: a syllable-final
consonant plus halant keeps both glyphs, as in Devanagari क्.  `init` is
a word-initial feature: HarfBuzz applies it to the first glyph of each
whitespace-delimited word only, not to every syllable of the word.

The presentation features (`pres', `abvs', `blws', `psts', `haln') are
not listed because HarfBuzz treats them as global: their rules often
start at the base and still substitute a pre-base glyph, so restricting
them by position would lose those substitutions.  The features that
select or move the base (`rphf', `pref', `blwf', `abvf', `pstf', `vatu',
`cjct', `nukt', `akhn') are global for the same reason.")

(defvar fontsloth-shape--position-gate nil
  "Per-glyph permission vector for the lookup being applied, or nil.
`fontsloth-shape--gated-p' consults it so a feature such as `half' can be
restricted to the glyphs before a syllable's base.")

(defun fontsloth-shape--gated-p (index)
  "Return non-nil when a lookup may apply at INDEX."
  (or (null fontsloth-shape--position-gate)
      (aref fontsloth-shape--position-gate index)))

(defun fontsloth-shape--space-character-p (character)
  "Return non-nil when CHARACTER separates words."
  (memq (get-char-code-property character 'general-category)
        '(Zs Zl Zp Cc)))

(defun fontsloth-shape--word-start-vector (text)
  "Return a vector mapping each TEXT index to the start of its word."
  (let* ((n (length text))
         (starts (make-vector n 0))
         (current 0))
    (dotimes (index n)
      (when (and (> index 0)
                 (fontsloth-shape--space-character-p (aref text (1- index))))
        (setq current index))
      (aset starts index current))
    starts))

(defun fontsloth-shape--feature-gate (lookup glyphs text syllable-of bases)
  "Return a per-glyph permission vector for LOOKUP, or nil when unmasked.
GLYPHS is the current glyph list, TEXT the shaped text, SYLLABLE-OF maps
a source index to its syllable start, and BASES maps a syllable start to
its base source index.  The vector is parallel to GLYPHS."
  (let ((position (cdr (assoc (alist-get 'feature-tag lookup)
                              fontsloth-shape-indic-feature-positions))))
    (when position
      (let ((gate (make-vector (length glyphs) nil))
            (seen (make-hash-table :test 'eq))
            (words (fontsloth-shape--word-start-vector text)))
        (dotimes (index (length glyphs))
          (let* ((glyph (nth index glyphs))
                 (source (fontsloth-shape-glyph-source glyph))
                 (start (aref syllable-of source))
                 (base (gethash start bases))
                 (word (aref words source)))
            (aset gate index
                  (pcase position
                    ('before-base (< source base))
                    ('after-base (>= source base))
                    ('word-start
                     (unless (gethash word seen)
                       (puthash word t seen)
                       t))))))
        gate))))

(defun fontsloth-shape-apply-indic-lookups (glyphs lookups text syllable-of
                                                  bases lookup-list)
  "Apply INDIC LOOKUPS to GLYPHS, gating each feature by syllable position.
TEXT, SYLLABLE-OF and BASES describe the shaped text and its syllables."
  (let ((result glyphs))
    (dolist (lookup lookups result)
      (let ((fontsloth-shape--position-gate
             (fontsloth-shape--feature-gate
              lookup result text syllable-of bases)))
        (setq result (fontsloth-shape-apply-lookup result lookup lookup-list))))))

(defun fontsloth-shape--glyph-syllable-blocks (glyphs syllable-of)
  "Split GLYPHS into per-syllable blocks, in source order.
SYLLABLE-OF maps a source index to its syllable start.  Shaping never
moves a glyph across a syllable boundary, so the glyphs of a syllable
stay adjacent."
  (let (blocks block current)
    (dolist (glyph glyphs)
      (let ((start (aref syllable-of
                         (fontsloth-shape-glyph-source glyph))))
        (unless (eql start current)
          (when block
            (push (nreverse block) blocks))
          (setq block nil
                current start)))
      (push glyph block))
    (when block
      (push (nreverse block) blocks))
    (nreverse blocks)))

(defun fontsloth-shape--insert-dotted-circles (glyphs text syllable-of font)
  "Insert a dotted circle into GLYPHS at the start of every syllable with no base.
A syllable that begins with a combining mark has nothing for its marks to
attach to, so HarfBuzz inserts U+25CC when FONT has a glyph for it.
TEXT is the shaped text and SYLLABLE-OF maps a source index to its
syllable start."
  (let ((dotted-id (fontsloth-font-glyph-id font fontsloth-shape--dotted-circle)))
    (if (null dotted-id)
        glyphs
      (apply #'append
             (mapcar
              (lambda (block)
                (let ((first (car block)))
                  (if (and first
                           (fontsloth-shape--indic-mark-character-p
                            (aref text (fontsloth-shape-glyph-source first))))
                      (cons (fontsloth-shape-glyph-create
                             :glyph-id dotted-id
                             :cluster (fontsloth-shape-glyph-cluster first)
                             :source (fontsloth-shape-glyph-source first)
                             :inserted? t)
                            block)
                    block)))
              (fontsloth-shape--glyph-syllable-blocks glyphs syllable-of))))))

(defun fontsloth-shape--set-cluster (glyph cluster)
  "Set GLYPH's cluster to CLUSTER and return GLYPH."
  (setf (fontsloth-shape-glyph-cluster glyph) cluster)
  glyph)

(defun fontsloth-shape--merge-cluster-range (glyphs)
  "Give every glyph in GLYPHS the lowest cluster among them."
  (let ((cluster (cl-loop for glyph in glyphs
                          minimize (fontsloth-shape-glyph-cluster glyph))))
    (mapcar (lambda (glyph)
              (fontsloth-shape--set-cluster glyph cluster))
            glyphs)))

(defun fontsloth-shape--reorder-left-matras (glyphs text syllable-of script)
  "Move pre-base matras of SCRIPT to the start of their syllable in GLYPHS.
TEXT is the shaped text and SYLLABLE-OF maps a source index to its
syllable start.  HarfBuzz performs this reordering after the conjunct
and half-form features and before the presentation features."
  (ignore script)
  (apply #'append
         (mapcar
          (lambda (block)
            (let (matras others)
              (dolist (glyph block)
                (if (and (not (fontsloth-shape-glyph-inserted? glyph))
                         (fontsloth-shape--pre-base-p
                          (aref text (fontsloth-shape-glyph-source glyph))))
                    (push glyph matras)
                  (push glyph others)))
              (let ((moved (nreverse matras))
                    (rest (nreverse others)))
                (if (null moved)
                    rest
                  ;; HarfBuzz merges the clusters of a reordered matra and
                  ;; the glyphs it crosses, so the syllable shares one.
                  (let ((cluster
                         (cl-loop for glyph in (append moved rest)
                                  minimize (fontsloth-shape-glyph-cluster glyph))))
                    (mapcar (lambda (glyph)
                              (fontsloth-shape--set-cluster glyph cluster))
                            (append moved rest)))))))
          (fontsloth-shape--glyph-syllable-blocks glyphs syllable-of))))

(defun fontsloth-shape--reorder-pref (glyphs text syllable-of script)
  "Move pre-base reordering consonant forms to the front of their syllable.
GLYPHS is the glyph list, TEXT the shaped text, SYLLABLE-OF maps source
indices to syllable starts, and SCRIPT selects the shaper.  HarfBuzz
applies the `pref' form before the base but after any pre-base matras,
so the form moves to just past the leading matras.  The moved glyph and
the glyphs it crosses share the lowest cluster."
  (ignore script)
  (apply #'append
         (mapcar
          (lambda (block)
            (let ((index (cl-position "pref" block
                                      :key #'fontsloth-shape-glyph-form
                                      :test #'equal)))
              (if (null index)
                  block
                (let* ((glyph (nth index block))
                       (rest (append (cl-subseq block 0 index)
                                     (nthcdr (1+ index) block)))
                       (lead (cl-loop for other in rest
                                      while (fontsloth-shape--pre-base-p
                                             (aref text
                                                   (fontsloth-shape-glyph-source
                                                    other)))
                                      collect other))
                       (tail (nthcdr (length lead) rest))
                       (cluster (cl-loop for other in (cons glyph lead)
                                         minimize (fontsloth-shape-glyph-cluster
                                                   other))))
                  (append (mapcar (lambda (other)
                                    (fontsloth-shape--set-cluster other cluster))
                                  lead)
                          (list (fontsloth-shape--set-cluster glyph cluster))
                          tail)))))
          (fontsloth-shape--glyph-syllable-blocks glyphs syllable-of))))

(defconst fontsloth-shape--use-preceding-rephas
  '(("mymr" . (#x1004)))
  "Syllable-initial letters whose cluster becomes a repha in USE.
Myanmar spells kinzi as NGA + ASAT + VIRAMA: the font ligates the whole
cluster into one glyph, and that glyph belongs after the base, sharing
its cluster, rather than where the ligature first formed.  Unicode's
Consonant_Preceding_Repha does not list these letters, so the script
lists them here.")

(defun fontsloth-shape--use-reordering-pair-p (text first second script)
  "Return non-nil when FIRST and SECOND lead their syllable in SCRIPT.
TEXT is the shaped text, FIRST is a stacker glyph and SECOND the letter
it stacks, and SCRIPT lists that letter in
`fontsloth-shape--use-reordering-consonants'."
  (let ((stacker (aref text (fontsloth-shape-glyph-source first)))
        (letter (aref text (fontsloth-shape-glyph-source second))))
    (and (fontsloth-shape--indic-halant-p stacker)
         (memq letter
               (cdr (assoc script
                           fontsloth-shape--use-reordering-consonants))))))

(defun fontsloth-shape--reorder-use-block (block text script)
  "Move BLOCK's pre-base items to the front the way the USE shaper does.
TEXT is the shaped text and SCRIPT selects the USE shaper.  Pre-base
vowel signs and a stacker plus reordering consonant pair lead the
syllable.  Each item moves to the front in turn, so they end up in
reverse logical order, and a syllable that moves something shares one
cluster, as HarfBuzz merges the glyphs it reorders across."
  (let (pre others
        (cell block))
    (while cell
      (let ((glyph (car cell))
            (next (cadr cell)))
        (cond
         ((or (fontsloth-shape--pre-base-p
               (aref text (fontsloth-shape-glyph-source glyph)))
              ;; The `pref' feature has already fused a stacker pair such
              ;; as Khmer COENG + RA into one glyph that leads the syllable.
              (equal (fontsloth-shape-glyph-form glyph) "pref"))
          (push (list glyph) pre)
          (setq cell (cdr cell)))
         ((and next
               (fontsloth-shape--use-reordering-pair-p
                text glyph next script))
          (push (list glyph next) pre)
          (setq cell (cddr cell)))
         (t
          (push glyph others)
          (setq cell (cdr cell))))))
    (setq others (nreverse others))
    (let ((moved (apply #'append pre)))
      (if moved
          (fontsloth-shape--merge-cluster-range (append moved others))
        others))))

(defun fontsloth-shape--move-after-base (moved rest &optional first-base)
  "Return REST with MOVED spliced in after a non-mark glyph.
FIRST-BASE puts MOVED after the first non-mark glyph, which keeps a
repha ahead of the post-base marks that follow the base.  Otherwise it
puts MOVED after the last one.  The moved glyphs and the glyphs they
cross share the lowest cluster, as HarfBuzz merges the clusters it
reorders across."
  (let ((base-index
         (cl-loop for other in rest
                  for position from 0
                  when (/= 3 (fontsloth-shape--glyph-class
                              (fontsloth-shape-glyph-glyph-id other)))
                  collect position into indices
                  finally return (if first-base
                                     (car indices)
                                   (car (last indices))))))
    (if (null base-index)
        (append moved rest)
      (let* ((head (cl-subseq rest 0 (1+ base-index)))
             (tail (nthcdr (1+ base-index) rest))
             (cluster (cl-loop for glyph in (append moved head)
                               minimize (fontsloth-shape-glyph-cluster glyph))))
        (append (mapcar (lambda (glyph)
                          (fontsloth-shape--set-cluster glyph cluster))
                        head)
                (mapcar (lambda (glyph)
                          (fontsloth-shape--set-cluster glyph cluster))
                        moved)
                tail)))))

(defun fontsloth-shape--reorder-use-repha-block (block text script)
  "Move BLOCK's repha cluster after its base.
TEXT is the shaped text and SCRIPT selects the USE shaper.  A repha
cluster starts a syllable with a letter listed in
`fontsloth-shape--use-preceding-rephas' together with the marks that
follow it, and it needs a stacker in that cluster: NGA on its own, or
NGA plus a vowel sign, is an ordinary base.  The cluster moves before
the presentation features ligate it, so the ligature forms in its new
place, as HarfBuzz's reorder_use does."
  (let* ((first (car block))
         (cluster (cl-loop for glyph in block
                           while (or (eq glyph first)
                                     (= 3 (fontsloth-shape--glyph-class
                                           (fontsloth-shape-glyph-glyph-id
                                            glyph))))
                           collect glyph))
         (rest (nthcdr (length cluster) block)))
    (if (and first
             rest
             (memq (aref text (fontsloth-shape-glyph-source first))
                   (cdr (assoc script fontsloth-shape--use-preceding-rephas)))
             (cl-some (lambda (glyph)
                        (fontsloth-shape--indic-halant-p
                         (aref text (fontsloth-shape-glyph-source glyph))))
                      cluster))
        (fontsloth-shape--move-after-base cluster rest t)
      block)))

(defun fontsloth-shape--reorder-use-rephas (glyphs text syllable-of script)
  "Move each USE repha of GLYPHS after the base of its syllable.
TEXT is the shaped text, SYLLABLE-OF maps source indices to syllable
starts, and SCRIPT selects the shaper.  The repha moves at HarfBuzz's
reordering pause, before the presentation features ligate the cluster."
  (apply #'append
         (mapcar (lambda (block)
                   (fontsloth-shape--reorder-use-repha-block block text script))
                 (fontsloth-shape--glyph-syllable-blocks glyphs syllable-of))))

(defun fontsloth-shape--reorder-use (glyphs text syllable-of script)
  "Reorder each USE syllable of GLYPHS before any GSUB lookup runs.
TEXT is the shaped text, SYLLABLE-OF maps source indices to syllable
starts, and SCRIPT selects the shaper.  HarfBuzz's USE shaper reorders
within the syllable at setup time, so the substitutions see pre-base
vowels and a reordering stacker pair already at the front of their
syllable.  The driver calls this at HarfBuzz's reordering pause, after
the orthographic unit group."
  (apply #'append
         (mapcar (lambda (block)
                   (fontsloth-shape--reorder-use-block block text script))
                 (fontsloth-shape--glyph-syllable-blocks glyphs syllable-of))))

(defun fontsloth-shape--merge-indic-mark-clusters (glyphs text syllable-of
                                                         &optional script)
  "Give each combining mark in GLYPHS the cluster of the glyph before it.
TEXT is the shaped text, SYLLABLE-OF maps source indices to syllable
starts, and SCRIPT is accepted so every reordering step takes the same
arguments.  Only glyphs from the same syllable merge, so a mark that
starts a syllable, or a pre-base matra that has been moved to the front
of one, keeps its own cluster."
  (ignore script)
  (let (previous)
    (dolist (glyph glyphs)
      (when (and previous
                 (fontsloth-shape--indic-mark-character-p
                  (aref text (fontsloth-shape-glyph-source glyph)))
                 (eql (aref syllable-of
                            (fontsloth-shape-glyph-source previous))
                      (aref syllable-of
                            (fontsloth-shape-glyph-source glyph))))
        (fontsloth-shape--set-cluster
         glyph
         (min (fontsloth-shape-glyph-cluster glyph)
              (fontsloth-shape-glyph-cluster previous))))
      (setq previous glyph))
    glyphs))

(defun fontsloth-shape--reorder-reph-block (block)
  "Move a reph glyph in BLOCK after its syllable's base.
A reph is the glyph the `rphf' feature produced.  It moves after the last
non-mark glyph and every glyph it crosses shares the lowest cluster,
matching HarfBuzz's final reordering."
  (let ((index (cl-position "rphf" block
                            :key #'fontsloth-shape-glyph-form
                            :test #'equal)))
    (if (null index)
        block
      (let* ((reph (nth index block))
             (rest (append (cl-subseq block 0 index)
                           (nthcdr (1+ index) block)))
             (base-index
              (cl-loop for glyph in rest
                       for position from 0
                       when (/= 3 (fontsloth-shape--glyph-class
                                   (fontsloth-shape-glyph-glyph-id glyph)))
                       collect position into indices
                       finally return (car (last indices)))))
        (if (null base-index)
            block
          (let* ((head (cl-subseq rest 0 (1+ base-index)))
                 (tail (nthcdr (1+ base-index) rest))
                 (cluster (cl-loop for glyph in (cons reph head)
                                   minimize (fontsloth-shape-glyph-cluster
                                             glyph))))
            (append (mapcar (lambda (glyph)
                              (fontsloth-shape--set-cluster glyph cluster))
                            head)
                    (list (fontsloth-shape--set-cluster reph cluster))
                    tail)))))))

(defun fontsloth-shape--reorder-reph (glyphs text syllable-of &optional script)
  "Move reph glyphs in GLYPHS after their syllable's base.
SYLLABLE-OF maps a source index to its syllable start.  TEXT and SCRIPT
are accepted so every reordering step takes the same arguments."
  (ignore text script)
  (apply #'append
         (mapcar #'fontsloth-shape--reorder-reph-block
                 (fontsloth-shape--glyph-syllable-blocks glyphs syllable-of))))

(defun fontsloth-shape--apply-complex-stages (shaped stages spec shaped-text
                                                     syllable-of bases script
                                                     font lookup-list)
  "Apply STAGES and SPEC's reordering steps to SHAPED.
SPEC is a `fontsloth-shape-complex-shapers' entry.  A step runs after the
stage whose index it names, which is how the family's HarfBuzz pause
points are expressed."
  (let ((gated (plist-get spec :gated))
        (steps (plist-get spec :steps)))
    (setq shaped (fontsloth-shape--insert-dotted-circles
                  shaped shaped-text syllable-of font))
    (cl-loop for stage in stages
             for index from 0
             do (setq shaped
                      (if gated
                          (fontsloth-shape-apply-indic-lookups
                           shaped stage shaped-text syllable-of bases
                           lookup-list)
                        (fontsloth-shape-apply-lookups
                         shaped stage lookup-list)))
             do (dolist (step steps)
                  (when (eql index (car step))
                    (setq shaped (funcall (cadr step) shaped shaped-text
                                          syllable-of script)))))
    shaped))

(defun fontsloth-shape-glyphs (font text &optional script lang feature-tags
                                    ppem)
  "Return shape glyphs for TEXT using FONT's GSUB and GPOS lookups.
SCRIPT and LANG select the language systems.  FEATURE-TAGS is an
alist of (TAG . VALUE) overrides: t or a positive integer enables the
tag, and the integer selects an alternate for alternate substitutions.
Nil or 0 disables it.  Tags without an entry are enabled when listed in
the script's default GSUB set, see
`fontsloth-shape-default-feature-tags-for-script', or, for GPOS, in
`fontsloth-shape-default-gpos-feature-tags'.  The alist applies to both
tables: disabling \"mark\" stops GPOS mark attachment, and enabling a
tag such as \"cpsp\" or \"vkrn\" opts into that GPOS feature.  PPEM is
the pixels-per-em for hinting device tables.  When nil their deltas are
omitted.  Variation-index device deltas use FONT's variation
coordinates either way.

Complex scripts are shaped through
`fontsloth-shape-complex-shapers', which gives each family its feature
stages, position gating, default tags, and the reordering steps to run
at stage boundaries.  Other scripts apply every enabled feature in
lookup-index order.  Complex runs are segmented into syllables, a
syllable with no base gets a dotted circle, and each family's steps move
pre-base items, reph or repha, and merge clusters at the pauses HarfBuzz
takes.  Two-part vowel signs are split into their parts, using the
family's decomposition rules, when the font has no glyph for the
composed character.  GPOS `kern' lookups apply unless FEATURE-TAGS
disables \"kern\".  See `fontsloth-shape-gpos-kern-applied-p' for asking
that question separately."
  (let* ((data (fontsloth--font-data font))
         (script (or script
                     (fontsloth-shape-text-script text)
                     (fontsloth-shape--script-from-characters text)))
         (fontsloth-shape--gdef (fontsloth-shape--gdef-tables data))
         (fontsloth-shape--ligature-id-counter 0)
         (fontsloth-shape--variation-coords
          (fontsloth--font-variation-coords-vector font data))
         (fontsloth-shape--device-ppem (and ppem (round ppem)))
         (fontsloth-shape--units-per-em (fontsloth-font-units-per-em font))
         (spec (fontsloth-shape--complex-shaper script))
         (complex? (and spec t))
         (indic? (and complex?
                      (member script fontsloth-shape-indic-scripts)
                      t))
         (normalized (if complex?
                         (fontsloth-shape--decomposed-text font text script)
                       (fontsloth-shape--normalized-text font text script)))
         (shaped-text (car normalized))
         (source-of (cdr normalized))
         (joining (fontsloth-shape-joining-forms shaped-text))
         (fontsloth-shape--joining-forms?
          (and (member script fontsloth-shape-joining-scripts) t))
         (clusters (fontsloth-shape--clusters shaped-text))
         (glyphs
          (cl-loop for character across shaped-text
                   for index from 0
                   for glyph-id = (or (fontsloth-font-glyph-id font character) 0)
                   for cluster = (aref clusters index)
                   collect (fontsloth-shape-glyph-create
                            :glyph-id glyph-id
                            :cluster (if source-of
                                         (aref source-of cluster)
                                       cluster)
                            :source index
                            :joining (and joining (aref joining index)))))
         (lookup-list (alist-get
                       'lookups
                       (fontsloth-otf--get-table-value
                        'lookup-list "GSUB" data)))
         (stages (fontsloth-shape--lookup-stages
                  data script lang feature-tags))
         (syllables (and complex?
                         (fontsloth-shape--indic-syllables shaped-text)))
         (syllable-of (and complex?
                           (fontsloth-shape--syllable-start-vector
                            shaped-text syllables)))
         (bases (and indic?
                     (fontsloth-shape--syllable-bases shaped-text syllables)))
         (gpos-tags (fontsloth-shape--gpos-feature-tags feature-tags))
         (gpos (fontsloth-shape--gpos-feature-lookups
                data script lang gpos-tags))
         (gpos-lookup-list
          (alist-get 'lookups
                     (fontsloth-otf--get-table-value 'lookup-list "GPOS" data))))
    (let ((shaped glyphs))
      (if complex?
          (setq shaped (fontsloth-shape--apply-complex-stages
                        shaped stages spec shaped-text syllable-of bases
                        script font lookup-list))
        (setq shaped (fontsloth-shape-apply-lookup-stages
                      shaped stages lookup-list)))
      (fontsloth-shape-apply-gpos
       shaped gpos gpos-lookup-list data
       (and (member script fontsloth-shape-rtl-scripts) t)))))

(defun fontsloth-shape-gpos-kern-applied-p (font script lang feature-tags)
  "Return non-nil when shaping FONT applies GPOS `kern' for SCRIPT and LANG.
FEATURE-TAGS is the same feature override alist passed to
`fontsloth-shape-glyphs'.  When this is non-nil the run's advances
already carry the kerning, so the legacy `kern' table is not a
fallback for it."
  (and (fontsloth-shape-feature-value "kern" feature-tags '("kern"))
       (fontsloth-shape--gpos-kern-lookups
        (fontsloth--font-data font) script lang)
       t))

(defconst fontsloth-shape-script-tags
  '((latin . "latn") (greek . "grek") (cyrillic . "cyrl")
    (arabic . "arab") (hebrew . "hebr") (armenian . "armn")
    (georgian . "geor") (devanagari . "deva") (bengali . "beng")
    (thai . "thai") (han . "hani") (kana . "kana") (hangul . "hang")
    (khmer . "khmr") (myanmar . "mymr") (burmese . "mymr") (tamil . "taml")
    (adlam . "adlm")
    ;; Non-joining USE scripts whose shaping needs nothing beyond the
    ;; staged feature list and the category tables.
    (tibetan . "tibt") (javanese . "java") (balinese . "bali")
    (batak . "batk") (buginese . "bugi") (lepcha . "lepc")
    (saurashtra . "saur") (tai-lue . "talu") (grantha . "gran")
    (newa . "newa") (soyombo . "soyo") (zanabazar-square . "zanb")
    (chakma . "cakm") (tai-viet . "tavt") (syloti-nagri . "sylo")
    (tai-le . "tale") (newa . "newa")
    (telugu . "telu") (kannada . "knda") (malayalam . "mlym")
    (gujarati . "gujr") (gurmukhi . "guru") (oriya . "orya")
    (sinhala . "sinh") (lao . "lao ") (tibetan . "tibt"))
  "Emacs script symbols mapped to OpenType script tags.")

(defconst fontsloth-shape--common-categories
  '(Zs Zl Zp Cc Cf Co Cn Cs Nd Nl No Mc Me Mn
    Pc Pd Pe Pf Pi Po Ps Sc Sk Sm So)
  "Unicode general categories treated as Common or Inherited script.")

(defun fontsloth-shape-script-tag (character)
  "Return CHARACTER's OpenType script tag, or nil for Common/Inherited."
  (unless (memq (get-char-code-property character 'general-category)
                fontsloth-shape--common-categories)
    (cdr (assq (aref char-script-table character)
               fontsloth-shape-script-tags))))

(defun fontsloth-shape-text-script (text)
  "Return the first concrete OpenType script tag in TEXT, or nil."
  (cl-loop for character across text
           for tag = (fontsloth-shape-script-tag character)
           when tag return tag))

(defun fontsloth-shape--script-from-characters (text)
  "Return the OpenType script tag of TEXT's first character with a script.
Unlike `fontsloth-shape-text-script' this also considers combining marks,
so a run that begins with a mark still selects its script: HarfBuzz
shapes a detached matra as Indic and gives it a dotted circle."
  (cl-loop for character across text
           for tag = (cdr (assq (aref char-script-table character)
                                fontsloth-shape-script-tags))
           when tag return tag))

(defun fontsloth-shape-script-runs (text)
  "Return script runs for TEXT as (START END SCRIPT-TAG) lists.
Characters whose script is Common or Inherited extend the preceding
run, or the following run when they begin TEXT.  SCRIPT-TAG is nil when
TEXT has no character with a concrete script.  Returns nil for empty
TEXT."
  (when (> (length text) 0)
    (let ((runs nil)
          (start 0)
          (current nil))
      (dotimes (i (length text))
        (let ((tag (fontsloth-shape-script-tag (aref text i))))
          (when tag
            (when (and current (not (equal tag current)))
              (push (list start i current) runs)
              (setq start i))
            (setq current tag))))
      (push (list start (length text) current) runs)
      (let* ((runs (nreverse runs))
             (first (cl-loop for run in runs
                             when (nth 2 run) return (nth 2 run))))
        (mapcar (lambda (run)
                  (list (nth 0 run) (nth 1 run)
                        (or (nth 2 run) first)))
                runs)))))

(defconst fontsloth-shape-joining-types
  '(;; Dual, right, left, join-causing, and transparent characters of
    ;; every joining script in Unicode 17.0.0 ArabicShaping.txt: Arabic,
    ;; Syriac, N'Ko, Thaana, Mandaic, Mongolian, Manichaean, Psalter
    ;; Pahlavi, Sogdian, Old Uyghur, Chorasmian, Adlam, Hanifi Rohingya,
    ;; and the rest.
    (#x0620 #x0620 D)
    (#x0622 #x0625 R)
    (#x0626 #x0626 D)
    (#x0627 #x0627 R)
    (#x0628 #x0628 D)
    (#x0629 #x0629 R)
    (#x062A #x062E D)
    (#x062F #x0632 R)
    (#x0633 #x063F D)
    (#x0640 #x0640 C)
    (#x0641 #x0647 D)
    (#x0648 #x0648 R)
    (#x0649 #x064A D)
    (#x066E #x066F D)
    (#x0671 #x0673 R)
    (#x0675 #x0677 R)
    (#x0678 #x0687 D)
    (#x0688 #x0699 R)
    (#x069A #x06BF D)
    (#x06C0 #x06C0 R)
    (#x06C1 #x06C2 D)
    (#x06C3 #x06CB R)
    (#x06CC #x06CC D)
    (#x06CD #x06CD R)
    (#x06CE #x06CE D)
    (#x06CF #x06CF R)
    (#x06D0 #x06D1 D)
    (#x06D2 #x06D3 R)
    (#x06D5 #x06D5 R)
    (#x06EE #x06EF R)
    (#x06FA #x06FC D)
    (#x06FF #x06FF D)
    (#x070F #x070F T)
    (#x0710 #x0710 R)
    (#x0712 #x0714 D)
    (#x0715 #x0719 R)
    (#x071A #x071D D)
    (#x071E #x071E R)
    (#x071F #x0727 D)
    (#x0728 #x0728 R)
    (#x0729 #x0729 D)
    (#x072A #x072A R)
    (#x072B #x072B D)
    (#x072C #x072C R)
    (#x072D #x072E D)
    (#x072F #x072F R)
    (#x074D #x074D R)
    (#x074E #x0758 D)
    (#x0759 #x075B R)
    (#x075C #x076A D)
    (#x076B #x076C R)
    (#x076D #x0770 D)
    (#x0771 #x0771 R)
    (#x0772 #x0772 D)
    (#x0773 #x0774 R)
    (#x0775 #x0777 D)
    (#x0778 #x0779 R)
    (#x077A #x077F D)
    (#x07CA #x07EA D)
    (#x07FA #x07FA C)
    (#x0840 #x0840 R)
    (#x0841 #x0845 D)
    (#x0846 #x0847 R)
    (#x0848 #x0848 D)
    (#x0849 #x0849 R)
    (#x084A #x0853 D)
    (#x0854 #x0854 R)
    (#x0855 #x0855 D)
    (#x0856 #x0858 R)
    (#x0860 #x0860 D)
    (#x0862 #x0865 D)
    (#x0867 #x0867 R)
    (#x0868 #x0868 D)
    (#x0869 #x086A R)
    (#x0870 #x0882 R)
    (#x0883 #x0885 C)
    (#x0886 #x0886 D)
    (#x0889 #x088D D)
    (#x088E #x088E R)
    (#x088F #x088F D)
    (#x08A0 #x08A9 D)
    (#x08AA #x08AC R)
    (#x08AE #x08AE R)
    (#x08AF #x08B0 D)
    (#x08B1 #x08B2 R)
    (#x08B3 #x08B8 D)
    (#x08B9 #x08B9 R)
    (#x08BA #x08C8 D)
    (#x1807 #x1807 D)
    (#x180A #x180A C)
    (#x1820 #x1878 D)
    (#x1885 #x1886 T)
    (#x1887 #x18A8 D)
    (#x18AA #x18AA D)
    (#x200C #x200C N)
    (#x200D #x200D C)
    (#x200D #x200D C)
    (#xA840 #xA871 D)
    (#xA872 #xA872 L)
    (#x10AC0 #x10AC4 D)
    (#x10AC5 #x10AC5 R)
    (#x10AC7 #x10AC7 R)
    (#x10AC9 #x10ACA R)
    (#x10ACD #x10ACD L)
    (#x10ACE #x10AD2 R)
    (#x10AD3 #x10AD6 D)
    (#x10AD7 #x10AD7 L)
    (#x10AD8 #x10ADC D)
    (#x10ADD #x10ADD R)
    (#x10ADE #x10AE0 D)
    (#x10AE1 #x10AE1 R)
    (#x10AE4 #x10AE4 R)
    (#x10AEB #x10AEE D)
    (#x10AEF #x10AEF R)
    (#x10B80 #x10B80 D)
    (#x10B81 #x10B81 R)
    (#x10B82 #x10B82 D)
    (#x10B83 #x10B85 R)
    (#x10B86 #x10B88 D)
    (#x10B89 #x10B89 R)
    (#x10B8A #x10B8B D)
    (#x10B8C #x10B8C R)
    (#x10B8D #x10B8D D)
    (#x10B8E #x10B8F R)
    (#x10B90 #x10B90 D)
    (#x10B91 #x10B91 R)
    (#x10BA9 #x10BAC R)
    (#x10BAD #x10BAE D)
    (#x10D00 #x10D00 L)
    (#x10D01 #x10D21 D)
    (#x10D22 #x10D22 R)
    (#x10D23 #x10D23 D)
    (#x10EC2 #x10EC2 R)
    (#x10EC3 #x10EC4 D)
    (#x10EC6 #x10EC7 D)
    (#x10F30 #x10F32 D)
    (#x10F33 #x10F33 R)
    (#x10F34 #x10F44 D)
    (#x10F51 #x10F53 D)
    (#x10F54 #x10F54 R)
    (#x10F70 #x10F73 D)
    (#x10F74 #x10F75 R)
    (#x10F76 #x10F81 D)
    (#x10FB0 #x10FB0 D)
    (#x10FB2 #x10FB3 D)
    (#x10FB4 #x10FB6 R)
    (#x10FB8 #x10FB8 D)
    (#x10FB9 #x10FBA R)
    (#x10FBB #x10FBC D)
    (#x10FBD #x10FBD R)
    (#x10FBE #x10FBF D)
    (#x10FC1 #x10FC1 D)
    (#x10FC2 #x10FC3 R)
    (#x10FC4 #x10FC4 D)
    (#x10FC9 #x10FC9 R)
    (#x10FCA #x10FCA D)
    (#x10FCB #x10FCB L)
    (#x1E900 #x1E943 D)
    (#x1E94B #x1E94B T))
  "Joining types as (LOW HIGH TYPE) code point ranges.
TYPE is D dual-joining, R right-joining, L left-joining, C
join-causing, T transparent, or N non-joining.  Characters that are
not listed are non-joining unless they are transparent marks; see
`fontsloth-shape--joining-type'.")

(defun fontsloth-shape--joining-transparent-p (character)
  "Return non-nil when CHARACTER is transparent for Arabic joining.
Marks take no part in joining: they neither join themselves nor break
the sequence their neighbours are in.  This is the DerivedJoiningType
default; characters ArabicShaping.txt lists as transparent, such as
Adlam's kombu, are in `fontsloth-shape-joining-types' instead."
  (memq (get-char-code-property character 'general-category) '(Mn Me)))

(defun fontsloth-shape--joining-type (character)
  "Return CHARACTER's Arabic joining type symbol, or nil."
  (or (cl-loop for (low high type) in fontsloth-shape-joining-types
               when (<= low character high)
               return type)
      (and (fontsloth-shape--joining-transparent-p character) 'T)))

(defun fontsloth-shape-joining-forms (text)
  "Return a vector of Arabic joining forms for TEXT.
Each entry is :isolated, :initial, :medial, :final, or nil for
join-transparent and non-joining characters."
  (let* ((n (length text))
         (types (make-vector n nil))
         (forms (make-vector n nil)))
    (dotimes (i n)
      (aset types i (fontsloth-shape--joining-type (aref text i))))
    (dotimes (i n)
      (let ((type (aref types i)))
        (when (eq type 'T)
          ;; A transparent mark takes the form the joining state expects
          ;; at its position, which HarfBuzz models with the state
          ;; machine's current action: a mark between two letters that
          ;; join each other continues the sequence as medial, while a
          ;; mark that ends or starts one stays unformed.
          (let ((prev (cl-loop for j from (1- i) downto 0
                               for other = (aref types j)
                               when (not (eq other 'T))
                               return other))
                (next (cl-loop for j from (1+ i) below n
                               for other = (aref types j)
                               when (not (eq other 'T))
                               return other)))
            (when (and (memq prev '(D L C)) (memq next '(D R C)))
              (aset forms i :medial))))
        (when (memq type '(D R L))
          ;; A joining sequence reaches only past transparent marks:
          ;; any other character, including a non-joining letter or a
          ;; space, ends it.
          (let ((prev (cl-loop for j from (1- i) downto 0
                               for other = (aref types j)
                               when (not (eq other 'T))
                               return other))
                (next (cl-loop for j from (1+ i) below n
                               for other = (aref types j)
                               when (not (eq other 'T))
                               return other)))
            (let ((joins-prev (memq prev '(D L C)))
                  (joins-next (memq next '(D R C))))
              (aset forms i
                    (cond ((and (eq type 'D) joins-prev joins-next)
                           :medial)
                          ((and (memq type '(D R)) joins-prev) :final)
                          ((and (memq type '(D L)) joins-next) :initial)
                          (t :isolated))))))))
    forms))

(defun fontsloth-shape--mark-to-base-offset (subtable mark-glyph-id base-glyph-id)
  "Return (DX . DY) placing MARK-GLYPH-ID on BASE-GLYPH-ID, or nil.
SUBTABLE is a parsed GPOS mark-to-base subtable."
  (let* ((mark-array (alist-get 'mark-array subtable))
         (base-array (alist-get 'base-array subtable))
         (class-count (alist-get 'class-count subtable))
         (mark-index
          (fontsloth-shape--coverage-index
           (alist-get 'mark-coverage subtable) mark-glyph-id))
         (base-index
          (fontsloth-shape--coverage-index
           (alist-get 'base-coverage subtable) base-glyph-id))
         (records (alist-get 'mark-records mark-array))
         (mark-anchors (alist-get 'anchors mark-array))
         (base-anchors (alist-get 'anchors base-array)))
    (when (and mark-index base-index
               (< mark-index (length records))
               (< mark-index (length mark-anchors)))
      (let* ((class (alist-get 'mark-class (aref records mark-index)))
             (mark-anchor (aref mark-anchors mark-index))
             (base-anchor-index (+ (* base-index class-count) class))
             (base-anchor (and (< base-anchor-index (length base-anchors))
                               (aref base-anchors base-anchor-index))))
        (when (and mark-anchor base-anchor (< class class-count))
          (cons (- (fontsloth-shape--anchor-x base-anchor)
                   (fontsloth-shape--anchor-x mark-anchor))
                (- (fontsloth-shape--anchor-y base-anchor)
                   (fontsloth-shape--anchor-y mark-anchor))))))))

(provide 'fontsloth-shape)
;;; fontsloth-shape.el ends here
