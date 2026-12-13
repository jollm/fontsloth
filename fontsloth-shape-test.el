;;; fontsloth-shape-test.el --- Basic shaping tests -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

;;; Commentary:
;; Tests for shaping: GSUB, GPOS, script analysis, and reordering.

;;; Code:

(require 'ert)
(require 'fontsloth-shape)

(defun fontsloth-shape-test--coverage (&rest glyph-ids)
  (list (cons 'format 1)
        (cons 'glyph-count (length glyph-ids))
        (cons 'glyphs (vconcat glyph-ids))))

(defun fontsloth-shape-test--single-lookup ()
  "Return a type-1 lookup mapping glyph 1 to 101."
  (list (cons 'lookup-type 1)
        (cons 'subtables
              (vector (list (cons 'format 1)
                            (cons 'coverage
                                  (fontsloth-shape-test--coverage 1))
                            (cons 'delta-glyph-id 100))))))

(defun fontsloth-shape-test--multiple-lookup (glyph-id substitutes)
  "Return a type-2 lookup mapping GLYPH-ID to SUBSTITUTES."
  (list (cons 'lookup-type 2)
        (cons 'subtables
              (vector
               (list (cons 'format 1)
                     (cons 'coverage
                           (fontsloth-shape-test--coverage glyph-id))
                     (cons 'sequence-count 1)
                     (cons 'sequences
                           (vector
                            (list (cons 'glyph-count (length substitutes))
                                  (cons 'substitute-glyph-ids
                                        substitutes)))))))))

(defun fontsloth-shape-test--alternate-lookup (glyph-id alternates)
  "Return a type-3 lookup mapping GLYPH-ID to ALTERNATES."
  (list (cons 'lookup-type 3)
        (cons 'subtables
              (vector
               (list (cons 'format 1)
                     (cons 'coverage
                           (fontsloth-shape-test--coverage glyph-id))
                     (cons 'alternate-set-count 1)
                     (cons 'alternate-sets
                           (vector
                            (list (cons 'glyph-count (length alternates))
                                  (cons 'alternate-glyph-ids
                                        alternates)))))))))

(defun fontsloth-shape-test--single-format2-lookup (glyph-id substitute)
  "Return a type-1 format-2 lookup mapping GLYPH-ID to SUBSTITUTE."
  (list (cons 'lookup-type 1)
        (cons 'subtables
              (vector (list (cons 'format 2)
                            (cons 'coverage
                                  (fontsloth-shape-test--coverage glyph-id))
                            (cons 'glyph-count 1)
                            (cons 'substitute-glyph-ids
                                  (vector substitute)))))))

(defun fontsloth-shape-test--nested-lookup ()
  "Return a type-1 format-2 lookup mapping glyph 2 to 200."
  (fontsloth-shape-test--single-format2-lookup 2 200))

(defun fontsloth-shape-test--extension-lookup (type subtable)
  "Return a type-7 extension lookup wrapping SUBTABLE as TYPE."
  (list (cons 'lookup-type 7)
        (cons 'subtables
              (vector (list (cons 'format 1)
                            (cons 'extension-lookup-type type)
                            (cons 'extension-offset 0)
                            (cons 'extension-subtable subtable))))))

(defun fontsloth-shape-test--record-at (sequence-index lookup-list-index)
  (list (cons 'sequence-index sequence-index)
        (cons 'lookup-list-index lookup-list-index)))

(defun fontsloth-shape-test--record ()
  (fontsloth-shape-test--record-at 0 0))

(defun fontsloth-shape-test--chain-rule (backtrack input lookahead)
  (list (cons 'backtrack-glyph-count (length backtrack))
        (cons 'backtrack-sequence (vconcat backtrack))
        (cons 'input-glyph-count (1+ (length input)))
        (cons 'input-sequence (vconcat input))
        (cons 'lookahead-glyph-count (length lookahead))
        (cons 'lookahead-sequence (vconcat lookahead))
        (cons 'subst-count 1)
        (cons 'subst-lookup-records
              (vector (fontsloth-shape-test--record)))))

(defun fontsloth-shape-test--chain-rule-records (records)
  "Return a context-free chain rule carrying RECORDS."
  (list (cons 'backtrack-glyph-count 0)
        (cons 'backtrack-sequence (vector))
        (cons 'input-glyph-count 1)
        (cons 'input-sequence (vector))
        (cons 'lookahead-glyph-count 0)
        (cons 'lookahead-sequence (vector))
        (cons 'subst-count (length records))
        (cons 'subst-lookup-records (vconcat records))))

(defun fontsloth-shape-test--chain-lookup (subtable)
  (list (cons 'lookup-type 6)
        (cons 'subtables (vector subtable))))

(defun fontsloth-shape-test--context-lookup (subtable)
  (list (cons 'lookup-type 5)
        (cons 'subtables (vector subtable))))

(defun fontsloth-shape-test--reverse-chain-lookup (subtable)
  (list (cons 'lookup-type 8)
        (cons 'subtables (vector subtable))))

(defun fontsloth-shape-test--chain-format1-lookup ()
  (fontsloth-shape-test--chain-lookup
   (list (cons 'format 1)
         (cons 'coverage (fontsloth-shape-test--coverage 1))
         (cons 'chain-sub-rule-set-count 1)
         (cons 'chain-sub-rule-sets
               (vector
                (list (cons 'rule-count 1)
                      (cons 'rules
                            (vector (fontsloth-shape-test--chain-rule
                                     (vector 5) nil (vector 6))))))))))

(ert-deftest fontsloth-shape-test-single-substitution ()
  "Substitute glyphs from type-1 lookups and keep their clusters."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 1)))
         (output (fontsloth-shape-apply-single-lookup
                  glyphs (fontsloth-shape-test--single-lookup)))
         (format2 (fontsloth-shape-apply-single-lookup
                   glyphs (fontsloth-shape-test--nested-lookup))))
    (should (= 2 (length output)))
    (should (= 101 (fontsloth-shape-glyph-glyph-id (nth 0 output))))
    (should (= 0 (fontsloth-shape-glyph-cluster (nth 0 output))))
    (should (= 2 (fontsloth-shape-glyph-glyph-id (nth 1 output))))
    (should (= 200 (fontsloth-shape-glyph-glyph-id (nth 1 format2))))))

(ert-deftest fontsloth-shape-test-single-lookup-ignores-other-types ()
  "Leave glyphs unchanged for non-type-1 lookups."
  (let ((glyphs (list (fontsloth-shape-test--glyph 1 0))))
    (should (eq glyphs
                (fontsloth-shape-apply-single-lookup
                 glyphs (list (cons 'lookup-type 4)))))))

(ert-deftest fontsloth-shape-test-multiple-substitution ()
  "Expand one glyph into several type-2 substitutes sharing its cluster."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 1)))
         (output (fontsloth-shape-apply-multiple-lookup
                  glyphs
                  (fontsloth-shape-test--multiple-lookup 1 (vector 7 8)))))
    (should (= 3 (length output)))
    (should (equal '(7 8 2)
                   (mapcar #'fontsloth-shape-glyph-glyph-id output)))
    (should (equal '(0 0 1)
                   (mapcar #'fontsloth-shape-glyph-cluster output)))))

(ert-deftest fontsloth-shape-test-multiple-tracking ()
  "A multiplied glyph records HarfBuzz's MULTIPLIED property.
Outputs without a ligature id get components 0, 1, 2.  A glyph that
already belongs to a ligature keeps its ligature properties.  A single
output is an ordinary replacement and is not multiplied."
  (let* ((source (fontsloth-shape-glyph-create :glyph-id 1 :cluster 0))
         (output (fontsloth-shape-apply-multiple-lookup
                  (list source)
                  (fontsloth-shape-test--multiple-lookup 1 (vector 7 8 9)))))
    (should (equal '(7 8 9)
                   (mapcar #'fontsloth-shape-glyph-glyph-id output)))
    (should (cl-every #'fontsloth-shape-glyph-multiplied? output))
    (should (equal '(0 0 0)
                   (mapcar #'fontsloth-shape-glyph-ligature-id output)))
    (should (equal '(0 0 0)
                   (mapcar #'fontsloth-shape-glyph-ligature-components
                           output)))
    (should (equal '(0 1 2)
                   (mapcar #'fontsloth-shape--glyph-lig-comp output))))
  (let* ((source (fontsloth-shape-glyph-create
                  :glyph-id 1 :cluster 0 :ligature-id 4
                  :ligature-component 2))
         (output (fontsloth-shape-apply-multiple-lookup
                  (list source)
                  (fontsloth-shape-test--multiple-lookup 1 (vector 7 8)))))
    (should (equal '(4 4)
                   (mapcar #'fontsloth-shape-glyph-ligature-id output)))
    (should (equal '(2 2)
                   (mapcar #'fontsloth-shape-glyph-ligature-component
                           output))))
  (let* ((source (fontsloth-shape-test--glyph 1 0))
         (output (fontsloth-shape-apply-multiple-lookup
                  (list source)
                  (fontsloth-shape-test--multiple-lookup 1 (vector 7)))))
    (should (= 1 (length output)))
    (should-not (fontsloth-shape-glyph-multiplied? (car output)))))

(ert-deftest fontsloth-shape-test-alternate-substitution ()
  "Replace a glyph with the first type-3 alternate."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 1)))
         (output (fontsloth-shape-apply-alternate-lookup
                  glyphs
                  (fontsloth-shape-test--alternate-lookup 1 (vector 8 9)))))
    (should (= 2 (length output)))
    (should (= 8 (fontsloth-shape-glyph-glyph-id (nth 0 output))))
    (should (= 0 (fontsloth-shape-glyph-cluster (nth 0 output))))
    (should (= 2 (fontsloth-shape-glyph-glyph-id (nth 1 output))))))

(ert-deftest fontsloth-shape-test-chain-context-nested-multiple ()
  "Expand a type-2 record and shift later contextual records."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 1)))
         (subtable
          (list (cons 'format 1)
                (cons 'coverage (fontsloth-shape-test--coverage 1))
                (cons 'chain-sub-rule-set-count 1)
                (cons 'chain-sub-rule-sets
                      (vector
                       (list (cons 'rule-count 1)
                             (cons 'rules
                                   (vector
                                    (fontsloth-shape-test--chain-rule-records
                                     (list
                                      (fontsloth-shape-test--record-at 0 0)
                                      (fontsloth-shape-test--record-at
                                       1 1))))))))))
         (output (fontsloth-shape-apply-chain-context-lookup
                  glyphs (fontsloth-shape-test--chain-lookup subtable)
                  (vector
                   (fontsloth-shape-test--multiple-lookup 1 (vector 7 8))
                   (fontsloth-shape-test--single-format2-lookup 2 200)))))
    (should (equal '(7 8 200)
                   (mapcar #'fontsloth-shape-glyph-glyph-id output)))))

(ert-deftest fontsloth-shape-test-chain-context-advance-past-expansion ()
  "Advance the chain scan past glyphs a multiple record created."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 1)))
         (applied (fontsloth-shape--apply-chain-records
                   glyphs 0
                   (vector (fontsloth-shape-test--record-at 0 0))
                   (vector
                    (fontsloth-shape-test--multiple-lookup 1 (vector 7 8))))))
    (should (equal '(7 8 2)
                   (mapcar #'fontsloth-shape-glyph-glyph-id (car applied))))
    (should (= 2 (cdr applied)))))

(ert-deftest fontsloth-shape-test-chain-context-format1 ()
  "Apply a format-1 contextual rule with backtrack and lookahead."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 5 0)
                       (fontsloth-shape-test--glyph 1 1)
                       (fontsloth-shape-test--glyph 6 2)))
         (lookup-list (vector (fontsloth-shape-test--single-lookup)))
         (output (fontsloth-shape-apply-chain-context-lookup
                  glyphs (fontsloth-shape-test--chain-format1-lookup)
                  lookup-list))
         (miss (fontsloth-shape-apply-chain-context-lookup
                (list (fontsloth-shape-test--glyph 7 0)
                      (fontsloth-shape-test--glyph 1 1)
                      (fontsloth-shape-test--glyph 6 2))
                (fontsloth-shape-test--chain-format1-lookup)
                lookup-list)))
    (should (= 3 (length output)))
    (should (= 101 (fontsloth-shape-glyph-glyph-id (nth 1 output))))
    (should (= 1 (fontsloth-shape-glyph-cluster (nth 1 output))))
    (should (= 5 (fontsloth-shape-glyph-glyph-id (nth 0 output))))
    (should (= 6 (fontsloth-shape-glyph-glyph-id (nth 2 output))))
    (should (= 1 (fontsloth-shape-glyph-glyph-id (nth 1 miss))))))

(defun fontsloth-shape-test--class-def (start class-value)
  (list (cons 'format 1)
        (cons 'start-glyph-id start)
        (cons 'glyph-count 1)
        (cons 'class-value-array (vector class-value))))

(ert-deftest fontsloth-shape-test-chain-context-format2 ()
  "Apply a format-2 chain class rule."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 10 0)
                       (fontsloth-shape-test--glyph 2 1)
                       (fontsloth-shape-test--glyph 20 2)))
         (subtable (list (cons 'format 2)
                         (cons 'coverage (fontsloth-shape-test--coverage 2))
                         (cons 'backtrack-class-def
                               (fontsloth-shape-test--class-def 10 1))
                         (cons 'input-class-def
                               (fontsloth-shape-test--class-def 20 3))
                         (cons 'chain-sub-class-set-count 1)
                         (cons 'chain-sub-class-sets
                               (vector
                                (list (cons 'rule-count 1)
                                      (cons 'rules
                                            (vector
                                             (fontsloth-shape-test--chain-rule
                                              (vector 1) (vector 3) nil))))))))
         (output (fontsloth-shape-apply-chain-context-lookup
                  glyphs (fontsloth-shape-test--chain-lookup subtable)
                  (vector (fontsloth-shape-test--nested-lookup))))
         (miss (fontsloth-shape-apply-chain-context-lookup
                (list (fontsloth-shape-test--glyph 11 0)
                      (fontsloth-shape-test--glyph 2 1)
                      (fontsloth-shape-test--glyph 20 2))
                (fontsloth-shape-test--chain-lookup subtable)
                (vector (fontsloth-shape-test--nested-lookup)))))
    (should (= 200 (fontsloth-shape-glyph-glyph-id (nth 1 output))))
    (should (= 10 (fontsloth-shape-glyph-glyph-id (nth 0 output))))
    (should (= 20 (fontsloth-shape-glyph-glyph-id (nth 2 output))))
    (should (= 2 (fontsloth-shape-glyph-glyph-id (nth 1 miss))))))

(ert-deftest fontsloth-shape-test-chain-context-format2-class-index ()
  "Index format-2 chain rule sets by the first input glyph's class.
Coverage only gates the start glyph.  The class value selects the set."
  (let* ((class-def (list (cons 'format 1)
                          (cons 'start-glyph-id 1)
                          (cons 'glyph-count 1)
                          (cons 'class-value-array (vector 1))))
         (subtable (list (cons 'format 2)
                         (cons 'coverage (fontsloth-shape-test--coverage 1))
                         (cons 'input-class-def class-def)
                         (cons 'chain-sub-class-set-count 2)
                         (cons 'chain-sub-class-sets
                               (vector
                                nil
                                (list (cons 'rule-count 1)
                                      (cons 'rules
                                            (vector
                                             (fontsloth-shape-test--chain-rule
                                              nil nil nil))))))))
         (lookup-list (vector (fontsloth-shape-test--single-lookup)))
         (output (fontsloth-shape-apply-chain-context-lookup
                  (list (fontsloth-shape-test--glyph 1 0))
                  (fontsloth-shape-test--chain-lookup subtable)
                  lookup-list))
         (uncovered (fontsloth-shape-apply-chain-context-lookup
                     (list (fontsloth-shape-test--glyph 2 0))
                     (fontsloth-shape-test--chain-lookup subtable)
                     lookup-list)))
    (should (= 101 (fontsloth-shape-glyph-glyph-id (nth 0 output))))
    (should (= 2 (fontsloth-shape-glyph-glyph-id (nth 0 uncovered))))))

(ert-deftest fontsloth-shape-test-chain-context-format3 ()
  "Apply a format-3 coverage-based chain rule."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 10 0)
                       (fontsloth-shape-test--glyph 2 1)
                       (fontsloth-shape-test--glyph 20 2)))
         (subtable (list (cons 'format 3)
                         (cons 'backtrack-glyph-count 1)
                         (cons 'backtrack-coverages
                               (vector (fontsloth-shape-test--coverage 10)))
                         (cons 'input-glyph-count 1)
                         (cons 'input-coverages
                               (vector (fontsloth-shape-test--coverage 2)))
                         (cons 'lookahead-glyph-count 1)
                         (cons 'lookahead-coverages
                               (vector (fontsloth-shape-test--coverage 20)))
                         (cons 'subst-count 1)
                         (cons 'subst-lookup-records
                               (vector (fontsloth-shape-test--record)))))
         (output (fontsloth-shape-apply-chain-context-lookup
                  glyphs (fontsloth-shape-test--chain-lookup subtable)
                  (vector (fontsloth-shape-test--nested-lookup))))
         (miss (fontsloth-shape-apply-chain-context-lookup
                (list (fontsloth-shape-test--glyph 10 0)
                      (fontsloth-shape-test--glyph 2 1)
                      (fontsloth-shape-test--glyph 21 2))
                (fontsloth-shape-test--chain-lookup subtable)
                (vector (fontsloth-shape-test--nested-lookup)))))
    (should (= 200 (fontsloth-shape-glyph-glyph-id (nth 1 output))))
    (should (= 1 (fontsloth-shape-glyph-cluster (nth 1 output))))
    (should (= 2 (fontsloth-shape-glyph-glyph-id (nth 1 miss))))))

(ert-deftest fontsloth-shape-test-lookup-dispatch ()
  "Dispatch types 1, 2, 3, 4, and 6, and leave other types alone."
  (let ((glyphs (list (fontsloth-shape-test--glyph 5 0)
                      (fontsloth-shape-test--glyph 1 1)
                      (fontsloth-shape-test--glyph 6 2)))
        (lookup-list (vector (fontsloth-shape-test--single-lookup))))
    (should (= 101 (fontsloth-shape-glyph-glyph-id
                    (nth 1 (fontsloth-shape-apply-lookup
                            glyphs (fontsloth-shape-test--single-lookup))))))
    (should (= 101 (fontsloth-shape-glyph-glyph-id
                    (nth 1 (fontsloth-shape-apply-lookups
                            glyphs (list (fontsloth-shape-test--chain-format1-lookup))
                            lookup-list)))))
    (should (equal '(7 8 1 6)
                   (mapcar #'fontsloth-shape-glyph-glyph-id
                           (fontsloth-shape-apply-lookup
                            glyphs (fontsloth-shape-test--multiple-lookup
                                    5 (vector 7 8))))))
    (should (= 8 (fontsloth-shape-glyph-glyph-id
                  (nth 0 (fontsloth-shape-apply-lookup
                          glyphs (fontsloth-shape-test--alternate-lookup
                                  5 (vector 8 9)))))))
    (should (eq glyphs
                (fontsloth-shape-apply-lookup
                 glyphs (list (cons 'lookup-type 5)))))))

(ert-deftest fontsloth-shape-test-extension-lookup ()
  "Dispatch type-7 extension lookups as the type they wrap."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 1)))
         (single-subtable
          (aref (alist-get 'subtables (fontsloth-shape-test--single-lookup))
                0))
         (ligature-subtable
          (aref (alist-get 'subtables (fontsloth-shape-test--lookup)) 0))
         (single-output
          (fontsloth-shape-apply-lookup
           glyphs
           (fontsloth-shape-test--extension-lookup 1 single-subtable)))
         (ligature-output
          (fontsloth-shape-apply-lookup
           glyphs
           (fontsloth-shape-test--extension-lookup 4 ligature-subtable))))
    (should (= 101 (fontsloth-shape-glyph-glyph-id (nth 0 single-output))))
    (should (= 1 (length ligature-output)))
    (should (= 9 (fontsloth-shape-glyph-glyph-id (nth 0 ligature-output))))
    (should (= 0 (fontsloth-shape-glyph-cluster (nth 0 ligature-output))))))

(ert-deftest fontsloth-shape-test-chain-context-nested-ligature ()
  "Apply a type-4 ligature from a contextual lookup record."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 1)
                       (fontsloth-shape-test--glyph 3 2)))
         (subtable (list (cons 'format 1)
                         (cons 'coverage (fontsloth-shape-test--coverage 1))
                         (cons 'chain-sub-rule-set-count 1)
                         (cons 'chain-sub-rule-sets
                               (vector
                                (list (cons 'rule-count 1)
                                      (cons 'rules
                                            (vector
                                             (fontsloth-shape-test--chain-rule
                                              nil nil nil))))))))
         (output (fontsloth-shape-apply-chain-context-lookup
                  glyphs (fontsloth-shape-test--chain-lookup subtable)
                  (vector (fontsloth-shape-test--lookup)))))
    (should (= 2 (length output)))
    (should (= 9 (fontsloth-shape-glyph-glyph-id (nth 0 output))))
    (should (= 0 (fontsloth-shape-glyph-cluster (nth 0 output))))
    (should (= 3 (fontsloth-shape-glyph-glyph-id (nth 1 output))))))

(ert-deftest fontsloth-shape-test-chain-context-skips-consumed-record ()
  "Skip records whose target glyph a ligature record consumed."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 1)
                       (fontsloth-shape-test--glyph 3 2)))
         (subtable
          (list (cons 'format 1)
                (cons 'coverage (fontsloth-shape-test--coverage 1))
                (cons 'chain-sub-rule-set-count 1)
                (cons 'chain-sub-rule-sets
                      (vector
                       (list (cons 'rule-count 1)
                             (cons 'rules
                                   (vector
                                    (fontsloth-shape-test--chain-rule-records
                                     (list
                                      (fontsloth-shape-test--record-at 0 0)
                                      (fontsloth-shape-test--record-at
                                       1 1))))))))))
         (output (fontsloth-shape-apply-chain-context-lookup
                  glyphs (fontsloth-shape-test--chain-lookup subtable)
                  (vector
                   (fontsloth-shape-test--lookup)
                   (fontsloth-shape-test--single-format2-lookup 3 300)))))
    (should (= 2 (length output)))
    (should (= 9 (fontsloth-shape-glyph-glyph-id (nth 0 output))))
    (should (= 3 (fontsloth-shape-glyph-glyph-id (nth 1 output))))))

(ert-deftest fontsloth-shape-test-context-substitution-format1 ()
  "Apply a type-5 format-1 context rule."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 7 1)
                       (fontsloth-shape-test--glyph 2 2)))
         (rule (list (cons 'glyph-count 2)
                     (cons 'input-sequence (vector 7))
                     (cons 'subst-count 1)
                     (cons 'subst-lookup-records
                           (vector (fontsloth-shape-test--record)))))
         (subtable (list (cons 'format 1)
                         (cons 'coverage (fontsloth-shape-test--coverage 1))
                         (cons 'sub-rule-set-count 1)
                         (cons 'sub-rule-sets
                               (vector (list (cons 'rule-count 1)
                                             (cons 'rules (vector rule)))))))
         (output (fontsloth-shape-apply-context-lookup
                  glyphs (fontsloth-shape-test--context-lookup subtable)
                  (vector (fontsloth-shape-test--single-lookup)))))
    (should (equal '(101 7 2)
                   (mapcar #'fontsloth-shape-glyph-glyph-id output)))))

(ert-deftest fontsloth-shape-test-context-substitution-format2 ()
  "Apply a type-5 format-2 class rule selected by the first glyph class."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 1)
                       (fontsloth-shape-test--glyph 7 2)))
         (class-def (list (cons 'format 1)
                          (cons 'start-glyph-id 1)
                          (cons 'glyph-count 2)
                          (cons 'class-value-array (vector 1 3))))
         (rule (list (cons 'glyph-count 2)
                     (cons 'input-sequence (vector 3))
                     (cons 'subst-count 1)
                     (cons 'subst-lookup-records
                           (vector (fontsloth-shape-test--record)))))
         (subtable (list (cons 'format 2)
                         (cons 'coverage (fontsloth-shape-test--coverage 1))
                         (cons 'class-def class-def)
                         (cons 'sub-class-set-count 2)
                         (cons 'sub-class-sets
                               (vector
                                nil
                                (list (cons 'rule-count 1)
                                      (cons 'rules (vector rule)))))))
         (output (fontsloth-shape-apply-context-lookup
                  glyphs (fontsloth-shape-test--context-lookup subtable)
                  (vector (fontsloth-shape-test--single-lookup)))))
    (should (equal '(101 2 7)
                   (mapcar #'fontsloth-shape-glyph-glyph-id output)))))

(ert-deftest fontsloth-shape-test-context-substitution-format3 ()
  "Apply a type-5 format-3 coverage rule."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 1)
                       (fontsloth-shape-test--glyph 7 2)))
         (subtable (list (cons 'format 3)
                         (cons 'glyph-count 2)
                         (cons 'input-coverages
                               (vector
                                (fontsloth-shape-test--coverage 1)
                                (fontsloth-shape-test--coverage 2)))
                         (cons 'subst-count 1)
                         (cons 'subst-lookup-records
                               (vector (fontsloth-shape-test--record)))))
         (output (fontsloth-shape-apply-context-lookup
                  glyphs (fontsloth-shape-test--context-lookup subtable)
                  (vector (fontsloth-shape-test--single-lookup)))))
    (should (equal '(101 2 7)
                   (mapcar #'fontsloth-shape-glyph-glyph-id output)))))

(ert-deftest fontsloth-shape-test-reverse-chain-substitution ()
  "Apply a type-8 reverse chain substitution with backtrack and lookahead."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 5 0)
                       (fontsloth-shape-test--glyph 1 1)
                       (fontsloth-shape-test--glyph 6 2)))
         (subtable (list (cons 'format 1)
                         (cons 'coverage (fontsloth-shape-test--coverage 1))
                         (cons 'backtrack-coverages
                               (vector (fontsloth-shape-test--coverage 5)))
                         (cons 'lookahead-coverages
                               (vector (fontsloth-shape-test--coverage 6)))
                         (cons 'glyph-count 1)
                         (cons 'substitute-glyph-ids (vector 101))))
         (lookup (fontsloth-shape-test--reverse-chain-lookup subtable))
         (output (fontsloth-shape-apply-reverse-chain-lookup glyphs lookup))
         (miss (fontsloth-shape-apply-reverse-chain-lookup
                (list (fontsloth-shape-test--glyph 5 0)
                      (fontsloth-shape-test--glyph 1 1)
                      (fontsloth-shape-test--glyph 5 2))
                lookup)))
    (should (equal '(5 101 6)
                   (mapcar #'fontsloth-shape-glyph-glyph-id output)))
    (should (equal '(5 1 5)
                   (mapcar #'fontsloth-shape-glyph-glyph-id miss)))))

(ert-deftest fontsloth-shape-test-chain-context-nested-context ()
  "Apply a nested type-5 context lookup from a chain record."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 1)
                       (fontsloth-shape-test--glyph 7 2)))
         (nested (list (cons 'format 3)
                       (cons 'glyph-count 2)
                       (cons 'input-coverages
                             (vector
                              (fontsloth-shape-test--coverage 1)
                              (fontsloth-shape-test--coverage 2)))
                       (cons 'subst-count 1)
                       (cons 'subst-lookup-records
                             (vector
                              (fontsloth-shape-test--record-at 0 1)))))
         (chain-subtable
          (list (cons 'format 1)
                (cons 'coverage (fontsloth-shape-test--coverage 1))
                (cons 'chain-sub-rule-set-count 1)
                (cons 'chain-sub-rule-sets
                      (vector
                       (list (cons 'rule-count 1)
                             (cons 'rules
                                   (vector
                                    (fontsloth-shape-test--chain-rule
                                     nil nil nil))))))))
         (output (fontsloth-shape-apply-chain-context-lookup
                  glyphs
                  (fontsloth-shape-test--chain-lookup chain-subtable)
                  (vector (fontsloth-shape-test--context-lookup nested)
                          (fontsloth-shape-test--single-lookup)))))
    (should (equal '(101 2 7)
                   (mapcar #'fontsloth-shape-glyph-glyph-id output)))))

(defun fontsloth-shape-test--glyph (glyph-id cluster &optional joining)
  (fontsloth-shape-glyph-create :glyph-id glyph-id :cluster cluster
                                :joining joining))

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

(defun fontsloth-shape-test--gsub-font (features)
  "Return a synthetic font whose GSUB has FEATURES.
FEATURES is a list of (TAG . LOOKUP-TYPE); each feature gets its own
single-subtable lookup."
  (let* ((lookups (vconcat
                   (mapcar (lambda (feature)
                             (list (cons 'lookup-type (cdr feature))
                                   (cons 'subtables (vector))))
                           features)))
         (feature-vector
          (vconcat
           (cl-loop for feature in features
                    for index from 0
                    collect (list (cons 'tag (car feature))
                                  (cons 'lookup-indices (vector index))))))
         (lang-sys (list (cons 'feature-indices
                               (vconcat (number-sequence 0
                                                         (1- (length features)))))))
         (script (list (cons 'tag "DFLT")
                       (cons 'default-lang-sys lang-sys)))
         (gsub (list (cons 'script-list
                           (list (cons 'scripts
                                       (vector
                                        script
                                        (list (cons 'tag "arab")
                                              (cons 'default-lang-sys
                                                    lang-sys))))))
                     (cons 'feature-list
                           (list (cons 'features feature-vector)))
                     (cons 'lookup-list
                           (list (cons 'lookups lookups)))))
         (tables (make-hash-table :test 'equal)))
    (puthash "GSUB" gsub tables)
    (fontsloth-otf-font-create :tables tables)))

(defun fontsloth-shape-test--gpos-font (features)
  "Return a synthetic font whose GPOS has FEATURES.
FEATURES is a list of (TAG . LOOKUP-TYPE).  Each feature gets its own
single-subtable lookup, so a collected lookup's type identifies the
feature that selected it."
  (let* ((lookups (vconcat
                   (mapcar (lambda (feature)
                             (list (cons 'lookup-type (cdr feature))
                                   (cons 'subtables (vector))))
                           features)))
         (feature-vector
          (vconcat
           (cl-loop for feature in features
                    for index from 0
                    collect (list (cons 'tag (car feature))
                                  (cons 'lookup-indices (vector index))))))
         (lang-sys (list (cons 'feature-indices
                               (vconcat (number-sequence 0
                                                         (1- (length features)))))))
         (script (list (cons 'tag "DFLT")
                       (cons 'default-lang-sys lang-sys)))
         (gpos (list (cons 'script-list
                           (list (cons 'scripts
                                       (vector script))))
                     (cons 'feature-list
                           (list (cons 'features feature-vector)))
                     (cons 'lookup-list
                           (list (cons 'lookups lookups)))))
         (tables (make-hash-table :test 'equal)))
    (puthash "GPOS" gpos tables)
    (fontsloth-otf-font-create :tables tables)))

(ert-deftest fontsloth-shape-test-gpos-feature-tags ()
  "GPOS defaults and user overrides decide the enabled GPOS tags.
A tag without an override keeps its default state.  A positive entry
adds a tag that is not a default, and nil or 0 removes one.  `dist'
stays tied to `kern' unless explicitly overridden."
  (should (equal '("mark" "mkmk" "abvm" "blwm" "curs" "kern" "dist")
                 (fontsloth-shape--gpos-feature-tags nil)))
  (should (equal '("mark" "mkmk" "abvm" "blwm" "curs" "kern" "dist")
                 (fontsloth-shape--gpos-feature-tags '(("liga" . nil)))))
  (should-not (member "mark"
                      (fontsloth-shape--gpos-feature-tags '(("mark" . nil)))))
  (should (member "cpsp"
                  (fontsloth-shape--gpos-feature-tags '(("cpsp" . t)))))
  (should (equal '("mark" "mkmk" "abvm" "blwm" "curs")
                 (fontsloth-shape--gpos-feature-tags '(("kern" . nil)))))
  (should (equal '("mark" "mkmk" "abvm" "blwm" "curs" "kern")
                 (fontsloth-shape--gpos-feature-tags '(("dist" . nil))))))

(ert-deftest fontsloth-shape-test-gpos-feature-selection ()
  "User overrides select GPOS lookups without disturbing the defaults."
  (let* ((font (fontsloth-shape-test--gpos-font
                '(("mark" . 4) ("cpsp" . 1) ("kern" . 2))))
         (types (lambda (tags)
                  (mapcar (lambda (lookup) (alist-get 'lookup-type lookup))
                          (fontsloth-shape--gpos-feature-lookups
                           font nil nil
                           (fontsloth-shape--gpos-feature-tags tags))))))
    (should (equal '(4 2) (funcall types nil)))
    (should (equal '(4 1 2) (funcall types '(("cpsp" . t)))))
    (should (equal '(2) (funcall types '(("mark" . nil)))))
    (should (equal '(4) (funcall types '(("kern" . nil)))))
    ;; An unknown tag is enabled but the font registers no such feature.
    (should (equal '(2) (funcall types '(("mark" . nil)
                                         ("zzzz" . t)))))))

(ert-deftest fontsloth-shape-test-feature-tags ()
  "Defaults and overrides decide which feature tags are enabled."
  (should (fontsloth-shape-feature-enabled-p "liga" nil))
  (should (fontsloth-shape-feature-enabled-p "ccmp" nil))
  (should-not (fontsloth-shape-feature-enabled-p "ss01" nil))
  (should-not (fontsloth-shape-feature-enabled-p "liga" '(("liga" . nil))))
  (should (fontsloth-shape-feature-enabled-p "ss01" '(("ss01" . t))))
  (should (= 1 (fontsloth-shape-feature-value "liga" nil)))
  (should (= 1 (fontsloth-shape-feature-value "ss01" '(("ss01" . t)))))
  (should (= 2 (fontsloth-shape-feature-value "ss01" '(("ss01" . 2)))))
  (should-not (fontsloth-shape-feature-value "ss01" '(("ss01" . 0))))
  (should-not (fontsloth-shape-feature-value "ss01" '(("ss01" . nil)))))

(ert-deftest fontsloth-shape-test-alternate-feature-value ()
  "Select the alternate by the enabling feature's value."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)))
         (lookup (fontsloth-shape-test--alternate-lookup 1 (vector 8 9)))
         (ids (lambda (value)
                (mapcar #'fontsloth-shape-glyph-glyph-id
                        (fontsloth-shape-apply-alternate-lookup
                         glyphs
                         (cons (cons 'feature-value value) lookup))))))
    (should (equal '(8) (funcall ids 1)))
    (should (equal '(9) (funcall ids 2)))
    (should (equal '(1) (funcall ids 3)))
    (should (equal '(1) (funcall ids 0)))))

(ert-deftest fontsloth-shape-test-chain-context-alternate-value ()
  "Nested alternate records inherit the outer lookup's feature value."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)))
         (subtable (list (cons 'format 1)
                         (cons 'coverage (fontsloth-shape-test--coverage 1))
                         (cons 'chain-sub-rule-set-count 1)
                         (cons 'chain-sub-rule-sets
                               (vector
                                (list (cons 'rule-count 1)
                                      (cons 'rules
                                            (vector
                                             (fontsloth-shape-test--chain-rule
                                              nil nil nil))))))))
         (chain (cons (cons 'feature-value 2)
                      (fontsloth-shape-test--chain-lookup subtable)))
         (output
          (fontsloth-shape-apply-chain-context-lookup
           glyphs chain
           (vector (fontsloth-shape-test--alternate-lookup 1 (vector 8 9))))))
    (should (= 9 (fontsloth-shape-glyph-glyph-id (nth 0 output))))))

(ert-deftest fontsloth-shape-test-lookup-selection ()
  "Feature tags select GSUB lookups in lookup-index order."
  (let* ((font (fontsloth-shape-test--gsub-font
                '(("ccmp" . 1) ("liga" . 4) ("ss01" . 3))))
         (types (lambda (tags)
                  (mapcar (lambda (lookup) (alist-get 'lookup-type lookup))
                          (fontsloth-shape--lookups font nil nil tags)))))
    (should (equal '(1 4) (funcall types nil)))
    (should (equal '(1) (funcall types '(("liga" . nil)))))
    (should (equal '(1 4 3) (funcall types '(("ss01" . t)))))
    (should (equal '(3) (funcall types '(("ccmp" . nil)
                                         ("liga" . nil)
                                         ("ss01" . t)))))))

(ert-deftest fontsloth-shape-test-lookup-flag-mark-filtering ()
  "Skip marks per the lookup flag, attachment type, and filtering set."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 1)))
         (mark-lookup (fontsloth-shape-test--single-format2-lookup 2 200))
         (gdef (list (cons 'glyph-class-def
                           (list (cons 'format 1)
                                 (cons 'start-glyph-id 1)
                                 (cons 'glyph-count 2)
                                 (cons 'class-value-array (vector 1 3))))
                     (cons 'mark-attach-class-def
                           (list (cons 'format 1)
                                 (cons 'start-glyph-id 2)
                                 (cons 'glyph-count 1)
                                 (cons 'class-value-array (vector 2))))
                     (cons 'mark-glyph-sets-def
                           (list (cons 'format 1)
                                 (cons 'count 1)
                                 (cons 'coverages
                                       (vector
                                        (fontsloth-shape-test--coverage
                                         2))))))))
    (let ((fontsloth-shape--gdef gdef))
      (cl-flet ((mark-id (lookup)
                  (fontsloth-shape-glyph-glyph-id
                   (nth 1 (fontsloth-shape-apply-lookup glyphs lookup)))))
        (should (= 200 (mark-id mark-lookup)))
        (should (= 2 (mark-id (cons (cons 'flag '((ignore-marks . t)))
                                    mark-lookup))))
        (should (= 200 (mark-id (cons (cons 'flag
                                            '((mark-attachment-type . 2)))
                                      mark-lookup))))
        (should (= 2 (mark-id (cons (cons 'flag
                                          '((mark-attachment-type . 1)))
                                    mark-lookup))))
        (should (= 200 (mark-id (cons (cons 'flag
                                            '((use-mark-filtering-set . t)))
                                      (cons (cons 'mark-filtering-set 0)
                                            mark-lookup)))))
        (should (= 2 (mark-id (cons (cons 'flag
                                          '((use-mark-filtering-set . t)))
                                    (cons (cons 'mark-filtering-set 1)
                                          mark-lookup)))))))))

(ert-deftest fontsloth-shape-test-gpos-lookup-flag-skip ()
  "A positioning lookup skips a glyph its flags ignore.
HarfBuzz checks the current glyph against IgnoreBaseGlyphs,
IgnoreMarks, the mark attachment type, and the mark filtering set
before it dispatches a positioning lookup."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 1)))
         (gdef (list (cons 'glyph-class-def
                           (list (cons 'format 1)
                                 (cons 'start-glyph-id 1)
                                 (cons 'glyph-count 2)
                                 (cons 'class-value-array (vector 1 3))))
                     (cons 'mark-attach-class-def
                           (list (cons 'format 1)
                                 (cons 'start-glyph-id 2)
                                 (cons 'glyph-count 1)
                                 (cons 'class-value-array (vector 2))))
                     (cons 'mark-glyph-sets-def
                           (list (cons 'format 1)
                                 (cons 'count 1)
                                 (cons 'coverages
                                       (vector
                                        (fontsloth-shape-test--coverage
                                         2)))))))
         (fontsloth-shape--gdef gdef)
         (base-lookup
          (list (cons 'lookup-type 1)
                (cons 'subtables
                      (vector (list (cons 'single-pos-format 1)
                                    (cons 'coverage
                                          (fontsloth-shape-test--coverage 1))
                                    (cons 'value
                                          (list (cons 'x-advance 40))))))))
         (mark-lookup
          (list (cons 'lookup-type 1)
                (cons 'subtables
                      (vector (list (cons 'single-pos-format 1)
                                    (cons 'coverage
                                          (fontsloth-shape-test--coverage 2))
                                    (cons 'value
                                          (list (cons 'x-advance 200)))))))))
    (cl-flet ((advance (index lookup)
                (fontsloth-shape-glyph-x-advance
                 (nth index
                      (fontsloth-shape-apply-gpos
                       glyphs (list lookup) nil nil nil)))))
      (should (= 40 (advance 0 base-lookup)))
      (should (= 0 (advance 0 (cons (cons 'flag '((ignore-base-glyphs . t)))
                                    base-lookup))))
      (should (= 200 (advance 1 mark-lookup)))
      (should (= 0 (advance 1 (cons (cons 'flag '((ignore-marks . t)))
                                    mark-lookup))))
      (should (= 200 (advance 1 (cons (cons 'flag
                                             '((mark-attachment-type . 2)))
                                      mark-lookup))))
      (should (= 0 (advance 1 (cons (cons 'flag
                                          '((mark-attachment-type . 1)))
                                    mark-lookup))))
      (should (= 200 (advance 1 (cons (cons 'flag
                                             '((use-mark-filtering-set . t)))
                                      (cons (cons 'mark-filtering-set 0)
                                            mark-lookup)))))
      (should (= 0 (advance 1 (cons (cons 'flag
                                          '((use-mark-filtering-set . t)))
                                    (cons (cons 'mark-filtering-set 1)
                                          mark-lookup))))))))

(ert-deftest fontsloth-shape-test-device-deltas ()
  "Device tables add hinting or variation deltas in font units.
A hinting device scales its pixel delta by units-per-em over ppem.  A
variation-index device reads the GDEF ItemVariationStore at the run's
normalized coordinates."
  (let* ((hinting (bindat-unpack fontsloth-otf-typo--device-spec
                                 (unibyte-string 0 10 0 10 0 3 5 0) 0))
         (variation (list (cons 'start-size 0)
                          (cons 'end-size 0)
                          (cons 'delta-format #x8000)))
         (store (list
                 (cons 'variation-data
                       (vector
                        (list (cons 'region-indices (vector 0))
                              (cons 'deltas
                                    (vector (list (cons 'word-deltas
                                                        (vector 100))
                                                  (cons 'byte-deltas
                                                        (vector)))))
                              (cons 'word-delta-count 1))))
                 (cons 'regions
                       (list (cons 'regions
                                   (vector
                                    (list
                                     (cons 'coords
                                           (vector
                                            (list
                                             (cons 'start-coord 0.0)
                                             (cons 'peak-coord 1.0)
                                             (cons 'end-coord 1.0))))))))))))
    (let ((fontsloth-shape--device-ppem 10)
          (fontsloth-shape--units-per-em 1000))
      (should (= 500 (fontsloth-shape--device-delta hinting))))
    (let ((fontsloth-shape--device-ppem nil)
          (fontsloth-shape--units-per-em 1000))
      (should-not (fontsloth-shape--device-delta hinting)))
    (let ((fontsloth-shape--gdef (list (cons 'item-var-store store)))
          (fontsloth-shape--variation-coords (vector 1.0)))
      (should (= 100.0 (fontsloth-shape--device-delta variation)))
      (let* ((glyph (fontsloth-shape-test--glyph 1 0))
             (value (list (cons 'x-placement 10)
                          (cons 'x-placement-device variation))))
        (should (= 110
                   (fontsloth-shape-glyph-x-offset
                    (fontsloth-shape--apply-value-record glyph value))))
        (should (= 110
                   (fontsloth-shape--anchor-x
                    (list (cons 'x-coord 10)
                          (cons 'x-device variation)))))))
    (let ((fontsloth-shape--gdef (list (cons 'item-var-store store)))
          (fontsloth-shape--variation-coords (vector 0.0)))
      (should (= 0.0 (fontsloth-shape--device-delta variation))))))

(ert-deftest fontsloth-shape-test-script-tag ()
  "Map characters to OpenType script tags."
  (should (equal "latn" (fontsloth-shape-script-tag ?a)))
  (should (equal "arab" (fontsloth-shape-script-tag ?ب)))
  (should-not (fontsloth-shape-script-tag ?\s))
  (should-not (fontsloth-shape-script-tag ?\u064e)))

(ert-deftest fontsloth-shape-test-script-runs ()
  "Segment text into script runs, extending runs with Common characters."
  (should (equal '((0 3 "latn"))
                 (fontsloth-shape-script-runs "abc")))
  (should (equal '((0 2 "latn") (2 4 "arab"))
                 (fontsloth-shape-script-runs "abبب")))
  (should (equal '((0 3 "arab"))
                 (fontsloth-shape-script-runs " بب")))
  (should (equal '((0 3 "arab") (3 5 "latn"))
                 (fontsloth-shape-script-runs "بب ab")))
  (should-not (fontsloth-shape-script-runs "")))

(ert-deftest fontsloth-shape-test-joining-types ()
  "Classify Arabic joining types."
  (should (eq 'D (fontsloth-shape--joining-type ?ب)))
  (should (eq 'R (fontsloth-shape--joining-type ?ا)))
  (should (eq 'T (fontsloth-shape--joining-type ?\u064e)))
  (should (eq 'N (fontsloth-shape--joining-type ?\u200c)))
  (should (eq 'C (fontsloth-shape--joining-type ?\u200d)))
  (should-not (fontsloth-shape--joining-type ?a)))

(ert-deftest fontsloth-shape-test-joining-forms ()
  "Compute Arabic joining forms, stepping over transparent marks.
A mark between two letters that join each other continues the sequence,
so it takes the medial form the state expects there, as HarfBuzz's
joining state machine does; a mark that ends a sequence stays unformed."
  (should (equal [:isolated] (fontsloth-shape-joining-forms "ب")))
  (should (equal [:initial :final]
                 (fontsloth-shape-joining-forms "بب")))
  (should (equal [:initial :medial :final]
                 (fontsloth-shape-joining-forms "ببب")))
  (should (equal [:initial :medial :final]
                 (fontsloth-shape-joining-forms "بَب")))
  (should (equal [:isolated nil]
                 (fontsloth-shape-joining-forms "بَ")))
  (should (equal [:initial :final]
                 (fontsloth-shape-joining-forms "با")))
  (should (equal [:isolated :isolated]
                 (fontsloth-shape-joining-forms "اب")))
  (should (equal [:isolated nil :isolated]
                 (fontsloth-shape-joining-forms "ب\u200cب"))))

(ert-deftest fontsloth-shape-test-joining-feature-gating ()
  "Apply init/medi/fina features only to matching joining forms."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 2 0 :initial)
                       (fontsloth-shape-test--glyph 2 1 :final)))
         (lookup (fontsloth-shape-test--single-format2-lookup 2 200))
         (ids (lambda (tag)
                (mapcar #'fontsloth-shape-glyph-glyph-id
                        (fontsloth-shape-apply-lookup
                         glyphs (cons (cons 'feature-tag tag)
                                      lookup))))))
    (should (equal '(200 2) (funcall ids "init")))
    (should (equal '(2 200) (funcall ids "fina")))
    (should (equal '(2 2) (funcall ids "medi")))
    (should (equal '(200 200) (funcall ids "ccmp")))))


(ert-deftest fontsloth-shape-test-script-defaults ()
  "Arabic script enables joining features by default."
  (should (equal fontsloth-shape-arabic-feature-tags
                 (fontsloth-shape-default-feature-tags-for-script "arab")))
  (should (equal fontsloth-shape-default-feature-tags
                 (fontsloth-shape-default-feature-tags-for-script nil)))
  (should (= 1 (fontsloth-shape-feature-value
                "init" nil fontsloth-shape-arabic-feature-tags)))
  (should-not (fontsloth-shape-feature-value "init" nil))
  (let* ((font (fontsloth-shape-test--gsub-font
                '(("ccmp" . 1) ("init" . 1) ("medi" . 2)
                  ("fina" . 3) ("rlig" . 4) ("liga" . 6))))
         (types (lambda (script tags)
                  (mapcar (lambda (lookup) (alist-get 'lookup-type lookup))
                          (fontsloth-shape--lookups font script nil tags)))))
    (should (equal '(1 4 6) (funcall types nil nil)))
    (should (equal '(1 1 2 3 4 6) (funcall types "arab" nil)))
    (should (equal '(1 2 3 4 6)
                   (funcall types "arab" '(("init" . nil)))))))

(ert-deftest fontsloth-shape-test-text-script ()
  "Infer the script of a text run."
  (should (equal "latn" (fontsloth-shape-text-script "abc")))
  (should (equal "arab" (fontsloth-shape-text-script " بب")))
  (should-not (fontsloth-shape-text-script " ")))

(ert-deftest fontsloth-shape-test-mark-to-base-offset ()
  "Compute the mark-to-base attachment offset."
  (let* ((mark-array
          (list (cons 'mark-records
                      (vector (list (cons 'mark-class 1))))
                (cons 'anchors
                      (vector (list (cons 'x-coord 10)
                                    (cons 'y-coord 20))))))
         (base-array
          (list (cons 'anchors
                      (vector (list (cons 'x-coord 100) (cons 'y-coord 200))
                              (list (cons 'x-coord 110) (cons 'y-coord 210))
                              (list (cons 'x-coord 120) (cons 'y-coord 220))
                              (list (cons 'x-coord 130) (cons 'y-coord 230))))))
         (subtable
          (list (cons 'class-count 2)
                (cons 'mark-coverage (fontsloth-shape-test--coverage 50))
                (cons 'base-coverage (fontsloth-shape-test--coverage 60))
                (cons 'mark-array mark-array)
                (cons 'base-array base-array))))
    (should (equal (cons 100 190)
                   (fontsloth-shape--mark-to-base-offset subtable 50 60)))
    (should-not (fontsloth-shape--mark-to-base-offset subtable 51 60))
    (should-not (fontsloth-shape--mark-to-base-offset subtable 50 61))))

(ert-deftest fontsloth-shape-test-mark-attachment ()
  "Attach a mark to the preceding base with a GPOS lookup."
  (let* ((mark-anchor (list (cons 'x-coord 10) (cons 'y-coord 20)))
         (base-anchor-0 (list (cons 'x-coord 100) (cons 'y-coord 200)))
         (base-anchor-1 (list (cons 'x-coord 110) (cons 'y-coord 210)))
         (mark-array (list (cons 'mark-records
                                 (vector (list (cons 'mark-class 1))))
                           (cons 'anchors (vector mark-anchor))))
         (base-array (list (cons 'anchors
                                 (vector base-anchor-0 base-anchor-1))))
         (subtable (list (cons 'class-count 2)
                         (cons 'mark-coverage
                               (fontsloth-shape-test--coverage 50))
                         (cons 'base-coverage
                               (fontsloth-shape-test--coverage 60))
                         (cons 'mark-array mark-array)
                         (cons 'base-array base-array)))
         (lookup (list (cons 'lookup-type 4)
                       (cons 'subtables (vector subtable))))
         (glyphs (list (fontsloth-shape-test--glyph 60 0)
                       (fontsloth-shape-test--glyph 50 1)))
         (class-def (list (cons 'format 1)
                          (cons 'start-glyph-id 50)
                          (cons 'glyph-count 11)
                          (cons 'class-value-array
                                (vector 3 0 0 0 0 0 0 0 0 0 1))))
         (fontsloth-shape--gdef (list (cons 'glyph-class-def class-def)))
         (output (fontsloth-shape-apply-mark-attachment
                  glyphs (list lookup))))
    (should (= 2 (length output)))
    (should (= 100 (fontsloth-shape-glyph-x-offset (nth 1 output))))
    (should (= 190 (fontsloth-shape-glyph-y-offset (nth 1 output))))))

(ert-deftest fontsloth-shape-test-multiplied-mark-to-base ()
  "A mark attaches to the first piece of a multiplied sequence.
HarfBuzz's MarkBasePos steps past later pieces unless the base table
covers them.  Here only the first piece (glyph 60) is covered, so the
mark skips the second piece and takes the first piece's anchor.  A mark
between the pieces makes the next piece acceptable."
  (let* ((mark-anchor (list (cons 'x-coord 10) (cons 'y-coord 20)))
         (base-anchors
          (vector (list (cons 'x-coord 100) (cons 'y-coord 200))
                  (list (cons 'x-coord 110) (cons 'y-coord 210))))
         (subtable (list (cons 'class-count 1)
                         (cons 'mark-coverage
                               (fontsloth-shape-test--coverage 50))
                         (cons 'base-coverage
                               (fontsloth-shape-test--coverage 60))
                         (cons 'mark-array
                               (list (cons 'mark-records
                                           (vector (list (cons 'mark-class 0))))
                                     (cons 'anchors (vector mark-anchor))))
                         (cons 'base-array
                               (list (cons 'anchors base-anchors)))))
         (lookup (list (cons 'lookup-type 4)
                       (cons 'subtables (vector subtable))))
         (first (fontsloth-shape-glyph-create
                 :glyph-id 60 :cluster 0 :multiplied? t
                 :ligature-component 0))
         (second (fontsloth-shape-glyph-create
                  :glyph-id 61 :cluster 0 :multiplied? t
                  :ligature-component 1))
         (glyphs (list first second (fontsloth-shape-test--glyph 50 0)))
         (class-def (list (cons 'format 1)
                          (cons 'start-glyph-id 50)
                          (cons 'glyph-count 12)
                          (cons 'class-value-array
                                (vector 3 0 0 0 0 0 0 0 0 0 1 1))))
         (fontsloth-shape--gdef (list (cons 'glyph-class-def class-def))))
    (should (= 0 (fontsloth-shape--apply-mark-to-base-at glyphs 2 lookup)))
    (should (= 90 (fontsloth-shape-glyph-x-offset (nth 2 glyphs))))
    (should (= 180 (fontsloth-shape-glyph-y-offset (nth 2 glyphs)))))
  ;; The same two pieces, with a mark between them and both covered:
  ;; the search stops at the second piece because it is acceptable.
  (let* ((mark-anchors
          (vector (list (cons 'x-coord 10) (cons 'y-coord 20))
                  (list (cons 'x-coord 10) (cons 'y-coord 20))))
         (base-anchors
          (vector (list (cons 'x-coord 100) (cons 'y-coord 200))
                  (list (cons 'x-coord 110) (cons 'y-coord 210))))
         (subtable (list (cons 'class-count 1)
                         (cons 'mark-coverage
                               (fontsloth-shape-test--coverage 50 52))
                         (cons 'base-coverage
                               (fontsloth-shape-test--coverage 60 61))
                         (cons 'mark-array
                               (list (cons 'mark-records
                                           (vector (list (cons 'mark-class 0))
                                                   (list (cons 'mark-class 0))))
                                     (cons 'anchors mark-anchors)))
                         (cons 'base-array
                               (list (cons 'anchors base-anchors)))))
         (lookup (list (cons 'lookup-type 4)
                       (cons 'subtables (vector subtable))))
         (glyphs (list (fontsloth-shape-glyph-create
                        :glyph-id 60 :cluster 0 :multiplied? t
                        :ligature-component 0)
                       (fontsloth-shape-test--glyph 50 0)
                       (fontsloth-shape-glyph-create
                        :glyph-id 61 :cluster 0 :multiplied? t
                        :ligature-component 1)
                       (fontsloth-shape-test--glyph 52 0)))
         (class-def (list (cons 'format 1)
                          (cons 'start-glyph-id 50)
                          (cons 'glyph-count 12)
                          (cons 'class-value-array
                                (vector 3 0 3 0 0 0 0 0 0 0 1 1))))
         (fontsloth-shape--gdef (list (cons 'glyph-class-def class-def))))
    (should (= 2 (fontsloth-shape--apply-mark-to-base-at glyphs 3 lookup)))
    (should (= 100 (fontsloth-shape-glyph-x-offset (nth 3 glyphs))))
    (should (= 190 (fontsloth-shape-glyph-y-offset (nth 3 glyphs))))))

(ert-deftest fontsloth-shape-test-clusters-merge-marks ()
  "Combining marks share their base character's cluster."
  (should (equal [0 0 2] (fontsloth-shape--clusters "e\u0301x")))
  (should (equal [0 0] (fontsloth-shape--clusters "مَ")))
  (should (equal [0 1 2] (fontsloth-shape--clusters "abc"))))

(ert-deftest fontsloth-shape-test-mark-to-mark-attachment ()
  "Attach a mark to the preceding mark with a GPOS type-6 lookup."
  (let* ((mark-anchor (list (cons 'x-coord 10) (cons 'y-coord 20)))
         (mark1-array (list (cons 'mark-records
                                  (vector (list (cons 'mark-class 1))))
                            (cons 'anchors (vector mark-anchor))))
         (mark2-array (list (cons 'anchors
                                  (vector (list (cons 'x-coord 100)
                                                (cons 'y-coord 200))
                                          (list (cons 'x-coord 110)
                                                (cons 'y-coord 210))))))
         (subtable (list (cons 'class-count 2)
                         (cons 'mark1-coverage
                               (fontsloth-shape-test--coverage 50))
                         (cons 'mark2-coverage
                               (fontsloth-shape-test--coverage 51))
                         (cons 'mark1-array mark1-array)
                         (cons 'mark2-array mark2-array)))
         (lookup (list (cons 'lookup-type 6)
                       (cons 'subtables (vector subtable))))
         (glyphs (list (fontsloth-shape-test--glyph 51 0)
                       (fontsloth-shape-test--glyph 50 1)))
         (class-def (list (cons 'format 1)
                          (cons 'start-glyph-id 50)
                          (cons 'glyph-count 2)
                          (cons 'class-value-array (vector 3 3))))
         (fontsloth-shape--gdef (list (cons 'glyph-class-def class-def)))
         (output (fontsloth-shape-apply-mark-attachment
                  glyphs (list lookup))))
    (should (= 100 (fontsloth-shape-glyph-x-offset (nth 1 output))))
    (should (= 190 (fontsloth-shape-glyph-y-offset (nth 1 output))))))

(ert-deftest fontsloth-shape-test-mark-to-mark-neighbour ()
  "Mark-to-mark only looks at the glyph directly before the mark.
HarfBuzz stops the backward search at the first non-mark glyph, so a
mark that follows a base does not attach to an earlier mark across it."
  (let* ((glyphs (list (fontsloth-shape-test--glyph 51 0)
                       (fontsloth-shape-test--glyph 52 1)
                       (fontsloth-shape-test--glyph 51 2)))
         (class-def (list (cons 'format 1)
                          (cons 'start-glyph-id 51)
                          (cons 'glyph-count 2)
                          (cons 'class-value-array (vector 3 1))))
         (fontsloth-shape--gdef (list (cons 'glyph-class-def class-def))))
    (should (= 0 (fontsloth-shape--previous-mark glyphs 1)))
    (should-not (fontsloth-shape--previous-mark glyphs 2))
    (should-not (fontsloth-shape--previous-mark glyphs 0))))

(ert-deftest fontsloth-shape-test-modified-combining-classes ()
  "The modified combining classes match HarfBuzz's table.
One representative per remapped run, including the classes HarfBuzz
leaves alone, plus the three code points special-cased before the table."
  (should (= 22 (fontsloth-shape--modified-combining-class ?\u05B0)))
  (should (= 23 (fontsloth-shape--modified-combining-class ?\u05B4)))
  (should (= 12 (fontsloth-shape--modified-combining-class ?\u05BC)))
  (should (= 26 (fontsloth-shape--modified-combining-class ?\uFB1E)))
  (should (= 28 (fontsloth-shape--modified-combining-class ?\u064B)))
  (should (= 31 (fontsloth-shape--modified-combining-class ?\u064E)))
  (should (= 27 (fontsloth-shape--modified-combining-class ?\u0651)))
  (should (= 34 (fontsloth-shape--modified-combining-class ?\u0652)))
  (should (= 35 (fontsloth-shape--modified-combining-class ?\u0670)))
  (should (= 36 (fontsloth-shape--modified-combining-class ?\u0711)))
  (should (= 4 (fontsloth-shape--modified-combining-class ?\u0C55)))
  (should (= 5 (fontsloth-shape--modified-combining-class ?\u0C56)))
  (should (= 3 (fontsloth-shape--modified-combining-class ?\u0E38)))
  (should (= 107 (fontsloth-shape--modified-combining-class ?\u0E48)))
  (should (= 118 (fontsloth-shape--modified-combining-class ?\u0EB8)))
  (should (= 122 (fontsloth-shape--modified-combining-class ?\u0EC8)))
  (should (= 129 (fontsloth-shape--modified-combining-class ?\u0F71)))
  (should (= 132 (fontsloth-shape--modified-combining-class ?\u0F72)))
  (should (= 131 (fontsloth-shape--modified-combining-class ?\u0F74)))
  (should (= 254 (fontsloth-shape--modified-combining-class ?\u1A60)))
  (should (= 254 (fontsloth-shape--modified-combining-class ?\u0FC6)))
  (should (= 127 (fontsloth-shape--modified-combining-class ?\u0F39))))

(ert-deftest fontsloth-shape-test-reorder-combining-marks ()
  "Mark runs sort by modified class for every script, stably.
Shadda sorts ahead of its vowel, carrying its source index along.  Two
marks with the same class keep their relative order, and a base ends the
run so marks on either side of it never compare."
  (should (= 27 (fontsloth-shape--modified-combining-class ?\u0651)))
  (should (= 31 (fontsloth-shape--modified-combining-class ?\u064E)))
  (should (= 220 (fontsloth-shape--modified-combining-class ?\u0323)))
  (let ((items (list (cons ?\u0628 0) (cons ?\u064E 1) (cons ?\u0651 2))))
    (should (equal (list (cons ?\u0628 0) (cons ?\u0651 2) (cons ?\u064E 1))
                   (fontsloth-shape--reorder-combining-marks items))))
  ;; Patah 20, sheva 22, dagesh 12: the sort is not the identity.
  (let ((items (list (cons ?\u05D0 0) (cons ?\u05B7 1)
                     (cons ?\u05B0 2) (cons ?\u05BC 3))))
    (should (equal (list (cons ?\u05D0 0) (cons ?\u05BC 3)
                         (cons ?\u05B7 1) (cons ?\u05B0 2))
                   (fontsloth-shape--reorder-combining-marks items))))
  ;; Equal modified classes are a stable sort.
  (let ((items (list (cons ?a 0) (cons ?\u0301 1) (cons ?\u0300 2))))
    (should (equal items (fontsloth-shape--reorder-combining-marks items))))
  ;; A base flushes the run: cedilla (202) after the second base sorts
  ;; before acute (230) within its own run only.
  (let ((items (list (cons ?a 0) (cons ?\u0301 1)
                     (cons ?b 2) (cons ?\u0327 3))))
    (should (equal items (fontsloth-shape--reorder-combining-marks items))))
  (let ((items (list (cons ?b 0) (cons ?\u0301 1) (cons ?\u0327 2))))
    (should (equal (list (cons ?b 0) (cons ?\u0327 2) (cons ?\u0301 1))
                   (fontsloth-shape--reorder-combining-marks items)))))

(ert-deftest fontsloth-shape-test-reorder-arabic-modifier-marks ()
  "Arabic modifier combining marks move to the start of their run.
HarfBuzz moves a Modifier_Combining_Mark ahead of the vowel it modifies,
so the hamza above is positioned before the fatha instead of stacking on
top of it.  The ccc-220 marks move before the ccc-230 ones."
  (let ((items (list (cons ?\u0628 0) (cons ?\u064E 1)
                     (cons ?\u0654 2))))
    (should (equal (list (cons ?\u0628 0) (cons ?\u0654 2)
                         (cons ?\u064E 1))
                   (fontsloth-shape--reorder-combining-marks items "arab"))))
  (should (equal (list (cons ?\u0655 1) (cons ?\u0654 2) (cons ?\u064E 0))
                 (fontsloth-shape--reorder-arabic-modifier-marks
                  (list (cons ?\u064E 0) (cons ?\u0655 1)
                        (cons ?\u0654 2)))))
  ;; A ccc-220 mark that is not a Modifier_Combining_Mark stays put.
  (let ((items (list (cons ?\u064E 0) (cons ?\u0323 1))))
    (should (equal items
                   (fontsloth-shape--reorder-arabic-modifier-marks items)))))

(ert-deftest fontsloth-shape-test-mark-to-ligature-attachment ()
  "Attach a mark to the matching ligature component with a type-5 lookup."
  (let* ((mark-anchor (list (cons 'x-coord 10) (cons 'y-coord 20)))
         (attach (list (cons 'component-count 2)
                       (cons 'anchors
                             (vector (list (cons 'x-coord 100)
                                           (cons 'y-coord 200))
                                     (list (cons 'x-coord 110)
                                           (cons 'y-coord 210))
                                     (list (cons 'x-coord 120)
                                           (cons 'y-coord 220))
                                     (list (cons 'x-coord 130)
                                           (cons 'y-coord 230))))))
         (subtable (list (cons 'class-count 2)
                         (cons 'mark-coverage
                               (fontsloth-shape-test--coverage 50))
                         (cons 'ligature-coverage
                               (fontsloth-shape-test--coverage 60))
                         (cons 'mark-array
                               (list (cons 'mark-records
                                           (vector (list (cons 'mark-class 1))))
                                     (cons 'anchors (vector mark-anchor))))
                         (cons 'ligature-array
                               (list (cons 'attachments (vector attach))))))
         (lookup (list (cons 'lookup-type 5)
                       (cons 'subtables (vector subtable))))
         (ligature (fontsloth-shape-glyph-create
                    :glyph-id 60 :cluster 0 :ligature? t
                    :ligature-components 2
                    :components (vector 0 1)))
         (glyphs (list ligature (fontsloth-shape-test--glyph 50 1)))
         (class-def (list (cons 'format 1)
                          (cons 'start-glyph-id 50)
                          (cons 'glyph-count 11)
                          (cons 'class-value-array
                                (vector 3 0 0 0 0 0 0 0 0 0 2))))
         (fontsloth-shape--gdef (list (cons 'glyph-class-def class-def)))
         (output (fontsloth-shape-apply-mark-attachment
                  glyphs (list lookup))))
    (should (= 120 (fontsloth-shape-glyph-x-offset (nth 1 output))))
    (should (= 210 (fontsloth-shape-glyph-y-offset (nth 1 output))))))

(ert-deftest fontsloth-shape-test-multiplied-mark-to-ligature ()
  "A multiplied piece cannot hide the ligature behind it from a mark.
HarfBuzz's MarkLigPos search steps over a multiplied piece whose ligature
component is past the first, unless the ligature table covers it.  Here
glyph 90 is not covered, so the mark reaches ligature 80 and takes its
last component anchor.  Without the search the mark would stop at 90 and
find no ligature there."
  (let* ((mark-anchor (list (cons 'x-coord 10) (cons 'y-coord 20)))
         (attach (list (cons 'component-count 2)
                       (cons 'anchors
                             (vector (list (cons 'x-coord 100)
                                           (cons 'y-coord 200))
                                     (list (cons 'x-coord 110)
                                           (cons 'y-coord 210))))))
         (subtable (list (cons 'class-count 1)
                         (cons 'mark-coverage
                               (fontsloth-shape-test--coverage 50))
                         (cons 'ligature-coverage
                               (fontsloth-shape-test--coverage 80))
                         (cons 'mark-array
                               (list (cons 'mark-records
                                           (vector (list (cons 'mark-class 0))))
                                     (cons 'anchors (vector mark-anchor))))
                         (cons 'ligature-array
                               (list (cons 'attachments (vector attach))))))
         (lookup (list (cons 'lookup-type 5)
                       (cons 'subtables (vector subtable))))
         (ligature (fontsloth-shape-glyph-create
                    :glyph-id 80 :cluster 0 :ligature? t
                    :ligature-id 5 :ligature-components 2))
         (piece (fontsloth-shape-glyph-create
                 :glyph-id 90 :cluster 0 :multiplied? t
                 :ligature-id 5 :ligature-component 1))
         (glyphs (list ligature piece (fontsloth-shape-test--glyph 50 0)))
         (class-def (list (cons 'format 1)
                          (cons 'start-glyph-id 50)
                          (cons 'glyph-count 41)
                          (cons 'class-value-array
                                (vconcat (list 3) (make-list 29 0)
                                         (list 2) (make-list 9 0)
                                         (list 2)))))
         (fontsloth-shape--gdef (list (cons 'glyph-class-def class-def))))
    (should (= 0 (fontsloth-shape--apply-mark-to-ligature-at
                  glyphs 2 lookup)))
    (should (= 100 (fontsloth-shape-glyph-x-offset (nth 2 glyphs))))
    (should (= 190 (fontsloth-shape-glyph-y-offset (nth 2 glyphs))))))

(ert-deftest fontsloth-shape-test-multiplied-ligation-components ()
  "Later pieces of a multiplied sequence add no ligature component.
HarfBuzz's `get_lig_num_comps_in_ligation' leaves them on the first
piece's component, so a ligature over the two pieces has one component.
The new ligature is not multiplied."
  (let* ((glyphs (list (fontsloth-shape-glyph-create
                        :glyph-id 1 :cluster 0 :multiplied? t
                        :ligature-component 0)
                       (fontsloth-shape-glyph-create
                        :glyph-id 2 :cluster 0 :multiplied? t
                        :ligature-component 1)))
         (output (fontsloth-shape-apply-ligature-lookup
                  glyphs (fontsloth-shape-test--lookup))))
    (should (= 1 (length output)))
    (should (= 9 (fontsloth-shape-glyph-glyph-id (car output))))
    (should (= 1 (fontsloth-shape-glyph-ligature-components (car output))))
    (should-not (fontsloth-shape-glyph-multiplied? (car output)))))

(ert-deftest fontsloth-shape-test-ligature-glyph-props ()
  "A ligature and the glyphs it skipped share a ligature id.
Each skipped glyph records the component it fell in, and GPOS picks the
matching component anchor from that instead of always taking the last
one."
  (let* ((fontsloth-shape--ligature-id-counter 0)
         (class-def (list (cons 'format 1)
                          (cons 'start-glyph-id 1)
                          (cons 'glyph-count 2)
                          (cons 'class-value-array (vector 1 3))))
         (fontsloth-shape--gdef (list (cons 'glyph-class-def class-def)))
         (glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 0)
                       (fontsloth-shape-test--glyph 3 0)
                       (fontsloth-shape-test--glyph 4 0)
                       (fontsloth-shape-test--glyph 5 0)))
         (chunk (car (fontsloth-shape--ligature-glyphs glyphs 0 9 '(2 4))))
         (ligature (car chunk))
         (skipped (cdr chunk))
         (plain (fontsloth-shape-test--glyph 6 0)))
    (should (= 3 (fontsloth-shape-glyph-ligature-components ligature)))
    (should (= 1 (fontsloth-shape-glyph-ligature-id ligature)))
    (should (= 2 (length skipped)))
    (should (equal '(2 4) (mapcar #'fontsloth-shape-glyph-glyph-id skipped)))
    (should (equal (make-list 2 (fontsloth-shape-glyph-ligature-id ligature))
                   (mapcar #'fontsloth-shape-glyph-ligature-id skipped)))
    (should (equal '(1 2)
                   (mapcar #'fontsloth-shape--glyph-lig-comp skipped)))
    (should (= 0 (fontsloth-shape--glyph-ligature-component-index
                  ligature (nth 0 skipped))))
    (should (= 1 (fontsloth-shape--glyph-ligature-component-index
                  ligature (nth 1 skipped))))
    (should (= 2 (fontsloth-shape--glyph-ligature-component-index
                  ligature plain)))
    (should (= 0 (fontsloth-shape--glyph-ligature-component-index
                  plain (nth 1 skipped))))))


(ert-deftest fontsloth-shape-test-kern-pair-format1 ()
  "Apply a GPOS format-1 pair kerning adjustment."
  (let* ((pair (list (cons 'second-glyph-id 2)
                     (cons 'value-1 (list (cons 'x-advance -50)))
                     (cons 'value-2 nil)))
         (set (list (cons 'pair-values (vector pair))))
         (subtable (list (cons 'pair-pos-format 1)
                         (cons 'coverage (fontsloth-shape-test--coverage 1))
                         (cons 'pair-sets (vector set))))
         (lookup (list (cons 'lookup-type 2)
                       (cons 'subtables (vector subtable))))
         (glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 1)))
         (output (fontsloth-shape-apply-kern glyphs (list lookup))))
    (should (= -50 (fontsloth-shape-glyph-x-advance (nth 0 output))))
    (should (= 0 (fontsloth-shape-glyph-x-advance (nth 1 output))))))

(ert-deftest fontsloth-shape-test-pair-placement-values ()
  "A pair's value records move both glyphs, not just their advances.
Value 1 applies to the first glyph and value 2 to the second, each
carrying x/y placement and x advance the way HarfBuzz applies a type-2
lookup."
  (let* ((pair (list (cons 'second-glyph-id 2)
                     (cons 'value-1 (list (cons 'x-placement 5)
                                          (cons 'x-advance -50)))
                     (cons 'value-2 (list (cons 'y-placement -7)
                                          (cons 'x-advance 10)))))
         (set (list (cons 'pair-values (vector pair))))
         (subtable (list (cons 'pair-pos-format 1)
                         (cons 'coverage (fontsloth-shape-test--coverage 1))
                         (cons 'pair-sets (vector set))))
         (lookup (list (cons 'lookup-type 2)
                       (cons 'subtables (vector subtable))))
         (glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 1)))
         (output (fontsloth-shape-apply-kern glyphs (list lookup))))
    (should (= 5 (fontsloth-shape-glyph-x-offset (nth 0 output))))
    (should (= -50 (fontsloth-shape-glyph-x-advance (nth 0 output))))
    (should (= -7 (fontsloth-shape-glyph-y-offset (nth 1 output))))
    (should (= 10 (fontsloth-shape-glyph-x-advance (nth 1 output))))))

(ert-deftest fontsloth-shape-test-kern-pair-format2 ()
  "Apply a GPOS format-2 class pair kerning adjustment."
  (let* ((record (list (cons 'value-1 (list (cons 'x-advance -30)))
                       (cons 'value-2 nil)))
         (subtable (list (cons 'pair-pos-format 2)
                         (cons 'coverage (fontsloth-shape-test--coverage 1))
                         (cons 'class-def-1
                               (fontsloth-shape-test--class-def 1 0))
                         (cons 'class-def-2
                               (fontsloth-shape-test--class-def 2 0))
                         (cons 'class-records (vector (vector record)))))
         (lookup (list (cons 'lookup-type 2)
                       (cons 'subtables (vector subtable))))
         (glyphs (list (fontsloth-shape-test--glyph 1 0)
                       (fontsloth-shape-test--glyph 2 1)))
         (output (fontsloth-shape-apply-kern glyphs (list lookup))))
    (should (= -30 (fontsloth-shape-glyph-x-advance (nth 0 output))))))

(ert-deftest fontsloth-shape-test-indic-syllables ()
  "Segment Indic text into syllables at bases and halant clusters."
  (should (equal '((0 . 2)) (fontsloth-shape--indic-syllables "कि")))
  (should (equal '((0 . 3)) (fontsloth-shape--indic-syllables "क्ष")))
  (should (equal '((0 . 2) (2 . 6))
                 (fontsloth-shape--indic-syllables "हिन्दी")))
  (should (equal '((0 . 1) (1 . 4))
                 (fontsloth-shape--indic-syllables "कर्म")))
  (should (equal '((0 . 6)) (fontsloth-shape--indic-syllables "स्त्री")))
  ;; Joiners keep the following consonant in the same syllable.
  (should (equal '((0 . 4))
                 (fontsloth-shape--indic-syllables "क्\u200dष"))))

(ert-deftest fontsloth-shape-test-indic-syllable-starts ()
  "Every source index maps to the start of its syllable."
  (let* ((text "कर्म")
         (starts (fontsloth-shape--syllable-start-vector
                  text (fontsloth-shape--indic-syllables text))))
    (should (equal [0 1 1 1] starts))))

(ert-deftest fontsloth-shape-test-pre-base-p ()
  "Pre-base items come from the positional category, not a script list."
  (should (fontsloth-shape--pre-base-p ?\u093F))
  (should-not (fontsloth-shape--pre-base-p ?\u0940))
  (should (fontsloth-shape--pre-base-p ?\u17C1))
  (should (fontsloth-shape--pre-base-p ?\u103C))
  (should-not (fontsloth-shape--pre-base-p ?a)))

(ert-deftest fontsloth-shape-test-halant-categories ()
  "Stackers come from the syllabic category, not the character name."
  (should (fontsloth-shape--indic-halant-p ?\u094D))
  (should (fontsloth-shape--indic-halant-p ?\u17D2))
  (should (fontsloth-shape--indic-halant-p ?\u1039))
  (should-not (fontsloth-shape--indic-halant-p ?\u103A)))

(ert-deftest fontsloth-shape-test-propagate-mark-offsets ()
  "Mark offsets accumulate the base offset and skip its advances.
HarfBuzz subtracts the advances between a base and its mark for
left-to-right text and adds them for right-to-left text."
  (cl-letf (((symbol-function 'fontsloth-shape--glyph-advance)
             (lambda (_glyph _data) 70)))
    (let* ((base (fontsloth-shape-glyph-create :glyph-id 1 :y-offset 5))
           (mark (fontsloth-shape-glyph-create :glyph-id 2 :x-offset 500))
           (glyphs (list base mark))
           (chains (vector nil 0)))
      (fontsloth-shape--propagate-mark-offsets glyphs chains nil nil)
      (should (= 430 (fontsloth-shape-glyph-x-offset mark)))
      (should (= 5 (fontsloth-shape-glyph-y-offset mark))))
    (let* ((base (fontsloth-shape-glyph-create :glyph-id 1))
           (mark (fontsloth-shape-glyph-create :glyph-id 2 :x-offset 500))
           (glyphs (list base mark))
           (chains (vector nil 0)))
      (fontsloth-shape--propagate-mark-offsets glyphs chains nil t)
      (should (= 570 (fontsloth-shape-glyph-x-offset mark)))))
  ;; A mark attached to a mark inherits the accumulated offset.
  (cl-letf (((symbol-function 'fontsloth-shape--glyph-advance)
             (lambda (_glyph _data) 0)))
    (let* ((base (fontsloth-shape-glyph-create :glyph-id 1 :x-offset 100
                                               :y-offset 5))
           (mark1 (fontsloth-shape-glyph-create :glyph-id 2 :x-offset 500))
           (mark2 (fontsloth-shape-glyph-create :glyph-id 3 :x-offset 20))
           (glyphs (list base mark1 mark2))
           (chains (vector nil 0 1)))
      (fontsloth-shape--propagate-mark-offsets glyphs chains nil nil)
      (should (= 600 (fontsloth-shape-glyph-x-offset mark1)))
      (should (= 620 (fontsloth-shape-glyph-x-offset mark2)))
      (should (= 5 (fontsloth-shape-glyph-y-offset mark2))))))

(ert-deftest fontsloth-shape-test-indic-syllable-base ()
  "The base is the last consonant that a halant does not follow."
  (should (= 2 (fontsloth-shape--syllable-base "क्ष" '(0 . 3))))
  (should (= 3 (fontsloth-shape--syllable-base "कर्म" '(1 . 4))))
  (should (= 4 (fontsloth-shape--syllable-base "स्त्री" '(0 . 6))))
  ;; A syllable-final halant leaves the consonant before it as the base.
  (should (= 0 (fontsloth-shape--syllable-base "क्" '(0 . 2)))))

(ert-deftest fontsloth-shape-test-indic-feature-gate ()
  "The half feature only reaches glyphs before the base."
  (let* ((text "क्ष")
         (syllables (fontsloth-shape--indic-syllables text))
         (syllable-of (fontsloth-shape--syllable-start-vector text syllables))
         (bases (fontsloth-shape--syllable-bases text syllables))
         (glyphs (cl-loop for index below 3
                          collect (fontsloth-shape-glyph-create
                                   :glyph-id index :source index))))
    (should (equal [t t nil]
                   (fontsloth-shape--feature-gate
                    '((feature-tag . "half")) glyphs text syllable-of bases))))
  (let* ((text "क्")
         (syllables (fontsloth-shape--indic-syllables text))
         (syllable-of (fontsloth-shape--syllable-start-vector text syllables))
         (bases (fontsloth-shape--syllable-bases text syllables))
         (glyphs (cl-loop for index below 2
                          collect (fontsloth-shape-glyph-create
                                   :glyph-id index :source index))))
    (should (equal [nil nil]
                   (fontsloth-shape--feature-gate
                    '((feature-tag . "half")) glyphs text syllable-of bases)))))

(ert-deftest fontsloth-shape-test-indic-word-start-gate ()
  "The init feature only reaches the first glyph of each word.
HarfBuzz treats it as a word-initial feature, so a second syllable of the
same word and a glyph after a space are excluded."
  (let* ((text "क क")
         (syllables (fontsloth-shape--indic-syllables text))
         (syllable-of (fontsloth-shape--syllable-start-vector text syllables))
         (bases (fontsloth-shape--syllable-bases text syllables))
         (glyphs (cl-loop for source in '(0 1 2)
                          collect (fontsloth-shape-glyph-create
                                   :glyph-id source :source source))))
    (should (equal [t nil t]
                   (fontsloth-shape--feature-gate
                    '((feature-tag . "init")) glyphs text syllable-of bases))))
  ;; A single word with two syllables only marks its first glyph.
  (let* ((text "कक")
         (syllables (fontsloth-shape--indic-syllables text))
         (syllable-of (fontsloth-shape--syllable-start-vector text syllables))
         (bases (fontsloth-shape--syllable-bases text syllables))
         (glyphs (cl-loop for source in '(0 1)
                          collect (fontsloth-shape-glyph-create
                                   :glyph-id source :source source))))
    (should (equal [t nil]
                   (fontsloth-shape--feature-gate
                    '((feature-tag . "init")) glyphs text syllable-of bases)))))

(ert-deftest fontsloth-shape-test-normalized-text ()
  "Compose a base and its mark when the font maps the composed character.
A character the font lacks is split into its canonical parts when the
font maps both of them, keeping the original index for both."
  (cl-labels ((font-with (characters)
                (let ((map (make-hash-table :test 'eq)))
                  (dolist (character characters)
                    (puthash character 1 map))
                  (fontsloth--font-create
                   :name "test" :char-to-glyph map
                   :glyphs (vector) :units-per-em 1000))))
    (let ((normalized (fontsloth-shape--normalized-text
                       (font-with (list ?e ?q #xe9 #x301))
                       (string ?e #x301))))
      (should (equal (string #xe9) (car normalized)))
      (should (equal [0] (cdr normalized))))
    ;; No composed glyph for q plus acute: the parts stay separate.
    (let ((normalized (fontsloth-shape--normalized-text
                       (font-with (list ?q #x301))
                       (string ?q #x301))))
      (should (equal (string ?q #x301) (car normalized)))
      (should (equal [0 1] (cdr normalized))))
    ;; The font maps e and acute but not e-acute, so e-acute splits.
    (let ((normalized (fontsloth-shape--normalized-text
                       (font-with (list ?e #x301))
                       (string #xe9))))
      (should (equal (string ?e #x301) (car normalized)))
      (should (equal [0 0] (cdr normalized))))))

(ert-deftest fontsloth-shape-test-single-pos-format1 ()
  "A format-1 single adjustment moves the glyph and its advance.
Placement values land in the offsets and advance values in the advance,
which is how HarfBuzz applies a type-1 lookup."
  (let* ((value (list (cons 'x-placement 7)
                      (cons 'y-placement -3)
                      (cons 'x-advance 40)))
         (subtable (list (cons 'single-pos-format 1)
                         (cons 'value-format 13)
                         (cons 'coverage
                               (list (cons 'format 1)
                                     (cons 'glyph-count 1)
                                     (cons 'glyphs (vector 5))))
                         (cons 'value value)))
         (lookup (list (cons 'lookup-type 1)
                       (cons 'subtables (vector subtable))))
         (glyphs (list (fontsloth-shape-glyph-create :glyph-id 5 :cluster 0)
                       (fontsloth-shape-glyph-create :glyph-id 6 :cluster 1)))
         (output (fontsloth-shape-apply-single-pos glyphs (list lookup))))
    (should (= 7 (fontsloth-shape-glyph-x-offset (nth 0 output))))
    (should (= -3 (fontsloth-shape-glyph-y-offset (nth 0 output))))
    (should (= 40 (fontsloth-shape-glyph-x-advance (nth 0 output))))
    ;; The uncovered glyph is untouched.
    (should (= 0 (fontsloth-shape-glyph-x-advance (nth 1 output)))
            )))

(ert-deftest fontsloth-shape-test-single-pos-format2 ()
  "A format-2 single adjustment indexes its value array by coverage."
  (let* ((subtable (list (cons 'single-pos-format 2)
                         (cons 'value-format 5)
                         (cons 'coverage
                               (list (cons 'format 1)
                                     (cons 'glyph-count 2)
                                     (cons 'glyphs (vector 5 6))))
                         (cons 'values
                               (vector (list (cons 'x-advance 10))
                                       (list (cons 'x-advance 20))))))
         (lookup (list (cons 'lookup-type 1)
                       (cons 'subtables (vector subtable))))
         (glyphs (list (fontsloth-shape-glyph-create :glyph-id 5 :cluster 0)
                       (fontsloth-shape-glyph-create :glyph-id 6 :cluster 1)))
         (output (fontsloth-shape-apply-single-pos glyphs (list lookup))))
    (should (= 10 (fontsloth-shape-glyph-x-advance (nth 0 output))))
    (should (= 20 (fontsloth-shape-glyph-x-advance (nth 1 output))))))

(ert-deftest fontsloth-shape-test-cursive-attachment ()
  "A cursive exit anchor joins the next glyph's entry anchor.
The advance and offset split is HarfBuzz's: the first glyph's advance
becomes the exit anchor x, and the second glyph moves left by its entry
anchor x and shortens its advance to match.  The second glyph carries
the vertical offset because the lookup is not flagged right-to-left."
  (let* ((records
          (vector
           (list (cons 'entry-anchor nil)
                 (cons 'exit-anchor (list (cons 'x-coord 100)
                                          (cons 'y-coord 10))))
           (list (cons 'entry-anchor (list (cons 'x-coord 20)
                                           (cons 'y-coord 0)))
                 (cons 'exit-anchor nil))))
         (subtable (list (cons 'cursive-pos-format 1)
                         (cons 'coverage
                               (list (cons 'format 1)
                                     (cons 'glyph-count 2)
                                     (cons 'glyphs (vector 1 2))))
                         (cons 'entry-exit-records records)))
         (lookup (list (cons 'lookup-type 3)
                       (cons 'flag (list (cons 'right-to-left nil)))
                       (cons 'subtables (vector subtable))))
         (glyphs (list (fontsloth-shape-glyph-create :glyph-id 1 :cluster 0)
                       (fontsloth-shape-glyph-create :glyph-id 2 :cluster 1))))
    (cl-letf (((symbol-function 'fontsloth-shape--glyph-advance)
               (lambda (_glyph _data) 50)))
      (let ((output (fontsloth-shape-apply-cursive glyphs (list lookup) nil)))
        ;; The first glyph's advance becomes the exit anchor x: 100 - 50.
        (should (= 50 (fontsloth-shape-glyph-x-advance (nth 0 output))))
        ;; The second glyph moves left by its entry anchor x (20).
        (should (= -20 (fontsloth-shape-glyph-x-offset (nth 1 output))))
        (should (= -20 (fontsloth-shape-glyph-x-advance (nth 1 output))))
        ;; 10 (exit y) - 0 (entry y) shifts the child glyph.
        (should (= 10 (fontsloth-shape-glyph-y-offset (nth 1 output))))))))

(ert-deftest fontsloth-shape-test-cursive-rtl-and-skip ()
  "A right-to-left cursive lookup steps over ignored marks.
The flag makes the left glyph the child, so it carries the vertical
offset and loses the exit anchor's advance.  The right glyph's advance
becomes its entry anchor.  The ignored mark in between is untouched."
  (let* ((records
          (vector
           (list (cons 'entry-anchor nil)
                 (cons 'exit-anchor (list (cons 'x-coord 100)
                                          (cons 'y-coord 10))))
           (list (cons 'entry-anchor (list (cons 'x-coord 20)
                                           (cons 'y-coord 0)))
                 (cons 'exit-anchor nil))))
         (subtable (list (cons 'cursive-pos-format 1)
                         (cons 'coverage
                               (list (cons 'format 1)
                                     (cons 'glyph-count 2)
                                     (cons 'glyphs (vector 1 2))))
                         (cons 'entry-exit-records records)))
         (lookup (list (cons 'lookup-type 3)
                       (cons 'flag (list (cons 'right-to-left t)
                                         (cons 'ignore-marks t)))
                       (cons 'subtables (vector subtable))))
         (class-def (list (cons 'format 1)
                          (cons 'start-glyph-id 3)
                          (cons 'glyph-count 1)
                          (cons 'class-value-array (vector 3))))
         (fontsloth-shape--gdef (list (cons 'glyph-class-def class-def)))
         (glyphs (list (fontsloth-shape-glyph-create :glyph-id 1 :cluster 0)
                       (fontsloth-shape-glyph-create :glyph-id 3 :cluster 1)
                       (fontsloth-shape-glyph-create :glyph-id 2 :cluster 2))))
    (cl-letf (((symbol-function 'fontsloth-shape--glyph-advance)
               (lambda (_glyph _data) 50)))
      (let ((output (fontsloth-shape-apply-cursive glyphs (list lookup) nil)))
        ;; i: advance -= exit_x (100); offset -= 100; child carries -10.
        (should (= -100 (fontsloth-shape-glyph-x-advance (nth 0 output))))
        (should (= -100 (fontsloth-shape-glyph-x-offset (nth 0 output))))
        (should (= -10 (fontsloth-shape-glyph-y-offset (nth 0 output))))
        ;; The ignored mark stays put.
        (should (= 0 (fontsloth-shape-glyph-x-offset (nth 1 output))))
        (should (= 0 (fontsloth-shape-glyph-y-offset (nth 1 output))))
        ;; j: advance becomes entry_x (20) minus its base advance (50).
        (should (= -30 (fontsloth-shape-glyph-x-advance (nth 2 output))))
        (should (= 0 (fontsloth-shape-glyph-y-offset (nth 2 output))))))))

(provide 'fontsloth-shape-test)
;;; fontsloth-shape-test.el ends here
