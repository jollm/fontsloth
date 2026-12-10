;;; bidi-conformance.el --- Optional full Unicode bidi conformance run -*- lexical-binding: t -*-

;; Copyright (C) 2025 Jo Gay <jo.gay@mailfence.com>

;; This file is NOT part of GNU Emacs.

;;; Commentary:

;; Run the full Unicode BidiCharacterTest.txt and BidiTest.txt files.
;; The files are not checked in.  Set:
;;
;;   FONTSLOTH_BIDI_CHARACTER_TEST_FILE=/path/BidiCharacterTest.txt
;;   FONTSLOTH_BIDI_TEST_FILE=/path/BidiTest.txt
;;
;; Optional:
;;   FONTSLOTH_BIDI_CONFORMANCE_STRICT=1
;;     Exit non-zero if any case fails.
;;   FONTSLOTH_BIDI_CONFORMANCE_MAX_FAILURES=N
;;     Number of failure details to print (default 20).

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'fontsloth-layout-bidi-conformance-test)

(defun fontsloth-bidi-conformance--file (variable)
  "Return the file named by VARIABLE, or nil."
  (let ((file (getenv variable)))
    (and file (not (string-empty-p file)) file)))

(defun fontsloth-bidi-conformance--check-character (file failures)
  "Check FILE, prepending failures to FAILURES."
  (let ((passed 0)
        (failed 0)
        (total 0))
    (dolist (line (fontsloth-layout-bidi-conformance-test--cases file))
      (cl-incf total)
      (let* ((fields (mapcar #'string-trim (split-string line ";")))
             (text (fontsloth-layout-bidi-conformance-test--codepoints
                    (nth 0 fields)))
             (direction (fontsloth-layout-bidi-conformance-test--direction
                         (nth 1 fields)))
             (expected-base (string-to-number (nth 2 fields)))
             (expected-levels (fontsloth-layout-bidi-conformance-test--levels
                               (nth 3 fields)))
             (expected-order (fontsloth-layout-bidi-conformance-test--reorder
                              (nth 4 fields)))
             (result (fontsloth-layout-bidi-resolve text direction))
             (actual-levels (append (car result) nil))
             (actual-base (cdr result))
             (masked-levels (fontsloth-layout-bidi-conformance-test--level-mask
                             expected-levels actual-levels))
             (ok (and (= actual-base expected-base)
                      (cl-loop for expected in expected-levels
                               for actual in actual-levels
                               always (or (null expected) (= expected actual)))
                      (equal (fontsloth-layout-bidi-reorder masked-levels)
                             expected-order))))
        (if ok
            (cl-incf passed)
          (cl-incf failed)
          (push (format "BidiCharacterTest: %s" line) failures))))
    (list :passed passed :failed failed :total total :failures failures)))

(defun fontsloth-bidi-conformance--check-bidi-test (file failures)
  "Check BidiTest FILE, prepending failures to FAILURES."
  (let ((passed 0)
        (failed 0)
        (total 0))
    (dolist (case (fontsloth-layout-bidi-conformance-test--bidi-test-cases
                   file))
      (cl-incf total)
      (let* ((line (plist-get case :line))
             (expected-levels (plist-get case :levels))
             (expected-order (plist-get case :order))
             (result (fontsloth-layout-bidi-resolve
                      (plist-get case :text)
                      (plist-get case :direction)))
             (actual-levels (append (car result) nil))
             (masked-levels (fontsloth-layout-bidi-conformance-test--level-mask
                             expected-levels actual-levels))
             (ok (and (cl-loop for expected in expected-levels
                               for actual in actual-levels
                               always (or (null expected) (= expected actual)))
                      (or (null expected-order)
                          (equal (fontsloth-layout-bidi-reorder masked-levels)
                                 expected-order)))))
        (if ok
            (cl-incf passed)
          (cl-incf failed)
          (push (format "BidiTest: %s" line) failures))))
    (list :passed passed :failed failed :total total :failures failures)))

(defun fontsloth-bidi-conformance--report (name result)
  "Print a summary of RESULT for NAME."
  (princ (format "%s: %d/%d passed, %d failed\n"
                 name
                 (plist-get result :passed)
                 (plist-get result :total)
                 (plist-get result :failed))))

(defun fontsloth-bidi-conformance--main ()
  "Run the configured full conformance files."
  (let ((character-file (fontsloth-bidi-conformance--file
                         "FONTSLOTH_BIDI_CHARACTER_TEST_FILE"))
        (bidi-file (fontsloth-bidi-conformance--file
                    "FONTSLOTH_BIDI_TEST_FILE"))
        (failures nil)
        (results nil))
    (unless (or character-file bidi-file)
      (user-error
       "Set FONTSLOTH_BIDI_CHARACTER_TEST_FILE and/or FONTSLOTH_BIDI_TEST_FILE"))
    (when character-file
      (let ((result (fontsloth-bidi-conformance--check-character
                     character-file failures)))
        (push (cons "BidiCharacterTest" result) results)
        (setq failures (plist-get result :failures))
        (fontsloth-bidi-conformance--report "BidiCharacterTest" result)))
    (when bidi-file
      (let ((result (fontsloth-bidi-conformance--check-bidi-test
                     bidi-file failures)))
        (push (cons "BidiTest" result) results)
        (setq failures (plist-get result :failures))
        (fontsloth-bidi-conformance--report "BidiTest" result)))
    (let ((max-failures (string-to-number
                         (or (getenv "FONTSLOTH_BIDI_CONFORMANCE_MAX_FAILURES")
                             "20")))
          (total-failures (cl-loop for (_ . result) in results
                                   sum (plist-get result :failed))))
      (when (and (> total-failures 0) (> max-failures 0))
        (princ "First failures:\n")
        (dolist (failure (seq-take (nreverse failures) max-failures))
          (princ (format "  %s\n" failure))))
      (when (and (getenv "FONTSLOTH_BIDI_CONFORMANCE_STRICT")
                 (> total-failures 0))
        (kill-emacs 1)))))

(fontsloth-bidi-conformance--main)
;;; bidi-conformance.el ends here
