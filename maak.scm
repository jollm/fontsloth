;;; maak.scm --- fontsloth task runner -*- scheme -*-

;;; Commentary:

;; Tasks for fontsloth.  Run `maak` with no arguments to run the tests,
;; or `maak -l` to list all tasks.
;;
;; The Emacs executable can be overridden with the EMACS environment
;; variable.  Test fonts are checked in under test/fonts/, so no system
;; fonts or window system are required.

(define-module (maak)
  #:declarative? #t
  #:use-module (ice-9 ftw)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (maak maak)
  #:export (default all compile test test-file coverage benchmark lint
            checkdoc package-lint melpazoid clean gpos-survey bidi-conformance))

(define emacs (or (getenv "EMACS") "emacs"))

(define source-files
  '("fontsloth-bbox.el"
    "fontsloth-cache.el"
    "fontsloth--common-types.el"
    "fontsloth-coords.el"
    "fontsloth.el"
    "fontsloth-geometry.el"
    "fontsloth-glyph.el"
    "fontsloth-layout-bidi.el"
    "fontsloth-layout.el"
    "fontsloth-layout-lb-tables.el"
    "fontsloth-layout-linebreak.el"
    "fontsloth-line.el"
    "fontsloth-shape.el"
    "fontsloth-log.el"
    "fontsloth-otf--mac-names.el"
    "fontsloth-otf-.el"
    "fontsloth-otf-cff-dict.el"
    "fontsloth-otf-cff.el"
    "fontsloth-otf-cff2.el"
    "fontsloth-otf-glyf.el"
    "fontsloth-otf-gvar.el"
    "fontsloth-otf-hvar.el"
    "fontsloth-otf-kern.el"
    "fontsloth-otf-typo.el"
    "fontsloth-otf-var.el"
    "fontsloth-otf.el"
    "fontsloth-point.el"
    "fontsloth-raster.el"
    "fontsloth-woff.el"))

(define (test-files)
  "Return the test files in this directory, sorted."
  (sort (filter (lambda (f) (string-suffix? "-test.el" f))
                (scandir "."))
        string<?))

(define (compile)
  "Byte-compile the fontsloth sources."
  (let ((files (string-join source-files " ")))
    ($ (list (format #f "~a --batch -L . -f batch-byte-compile ~a"
                     emacs files)))))

(define (test)
  "Run the complete ERT suite in batch mode."
  (let* ((files (test-files))
         (loads (string-join (map (lambda (f) (string-append "-l " f))
                                  files)
                             " ")))
    (when (null? files)
      (error "No test files found"))
    ($ (list (format #f "~a --batch -L . -l ert ~a --eval '(ert-run-tests-batch-and-exit)'"
                     emacs loads)))))

(define (test-file file)
  "Run one ERT test file, e.g. `maak test-file -- fontsloth-test.el'."
  ($ (list (format #f "~a --batch -L . -l ert -l ~a --eval '(ert-run-tests-batch-and-exit)'"
                   emacs file))))

(define (coverage-test-files)
  "Return the test files used for per-file coverage.
The end-to-end and invariant suites are excluded: they are expensive and
are re-run for every source file."
  (remove (lambda (file)
            (or (string-suffix? "-e2e-test.el" file)
                (string-suffix? "-invariant-test.el" file)))
          (test-files)))

(define (coverage)
  "Report per-file test coverage, one Emacs process per source file."
  (dynamic-wind
    (lambda () (compile))
    (lambda ()
      (let ((tests (string-join (coverage-test-files) " ")))
        (for-each
         (lambda (source)
           ($ (list (format #f "~a --batch -L . -l scripts/coverage.el -- ~a ~a"
                            emacs source tests))))
         source-files)))
    (lambda () (clean))))

(define (benchmark . fonts)
  "Byte-compile, then run the load/outline/shape/raster benchmark on FONTS.
With no fonts, use the checked-in fixtures plus FONTSLOTH_BENCH_FONT.
Byte-compiling is important: interpreted closures dominate the
outlining measurements and are not representative of installed use."
  (compile)
  (dynamic-wind
    (lambda () #f)
    (lambda ()
      (let ((args (if (null? fonts) "" (string-join fonts " "))))
        ($ (list (or emacs "emacs")
                 "--batch -L . -l scripts/benchmark.el --"
                 args))))
    (lambda () (clean))))

(define (checkdoc)
  "Run checkdoc over the fontsloth sources."
  (for-each
   (lambda (file)
     ($ (list (format #f "~a --batch -L . --eval '(progn (require (quote checkdoc)) (checkdoc-file \"~a\"))'"
                      emacs file))))
   source-files))

(define (package-lint)
  "Run package-lint over the fontsloth sources."
  ($ `("guix shell -C -m manifest.scm --"
       "emacs --batch -L . -l scripts/package-lint.el"
       "-f package-lint-batch-and-exit"
       ,@source-files)))

(define (lint)
  "Run checkdoc and package-lint."
  (checkdoc)
  (package-lint))

(define (gpos-survey)
  "Compare every golden case's GPOS offsets and advances with hb-shape.
Set FONTSLOTH_SURVEY_STRICT=1 to exit non-zero on a mismatch and
FONTSLOTH_SURVEY_FILTER to limit the cases."
  ($ (list (format #f "~a --batch -L . -l scripts/gpos-offset-survey.el"
                   emacs))))

(define (bidi-conformance)
  "Run the optional full Unicode bidi conformance files.
Set FONTSLOTH_BIDI_TEST_FILE and/or FONTSLOTH_BIDI_CHARACTER_TEST_FILE."
  ($ (list (format #f "~a --batch -L . -l scripts/bidi-conformance.el"
                   emacs))))

(define melpazoid-recipe
  "(fontsloth :fetcher github :repo \"jollm/fontsloth\")")

(define (melpazoid)
  "Run melpazoid against the fontsloth MELPA recipe from this checkout.
Requires a melpazoid checkout at ../melpazoid (override with MELPAZOID_DIR)
and a working Docker daemon.  The container build can fail transiently.
Set MELPAZOID_RECIPE to override the recipe, and WARN_IS_ERROR=true to make
warnings fail the run."
  (let* ((dir (or (getenv "MELPAZOID_DIR") "../melpazoid"))
         (recipe (or (getenv "MELPAZOID_RECIPE") melpazoid-recipe))
         (local-repo (or (getenv "LOCAL_REPO") (getcwd)))
         (exist-ok (or (getenv "EXIST_OK") "true"))
         (warn-is-error (or (getenv "WARN_IS_ERROR") "false")))
    (unless (file-exists? (string-append dir "/melpazoid/melpazoid.py"))
      (error "melpazoid checkout not found at ~a; set MELPAZOID_DIR" dir))
    (with-env-vars `(("RECIPE" . ,recipe)
                     ("LOCAL_REPO" . ,local-repo)
                     ("EXIST_OK" . ,exist-ok)
                     ("WARN_IS_ERROR" . ,warn-is-error))
      (lambda ()
        ($ (list (format #f "make -C ~a" (shell-quote dir))))))))

(define (clean)
  "Remove byte-compiled files."
  ($ (list "rm -f *.elc test/*.elc")))

(define (all)
  "Compile and test."
  (compile)
  (test)
  (clean))

(define (default)
  "Run the test suite."
  (dynamic-wind
    (lambda () (compile))
    (lambda () (test))
    (lambda () (clean))))
