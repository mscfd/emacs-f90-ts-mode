;;; toc-diagnostics.el --- Diagnostics tests for the toc buffer of f90-ts-mode -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Martin Stein

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;;; Commentary:

;; Resource file with subtests for `f90-ts-toc', not meant to be loaded
;; directly.  It is registered in f90-ts-mode-test.el through
;; `f90-ts-mode-test--collection-register' and runs as a single ert test, with
;; one subtest per `f90-ts-mode-test-defsub' form below.
;;
;; These subtests check the Flymake diagnostic marks in the left fringe of the
;; toc buffer.  Flymake runs with a mock backend which reports diagnostics from
;; a table, so no compiler or LSP server is needed.  The marks are overlays of
;; the toc buffer, which are looked at directly, so the tests do not need a
;; graphical display.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'flymake)
(require 'f90-ts-mode)
(require 'f90-ts-mode-test)
(require 'f90-ts-toc)
(require 'toc-common)


;;;-----------------------------------------------------------------------------
;; mock Flymake backend

;; The basic text of `f90-ts-mode-test--toc-text' is used, with the entries m, a,
;; b, s, x and f.  The variables a and b share the span of their statement, so
;; a diagnostic only marks the variable whose identifier it overlaps.

(defvar f90-ts-mode-test--toc-diag-specs nil
  "Diagnostics which the mock Flymake backend reports.
A list of (BEG END TYPE), see `f90-ts-mode-test--toc-diag-report'.")


(defun f90-ts-mode-test--toc-diag-backend (report-fn &rest _)
  "Report `f90-ts-mode-test--toc-diag-specs' with REPORT-FN, synchronously."
  (let ((buffer (current-buffer)))
    (funcall report-fn
             (mapcar (lambda (spec)
                       (flymake-make-diagnostic
                        buffer (nth 0 spec) (nth 1 spec) (nth 2 spec) "mock"))
                     f90-ts-mode-test--toc-diag-specs))))


(defconst f90-ts-mode-test--toc-diag-error-bitmap
  '(flymake-double-exclamation-mark compilation-error)
  "Bitmap and face for errors, the defaults of Flymake.")


(defconst f90-ts-mode-test--toc-diag-warning-bitmap
  '(exclamation-mark compilation-warning)
  "Bitmap and face for warnings, the defaults of Flymake.")


;; introduced with Emacs 30, keep older versions quiet
;; required for flymake diagnostic testing
(defvar trusted-content)


(defmacro f90-ts-mode-test--toc-with-diag (var &rest body)
  "Run BODY with VAR a source buffer with basic text, the panel and Flymake on.
Flymake runs with the mock backend, which reports nothing at first.  The
diagnostic option and the bitmaps are bound to fixed values.  The toc is built
from the real parse tree, see `f90-ts-mode-test--toc-with-real'."
  (declare (indent 1))
  `(f90-ts-mode-test--toc-with-real ,var f90-ts-mode-test--toc-text
     (let ((f90-ts-toc-show-diagnostics t)
           (flymake-error-bitmap   f90-ts-mode-test--toc-diag-error-bitmap)
           (flymake-warning-bitmap f90-ts-mode-test--toc-diag-warning-bitmap)
           (f90-ts-mode-test--toc-diag-specs nil))
       (with-current-buffer ,var
         ;; this is required to allow execution of flymake backend in some
         ;; setups, this might open critical security holes if applied
         ;; generally, here it is restricted locally to a temporary buffer
         ;; with prepare fixed content, and a fixed flymake backend (see below)
         (setq-local trusted-content :all)
         (setq-local flymake-diagnostic-functions
                     (list #'f90-ts-mode-test--toc-diag-backend))
         (flymake-mode 1)
         (flymake-start))
       (f90-ts-toc--tick)
       ,@body)))


(defun f90-ts-mode-test--toc-diag-report (src &rest specs)
  "Let the mock backend of SRC report SPECS, and let the toc timer run once.
Each spec is (REGEXP TYPE) or (REGEXP GROUP TYPE): the diagnostic covers the
first match of REGEXP in SRC, or its GROUP, and has TYPE, for example `:error'.
Without specs, the diagnostics are removed."
  (setq f90-ts-mode-test--toc-diag-specs
        (with-current-buffer src
          (mapcar (lambda (spec)
                    (let ((regexp (nth 0 spec))
                          (group  (if (nth 2 spec) (nth 1 spec) 0))
                          (type   (or (nth 2 spec) (nth 1 spec))))
                      (save-excursion
                        (goto-char (point-min))
                        (re-search-forward regexp)
                        (list (match-beginning group) (match-end group) type))))
                  specs)))
  (with-current-buffer src
    (flymake-start))
  (should (memq 'f90-ts-mode-test--toc-diag-backend
                (flymake-running-backends)))
  ;; Flymake has no hook for new diagnostics, the timer function picks them up
  (f90-ts-toc--tick))


(defun f90-ts-mode-test--toc-diag-overlays ()
  "Return the diagnostic mark overlays of the toc buffer, in buffer order."
  (with-current-buffer f90-ts-toc--buffer-name
    (sort (cl-remove-if-not
           (lambda (ov) (overlay-get ov 'f90-ts-toc-diagnostic))
           (overlays-in (point-min) (point-max)))
          (lambda (a b) (< (overlay-start a) (overlay-start b))))))


(defun f90-ts-mode-test--toc-diag-mark-spec (ov)
  "Return the fringe display spec (left-fringe BITMAP FACE) of the mark OV."
  (get-text-property 0 'display (overlay-get ov 'before-string)))


(defun f90-ts-mode-test--toc-diag-marks ()
  "Return the marks of the toc buffer as an alist (LINE . LEVEL).
LINE is the trimmed toc line, LEVEL `error' or `warning', according to the
bitmap of the mark.  The marks are in buffer order."
  (with-current-buffer f90-ts-toc--buffer-name
    (cl-loop
     for ov in (f90-ts-mode-test--toc-diag-overlays)
     for spec = (f90-ts-mode-test--toc-diag-mark-spec ov)
     for bitmap = (nth 1 spec)
     collect (cons (save-excursion
                     (goto-char (overlay-start ov))
                     (string-trim (buffer-substring-no-properties
                                   (line-beginning-position)
                                   (line-end-position))))
                   (cond
                    ((eq bitmap (car f90-ts-mode-test--toc-diag-error-bitmap))
                     'error)
                    ((eq bitmap (car f90-ts-mode-test--toc-diag-warning-bitmap))
                     'warning)
                    (t bitmap))))))


;;;-----------------------------------------------------------------------------
;; marks

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--diag-none ()
  "Without diagnostics there are no marks, and the lines are as before."
  (f90-ts-mode-test--toc-with-diag src
    (should-not (f90-ts-mode-test--toc-diag-overlays))
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m" "  var: a" "  var: b" "  ---contains---"
                     "  subr: s" "    var: x" "  fun: f")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--diag-variable ()
  "A diagnostic on a variable marks the variable and its parents only.
The variable b shares the span of the statement with a, but has its own
identifier, so it is not marked."
  (f90-ts-mode-test--toc-with-diag src
    (f90-ts-mode-test--toc-diag-report src '("integer :: \\(a\\)" 1 :error))
    (should (equal (f90-ts-mode-test--toc-diag-marks)
                   '(("mod: m" . error) ("var: a" . error))))
    ;; the other one
    (f90-ts-mode-test--toc-diag-report src '("integer :: a, \\(b\\)" 1 :error))
    (should (equal (f90-ts-mode-test--toc-diag-marks)
                   '(("mod: m" . error) ("var: b" . error))))
    ;; a variable in a subroutine marks the subroutine as well
    (f90-ts-mode-test--toc-diag-report src '("real :: \\(x\\)" 1 :error))
    (should (equal (f90-ts-mode-test--toc-diag-marks)
                   '(("mod: m" . error) ("subr: s" . error)
                     ("var: x" . error))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--diag-statement ()
  "A diagnostic on the whole statement marks all variables declared in it."
  (f90-ts-mode-test--toc-with-diag src
    (f90-ts-mode-test--toc-diag-report src '("integer :: a, b" :warning))
    (should (equal (f90-ts-mode-test--toc-diag-marks)
                   '(("mod: m" . warning) ("var: a" . warning)
                     ("var: b" . warning))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--diag-statement-in-body ()
  "A diagnostic in a statement of a subroutine does not mark its variables.
The variable x only owns its identifier, not the statements around."
  (f90-ts-mode-test--toc-with-diag src
    (f90-ts-mode-test--toc-diag-report src '("x = 1" :warning))
    (should (equal (f90-ts-mode-test--toc-diag-marks)
                   '(("mod: m" . warning) ("subr: s" . warning))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--diag-boundaries ()
  "Subroutine and function are adjacent: a diagnostic marks one of them only."
  (f90-ts-mode-test--toc-with-diag src
    (f90-ts-mode-test--toc-diag-report src '("end subroutine" :error))
    (should (equal (f90-ts-mode-test--toc-diag-marks)
                   '(("mod: m" . error) ("subr: s" . error))))
    (f90-ts-mode-test--toc-diag-report src '("function f()" :error))
    (should (equal (f90-ts-mode-test--toc-diag-marks)
                   '(("mod: m" . error) ("fun: f" . error))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--diag-parent-only ()
  "A diagnostic outside of all children marks the parent only."
  (f90-ts-mode-test--toc-with-diag src
    (f90-ts-mode-test--toc-diag-report src '("end module" :error))
    (should (equal (f90-ts-mode-test--toc-diag-marks)
                   '(("mod: m" . error))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--diag-severity ()
  "Errors take precedence over warnings, notes are ignored."
  (f90-ts-mode-test--toc-with-diag src
    ;; the warning is on x, the error in the statement after it
    (f90-ts-mode-test--toc-diag-report src
                                       '("real :: \\(x\\)" 1 :warning)
                                       '("x = 1" :error))
    (should (equal (f90-ts-mode-test--toc-diag-marks)
                   '(("mod: m" . error) ("subr: s" . error)
                     ("var: x" . warning))))
    ;; errors and warnings in different entries
    (f90-ts-mode-test--toc-diag-report src
                                       '("integer :: \\(a\\)" 1 :warning)
                                       '("function f()" :error))
    (should (equal (f90-ts-mode-test--toc-diag-marks)
                   '(("mod: m" . error) ("var: a" . warning)
                     ("fun: f" . error))))
    ;; notes are not shown
    (f90-ts-mode-test--toc-diag-report src
                                       '("x = 1" :note)
                                       '("integer :: \\(a\\)" 1 :note))
    (should-not (f90-ts-mode-test--toc-diag-overlays))
    ;; a note does not hide a warning in the same entry
    (f90-ts-mode-test--toc-diag-report src
                                       '("x = 1" :note)
                                       '("x = 1" :warning))
    (should (equal (f90-ts-mode-test--toc-diag-marks)
                   '(("mod: m" . warning) ("subr: s" . warning))))))


(defconst f90-ts-mode-test--toc-diag-category-type
  'f90-ts-mode-test-diag-error
  "A diagnostic type of a backend, which only inherits from a category.")

(put 'f90-ts-mode-test-diag-error 'flymake-category 'flymake-error)


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--diag-backend-type ()
  "Types defined by backends count by their severity, not by their name.
Eglot defines types like `eglot-error', which inherit from a category of
Flymake."
  (f90-ts-mode-test--toc-with-diag src
    (f90-ts-mode-test--toc-diag-report
     src (list "function f()" f90-ts-mode-test--toc-diag-category-type))
    (should (equal (f90-ts-mode-test--toc-diag-marks)
                   '(("mod: m" . error) ("fun: f" . error))))))


(defconst f90-ts-mode-test--toc-diag-vars-text
  "module m
  integer :: x, y, z
end module
"
  "Source text with three variables in one statement.")


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--diag-three-variables ()
  "Of three variables in one statement only the ones with a diagnostic are marked.
The middle one is marked on its own as well.  A diagnostic between the
identifiers, like the comma, marks none of them."
  (let ((f90-ts-mode-test--toc-text f90-ts-mode-test--toc-diag-vars-text))
    (f90-ts-mode-test--toc-with-diag src
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  var: x" "  var: y" "  var: z")))
      (f90-ts-mode-test--toc-diag-report src '("integer :: x, \\(y\\)" 1 :error))
      (should (equal (f90-ts-mode-test--toc-diag-marks)
                     '(("mod: m" . error) ("var: y" . error))))
      (f90-ts-mode-test--toc-diag-report src '("integer :: \\(x\\)" 1 :error))
      (should (equal (f90-ts-mode-test--toc-diag-marks)
                     '(("mod: m" . error) ("var: x" . error))))
      (f90-ts-mode-test--toc-diag-report src '("integer :: x, y, \\(z\\)" 1 :error))
      (should (equal (f90-ts-mode-test--toc-diag-marks)
                     '(("mod: m" . error) ("var: z" . error))))
      ;; two of them, with different severities
      (f90-ts-mode-test--toc-diag-report src
                                         '("integer :: x, \\(y\\)" 1 :warning)
                                         '("integer :: x, y, \\(z\\)" 1 :error))
      (should (equal (f90-ts-mode-test--toc-diag-marks)
                     '(("mod: m" . error) ("var: y" . warning)
                       ("var: z" . error))))
      ;; one diagnostic over two identifiers
      (f90-ts-mode-test--toc-diag-report src '("y, z" :error))
      (should (equal (f90-ts-mode-test--toc-diag-marks)
                     '(("mod: m" . error) ("var: y" . error)
                       ("var: z" . error))))
      ;; the comma between x and y belongs to no identifier
      (f90-ts-mode-test--toc-diag-report src '("x\\(,\\) y" 1 :error))
      (should (equal (f90-ts-mode-test--toc-diag-marks)
                     '(("mod: m" . error))))
      ;; the whole statement marks all of them
      (f90-ts-mode-test--toc-diag-report src '("integer :: x, y, z" :error))
      (should (equal (f90-ts-mode-test--toc-diag-marks)
                     '(("mod: m" . error) ("var: x" . error)
                       ("var: y" . error) ("var: z" . error)))))))


;;;-----------------------------------------------------------------------------
;; timer, options and commands

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--diag-timer ()
  "The timer function draws new diagnostics, and redraws only if they changed."
  (f90-ts-mode-test--toc-with-diag src
    (f90-ts-mode-test--toc-diag-report src '("function f()" :error))
    (let ((marks (f90-ts-mode-test--toc-diag-overlays)))
      (should (= (length marks) 2))
      ;; nothing changed, the marks are the very same overlays
      (f90-ts-toc--tick)
      (should (cl-every #'eq marks (f90-ts-mode-test--toc-diag-overlays)))
      ;; changed diagnostics are drawn
      (f90-ts-mode-test--toc-diag-report src '("end subroutine" :warning))
      (should (equal (f90-ts-mode-test--toc-diag-marks)
                     '(("mod: m" . warning) ("subr: s" . warning))))
      ;; fixed
      (f90-ts-mode-test--toc-diag-report src)
      (should-not (f90-ts-mode-test--toc-diag-overlays)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--diag-flymake-off ()
  "The marks are gone if Flymake is switched off in the source buffer."
  (f90-ts-mode-test--toc-with-diag src
    (f90-ts-mode-test--toc-diag-report src '("function f()" :error))
    (should (f90-ts-mode-test--toc-diag-overlays))
    (with-current-buffer src (flymake-mode -1))
    (f90-ts-toc--tick)
    (should-not (f90-ts-mode-test--toc-diag-overlays))
    ;; and back again
    (with-current-buffer src (flymake-mode 1))
    (f90-ts-mode-test--toc-diag-report src '("function f()" :error))
    (should (equal (f90-ts-mode-test--toc-diag-marks)
                   '(("mod: m" . error) ("fun: f" . error))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--diag-toggle ()
  "The command toggles the marks, the option decides whether they are drawn."
  (f90-ts-mode-test--toc-with-diag src
    (f90-ts-mode-test--toc-diag-report src '("function f()" :error))
    (should (= (length (f90-ts-mode-test--toc-diag-overlays)) 2))
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-toggle-diagnostics))
    (should-not f90-ts-toc-show-diagnostics)
    (should-not (f90-ts-mode-test--toc-diag-overlays))
    ;; the timer does not bring them back
    (f90-ts-toc--tick)
    (should-not (f90-ts-mode-test--toc-diag-overlays))
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-toggle-diagnostics))
    (should f90-ts-toc-show-diagnostics)
    (should (equal (f90-ts-mode-test--toc-diag-marks)
                   '(("mod: m" . error) ("fun: f" . error))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--diag-level-option ()
  "`f90-ts-toc--diagnostic-level' is nil if diagnostics are off, or span empty."
  (f90-ts-mode-test--toc-with-diag src
    (f90-ts-mode-test--toc-diag-report src '("x = 1" :error))
    (let ((beg (with-current-buffer src (point-min)))
          (end (with-current-buffer src (point-max))))
      (should (eq (f90-ts-toc--diagnostic-level src beg end) 'error))
      ;; no char in the span
      (should-not (f90-ts-toc--diagnostic-level src beg beg))
      (should-not (f90-ts-toc--diagnostic-level src beg nil))
      (let ((f90-ts-toc-show-diagnostics nil))
        (should-not (f90-ts-toc--diagnostic-level src beg end))
        (should-not (f90-ts-toc--diagnostics-snapshot src)))
      ;; a killed source buffer has no diagnostics
      (with-temp-buffer
        (let ((dead (current-buffer)))
          (kill-buffer dead)
          (should-not (f90-ts-toc--diagnostic-level dead 1 2)))))))


;;;-----------------------------------------------------------------------------
;; fringe marks

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--diag-fringe-spec ()
  "The marks use the bitmaps and faces of Flymake, with fallbacks."
  ;; list (BITMAP FACE)
  (let ((flymake-error-bitmap   '(my-error-bitmap my-error-face))
        (flymake-warning-bitmap '(my-warning-bitmap my-warning-face)))
    (should (equal (f90-ts-toc--diagnostic-fringe-spec 'error)
                   '(left-fringe my-error-bitmap my-error-face)))
    (should (equal (f90-ts-toc--diagnostic-fringe-spec 'warning)
                   '(left-fringe my-warning-bitmap my-warning-face))))
  ;; bare bitmap: the face of the toc
  (let ((flymake-error-bitmap   'my-error-bitmap)
        (flymake-warning-bitmap 'my-warning-bitmap))
    (should (equal (f90-ts-toc--diagnostic-fringe-spec 'error)
                   '(left-fringe my-error-bitmap
                                 f90-ts-toc-diagnostic-error-face)))
    (should (equal (f90-ts-toc--diagnostic-fringe-spec 'warning)
                   '(left-fringe my-warning-bitmap
                                 f90-ts-toc-diagnostic-warning-face))))
  ;; nothing: default bitmap
  (let ((flymake-error-bitmap   nil)
        (flymake-warning-bitmap nil))
    (should (equal (f90-ts-toc--diagnostic-fringe-spec 'error)
                   '(left-fringe exclamation-mark
                                 f90-ts-toc-diagnostic-error-face)))
    (should (equal (f90-ts-toc--diagnostic-fringe-spec 'warning)
                   '(left-fringe exclamation-mark
                                 f90-ts-toc-diagnostic-warning-face)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--diag-mark-display ()
  "A mark is an empty overlay at the start of the line with a fringe display."
  (f90-ts-mode-test--toc-with-diag src
    (f90-ts-mode-test--toc-diag-report src '("function f()" :error))
    (with-current-buffer f90-ts-toc--buffer-name
      (cl-loop
       for ov in (f90-ts-mode-test--toc-diag-overlays)
       do (progn
            (should (= (overlay-start ov) (overlay-end ov)))
            (save-excursion
              (goto-char (overlay-start ov))
              (should (bolp)))
            (should (equal (f90-ts-mode-test--toc-diag-mark-spec ov)
                           `(left-fringe
                             ,@f90-ts-mode-test--toc-diag-error-bitmap))))))))


(provide 'toc-diagnostics)

;;; toc-diagnostics.el ends here
