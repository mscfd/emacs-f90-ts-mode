;;; toc-navigation.el --- Navigation tests for the toc buffer of f90-ts-mode -*- lexical-binding: t; -*-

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
;; These subtests check how the toc buffer is used and kept in step with the
;; sources: filter, point sync and refresh, switching between source buffers,
;; jump, preview and mouse commands, source window choice, and the timer life
;; cycle.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'ert-x)
(require 'f90-ts-mode)
(require 'f90-ts-mode-test)
(require 'f90-ts-toc)
(require 'toc-common)


;;;-----------------------------------------------------------------------------
;; filter

(defmacro f90-ts-mode-test--toc-with-filter-state (&rest body)
  "Run BODY with the filter variables bound, so that no filter leaks out."
  (declare (indent 0))
  `(let ((f90-ts-toc--filter                ""  )
         (f90-ts-toc--filter-is-regexp      nil )
         (f90-ts-toc--filter-valid-pattern  nil ))
     ,@body))


(defun f90-ts-mode-test--toc-between-mark-text ()
  "Return the text of the toc line which has the in between mark, or nil.
The mark starts at the beginning of the line, so the indentation of the entry
is part of it.  The normal mark is not there in that case."
  (with-current-buffer f90-ts-toc--buffer-name
    (when (f90-ts-toc--buffer-between-mark-p)
      (should-not f90-ts-toc--buffer-position-overlay)
      (let ((ov f90-ts-toc--buffer-between-overlay))
        (should (eq (overlay-get ov 'face)
                    'f90-ts-toc-position-between-face))
        (should (= (overlay-start ov)
                   (save-excursion (goto-char (overlay-start ov))
                                   (line-beginning-position))))
        (buffer-substring-no-properties (overlay-start ov)
                                        (overlay-end ov))))))


(defun f90-ts-mode-test--toc-normal-mark-text ()
  "Return the text of the toc line which has the normal mark, or nil.
The normal mark is the one of `f90-ts-toc-position-face'.  It covers the line
including its newline, which is not part of the result.  The in between mark
is not there in that case."
  (with-current-buffer f90-ts-toc--buffer-name
    (let ((ov f90-ts-toc--buffer-position-overlay))
      (when (and (overlayp ov)
                 (overlay-buffer ov))
        (should-not (f90-ts-toc--buffer-between-mark-p))
        (should (eq (overlay-get ov 'face)
                    'f90-ts-toc-position-face))
        (should (= (overlay-start ov)
                   (save-excursion
                     (goto-char (overlay-start ov))
                     (line-beginning-position))))
        (string-trim-right
         (buffer-substring-no-properties (overlay-start ov) (overlay-end ov))
         "\n")))))


(defconst f90-ts-mode-test--toc-all-lines
  '("mod: m" "  var: a" "  var: b" "  ---contains---" "  subr: s" "    var: x"
    "  fun: f")
  "TOC lines of `f90-ts-mode-test--toc-text' without filter.")


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-lines ()
  "A filter keeps matching entries and their parents, and removes the rest."
  (f90-ts-mode-test--toc-with-filter-state
    (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
      (with-current-buffer src (f90-ts-toc-buffer-open))
      (should (equal (f90-ts-mode-test--toc-lines)
                     f90-ts-mode-test--toc-all-lines))
      (f90-ts-toc--set-filter "x")
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  subr: s" "    var: x")))
      ;; the names are compared ignoring case
      (f90-ts-toc--set-filter "S")
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  ---contains---" "  subr: s")))
      ;; nothing matches
      (f90-ts-toc--set-filter "zzz")
      (should (null (f90-ts-mode-test--toc-lines)))
      ;; clearing shows everything again
      (f90-ts-toc-buffer-filter-clear)
      (should (equal (f90-ts-mode-test--toc-lines)
                     f90-ts-mode-test--toc-all-lines)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-contains ()
  "The contains separator is shown only if its own label matches the filter.
The entries next to it do not matter, whether before or after the separator."
  (f90-ts-mode-test--toc-with-filter-state
    (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
      (with-current-buffer src (f90-ts-toc-buffer-open))
      ;; only entries after the separator, which does not match
      (f90-ts-toc--set-filter "f")
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  fun: f")))
      ;; only entries before the separator
      (f90-ts-toc--set-filter-is-regexp t)
      (f90-ts-toc--set-filter "^a$")
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  var: a")))
      ;; entries on both sides
      (f90-ts-toc--set-filter "^[af]$")
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  var: a" "  fun: f")))
      ;; the label of the separator matches: it is shown, and its parent
      (f90-ts-toc--set-filter "^-+contains-+$")
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  ---contains---")))
      ;; the parent matches, but no child: no separator
      (f90-ts-toc--set-filter "^m$")
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-header ()
  "The filter line shows the filter and the regexp flag, the header stays."
  (f90-ts-mode-test--toc-with-filter-state
    (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
      (with-current-buffer src (f90-ts-toc-buffer-open))
      (f90-ts-toc--set-filter "x")
      (let ((header (f90-ts-mode-test--toc-header-lines))
            (width  (f90-ts-mode-test--toc-panel-width)))
        (should (= 3 (length header)))
        (should (equal (car header)
                       "a.f90"))
        (should (string-prefix-p "Filter: x " (nth 1 header)))
        (should (string-suffix-p "[ ] rx" (nth 1 header)))
        (should (= (string-width (nth 1 header))
                   width))
        (should (equal (nth 2 header)
                       (make-string width ?=))))
      (f90-ts-toc--set-filter-is-regexp t)
      (should (string-suffix-p "[x] rx"
                               (nth 1 (f90-ts-mode-test--toc-header-lines))))
      ;; the filter string has its own face
      (with-current-buffer f90-ts-toc--buffer-name
        (let ((pos (+ (length "Filter: ")
                      (save-excursion
                        (goto-char (point-min))
                        (forward-line 1)
                        (point)))))
          (should (eq (get-text-property pos 'face)
                      'f90-ts-toc-filter-face))
          (should (eq (get-text-property pos 'keymap)
                      f90-ts-toc--filter-map))))
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  subr: s" "    var: x"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-invalid-regexp ()
  "Check that invalid regexp is coloured and last valid filter is applied."
  (f90-ts-mode-test--toc-with-filter-state
    (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
      (with-current-buffer src (f90-ts-toc-buffer-open))
      (f90-ts-toc--set-filter-is-regexp t)
      (f90-ts-toc--set-filter "x")
      (let ((lines (f90-ts-mode-test--toc-lines)))
        (f90-ts-toc--set-filter "x\\(")
        (should (equal (f90-ts-mode-test--toc-lines)
                       lines))
        (with-current-buffer f90-ts-toc--buffer-name
          (let ((pos (+ (length "Filter: ")
                        (save-excursion
                          (goto-char (point-min))
                          (forward-line 1)
                          (point)))))
            (should (eq (get-text-property pos 'face)
                        'f90-ts-toc-filter-invalid-face))))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-no-position-mark ()
  "Without filter there is never a position mark."
  (f90-ts-mode-test--toc-with-filter-state
    (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
      (with-current-buffer src (f90-ts-toc-buffer-open))
      (cl-loop
       for regexp in '("integer" "real" "x = 1" "function f")
       do (progn
            (f90-ts-mode-test--toc-sync-at-match src regexp)
            (should-not (f90-ts-mode-test--toc-between-mark-text)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-position-mark ()
  "Point on a hidden entry underlines the entry above, without extra line.
That is also so for hidden variables, as there is no section for them."
  (f90-ts-mode-test--toc-with-filter-state
    (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
      (with-current-buffer src (f90-ts-toc-buffer-open))
      (f90-ts-toc--set-filter "s")
      (let ((lines '("mod: m" "  ---contains---" "  subr: s")))
        (should (equal (f90-ts-mode-test--toc-lines)
                       lines))
        ;; the hidden variables a and b before the separator: the line is
        ;; between the module and the separator
        (f90-ts-mode-test--toc-sync-at-match src "integer")
        (should (equal (f90-ts-mode-test--toc-between-mark-text)
                       "mod: m"))
        (f90-ts-mode-test--toc-sync-at-match src "b$")
        (should (equal (f90-ts-mode-test--toc-between-mark-text)
                       "mod: m"))
        ;; the separator and the subroutine are shown
        (f90-ts-mode-test--toc-sync-at-match src "contains")
        (should-not (f90-ts-mode-test--toc-between-mark-text))
        (f90-ts-mode-test--toc-sync-at-match src "subroutine s")
        (should-not (f90-ts-mode-test--toc-between-mark-text))
        ;; a line of the shown subroutine without own entry
        (f90-ts-mode-test--toc-sync-at-match src "x = 1")
        (should-not (f90-ts-mode-test--toc-between-mark-text))
        ;; the hidden variable x in the subroutine
        (f90-ts-mode-test--toc-sync-at-match src "real")
        (should (equal (f90-ts-mode-test--toc-between-mark-text)
                       "  subr: s"))
        ;; the hidden function after the subroutine
        (f90-ts-mode-test--toc-sync-at-match src "function f")
        (should (equal (f90-ts-mode-test--toc-between-mark-text)
                       "  subr: s"))
        ;; back to a shown entry: the mark is gone
        (f90-ts-mode-test--toc-sync-at-match src "module m")
        (should-not (f90-ts-mode-test--toc-between-mark-text))
        ;; the mark never adds a line or changes the text
        (should (equal (f90-ts-mode-test--toc-lines)
                       lines))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-position-mark-gap ()
  "A position behind a hidden entry is hidden, like the entry itself.
That is the gap between a hidden entry and the next shown one."
  (f90-ts-mode-test--toc-with-filter-state
    (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
      (with-current-buffer src (f90-ts-toc-buffer-open))
      (f90-ts-toc--set-filter "f")
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  fun: f")))
      ;; the end of the hidden subroutine is before the function: between the
      ;; module and the function, the separator is hidden as well
      (f90-ts-mode-test--toc-sync-at-match src "end subroutine")
      (should (equal (f90-ts-mode-test--toc-between-mark-text)
                     "mod: m"))
      ;; the shown function, and its end
      (f90-ts-mode-test--toc-sync-at-match src "end function")
      (should-not (f90-ts-mode-test--toc-between-mark-text)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-position-mark-top ()
  "With nothing shown, the last header line is underlined."
  (f90-ts-mode-test--toc-with-filter-state
    (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
      (with-current-buffer src (f90-ts-toc-buffer-open))
      (f90-ts-toc--set-filter "zzz")
      (f90-ts-mode-test--toc-sync-at-match src "subroutine s")
      (should (equal (f90-ts-mode-test--toc-between-mark-text)
                     (make-string (f90-ts-mode-test--toc-panel-width) ?=)))
      ;; no filter: no mark
      (f90-ts-toc-buffer-filter-clear)
      (should-not (f90-ts-mode-test--toc-between-mark-text)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-position-mark-update ()
  "Changing the filter updates the position mark for the unchanged point."
  (f90-ts-mode-test--toc-with-filter-state
    (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
      (with-current-buffer src (f90-ts-toc-buffer-open))
      (f90-ts-mode-test--toc-sync-at-match src "function f")
      (should-not (f90-ts-mode-test--toc-between-mark-text))
      ;; the function is hidden now
      (f90-ts-toc--set-filter "s")
      (should (equal (f90-ts-mode-test--toc-between-mark-text)
                     "  subr: s"))
      ;; and shown again
      (f90-ts-toc--set-filter "f")
      (should-not (f90-ts-mode-test--toc-between-mark-text)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-dim-lines ()
  "With dimming no entry is removed, the ones the filter does not show are dimmed.
Not dimmed are the lines which the filter shows without dimming: the matching
entries, their parents and the separators whose label matches."
  (f90-ts-mode-test--toc-with-filter-state
    (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
      (let ((f90-ts-toc-filter-dim-hide t))
        (with-current-buffer src (f90-ts-toc-buffer-open))
        ;; no filter: nothing is dimmed
        (should (equal (f90-ts-mode-test--toc-lines)
                       f90-ts-mode-test--toc-all-lines))
        (should-not (f90-ts-mode-test--toc-filter-dimmed-lines))
        ;; x: its parents m and s are not dimmed, the separator is, as its label
        ;; does not match: the lines which are not dimmed are the filtered ones
        (f90-ts-toc--set-filter "x")
        (should (equal (f90-ts-mode-test--toc-lines)
                       f90-ts-mode-test--toc-all-lines))
        (should (equal (f90-ts-mode-test--toc-filter-dimmed-lines)
                       '("var: a" "var: b" "---contains---" "fun: f")))
        ;; a: matches the variable a and the label of the separator
        (f90-ts-toc--set-filter "a")
        (should (equal (f90-ts-mode-test--toc-lines)
                       f90-ts-mode-test--toc-all-lines))
        (should (equal (f90-ts-mode-test--toc-filter-dimmed-lines)
                       '("var: b" "subr: s" "var: x" "fun: f")))
        ;; nothing matches: everything is dimmed, nothing removed
        (f90-ts-toc--set-filter "zzz")
        (should (equal (f90-ts-mode-test--toc-lines)
                       f90-ts-mode-test--toc-all-lines))
        (should (= (length (f90-ts-mode-test--toc-filter-dimmed-lines))
                   (length f90-ts-mode-test--toc-all-lines)))
        ;; clearing removes the dimming
        (f90-ts-toc-buffer-filter-clear)
        (should-not (f90-ts-mode-test--toc-filter-dimmed-lines))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-dim-position-mark ()
  "A dimmed entry is hidden like a removed one: the in between mark is used.
Point in the panel never stays on a dimmed line, so the position is marked
below the nearest line which is not dimmed."
  (f90-ts-mode-test--toc-with-filter-state
    (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
      (let ((f90-ts-toc-filter-dim-hide t))
        (with-current-buffer src (f90-ts-toc-buffer-open))
        (f90-ts-toc--set-filter "s")
        ;; function f does not match, it is dimmed: the line above is marked
        (f90-ts-mode-test--toc-sync-at-match src "function f")
        (should-not (f90-ts-mode-test--toc-normal-mark-text))
        (should (equal (f90-ts-mode-test--toc-between-mark-text)
                       "  subr: s"))
        ;; the dimmed variables before the separator
        (f90-ts-mode-test--toc-sync-at-match src "integer")
        (should (equal (f90-ts-mode-test--toc-between-mark-text)
                       "mod: m"))
        ;; a shown entry has the normal mark
        (f90-ts-mode-test--toc-sync-at-match src "subroutine s")
        (should-not (f90-ts-mode-test--toc-between-mark-text))
        (should (equal (f90-ts-mode-test--toc-normal-mark-text)
                       "  subr: s"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-dim-walk ()
  "Moving point jumps from one undimmed line to the next one, mouse excepted.
The parents of matches are not dimmed, point stops on them."
  (f90-ts-mode-test--toc-with-filter-state
    (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
      (let ((f90-ts-toc-filter-dim-hide t))
        (with-current-buffer src (f90-ts-toc-buffer-open))
        (f90-ts-toc--set-filter-is-regexp t)
        ;; matches are a, x and f, parents of them are m and s, only b and the
        ;; separator are dimmed
        (f90-ts-toc--set-filter "^[afx]$")
        (should (equal (f90-ts-mode-test--toc-filter-dimmed-lines)
                       '("var: b" "---contains---")))
        (with-current-buffer f90-ts-toc--buffer-name
          (goto-char (f90-ts-toc--buffer-body-start))
          (forward-line 1))
        ;; forward over b and the separator, which are dimmed
        ;; s is a parent of a match, point is not moved over it
        (should (equal (f90-ts-mode-test--toc-move-line #'next-line)
                       "subr: s"))
        (should (equal (f90-ts-mode-test--toc-move-line #'next-line)
                       "var: x"))
        (should (equal (f90-ts-mode-test--toc-move-line #'next-line)
                       "fun: f"))
        ;; backward
        (should (equal (f90-ts-mode-test--toc-move-line #'previous-line)
                       "var: x"))
        (should (equal (f90-ts-mode-test--toc-move-line #'previous-line)
                       "subr: s"))
        ;; over the separator and b to a
        (should (equal (f90-ts-mode-test--toc-move-line #'previous-line)
                       "var: a"))
        ;; m is a parent of the matches as well
        (should (equal (f90-ts-mode-test--toc-move-line #'previous-line)
                       "mod: m"))
        (should (equal (f90-ts-mode-test--toc-move-line #'next-line)
                       "var: a"))
        ;; the mouse works on dimmed lines
        (should (equal (f90-ts-mode-test--toc-move-line #'next-line
                                                        (list 'mouse-1))
                       "var: b"))
        ;; so do commands which do not move point
        (let ((this-command #'ignore))
          (with-current-buffer f90-ts-toc--buffer-name
            (f90-ts-toc--buffer-remember-line)
            (f90-ts-toc--buffer-skip-dimmed)
            (should (equal (string-trim
                            (buffer-substring-no-properties
                             (line-beginning-position) (line-end-position)))
                           "var: b"))))
        ;; without dimming every line can be visited
        (setq f90-ts-toc-filter-dim-hide nil)
        (f90-ts-toc--buffer-refilter)
        (with-current-buffer f90-ts-toc--buffer-name
          (goto-char (f90-ts-toc--buffer-body-start)))
        ;; the filter removes the entries now: b and the separator are gone
        (should (equal (f90-ts-mode-test--toc-move-line #'next-line)
                       "var: a"))
        (should (equal (f90-ts-mode-test--toc-move-line #'next-line)
                       "subr: s"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--normal-position-mark ()
  "Check that the entry got the correct (shown versus hidden) mark.
The two marks are never there at the same time.  Without filter, there is only
the normal mark."
  (f90-ts-mode-test--toc-with-filter-state
    (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
      (with-current-buffer src (f90-ts-toc-buffer-open))
      ;; no filter: normal mark on the associated entry
      (f90-ts-mode-test--toc-sync-at-match src "subroutine s")
      (should (equal (f90-ts-mode-test--toc-normal-mark-text)
                     "  subr: s"))
      (should-not (f90-ts-mode-test--toc-between-mark-text))
      (f90-ts-mode-test--toc-sync-at-match src "module m")
      (should (equal (f90-ts-mode-test--toc-normal-mark-text)
                     "mod: m"))
      ;; filter shows the entry: still the normal mark
      (f90-ts-toc--set-filter "s")
      (f90-ts-mode-test--toc-sync-at-match src "subroutine s")
      (should (equal (f90-ts-mode-test--toc-normal-mark-text)
                     "  subr: s"))
      (should-not (f90-ts-mode-test--toc-between-mark-text))
      ;; filter hides it: in between mark instead of the normal one
      (f90-ts-mode-test--toc-sync-at-match src "function f")
      (should-not (f90-ts-mode-test--toc-normal-mark-text))
      (should (equal (f90-ts-mode-test--toc-between-mark-text)
                     "  subr: s"))
      ;; no filter again
      (f90-ts-toc-buffer-filter-clear)
      (should (equal (f90-ts-mode-test--toc-normal-mark-text)
                     "  fun: f"))
      (should-not (f90-ts-mode-test--toc-between-mark-text)))))


(defun f90-ts-mode-test--toc-has-match-face-p ()
  "Return non-nil if some text in the toc buffer has `f90-ts-toc-match-face'."
  (with-current-buffer f90-ts-toc--buffer-name
    (cl-loop
     for pos from (point-min) below (point-max)
     thereis (memq 'f90-ts-toc-match-face
                   (ensure-list (get-text-property pos 'face))))))


(defun f90-ts-mode-test--toc-matched-text ()
  "Return the text with `f90-ts-toc-match-face' in the toc buffer, concatenated."
  (with-current-buffer f90-ts-toc--buffer-name
    (apply #'concat
           (cl-loop
            for pos from (point-min) below (point-max)
            when (memq 'f90-ts-toc-match-face
                       (ensure-list (get-text-property pos 'face)))
            collect (char-to-string (char-after pos))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-match-highlight ()
  "Matches of the filter are highlighted while typing, and not after it."
  (f90-ts-mode-test--toc-with-filter-state
    (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
      (with-current-buffer src (f90-ts-toc-buffer-open))
      (should-not (f90-ts-mode-test--toc-has-match-face-p))
      ;; typing: the filter is applied live
      (let ((f90-ts-toc--filter-typing t))
        (f90-ts-toc--set-filter "s")
        (should (f90-ts-mode-test--toc-has-match-face-p)))
      ;; done: same filter, but rendered again without highlight
      (f90-ts-toc--set-filter "s" t)
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  ---contains---" "  subr: s")))
      (should-not (f90-ts-mode-test--toc-has-match-face-p))
      ;; changes outside of the minibuffer do not highlight either
      (f90-ts-toc--set-filter-is-regexp t)
      (f90-ts-toc--set-filter "^s")
      (should-not (f90-ts-mode-test--toc-has-match-face-p)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-match-highlight-symbol ()
  "With symbol labels the highlight is on the name and not on the symbol.
The symbols are the letters of the names, so a match on a symbol would show."
  (f90-ts-mode-test--toc-with-filter-state
    (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
      (let ((f90-ts-toc-label-style 'symbol)
            (f90-ts-toc-fortran-labels
             (append '(("module" "mod" ?m) ("subroutine" "subr" ?s))
                     f90-ts-mode-test--toc-labels)))
        (with-current-buffer src (f90-ts-toc-buffer-open))
        (let ((f90-ts-toc--filter-typing t))
          (f90-ts-toc--set-filter "s")
          (should (equal (f90-ts-mode-test--toc-lines)
                         '("m m" "  ---contains---" "  s s")))
          (should (equal (f90-ts-mode-test--toc-matched-text) "s")))))))


;;;-----------------------------------------------------------------------------
;; point sync

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--sync-positions ()
  "Point in the source selects the matching toc line.
Covers names, declarations, the separator, body lines and a position
inside a keyword."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "module m")
                   "mod: m"))
    ;; first variable on the line also captures point before it
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "integer")
                   "var: a"))
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "b$")
                   "var: b"))
    ;; lines without own entry map to the closest preceding non-variable entry
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "contains")
                   "---contains---"))
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "subroutine s")
                   "subr: s"))
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "real")
                   "var: x"))
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "x = 1")
                   "subr: s"))
    (should (equal (f90-ts-mode-test--toc-sync-at-pos
                    src (with-current-buffer src
                          (+ 3 (f90-ts-mode-test--toc-pos "function f"))))
                   "fun: f"))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--sync-before-first-entry ()
  "Point before the first entry selects the first entry."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (let* ((header "! header comment\n")
           ;; the header is inserted before the tree is built, so all
           ;; positions of the tree are moved by its length
           (f90-ts-mode-test--toc-tree-function
            (lambda ()
              (cl-incf f90-ts-mode-test--toc-build-count)
              (f90-ts-mode-test--toc-tree-shift
               f90-ts-mode-test--toc-text-tree (length header)))))
      (with-current-buffer src
        (goto-char (point-min))
        (insert header)
        (f90-ts-toc-buffer-open))
      (should (equal (f90-ts-mode-test--toc-sync-at-pos src (point-min))
                     "mod: m")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--auto-sync-off ()
  "Without `f90-ts-toc-buffer-auto-sync' the toc point does not follow."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (let ((f90-ts-toc-buffer-auto-sync nil))
      (f90-ts-mode-test--toc-sync-at-match src "function f")
      (should-not (equal (f90-ts-mode-test--toc-current-line)
                         "fun: f")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tick-idempotent ()
  "Nothing is rebuilt if neither buffer nor point changed."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (f90-ts-toc--tick)
    (let ((n f90-ts-mode-test--toc-build-count))
      (f90-ts-toc--tick)
      (f90-ts-toc--tick)
      (should (= n f90-ts-mode-test--toc-build-count)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refresh-after-edit ()
  "A change of the source makes the next tick rebuild the toc."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (let ((n f90-ts-mode-test--toc-build-count))
      (with-current-buffer src (goto-char (point-max)) (insert "! c\n"))
      (f90-ts-toc--tick)
      (should (> f90-ts-mode-test--toc-build-count n)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--markers-follow-edits ()
  "Entries keep pointing at their name after text is inserted before them."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (with-current-buffer src (goto-char (point-min)) (insert "! new\n"))
    (f90-ts-mode-test--toc-goto-line 5)
    (with-current-buffer f90-ts-toc--buffer-name
      (let ((marker (f90-ts-toc--buffer-marker-at-point)))
        (with-current-buffer src
          (goto-char marker)
          (should (looking-at "s$")))))))


;;;-----------------------------------------------------------------------------
;; switching between source buffers and non-source buffers

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--switch-source ()
  "Opening another f90-ts buffer switches the panel (and syncs)."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90") (src2 "b.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (switch-to-buffer src2)
    (with-current-buffer src2
      (goto-char (f90-ts-mode-test--toc-pos "subroutine s")))
    (f90-ts-toc--tick)
    (should (eq (buffer-local-value 'f90-ts-toc--buffer-source
                                    (get-buffer f90-ts-toc--buffer-name))
                src2))
    (should (equal (f90-ts-mode-test--toc-current-line)
                   "subr: s"))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--quick-switch-to-panel ()
  "Buffer A to buffer B to the panel quickly: the panel shows B afterwards.
The timer only runs when Emacs is idle, so it may first see the panel selected."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90") (src2 "b.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (switch-to-buffer src2)
    (with-current-buffer src2
      (goto-char (f90-ts-mode-test--toc-pos "subroutine s")))
    ;; no tick in between: the user is faster than the idle timer
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-toc--tick)
    (should (eq (buffer-local-value 'f90-ts-toc--buffer-source
                                    (get-buffer f90-ts-toc--buffer-name))
                src2))
    (should (equal (f90-ts-mode-test--toc-header-name)
                   "b.f90"))
    (should (equal (f90-ts-mode-test--toc-current-line)
                   "subr: s"))
    ;; the panel keeps the focus
    (should (eq (window-buffer (selected-window))
                (get-buffer f90-ts-toc--buffer-name)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--panel-follows-last-source-window ()
  "With the panel selected, the f90-ts window selected before it is followed."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90") (src2 "b.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (let* ((left  (selected-window))
           (mid   (split-window left nil 'right))
           (panel (get-buffer-window f90-ts-toc--buffer-name 'visible)))
      (set-window-buffer mid src2)
      ;; A, then B, then the panel
      (select-window left)
      (select-window mid)
      (select-window panel)
      (f90-ts-toc--tick)
      (should (eq (buffer-local-value 'f90-ts-toc--buffer-source
                                      (get-buffer f90-ts-toc--buffer-name))
                  src2))
      ;; B, then A, then the panel
      (select-window mid)
      (select-window left)
      (select-window panel)
      (f90-ts-toc--tick)
      (should (eq (buffer-local-value 'f90-ts-toc--buffer-source
                                      (get-buffer f90-ts-toc--buffer-name))
                  src)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--panel-follow-uses-window-point ()
  "A source window which is not selected is followed at the point of its window."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90") (src2 "b.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (let* ((left  (selected-window))
           (mid   (split-window left nil 'right))
           (panel (get-buffer-window f90-ts-toc--buffer-name 'visible)))
      (set-window-buffer mid src2)
      (set-window-point mid (with-current-buffer src2
                              (f90-ts-mode-test--toc-pos "function f")))
      (select-window left)
      (select-window mid)
      (select-window panel)
      (f90-ts-toc--tick)
      (should (equal (f90-ts-mode-test--toc-current-line)
                     "fun: f")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--panel-selected-no-needless-work ()
  "With the panel selected and its source followed already, nothing is rebuilt.
Point in the panel is not moved either, it belongs to the user then."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (f90-ts-toc--tick)
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-mode-test--toc-goto-line 6)
    (let ((n f90-ts-mode-test--toc-build-count))
      (f90-ts-toc--tick)
      (f90-ts-toc--tick)
      (should (= n f90-ts-mode-test--toc-build-count))
      (should (equal (f90-ts-mode-test--toc-current-line)
                     "var: x")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--panel-selected-without-source-window ()
  "If no window shows a f90-ts buffer, the selected panel is left as it is."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (f90-ts-mode-test--toc-with-other-buffer other
      (let ((panel (get-buffer-window f90-ts-toc--buffer-name 'visible)))
        (unwind-protect
            (progn
              (set-window-buffer (get-buffer-window src) other)
              (select-window panel)
              (should-not (f90-ts-toc--followed-window
                           (get-buffer f90-ts-toc--buffer-name)))
              (f90-ts-toc--tick)
              (should (eq (buffer-local-value 'f90-ts-toc--buffer-source
                                              (get-buffer f90-ts-toc--buffer-name))
                          src)))
          ;; show the source again, if the window still shows the other buffer
          (when-let* ((win (get-buffer-window other)))
            (set-window-buffer win src)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--followed-window ()
  "The followed window: the selected source window, or the last used one."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90") (src2 "b.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (let* ((toc-buf (get-buffer f90-ts-toc--buffer-name))
           (left    (selected-window))
           (mid     (split-window left nil 'right))
           (panel   (get-buffer-window toc-buf 'visible)))
      (set-window-buffer mid src2)
      ;; a source window selected: it is followed
      (select-window left)
      (should (eq (f90-ts-toc--followed-window toc-buf) left))
      (select-window mid)
      (should (eq (f90-ts-toc--followed-window toc-buf) mid))
      ;; the panel selected: the source window used last
      (select-window panel)
      (should (eq (f90-ts-toc--followed-window toc-buf) mid))
      (select-window left)
      (select-window panel)
      (should (eq (f90-ts-toc--followed-window toc-buf) left)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--other-buffer-leaves-panel ()
  "Selecting an unrelated buffer neither rebuilds nor changes the panel."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (f90-ts-toc--tick)
    (let ((n f90-ts-mode-test--toc-build-count))
      (f90-ts-mode-test--toc-with-other-buffer other
        (switch-to-buffer other)
        (f90-ts-toc--tick)
        (should (= n f90-ts-mode-test--toc-build-count))
        (should (eq (buffer-local-value 'f90-ts-toc--buffer-source
                                        (get-buffer f90-ts-toc--buffer-name))
                    src))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--source-killed-clears-panel ()
  "Killing the source buffer empties the panel at the next tick."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90") (src2 "b.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (switch-to-buffer src2)
    (f90-ts-toc--tick)                  ; panel now shows src2
    (switch-to-buffer src)
    (f90-ts-toc--tick)                  ; and src again
    (f90-ts-mode-test--toc-with-other-buffer other
      (switch-to-buffer other)
      (kill-buffer src)
      (f90-ts-toc--tick)
      (should (null (f90-ts-mode-test--toc-lines)))
      ;; no header for a buffer which is gone either
      (should (null (f90-ts-mode-test--toc-header-lines)))
      (should (zerop (buffer-size (get-buffer f90-ts-toc--buffer-name)))))))


;;;-----------------------------------------------------------------------------
;; jump, preview, mouse

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--preview-keeps-toc-selected ()
  "Preview moves point in the source but keeps the toc window selected.
The timer must not move point in the selected panel."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-mode-test--toc-goto-line 7)
    (f90-ts-toc-buffer-preview)
    (should (eq (window-buffer (selected-window))
                (get-buffer f90-ts-toc--buffer-name)))
    ;; a structure is previewed at the start of its line
    (should (= (with-current-buffer src (point))
               (with-current-buffer src
                 (f90-ts-mode-test--toc-pos "^  function f()"))))
    ;; the timer must not yank point in the panel while it is selected
    (f90-ts-toc--tick)
    (should (equal (f90-ts-mode-test--toc-current-line)
                   "fun: f"))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--jump ()
  "Jump selects the source window and moves point to the start of the structure.
Entries of variables and procedure statements keep point at their name, see
`f90-ts-mode-test--toc--mouse'."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-mode-test--toc-goto-line 5)
    (f90-ts-toc-buffer-jump)
    (should (eq (window-buffer (selected-window))
                src))
    (should (= (point)
               (f90-ts-mode-test--toc-pos "^  subroutine s")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--jump-displays-hidden-source ()
  "Jump and preview work if the source buffer has no window."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (f90-ts-mode-test--toc-with-other-buffer other
      (set-window-buffer (get-buffer-window src) other)
      (select-window (get-buffer-window f90-ts-toc--buffer-name))
      (f90-ts-mode-test--toc-goto-line 5)
      (f90-ts-toc-buffer-preview)
      (should (get-buffer-window src 'visible)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--dead-source-is-user-error ()
  "Jumping after the source buffer was killed is a user error."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90") (src2 "b.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-mode-test--toc-goto-line 1)
    (kill-buffer src)
    (should-error (f90-ts-toc-buffer-jump) :type 'user-error)))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--mouse ()
  "Mouse bindings: click previews, double click and mouse-2 jump.
Uses a fake click event on the toc window."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (should (eq (lookup-key f90-ts-toc-mode-map [mouse-1])
                'f90-ts-toc-buffer-mouse-preview))
    (should (eq (lookup-key f90-ts-toc-mode-map [double-mouse-1])
                'f90-ts-toc-buffer-mouse-jump))
    (should (eq (lookup-key f90-ts-toc-mode-map [mouse-2])
                'f90-ts-toc-buffer-mouse-jump))
    (should (eq (lookup-key f90-ts-toc-mode-map [mouse-3])
                'f90-ts-toc-buffer-context-menu))
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (let ((event (f90-ts-mode-test--toc-click-event 2)))      ; "var: a"
      (f90-ts-toc-buffer-mouse-preview event)
      (should (eq (window-buffer (selected-window))
                  (get-buffer f90-ts-toc--buffer-name)))
      (should (= (with-current-buffer src (point))
                 (with-current-buffer src (f90-ts-mode-test--toc-pos "a, b"))))
      (f90-ts-toc-buffer-mouse-jump event)
      (should (eq (window-buffer (selected-window))
                  src)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--click-on-empty-area ()
  "A click below the last entry does nothing and does not signal."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (let ((event (f90-ts-mode-test--toc-click-event 99))
          (point-before (with-current-buffer src (point))))
      (f90-ts-toc-buffer-mouse-preview event)
      (should (= point-before (with-current-buffer src (point)))))))


;;;-----------------------------------------------------------------------------
;; life cycle: no pop-up, no stale timers

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--open-state ()
  "Opening shows the panel and starts the timer, focus stays in the source."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (should (get-buffer-window f90-ts-toc--buffer-name 'visible))
    (should (timerp f90-ts-toc--timer))
    ;; focus stays in the source buffer
    (should (eq (window-buffer (selected-window))
                src))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--no-popup-after-window-closed ()
  "Edits must not re-open a panel whose window was closed."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (f90-ts-mode-test--toc-close-panel-window)
    (with-current-buffer src (insert "! edit\n"))
    (f90-ts-toc--tick)
    (should-not (get-buffer-window f90-ts-toc--buffer-name 'visible))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--focus-reopens ()
  "The focus command re-opens a closed panel and selects it."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (f90-ts-mode-test--toc-close-panel-window)
    (with-current-buffer src (f90-ts-toc-buffer-focus))
    (should (eq (window-buffer (selected-window))
                (get-buffer f90-ts-toc--buffer-name)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--quit-stops-everything ()
  "Quit kills the panel and the timer, and later ticks do not reopen it."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (with-current-buffer f90-ts-toc--buffer-name (f90-ts-toc-buffer-quit))
    (should-not (get-buffer f90-ts-toc--buffer-name))
    (should-not f90-ts-toc--timer)
    (with-current-buffer src (insert "! edit\n"))
    (f90-ts-toc--tick)
    (should-not (get-buffer-window f90-ts-toc--buffer-name 'visible))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--kill-buffer-cancels-timer ()
  "Killing the toc buffer cancels the timer."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (should (timerp f90-ts-toc--timer))
    (kill-buffer f90-ts-toc--buffer-name)
    (should-not f90-ts-toc--timer)))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--single-timer ()
  "Opening repeatedly never leaves more than one timer behind."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (let ((count-before (cl-count-if
                         (lambda (tm) (eq (timer--function tm) #'f90-ts-toc--tick))
                         timer-idle-list)))
      (with-current-buffer src
        (f90-ts-toc-buffer-open)
        (f90-ts-toc-buffer-open)
        (f90-ts-toc-buffer-open))
      (should (= (1+ count-before)
                 (cl-count-if
                  (lambda (tm) (eq (timer--function tm) #'f90-ts-toc--tick))
                  timer-idle-list))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tick-error-stops-timer ()
  "An error in the background update cancels the timer instead of repeating."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    ;; if max-failures is set to 0, then adjust the test, but for the test to
    ;; work as expected, max-failures must be larger than 1
    (should (> f90-ts-toc--tick-max-failures 1))

    (cl-letf (((symbol-function 'f90-ts-toc--update-visible)
               (lambda (_)
                 (error "Boom")))
              ((symbol-function 'message) #'ignore))
      (let ((debug-on-error nil))
        (cl-loop
         repeat (1- f90-ts-toc--tick-max-failures)
         do (f90-ts-toc--tick)))
      (should f90-ts-toc--timer)

      (setq f90-ts-toc--tick-failures 0)
      (let ((debug-on-error nil))
        (cl-loop
         repeat f90-ts-toc--tick-max-failures
         do (f90-ts-toc--tick)))
      (should-not f90-ts-toc--timer))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--open-in-wrong-mode ()
  "Opening the panel from a buffer not derived from `f90-ts-mode' fails."
  (with-temp-buffer
    (should-error (f90-ts-toc-buffer-open) :type 'user-error)))


;;;-----------------------------------------------------------------------------
;; source window choice

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--source-window-most-recent ()
  "With the source in several windows, the one selected last is used."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (let* ((left  (selected-window))
           (mid   (split-window left nil 'right))
           (panel (get-buffer-window f90-ts-toc--buffer-name 'visible)))
      (set-window-buffer mid src)
      ;; select the right one last, then go to the panel
      (select-window left)
      (select-window mid)
      (select-window panel)
      (should (eq (f90-ts-toc--buffer-source-window src)
                  mid))
      ;; the other way round
      (select-window mid)
      (select-window left)
      (select-window panel)
      (should (eq (f90-ts-toc--buffer-source-window src)
                  left)))))


;;;-----------------------------------------------------------------------------
;; filter commands

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-regexp-error ()
  "Only a regexp filter can be invalid, a substring and the empty string never."
  (let ((f90-ts-toc--filter-is-regexp nil))
    (should-not (f90-ts-toc--regexp-error "x\\("))
    (should-not (f90-ts-toc--regexp-error "")))
  (let ((f90-ts-toc--filter-is-regexp t))
    (should-not (f90-ts-toc--regexp-error ""))
    (should-not (f90-ts-toc--regexp-error "^[af]$"))
    (should (stringp (f90-ts-toc--regexp-error "x\\(")))
    (should (stringp (f90-ts-toc--regexp-error "[a")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-toggle-regexp-command ()
  "The command flips the regexp flag, which changes what the filter matches."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (let ((inhibit-message t))
      (f90-ts-toc--set-filter "^[af]$")
      ;; no entry contains this string
      (should-not f90-ts-toc--filter-is-regexp)
      (should (null (f90-ts-mode-test--toc-lines)))
      (should (string-suffix-p "[ ] rx"
                               (nth 1 (f90-ts-mode-test--toc-header-lines))))
      (f90-ts-toc-buffer-toggle-regexp)
      (should f90-ts-toc--filter-is-regexp)
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  var: a" "  fun: f")))
      (should (string-suffix-p "[x] rx"
                               (nth 1 (f90-ts-mode-test--toc-header-lines))))
      ;; the flag is stored with the filter in the source buffer
      (should (equal (buffer-local-value 'f90-ts-toc--source-filter src)
                     '("^[af]$" . t)))
      (f90-ts-toc-buffer-toggle-regexp)
      (should-not f90-ts-toc--filter-is-regexp)
      (should (null (f90-ts-mode-test--toc-lines))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-toggle-dim-command ()
  "The command switches between removing and dimming the other entries."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (let ((inhibit-message t))
      (should-not f90-ts-toc-filter-dim-hide)
      (f90-ts-toc--set-filter "x")
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  subr: s" "    var: x")))
      (should-not (f90-ts-mode-test--toc-filter-dimmed-lines))
      (f90-ts-toc-buffer-toggle-filter-dim-hide)
      (should f90-ts-toc-filter-dim-hide)
      (should (equal (f90-ts-mode-test--toc-lines)
                     f90-ts-mode-test--toc-all-lines))
      ;; the entries which the filtered panel shows are not dimmed
      (should (equal (f90-ts-mode-test--toc-filter-dimmed-lines)
                     '("var: a" "var: b" "---contains---" "fun: f")))
      (f90-ts-toc-buffer-toggle-filter-dim-hide)
      (should-not f90-ts-toc-filter-dim-hide)
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  subr: s" "    var: x")))
      (should-not (f90-ts-mode-test--toc-filter-dimmed-lines)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-command-accept ()
  "Typing a filter in the minibuffer and RET apply and store it."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (with-current-buffer f90-ts-toc--buffer-name
      (ert-simulate-keys (vconcat "x" (kbd "RET"))
        (f90-ts-toc-buffer-filter)))
    (should (equal f90-ts-toc--filter "x"))
    (should-not f90-ts-toc--filter-is-regexp)
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m" "  subr: s" "    var: x")))
    (should (equal (buffer-local-value 'f90-ts-toc--source-filter src)
                   '("x" . nil)))
    (should (equal (car f90-ts-toc--filter-history) "x"))
    ;; the filter is not being typed any more
    (should-not f90-ts-toc--filter-typing)))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-command-starts-with-old ()
  "The minibuffer starts with the current filter, an empty result clears it."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (f90-ts-toc--set-filter "x")
    ;; append to the old filter: "x" and "s" never occur in one name
    (with-current-buffer f90-ts-toc--buffer-name
      (ert-simulate-keys (vconcat "s" (kbd "RET"))
        (f90-ts-toc-buffer-filter)))
    (should (equal f90-ts-toc--filter "xs"))
    (should (null (f90-ts-mode-test--toc-lines)))
    ;; delete everything: all entries are shown again
    (with-current-buffer f90-ts-toc--buffer-name
      (ert-simulate-keys (vconcat (kbd "DEL DEL RET"))
        (f90-ts-toc-buffer-filter)))
    (should (equal f90-ts-toc--filter ""))
    (should (equal (f90-ts-mode-test--toc-lines)
                   f90-ts-mode-test--toc-all-lines))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-command-quit ()
  "C-g restores the old filter and its regexp flag, which M-r may have changed."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (f90-ts-toc--set-filter "x")
    (let ((lines (f90-ts-mode-test--toc-lines)))
      (with-current-buffer f90-ts-toc--buffer-name
        (condition-case nil
            (ert-simulate-keys (vconcat "y" (kbd "M-r") (kbd "C-g"))
              (f90-ts-toc-buffer-filter))
          (quit nil)))
      (should (equal f90-ts-toc--filter "x"))
      (should-not f90-ts-toc--filter-is-regexp)
      (should (equal (f90-ts-mode-test--toc-lines) lines))
      (should (equal (buffer-local-value 'f90-ts-toc--source-filter src)
                     '("x" . nil)))
      (should-not f90-ts-toc--filter-typing))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-command-toggle-regexp-key ()
  "M-r in the minibuffer toggles regexp matching, which stays after RET."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (with-current-buffer f90-ts-toc--buffer-name
      (ert-simulate-keys (vconcat "^[af]$" (kbd "M-r") (kbd "RET"))
        (f90-ts-toc-buffer-filter)))
    (should (equal f90-ts-toc--filter "^[af]$"))
    (should f90-ts-toc--filter-is-regexp)
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m" "  var: a" "  fun: f")))
    (should (equal (buffer-local-value 'f90-ts-toc--source-filter src)
                   '("^[af]$" . t)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-minibuffer-exit-invalid ()
  "RET on an invalid regexp is refused with the message of the regexp error."
  (let ((f90-ts-toc--filter-is-regexp t))
    (with-temp-buffer
      (insert "x\\(")
      (let ((err (should-error (f90-ts-toc--filter-minibuffer-exit)
                               :type 'user-error)))
        (should (string-prefix-p "Invalid regexp: " (cadr err)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-minibuffer-toggle-regexp ()
  "The minibuffer command flips the flag and renders the panel again."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (f90-ts-toc--set-filter "^[af]$")
    (should (null (f90-ts-mode-test--toc-lines)))
    ;; outside of a minibuffer: no prompt, the input is the whole buffer
    (with-temp-buffer
      (f90-ts-toc--filter-minibuffer-toggle-regexp))
    (should f90-ts-toc--filter-is-regexp)
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m" "  var: a" "  fun: f")))
    (with-temp-buffer
      (f90-ts-toc--filter-minibuffer-toggle-regexp))
    (should-not f90-ts-toc--filter-is-regexp)
    (should (null (f90-ts-mode-test--toc-lines)))))


;;;-----------------------------------------------------------------------------
;; protection of the panel window

(defun f90-ts-mode-test--toc-add-other-side-window (buf)
  "Show BUF in a side window at the bottom of the frame."
  (display-buffer buf '(display-buffer-in-side-window (side . bottom))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--protect-from-source ()
  "Deleting windows from the source window keeps the panel as it is.
This is checked for several layouts of the remaining windows."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (f90-ts-mode-test--toc-with-other-buffer other
      (let ((panel (f90-ts-mode-test--toc-panel-window))
            (main  (get-buffer-window src)))
        (cl-loop
         for layout in (list #'ignore
                             #'split-window-right
                             #'split-window-below
                             (lambda ()
                               (f90-ts-mode-test--toc-add-other-side-window other)))
         do (cl-loop
             for command in (list #'delete-window #'delete-other-windows)
             do (progn
                  (select-window main)
                  (funcall layout)
                  (let ((width (window-total-width panel)))
                    ;; `delete-window' on the last main window signals an
                    ;; error, which is fine as long as the panel stays
                    (ignore-errors (funcall command))
                    (should (window-live-p panel))
                    (should (eq (window-buffer panel)
                                (get-buffer f90-ts-toc--buffer-name)))
                    (should (eq (window-parameter panel 'window-side)
                                'left))
                    (should (= (window-total-width panel)
                               width)))
                  ;; `delete-window' may have removed `main', then continue
                  ;; with the remaining source window
                  (setq main (get-buffer-window src))
                  (should main))))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--protect-from-panel ()
  "`delete-window' and `delete-other-windows' do nothing in the panel."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (split-window-below)
    (select-window (f90-ts-mode-test--toc-panel-window))
    (let ((windows (window-list)))
      (cl-loop
       for command in (list #'delete-window
                            #'delete-other-windows)
       do (progn
            (funcall command)
            (should (equal (window-list)
                           windows)))))))


(defun f90-ts-mode-test--toc-run-window-hook ()
  "Run the protection of the panel as redisplay would do it.
There is no redisplay while a test runs, so check that the function is in the
buffer local hook and call it with the panel window."
  (let ((panel (f90-ts-mode-test--toc-panel-window)))
    (should panel)
    (should (memq #'f90-ts-toc--buffer-protect-window
                  (buffer-local-value 'window-buffer-change-functions
                                      (window-buffer panel))))
    (f90-ts-toc--buffer-protect-window panel)))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--protect-survives-window-state ()
  "The protection survives rebuilding the windows from a window state."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (cl-loop
     for rebuild in (list (lambda ()
                            (window-toggle-side-windows)
                            (window-toggle-side-windows))
                          (lambda ()
                            (window-state-put (window-state-get nil t)
                                              (frame-root-window)
                                              'safe)))
     do (progn
          (funcall rebuild)
          (f90-ts-mode-test--toc-run-window-hook)
          (select-window (get-buffer-window src))
          (delete-other-windows)
          (let ((panel (f90-ts-mode-test--toc-panel-window)))
            (should panel)
            (should (eq (window-parameter panel 'delete-window)
                        #'ignore))
            (should (eq (window-dedicated-p panel)
                        t)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--protect-after-toggle-side ()
  "A panel moved to the other side is protected again."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-toggle-side))
    (select-window (get-buffer-window src))
    (delete-other-windows)
    (let ((panel (f90-ts-mode-test--toc-panel-window)))
      (should panel)
      (should (eq (window-parameter panel 'window-side)
                  'right)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--kill-removes-panel-window ()
  "Killing the toc buffer or quitting removes the protected window."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (cl-loop
     for close in (list (lambda () (kill-buffer f90-ts-toc--buffer-name))
                        (lambda () (f90-ts-toc-buffer-quit)))
     do (progn
          (with-current-buffer src (f90-ts-toc-buffer-open))
          (let ((panel (f90-ts-mode-test--toc-panel-window)))
            (select-window panel)
            (funcall close)
            (should-not (window-live-p panel))
            (should (eq (window-buffer (selected-window))
                        src)))))))


(provide 'toc-navigation)

;;; toc-navigation.el ends here
