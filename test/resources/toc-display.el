;;; toc-display.el --- Display tests for the toc buffer of f90-ts-mode -*- lexical-binding: t; -*-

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
;; These subtests check what the toc buffer shows: rendering and labels, the
;; header, the contains separator, interface blocks, the side of the panel,
;; shortening of long names and the display toggles.  The last two sections
;; check the hard coded sparse trees against the real grammar and render real
;; source.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'f90-ts-mode)
(require 'f90-ts-mode-test)
(require 'f90-ts-toc)
(require 'f90-ts-toc-fortran)
(require 'toc-common)


;;;-----------------------------------------------------------------------------
;; rendering and labels

(defmacro f90-ts-mode-test--toc-in-mode-buffer (&rest body)
  "Run BODY in a temporary `f90-ts-mode' buffer.
Labels, faces and kinds belong to the toc backend, which is found through the
major mode of the current buffer."
  (declare (indent 0))
  `(with-temp-buffer
     (f90-ts-mode)
     ,@body))



(f90-ts-mode-test-defsub f90-ts-mode-test--toc--render-abbreviated ()
  "Abbreviated labels render the whole tree with the contains separator."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m" "  var: a" "  var: b" "  ---contains---"
                     "  subr: s" "    var: x" "  fun: f")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--render-long-labels ()
  "With the label style `full', entries use the long labels."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (let ((f90-ts-toc-label-style 'full))
      (with-current-buffer src (f90-ts-toc-buffer-open))
      (should (equal (car (f90-ts-mode-test--toc-lines))
                     (f90-ts-toc--entry-label "module" "m"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--short-label-fallback ()
  "Short labels: customized label first, then the backend default, then the long one.
The labels and queries belong to the backend, which is found through the major
mode, so this needs an `f90-ts-mode' buffer."
  (f90-ts-mode-test--toc-in-mode-buffer
    (let ((f90-ts-toc-label-style 'short)
          (f90-ts-toc-fortran-labels '(("module" "mm" nil))))
      ;; the option overrides the short label of the kind
      (should (equal (f90-ts-toc--entry-short-label "module" "m")
                     "mm: m"))
      (should (equal (f90-ts-toc--entry-short-label "module" "")
                     "mm"))
      ;; kinds without an element in the option keep the default of the backend
      (should (equal (f90-ts-toc--entry-short-label "function" "f")
                     "fun: f")))
    ;; kinds without short label, nil or empty, use the long label
    (cl-loop
     for short in '(nil "")
     do (let ((f90-ts-toc-label-style 'short)
              (f90-ts-toc-fortran-labels `(("module" ,short nil))))
          (should (equal (f90-ts-toc--entry-short-label "module" "m")
                         (f90-ts-toc--entry-label "module" "m")))))
    ;; with full labels the option is ignored as well
    (let ((f90-ts-toc-label-style 'full)
          (f90-ts-toc-fortran-labels '(("module" "mm" nil))))
      (should (equal (f90-ts-toc--entry-short-label "module" "m")
                     (f90-ts-toc--entry-label "module" "m"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--render-symbols ()
  "Symbol labels render the whole tree, a symbol and one space before the name."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (let ((f90-ts-toc-label-style 'symbol))
      (with-current-buffer src (f90-ts-toc-buffer-open))
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("M m" "  v a" "  v b" "  ---contains---"
                       "  S s" "    v x" "  F f"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--symbol-label-fallback ()
  "Symbols: customized symbol first, then the backend default, then short and long label.
A symbol is a character or a string, and one space follows it.  The labels
belong to the backend, which is found through the major mode."
  (f90-ts-mode-test--toc-in-mode-buffer
    (let ((f90-ts-toc-label-style 'symbol))
      (let ((f90-ts-toc-fortran-labels '(("module" nil ?x) ("function" nil "ff"))))
        (should (equal (f90-ts-toc--entry-short-label "module" "m")
                       "x m"))
        (should (equal (f90-ts-toc--entry-short-label "function" "f")
                       "ff f"))
        ;; without name there is only the symbol label
        (should (equal (f90-ts-toc--entry-short-label "module" "")
                       "x "))
        (should (equal (f90-ts-toc--entry-short-label "module" nil)
                       "x ")))
      ;; kinds without an element in the option use the symbol of the backend
      (let* ((f90-ts-toc-fortran-labels nil)
             (symbol (f90-ts-toc--kind-prop "subroutine" :symbol)))
        (should (characterp symbol))
        (should (equal (f90-ts-toc--entry-short-label "subroutine" "s")
                       (concat (string symbol) " s"))))
      ;; kinds without symbol use the short label, then the long label
      (let ((f90-ts-toc-fortran-labels '(("function" "fn" nil))))
        (should (equal (f90-ts-toc--entry-short-label "function" "f")
                       "fn: f")))
      (let ((f90-ts-toc-fortran-labels '(("function" nil nil))))
        (should (equal (f90-ts-toc--entry-short-label "function" "f")
                       (f90-ts-toc--entry-label "function" "f")))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--symbol-label-two-characters ()
  "Every kind of the backend has a symbol, and its label has two characters.
The second one is a space, because glyphs are rendered with different widths,
and then the name would touch a wide glyph."
  (f90-ts-mode-test--toc-in-mode-buffer
    (let ((f90-ts-toc-label-style 'symbol)
          (f90-ts-toc-fortran-labels nil))
      (cl-loop
       for kind in (mapcar #'car (f90-ts-toc--lang-kinds (f90-ts-toc--lang)))
       for label = (f90-ts-toc--entry-short-label kind nil)
       do (should (f90-ts-toc--kind-prop kind :symbol))
          (should (= (length label) 2))
          (should (string-suffix-p " " label))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fortran-labels-merge ()
  "Customized labels replace :short and :symbol only, the kind table is cached.
Other properties of a kind stay, the kinds and their order do not change, and
the table is made again if the option has a new value."
  (let ((f90-ts-toc-fortran-labels '(("variable_declaration" "v" ?v))))
    (let ((props (cdr (assoc "variable_declaration" (f90-ts-toc--fortran-kinds)))))
      (should (equal (plist-get props :short) "v"))
      (should (eq (plist-get props :symbol) ?v))
      (should (eq (plist-get props :face) 'f90-ts-toc-variable-face))
      (should (equal (plist-get props :group) "variable_group"))
      (should (plist-member props :struct-p))
      (should-not (plist-get props :struct-p)))
    (should (equal (mapcar #'car (f90-ts-toc--fortran-kinds))
                   (mapcar #'car f90-ts-toc--fortran-kind-table)))
    (let ((table (f90-ts-toc--fortran-kinds)))
      (should (eq table (f90-ts-toc--fortran-kinds)))
      (let ((f90-ts-toc-fortran-labels '(("variable_declaration" "w" ?w))))
        (should-not (eq table (f90-ts-toc--fortran-kinds)))
        (should (equal (plist-get (cdr (assoc "variable_declaration"
                                              (f90-ts-toc--fortran-kinds)))
                                  :short)
                       "w"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fortran-labels-type ()
  "The default of `f90-ts-toc-fortran-labels' matches its type and lists all kinds.
The Customize menu is built from the kinds of the table, one entry for each."
  (let ((default (eval (car (get 'f90-ts-toc-fortran-labels 'standard-value)) t)))
    (should (widget-apply (widget-convert
                           (get 'f90-ts-toc-fortran-labels 'custom-type))
                          :match default))
    (should (equal (mapcar #'car default)
                   (mapcar #'car f90-ts-toc--fortran-kind-table)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fortran-symbol-pick ()
  "The button of the symbol widget replaces the character by the one picked.
The character is read by name as `insert-char' does."
  (with-temp-buffer
    (let ((widget (widget-create 'f90-ts-toc-fortran-symbol :value ?a)))
      (widget-setup)
      (cl-flet ((pick (char)
                  ;; the field and its button are made again by every change
                  (goto-char (point-min))
                  (search-forward "Pick")
                  (cl-letf (((symbol-function 'read-char-by-name)
                             (lambda (&rest _) char)))
                    (widget-apply (widget-at (1- (point))) :action))))
        (should (eq (widget-value widget) ?a))
        (pick #x3bb)
        (should (eq (widget-value widget) #x3bb))
        ;; a cancelled selection keeps the value
        (pick nil)
        (should (eq (widget-value widget) #x3bb))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--symbol-tooltip ()
  "The tooltip of a line shown as symbol is still the long label."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (let ((f90-ts-toc-label-style 'symbol)
          (long (f90-ts-toc--entry-label "module" "m")))
      (with-current-buffer src (f90-ts-toc-buffer-open))
      (with-current-buffer f90-ts-toc--buffer-name
        (should (equal (get-text-property (f90-ts-toc--buffer-body-start)
                                          'help-echo)
                       long))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--face-lookup-key-types ()
  "Face lookup uses the kind strings of the backend, default for unknown ones.
The keys are strings, as in the queries and the kind table of the backend.
Symbols are not kinds and get the default face."
  (f90-ts-mode-test--toc-in-mode-buffer
    (should (eq (f90-ts-toc--entry-face "subroutine")
                'f90-ts-toc-procedure-face))
    (should (eq (f90-ts-toc--entry-face "module")
                'f90-ts-toc-module-face))
    (should (eq (f90-ts-toc--entry-face "nonexistent")
                'f90-ts-toc-variable-face))
    (should (eq (f90-ts-toc--entry-face 'subroutine)
                'f90-ts-toc-variable-face))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--text-properties ()
  "Each line carries marker, kind, mouse face and tooltip."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (with-current-buffer f90-ts-toc--buffer-name
      (goto-char (f90-ts-toc--buffer-body-start))
      (forward-line 4)
      (let ((pos (line-beginning-position)))
        (should (markerp (get-text-property pos 'f90-ts-toc-marker)))
        (should (equal (get-text-property pos 'f90-ts-toc-kind)
                       "subroutine"))
        (should (eq (get-text-property pos 'mouse-face)
                    'highlight))
        (should (equal (get-text-property pos 'help-echo)
                       (f90-ts-toc--entry-label "subroutine" "s")))))))


;;;-----------------------------------------------------------------------------
;; header

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--header-lines ()
  "The header has the buffer name, the filter line and a separator.
The filter line and the separator are as wide as the panel."
  (f90-ts-mode-test--toc-with-sources ((src "my_code.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (let ((header (f90-ts-mode-test--toc-header-lines))
          (width  (f90-ts-mode-test--toc-panel-width)))
      (should (= 3 (length header)))
      (should (equal (nth 0 header)
                     "my_code.f90"))
      (should (string-prefix-p "Filter: <none>" (nth 1 header)))
      (should (string-suffix-p "[ ] rx" (nth 1 header)))
      (should (= (string-width (nth 1 header))
                 width))
      (should (equal (nth 2 header)
                     (make-string width ?=))))
    ;; the entries follow directly, the header does not change them
    (should (equal (car (f90-ts-mode-test--toc-lines))
                   "mod: m"))
    (with-current-buffer f90-ts-toc--buffer-name
      (should (= (f90-ts-toc--buffer-body-start)
                 (save-excursion
                   (goto-char (point-min))
                   (forward-line 3)
                   (point)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--header-separator-width ()
  "The separator is as wide as the wider of the name and the filter line.
The filter line is as wide as the panel, so only a name which is longer than
the panel (shown whole with `truncate') makes the separator wider."
  (f90-ts-mode-test--toc-with-sources ((src "a_longer_name.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (let ((header (f90-ts-mode-test--toc-header-lines)))
      (should (equal (car header)
                     "a_longer_name.f90"))
      (should (equal (nth 2 header)
                     (make-string (f90-ts-mode-test--toc-panel-width) ?=)))))
  (let ((name "a_rather_long_buffer_name_of_a_source.f90"))
    (f90-ts-mode-test--toc-with-sources ((src name))
      (let ((f90-ts-toc-buffer-width 24))
        (with-current-buffer src (f90-ts-toc-buffer-open)))
      (let ((header (f90-ts-mode-test--toc-header-lines)))
        (should (equal (car header)
                       name))
        (should (> (length name)
                   (f90-ts-mode-test--toc-panel-width)))
        (should (equal (nth 2 header)
                       (make-string (length name) ?=)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--header-properties ()
  "Header lines are marked, have faces and a tooltip, but no marker or kind."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (with-current-buffer f90-ts-toc--buffer-name
      (let ((line-start (lambda (n)
                          (save-excursion (goto-char (point-min))
                                          (forward-line n)
                                          (point)))))
        (cl-loop
         for n from 0 to 2
         for pos = (funcall line-start n)
         do (progn
              (should (get-text-property pos 'f90-ts-toc-header))
              (should-not (get-text-property pos 'f90-ts-toc-marker))
              (should-not (get-text-property pos 'f90-ts-toc-kind))
              (should-not (get-text-property pos 'mouse-face))))
        ;; clicks: name and separator do nothing, the filter line edits
        (should (eq (get-text-property (funcall line-start 0) 'keymap)
                    f90-ts-toc--header-map))
        (should (eq (get-text-property (funcall line-start 1) 'keymap)
                    f90-ts-toc--filter-map))
        (should (eq (get-text-property (funcall line-start 2) 'keymap)
                    f90-ts-toc--header-map))
        (should (eq (get-text-property (funcall line-start 0) 'face)
                    'f90-ts-toc-header-face))
        (should (eq (get-text-property (funcall line-start 1) 'face)
                    'f90-ts-toc-separator-face))
        (should (eq (get-text-property (funcall line-start 2) 'face)
                    'f90-ts-toc-separator-face))
        ;; the last character of the filter line belongs to the checkbox
        (should (eq (get-text-property (- (funcall line-start 2) 2) 'mouse-face)
                    'highlight))
        (should (eq (get-text-property (- (funcall line-start 2) 2) 'keymap)
                    f90-ts-toc--regexp-map)))
      ;; no file: the tooltip is the buffer name
      (should (equal (get-text-property (point-min) 'help-echo)
                     "a.f90"))
      ;; the first entry is not part of the header
      (should-not (get-text-property (f90-ts-toc--buffer-body-start)
                                     'f90-ts-toc-header)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--header-tooltip-file ()
  "For a buffer visiting a file the tooltip is the file name."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src
      (setq buffer-file-name "/tmp/some/dir/a.f90")
      (f90-ts-toc-buffer-open))
    (unwind-protect
        (with-current-buffer f90-ts-toc--buffer-name
          (should (equal (get-text-property (point-min) 'help-echo)
                         "/tmp/some/dir/a.f90")))
      ;; do not leave a file name on a buffer which is about to be killed
      (with-current-buffer src (setq buffer-file-name nil)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--header-mouse-ignored ()
  "Mouse clicks on the header do nothing."
  (cl-loop
   for key in '([down-mouse-1] [mouse-1] [double-mouse-1] [mouse-2] [mouse-3])
   do (should (eq (lookup-key f90-ts-toc--header-map key)
                  #'ignore))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--header-not-selectable ()
  "Point never stays in the header, so no entry command works on it."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (with-current-buffer f90-ts-toc--buffer-name
      (should (memq #'f90-ts-toc--buffer-keep-off-header post-command-hook))
      ;; the hook runs before walking, so walking never sees the header
      (should (< (cl-position #'f90-ts-toc--buffer-keep-off-header
                              post-command-hook)
                 (cl-position #'f90-ts-toc--buffer-walk post-command-hook)))
      (let ((body (f90-ts-toc--buffer-body-start)))
        ;; first line of the header, second line, end of the separator
        (cl-loop
         for pos in (list (point-min)
                          (1+ (point-min))
                          (1- body))
         do (progn
              (goto-char pos)
              (f90-ts-toc--buffer-keep-off-header)
              (should (= (point) body))))

        ;; positions below the header stay
        (goto-char (1+ body))
        (f90-ts-toc--buffer-keep-off-header)
        (should (= (point) (1+ body)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--header-motion-commands ()
  "Check that point does not move into the header.
Moving up from the first entry or going to the buffer start should leave point
below the header."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (with-current-buffer f90-ts-toc--buffer-name
      (let ((body (f90-ts-toc--buffer-body-start)))
        ;; the motion, followed by the hook as after a command
        (goto-char body)
        (forward-line -1)              ; `previous-line' from the first entry
        (should (< (point) body))
        (f90-ts-toc--buffer-keep-off-header)
        (should (= (point) body))
        (goto-char (point-min))        ; `beginning-of-buffer'
        (f90-ts-toc--buffer-keep-off-header)
        (should (= (point) body))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--header-is-no-entry ()
  "Entry commands on a header line signal a user error, jump does nothing."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (with-current-buffer f90-ts-toc--buffer-name
      (goto-char (point-min))
      (should-not (f90-ts-toc--buffer-marker-at-point))
      (should-error (f90-ts-toc-buffer-narrow-node) :type 'user-error)
      (should-error (f90-ts-toc-buffer-mark-node) :type 'user-error)
      (should-error (f90-ts-toc-buffer-comment-node) :type 'user-error)
      (let ((point-before (with-current-buffer src (point))))
        (f90-ts-toc-buffer-jump)
        (f90-ts-toc-buffer-preview)
        (should (eq (window-buffer (selected-window))
                    (get-buffer f90-ts-toc--buffer-name)))
        (should (= point-before (with-current-buffer src (point))))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--header-switches-with-source ()
  "The header shows the name of the buffer the panel belongs to."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90") (src2 "bb.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (should (equal (f90-ts-mode-test--toc-header-name)
                   "a.f90"))
    (switch-to-buffer src2)
    (f90-ts-toc--tick)
    (should (equal (f90-ts-mode-test--toc-header-name)
                   "bb.f90"))
    (should (= 3 (length (f90-ts-mode-test--toc-header-lines))))
    ;; and back
    (switch-to-buffer src)
    (f90-ts-toc--tick)
    (should (equal (f90-ts-mode-test--toc-header-name)
                   "a.f90"))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--header-follows-rename ()
  "Renaming the source buffer updates the header at the next tick."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (with-current-buffer src (rename-buffer "renamed.f90"))
    (f90-ts-toc--tick)
    (should (equal (f90-ts-mode-test--toc-header-name)
                   "renamed.f90"))
    ;; nothing is rebuilt as long as the name stays
    (let ((n f90-ts-mode-test--toc-build-count))
      (f90-ts-toc--tick)
      (should (= n f90-ts-mode-test--toc-build-count)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--header-survives-refresh ()
  "Refresh and folds keep exactly one header."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-refresh)
      ;; collapse and expand the module
      (goto-char (f90-ts-toc--buffer-body-start))
      (f90-ts-toc-buffer-toggle-fold)
      (f90-ts-toc-buffer-toggle-fold))
    (should (equal (f90-ts-mode-test--toc-header-name)
                   "a.f90"))
    (should (= 3 (length (f90-ts-mode-test--toc-header-lines))))
    (should (= 7 (length (f90-ts-mode-test--toc-lines))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--header-refresh-keeps-point ()
  "Rendering again keeps point on its entry, never in the header."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-mode-test--toc-goto-line 5)
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-refresh))
    (should (equal (f90-ts-mode-test--toc-current-line)
                   "subr: s"))
    (with-current-buffer f90-ts-toc--buffer-name
      (should (>= (point)
                  (f90-ts-toc--buffer-body-start))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--header-shortened ()
  "A long buffer name in the header is shortened as the entries are."
  (f90-ts-mode-test--toc-with-sources ((src "a_rather_long_buffer_name_of_a_source.f90"))
    (let ((f90-ts-toc-buffer-width 24))
      (with-current-buffer src (f90-ts-toc-buffer-open)))
    ;; truncate: the name stays whole, the window cuts it
    (should (equal (car (f90-ts-mode-test--toc-header-lines))
                   "a_rather_long_buffer_name_of_a_source.f90"))
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-set-shortening 'left))
    (let ((header (f90-ts-mode-test--toc-header-lines))
          (width  (f90-ts-mode-test--toc-panel-width)))
      (should (<= (string-width (car header)) width))
      (should (string-prefix-p "…" (car header)))
      (should (string-suffix-p "source.f90" (car header)))
      ;; filter line and separator are as wide as the panel
      (should (= (string-width (nth 1 header)) width))
      (should (= (string-width (nth 2 header)) width)))
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-set-shortening 'right))
    (let ((header (f90-ts-mode-test--toc-header-lines)))
      (should (<= (string-width (car header)) (f90-ts-mode-test--toc-panel-width)))
      (should (string-suffix-p "…" (car header)))
      (should (string-prefix-p "a_rather" (car header)))
      (should (= (string-width (nth 2 header))
                 (f90-ts-mode-test--toc-panel-width))))))


;;;-----------------------------------------------------------------------------
;; contains separator

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--contains-separator-line ()
  "The separator sits between the entries before and after `contains'."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (should (equal (nth 3 (f90-ts-mode-test--toc-lines))
                   "  ---contains---"))
    (with-current-buffer f90-ts-toc--buffer-name
      (goto-char (f90-ts-toc--buffer-body-start))
      (forward-line 3)
      (let ((pos (line-beginning-position)))
        (should (equal (get-text-property pos 'f90-ts-toc-kind)
                       "separator"))
        (should (eq (get-text-property (+ pos 3) 'face)
                    'f90-ts-toc-separator-face))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--contains-jump ()
  "Jumping to the separator goes to the `contains' keyword."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-mode-test--toc-goto-line 4)
    (f90-ts-toc-buffer-jump)
    (should (eq (window-buffer (selected-window))
                src))
    (should (= (point)
               (f90-ts-mode-test--toc-pos "contains")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--separator-node-from-entry ()
  "The text of a separator is the label of its entry, the face is the one of its kind."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src
      (let ((node (f90-ts-toc--buffer-node-from-entry
                   (f90-ts-toc-separator-entry
                    12 "-- part --" "the part" '(12 . 20) '(12 . 20))))
            (plain (f90-ts-toc--buffer-node-from-entry
                    (f90-ts-toc-separator-entry 12 "-- part --"))))
        (should (equal (f90-ts-toc-buffer-node-kind node)
                       f90-ts-toc--separator-kind))
        (should (equal (f90-ts-toc-buffer-node-label node) "-- part --"))
        (should (equal (f90-ts-toc-buffer-node-help node) "the part"))
        (should-not (f90-ts-toc-buffer-node-name node))
        (should (eq (f90-ts-toc-buffer-node-face node)
                    'f90-ts-toc-separator-face))
        (should (= (marker-position (f90-ts-toc-buffer-node-marker node)) 12))
        ;; a separator has a span, so registers are shown on its line
        (should (equal (f90-ts-toc-buffer-node-span node) '(12 . 20)))
        (should (equal (f90-ts-toc-buffer-node-trimmed node) '(12 . 20)))
        (should-not (f90-ts-toc-buffer-node-doc-beg node))
        ;; the tooltip is the label unless there is one
        (should (equal (f90-ts-toc-buffer-node-help plain) "-- part --"))
        ;; a separator is not a structure
        (should (f90-ts-toc--non-struct-kind-p f90-ts-toc--separator-kind))
        (should-not (f90-ts-toc--group-kind-p f90-ts-toc--separator-kind))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--filter-separators ()
  "A separator is kept by the filter only if its own label matches.
Its neighbours do not matter.  A separator has no name, it matches through its
label."
  (cl-flet ((reg  (name)
              (make-f90-ts-toc-buffer-node :kind "variable_declaration"
                                           :name name :label name))
            (sep  (label)
              (make-f90-ts-toc-buffer-node :kind f90-ts-toc--separator-kind
                                           :label label))
            (kept (nodes regexp)
              (mapcar #'f90-ts-toc-buffer-node-label
                      (f90-ts-toc--filter-nodes nodes regexp))))
    (let ((a (reg "a")) (b (reg "b")) (s (sep "---contains---")))
      ;; the label is matched, the case is ignored
      (should (f90-ts-toc--filter-match-p s "contains"))
      (should (f90-ts-toc--filter-match-p s "CONTAINS"))
      (should-not (f90-ts-toc--filter-match-p s "^a$"))
      ;; a node without name does not match
      (should-not (f90-ts-toc--filter-match-p
                   (make-f90-ts-toc-buffer-node :kind "variable_declaration")
                   "a"))
      ;; no neighbour keeps a separator, before or after it, or on both sides
      (should (equal (kept (list a s b) "^a$") '("a")))
      (should (equal (kept (list s a) "^a$") '("a")))
      (should (equal (kept (list a s) "^a$") '("a")))
      (should (equal (kept (list a s b) "^[ab]$") '("a" "b")))
      ;; a matching separator is kept without any other node
      (should (equal (kept (list s) "contains") '("---contains---")))
      (should (equal (kept (list a s b) "contains") '("---contains---")))
      (should-not (kept (list s) "^a$"))
      (should-not (kept nil "a")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--separator-in-middle ()
  "A separator keeps its place among its siblings and splits runs of variables."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src
      (let* ((entry (lambda (key name pos)
                      (make-f90-ts-toc-entry :key key :name name :pos pos)))
             ;; a sparse leaf is ((ENTRY))
             (leaf  (lambda (e) (list (list e))))
             (tree  (cons (list (funcall entry "module" "m" 1))
                          (list
                           (funcall leaf (funcall entry "variable_declaration" "a"
                                                  (f90-ts-mode-test--toc-pos "a, b")))
                           (funcall leaf (f90-ts-toc-separator-entry
                                          (f90-ts-mode-test--toc-pos "contains")
                                          "---contains---"))
                           (funcall leaf (funcall entry "variable_declaration" "x"
                                                  (f90-ts-mode-test--toc-pos
                                                   "real :: \\(x\\)" 1)))
                           (funcall leaf (funcall entry "function" "f"
                                                  (f90-ts-mode-test--toc-pos "f()"))))))
             (module   (car (f90-ts-toc--buffer-from-sparse-tree tree)))
             (children (f90-ts-toc-buffer-node-children module))
             (kinds    (mapcar #'f90-ts-toc-buffer-node-kind children)))
        ;; the variables on both sides are not gathered in one group
        (should (= (length children) 4))
        (should (f90-ts-toc--separator-kind-p (nth 1 kinds)))
        (should-not (f90-ts-toc--separator-kind-p (nth 0 kinds)))
        (should-not (f90-ts-toc--separator-kind-p (nth 2 kinds)))
        (should (equal (nth 3 kinds) "function"))))))


;;;-----------------------------------------------------------------------------
;; interfaces: unnamed interface lines and procedure statements

(defconst f90-ts-mode-test--toc-iface-text
  "module m
  interface gen
     module procedure sub1
     module procedure sub2, sub3
  end interface gen
  interface
     module subroutine fs()
     end subroutine
  end interface
end module
"
  "Source text for the interface tests.")


(defconst f90-ts-mode-test--toc-iface-text-tree
  `(nil ((,(make-f90-ts-toc-entry :key "module" :name "m"
                                  :pos 8 :span '(1 . 192) :trimmed '(1 . 192)))
         ((,(make-f90-ts-toc-entry :key "interface" :name "gen"
                                   :pos 22 :span '(10 . 105) :trimmed '(12 . 105)))
          ((,(make-f90-ts-toc-entry :key "procedure_statement" :name "sub1"
                                    :pos 48 :span '(31 . 52) :trimmed '(31 . 52))))
          ((,(make-f90-ts-toc-entry :key "procedure_statement" :name "sub2"
                                    :pos 75 :span '(58 . 85) :trimmed '(58 . 85))
            ,(make-f90-ts-toc-entry :key "procedure_statement" :name "sub3"
                                    :pos 81 :span '(58 . 85) :trimmed '(58 . 85)))))
         ((,(make-f90-ts-toc-entry :key "interface" :name f90-ts-toc--fortran-unnamed-interface-name
                                   :pos 108 :span '(106 . 181) :trimmed '(108 . 181)))
          ((,(make-f90-ts-toc-entry :key "subroutine" :name "fs"
                                    :pos 141 :span '(118 . 165) :trimmed '(123 . 165)))))))
  "Sparse toc tree of `f90-ts-mode-test--toc-iface-text', from the real grammar.
See `f90-ts-mode-test--toc-text-tree'.  The unnamed interface has the
placeholder name `f90-ts-toc--fortran-unnamed-interface-name' and
its position is the one of the statement.")


(defun f90-ts-mode-test--toc-iface-tree ()
  "Return the sparse tree for `f90-ts-mode-test--toc-iface-text'.
This is a copy of `f90-ts-mode-test--toc-iface-text-tree'.  Count the build in
`f90-ts-mode-test--toc-build-count'."
  (cl-incf f90-ts-mode-test--toc-build-count)
  (copy-tree f90-ts-mode-test--toc-iface-text-tree))


(defmacro f90-ts-mode-test--toc-with-iface (var &rest body)
  "Run BODY with VAR bound to a source buffer holding the interface text."
  (declare (indent 1))
  `(let ((f90-ts-mode-test--toc-text f90-ts-mode-test--toc-iface-text)
         (f90-ts-mode-test--toc-tree-function #'f90-ts-mode-test--toc-iface-tree))
     (f90-ts-mode-test--toc-with-sources ((,var "i.f90"))
       (with-current-buffer ,var (f90-ts-toc-buffer-open))
       ,@body)))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--iface-render ()
  "Unnamed interfaces get a line, their contents are indented below it."
  (f90-ts-mode-test--toc-with-iface src
    (should (equal (f90-ts-mode-test--toc-lines)
                   `("mod: m"
                     "  ifc: gen"
                     "    proc: sub1" "    proc: sub2" "    proc: sub3"
                     ,(concat "  ifc: " f90-ts-toc--fortran-unnamed-interface-name)
                     "    subr: fs")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--iface-long-labels ()
  "With the label style `full', interface lines use the long labels."
  (f90-ts-mode-test--toc-with-iface src
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-set-label-style 'full))
    (should (equal (nth 1 (f90-ts-mode-test--toc-lines))
                   (concat "  " (f90-ts-toc--entry-label "interface" "gen"))))
    (should (equal (nth 2 (f90-ts-mode-test--toc-lines))
                   (concat "    " (f90-ts-toc--entry-label
                                   "procedure_statement" "sub1"))))
    (should (equal (nth 5 (f90-ts-mode-test--toc-lines))
                   (concat "  " (f90-ts-toc--entry-label "interface" f90-ts-toc--fortran-unnamed-interface-name))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--iface-symbols ()
  "Interface lines as symbols, an unnamed interface shows the placeholder name."
  (f90-ts-mode-test--toc-with-iface src
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-set-label-style 'symbol))
    (should (equal (f90-ts-mode-test--toc-lines)
                   `("M m"
                     "  I gen"
                     "    i sub1" "    i sub2" "    i sub3"
                     ,(concat "  I " f90-ts-toc--fortran-unnamed-interface-name)
                     "    S fs")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--iface-fold ()
  "An interface keeps its line, collapsed it shows the number of its children.
Procedure statements have nothing to fold."
  (f90-ts-mode-test--toc-with-iface src
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-mode-test--toc-goto-line 2)         ; "ifc: gen"
    (f90-ts-toc-buffer-toggle-fold)
    (should (equal (f90-ts-mode-test--toc-lines)
                   `("mod: m"
                     "  ifc: gen +3"
                     ,(concat "  ifc: " f90-ts-toc--fortran-unnamed-interface-name)
                     "    subr: fs")))
    (f90-ts-toc-buffer-toggle-fold)
    (should (= (length (f90-ts-mode-test--toc-lines)) 7))
    ;; a procedure statement is no entry to fold, neither is the interface
    ;; which holds it
    (f90-ts-mode-test--toc-goto-line 3)         ; "proc: sub1"
    (should-error (f90-ts-toc-buffer-toggle-fold) :type 'user-error)
    (should (= (length (f90-ts-mode-test--toc-lines)) 7))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--iface-sync ()
  "Point in an interface block selects the matching entry.
Covers named and unnamed interfaces, procedure statements and the
subroutine declared inside an interface."
  (f90-ts-mode-test--toc-with-iface src
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "interface gen")
                   "ifc: gen"))
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "module procedure sub1")
                   "proc: sub1"))
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "sub3")
                   "proc: sub3"))
    ;; the first procedure on the line captures point before it
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "module procedure sub2")
                   "proc: sub2"))
    ;; the line after the procedures belongs to the interface again
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "end interface gen")
                   "ifc: gen"))
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "interface$")
                   (concat "ifc: " f90-ts-toc--fortran-unnamed-interface-name)))
    ;; the name of the subroutine is on that line
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "module subroutine")
                   "subr: fs"))
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "fs()")
                   "subr: fs"))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--iface-sync-collapsed ()
  "With an interface collapsed, its lines belong to the interface."
  (f90-ts-mode-test--toc-with-iface src
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-mode-test--toc-goto-line 2)         ; "ifc: gen"
    (f90-ts-toc-buffer-toggle-fold)
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "sub3")
                   "ifc: gen +3"))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--iface-jump-unnamed ()
  "Jumping to an unnamed interface goes to the start of its line."
  (f90-ts-mode-test--toc-with-iface src
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-mode-test--toc-goto-line 6)
    (f90-ts-toc-buffer-jump)
    (should (eq (window-buffer (selected-window))
                src))
    (should (= (point)
               (f90-ts-mode-test--toc-pos "^  interface$")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--kind-predicates ()
  "`f90-ts-toc--non-struct-kind-p' reports the kinds which are a single line.
Only the variable group has no line while it is expanded."
  (f90-ts-mode-test--toc-in-mode-buffer
   (should-not (f90-ts-toc--non-struct-kind-p nil))
   (should (f90-ts-toc--non-struct-kind-p "variable_declaration"))
   (should (f90-ts-toc--non-struct-kind-p "procedure_statement"))
   (should (f90-ts-toc--non-struct-kind-p "generic_statement"))
   (should (f90-ts-toc--non-struct-kind-p "final_statement"))
   (should-not (f90-ts-toc--non-struct-kind-p "interface"))
   ;; type-bound statements are expanded and not grouped, unlike variables
   (should-not (f90-ts-toc--kind-prop "procedure_statement" :collapsed))
   (should-not (f90-ts-toc--kind-prop "generic_statement" :collapsed))
   (should-not (f90-ts-toc--kind-prop "final_statement" :collapsed))
   (should-not (f90-ts-toc--kind-prop "procedure_statement" :group))
   (should-not (f90-ts-toc--kind-prop "generic_statement" :group))
   (should-not (f90-ts-toc--kind-prop "final_statement" :group))
   (should (f90-ts-toc--kind-prop "variable_declaration" :group))
   (should (f90-ts-toc--kind-prop "variable_group" :hide-expanded))
   (should-not (f90-ts-toc--kind-prop "interface" :hide-expanded))
   (should-not (f90-ts-toc--kind-prop "subroutine" :hide-expanded))))


;;;-----------------------------------------------------------------------------
;; side of the pane))

(defun f90-ts-mode-test--toc-panel-side ()
  "Return the side (left or right) of the visible toc panel window."
  (window-parameter (get-buffer-window f90-ts-toc--buffer-name 'visible)
                    'window-side))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--side-default-left ()
  "The panel opens on the left by default."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (should (eq (f90-ts-mode-test--toc-panel-side)
                'left))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--side-right-option ()
  "With side set to right the panel opens right of the source window."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (let ((f90-ts-toc-buffer-side 'right))
      (with-current-buffer src (f90-ts-toc-buffer-open))
      (should (eq (f90-ts-mode-test--toc-panel-side)
                  'right))
      ;; the panel is right of the source window
      (should (> (window-left-column (get-buffer-window f90-ts-toc--buffer-name))
                 (window-left-column (get-buffer-window src)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--side-toggle-moves-panel ()
  "Toggling the side moves the panel and keeps its selected entry.
Only one panel window may exist after the move."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (f90-ts-mode-test--toc-sync-at-match src "function f")
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-toggle-side))
    (should (eq f90-ts-toc-buffer-side
                'right))
    (should (eq (f90-ts-mode-test--toc-panel-side)
                'right))
    (should (equal (f90-ts-mode-test--toc-current-line)
                   "fun: f"))
    (should (= 1 (cl-count-if
                  (lambda (w)
                    (eq (window-buffer w)
                        (get-buffer f90-ts-toc--buffer-name)))
                  (window-list))))
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-toggle-side))
    (should (eq f90-ts-toc-buffer-side
                'left))
    (should (eq (f90-ts-mode-test--toc-panel-side)
                'left))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--side-toggle-keeps-focus ()
  "A selected panel stays selected, a source window stays selected."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    ;; toggle from the source buffer: focus stays there
    (f90-ts-toc-buffer-toggle-side)
    (should (eq (window-buffer (selected-window))
                src))
    ;; toggle from the panel: focus stays in the panel
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-toc-buffer-toggle-side)
    (should (eq (window-buffer (selected-window))
                (get-buffer f90-ts-toc--buffer-name)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--side-toggle-without-panel ()
  "Without a panel only the option changes, no window is created."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-toggle-side))
    (should (eq f90-ts-toc-buffer-side
                'right))
    (should-not (get-buffer-window f90-ts-toc--buffer-name 'visible))))


;;;-----------------------------------------------------------------------------
;; shortening of long names

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--shorten-name ()
  "`f90-ts-toc--shorten-name' cuts names left or right, or leaves them.
Names are kept if they fit, if the width is too small for the marker,
or if shortening is `truncate'."
  (let ((f90-ts-toc-ellipsis "…"))
    (let ((f90-ts-toc-name-shortening 'left))
      (should (equal (f90-ts-toc--shorten-name "very_long_name" 8)
                     "…ng_name"))
      (should (equal (f90-ts-toc--shorten-name "very_long_name" 14)
                     "very_long_name"))
      (should (equal (f90-ts-toc--shorten-name "very_long_name" 99)
                     "very_long_name"))
      ;; too narrow for anything besides the marker
      (should (equal (f90-ts-toc--shorten-name "very_long_name" 1)
                     "very_long_name"))
      (should (equal (f90-ts-toc--shorten-name "very_long_name" 2)
                     "…e")))
    (let ((f90-ts-toc-name-shortening 'right))
      (should (equal (f90-ts-toc--shorten-name "very_long_name" 8)
                     "very_lo…"))
      (should (equal (f90-ts-toc--shorten-name "very_long_name" 14)
                     "very_long_name"))
      (should (equal (f90-ts-toc--shorten-name "very_long_name" 1)
                     "very_long_name")))
    (let ((f90-ts-toc-name-shortening 'truncate))
      (should (equal (f90-ts-toc--shorten-name "very_long_name" 8)
                     "very_long_name")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--shorten-name-ellipsis-choices ()
  "Every predefined ellipsis choice works, and the default is among them."
  (let* ((choices (cl-loop
                   for item in (cdr (get 'f90-ts-toc-ellipsis 'custom-type))
                   when (eq (car item) 'const)
                   collect (car (last item))))
         (f90-ts-toc-name-shortening 'left))
    (should (>= (length choices) 8))
    (should (member "…" choices))
    (should (member "*" choices))
    (should (member "+" choices))
    (cl-loop
     for ellipsis in choices
     do (progn
          (should (= (length ellipsis) 1))
          (let* ((f90-ts-toc-ellipsis ellipsis)
                 (result (f90-ts-toc--shorten-name "very_long_name" 8)))
            (should (<= (string-width result) 8))
            (should (string-prefix-p ellipsis result))
            (should (string-suffix-p "name" result)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fit-label ()
  "`f90-ts-toc--fit-label' shortens only the name part of a label.
The prefix is kept, and labels which fit or do not end with the name
stay unchanged."
  (let ((f90-ts-toc-ellipsis "…")
        (f90-ts-toc-name-shortening 'left))
    (should (equal (f90-ts-toc--fit-label "subr: very_long_name" "very_long_name" 12)
                   "subr: …_name"))
    ;; prefix is kept
    (should (string-prefix-p "subr: "
                             (f90-ts-toc--fit-label "subr: very_long_name"
                                                    "very_long_name" 10)))
    ;; unchanged: fits, no width, no name, label does not end with name
    (should (equal (f90-ts-toc--fit-label "subr: x" "x" 12)
                   "subr: x"))
    (should (equal (f90-ts-toc--fit-label "subr: very_long_name" "very_long_name" nil)
                   "subr: very_long_name"))
    (should (equal (f90-ts-toc--fit-label "---contains---" nil 5)
                   "---contains---"))
    (should (equal (f90-ts-toc--fit-label "subr" "very_long_name" 3)
                   "subr"))))


(defconst f90-ts-mode-test--toc-long-text
  "module a_rather_long_module_name
contains
  subroutine very_long_subroutine_name_which_does_not_fit
  end subroutine
end module
"
  "Source text with long names.")


(defconst f90-ts-mode-test--toc-long-text-tree
  `(nil ((,(make-f90-ts-toc-entry :key "module" :name "a_rather_long_module_name"
                                  :pos 8 :span '(1 . 128) :trimmed '(1 . 128)))
         ((,(f90-ts-toc-separator-entry
             34 "---contains---" "contains" '(34 . 42) '(34 . 42))))
         ((,(make-f90-ts-toc-entry :key "subroutine" :name "very_long_subroutine_name_which_does_not_fit"
                                   :pos 56 :span '(43 . 117) :trimmed '(45 . 117))))))
  "Sparse toc tree of `f90-ts-mode-test--toc-long-text' from the real grammar.
See `f90-ts-mode-test--toc-text-tree'.")


(defun f90-ts-mode-test--toc-long-tree ()
  "Return the sparse tree for `f90-ts-mode-test--toc-long-text'.
This is a copy of `f90-ts-mode-test--toc-long-text-tree'.  Count the build in
`f90-ts-mode-test--toc-build-count'."
  (cl-incf f90-ts-mode-test--toc-build-count)
  (copy-tree f90-ts-mode-test--toc-long-text-tree))


(defmacro f90-ts-mode-test--toc-with-long (var &rest body)
  "Run BODY with VAR bound to a source buffer with long names.
The panel is opened with a width of 24 columns."
  (declare (indent 1))
  `(let ((f90-ts-mode-test--toc-text f90-ts-mode-test--toc-long-text)
         (f90-ts-mode-test--toc-tree-function #'f90-ts-mode-test--toc-long-tree))
     (f90-ts-mode-test--toc-with-sources ((,var "long.f90"))
       (let ((f90-ts-toc-buffer-width 24))
         (with-current-buffer ,var (f90-ts-toc-buffer-open)))
       ,@body)))


(defun f90-ts-mode-test--toc-all-lines-fit-p ()
  "Return non-nil if no toc line is wider than the panel."
  (let ((width (f90-ts-mode-test--toc-panel-width)))
    (cl-every (lambda (line) (<= (string-width line) width))
              (f90-ts-mode-test--toc-lines))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--shortening-truncate-keeps-names ()
  "With `truncate' names stay whole, so long lines may exceed the panel."
  (f90-ts-mode-test--toc-with-long src
    (should (equal (car (f90-ts-mode-test--toc-lines))
                   "mod: a_rather_long_module_name"))
    (should-not (f90-ts-mode-test--toc-all-lines-fit-p))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--shortening-left ()
  "Left shortening cuts the start of long names so all lines fit."
  (f90-ts-mode-test--toc-with-long src
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-set-shortening 'left))
    (should (f90-ts-mode-test--toc-all-lines-fit-p))
    (let ((lines (f90-ts-mode-test--toc-lines)))
      (should (string-prefix-p "mod: …" (car lines)))
      (should (string-suffix-p "module_name" (car lines)))
      ;; the second line is the contains separator
      (should (string-prefix-p "  subr: …" (nth 2 lines)))
      (should (string-suffix-p "oes_not_fit" (nth 2 lines))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--shortening-right ()
  "Right shortening cuts the end of long names so all lines fit."
  (f90-ts-mode-test--toc-with-long src
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-set-shortening 'right))
    (should (f90-ts-mode-test--toc-all-lines-fit-p))
    (let ((lines (f90-ts-mode-test--toc-lines)))
      (should (string-prefix-p "mod: a_rather" (car lines)))
      (should (string-suffix-p "…" (car lines)))
      ;; the second line is the contains separator
      (should (string-prefix-p "  subr: very_long" (nth 2 lines)))
      (should (string-suffix-p "…" (nth 2 lines))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--shortening-ellipsis-option ()
  "`f90-ts-toc-ellipsis' replaces the default ellipsis character."
  (f90-ts-mode-test--toc-with-long src
    (let ((f90-ts-toc-ellipsis "*"))
      (with-current-buffer f90-ts-toc--buffer-name
        (f90-ts-toc-buffer-set-shortening 'left))
      (should (string-prefix-p "mod: *" (car (f90-ts-mode-test--toc-lines))))
      (should-not (string-match-p "…" (car (f90-ts-mode-test--toc-lines)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--shortening-cycle ()
  "Cycling the shortening mode goes truncate, left, right, truncate."
  (f90-ts-mode-test--toc-with-long src
    (should (eq f90-ts-toc-name-shortening
                'truncate))
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-cycle-shortening))
    (should (eq f90-ts-toc-name-shortening
                'left))
    (should (string-prefix-p "mod: …" (car (f90-ts-mode-test--toc-lines))))
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-cycle-shortening))
    (should (eq f90-ts-toc-name-shortening
                'right))
    (should (string-suffix-p "…" (car (f90-ts-mode-test--toc-lines))))
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-cycle-shortening))
    (should (eq f90-ts-toc-name-shortening
                'truncate))
    (should (equal (car (f90-ts-mode-test--toc-lines))
                   "mod: a_rather_long_module_name"))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--shortening-tooltip-and-jump ()
  "The full name stays available and the entry still points at the source."
  (f90-ts-mode-test--toc-with-long src
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-set-shortening 'left))
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-mode-test--toc-goto-line 3)          ; line 2 is the separator
    (should (string-match-p
             "very_long_subroutine_name_which_does_not_fit"
             (get-text-property (line-beginning-position) 'help-echo)))
    (f90-ts-toc-buffer-jump)
    (should (eq (window-buffer (selected-window))
                src))
    ;; a structure is shown at the start of its line
    (should (looking-at "  subroutine very_long_subroutine_name_which_does_not_fit"))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--shortening-sync ()
  "Point sync still finds an entry whose name is shortened."
  (f90-ts-mode-test--toc-with-long src
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-set-shortening 'left))
    (should (string-prefix-p
             "subr: "
             (f90-ts-mode-test--toc-sync-at-match src "very_long_subroutine")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--shortening-follows-resize ()
  "Shortened names are fitted again after the panel was resized."
  (f90-ts-mode-test--toc-with-long src
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-set-shortening 'left))
    (let ((old-width (f90-ts-mode-test--toc-panel-width))
          (win (get-buffer-window f90-ts-toc--buffer-name 'visible)))
      (window-resize win 10 t)
      (should (> (f90-ts-mode-test--toc-panel-width) old-width))
      (f90-ts-toc--tick)
      (should (f90-ts-mode-test--toc-all-lines-fit-p))
      ;; the cut moved: more of the name is visible now
      (should (> (string-width (car (f90-ts-mode-test--toc-lines)))
                 old-width)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--shortening-open-fits-immediately ()
  "Opening with shortening already active fits names without a tick."
  (let ((f90-ts-mode-test--toc-text f90-ts-mode-test--toc-long-text)
        (f90-ts-mode-test--toc-tree-function #'f90-ts-mode-test--toc-long-tree))
    (f90-ts-mode-test--toc-with-sources ((src "long.f90"))
      (let ((f90-ts-toc-buffer-width 24)
            (f90-ts-toc-name-shortening 'right))
        (with-current-buffer src (f90-ts-toc-buffer-open)))
      (should (f90-ts-mode-test--toc-all-lines-fit-p)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--shortening-invalid-mode ()
  "An unknown shortening mode is a user error."
  (should-error (f90-ts-toc-buffer-set-shortening 'middle) :type 'user-error))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--shortening-key ()
  "The key t is bound to cycling the name shortening."
  (should (eq (lookup-key f90-ts-toc-mode-map "t")
              'f90-ts-toc-buffer-cycle-shortening)))


;;;-----------------------------------------------------------------------------
;; display options

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-var-collapses-group ()
  "On a variable, the group which holds it is collapsed.
An expanded group has no line of its own, collapsed it has one with the number
of its variables, and the toggle on it expands it again."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-mode-test--toc-goto-line 3)         ; "var: b"
    (f90-ts-toc-buffer-toggle-fold)
    (let ((lines (f90-ts-mode-test--toc-lines)))
      (should (= (length lines) 6))
      (should (string-match-p "\\`  variables.* \\+2\\'" (nth 1 lines)))
      (should (equal (nth 2 lines) "  ---contains---")))
    ;; point is on the group line now
    (should (string-match-p "\\`variables.* \\+2\\'"
                            (f90-ts-mode-test--toc-current-line)))
    (f90-ts-toc-buffer-toggle-fold)
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m" "  var: a" "  var: b" "  ---contains---"
                     "  subr: s" "    var: x" "  fun: f")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-leaf-does-nothing ()
  "An entry without children is not folded, nor is the entry which holds it."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (let ((before (f90-ts-mode-test--toc-lines)))
      ;; the function, and the separator
      (cl-loop
       for line in '(7 4)
       do (progn
            (f90-ts-mode-test--toc-goto-line line)
            (should-error (f90-ts-toc-buffer-toggle-fold) :type 'user-error)
            (should (equal (f90-ts-mode-test--toc-lines) before)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-keeps-entry ()
  "Collapsing a group keeps the cursor on the group line."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-mode-test--toc-goto-line 6)         ; "var: x"
    (f90-ts-toc-buffer-toggle-fold)
    (should (string-match-p "\\`variables.* \\+1\\'"
                            (f90-ts-mode-test--toc-current-line)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--label-style-cycle ()
  "Cycling the label style goes short, symbol, full, and short again."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (should (eq f90-ts-toc-label-style 'short))
    (should (equal (car (f90-ts-mode-test--toc-lines))
                   "mod: m"))
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-cycle-label-style))
    (should (eq f90-ts-toc-label-style 'symbol))
    (should (equal (car (f90-ts-mode-test--toc-lines))
                   "M m"))
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-cycle-label-style))
    (should (eq f90-ts-toc-label-style 'full))
    (should (equal (car (f90-ts-mode-test--toc-lines))
                   (f90-ts-toc--entry-label "module" "m")))
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-cycle-label-style))
    (should (eq f90-ts-toc-label-style 'short))
    (should (equal (car (f90-ts-mode-test--toc-lines))
                   "mod: m"))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--label-style-invalid ()
  "An unknown label style is rejected and leaves the option alone."
  (f90-ts-mode-test--toc-with-options ()
    (should-error (f90-ts-toc-buffer-set-label-style 'tiny)
                  :type 'user-error)
    (should (eq f90-ts-toc-label-style 'short))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--label-style-key-binding ()
  "The key a is bound to the label style cycle."
  (should (eq (lookup-key f90-ts-toc-mode-map "a")
              'f90-ts-toc-buffer-cycle-label-style)))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--shortening-symbol-prefix ()
  "Shortening a name keeps the symbol in front of it."
  (f90-ts-mode-test--toc-with-long src
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-set-label-style 'symbol)
      (f90-ts-toc-buffer-set-shortening 'left))
    (should (f90-ts-mode-test--toc-all-lines-fit-p))
    (let ((lines (f90-ts-mode-test--toc-lines)))
      (should (string-prefix-p "M …" (car lines)))
      (should (string-suffix-p "module_name" (car lines)))
      ;; the second line is the contains separator
      (should (string-prefix-p "  S …" (nth 2 lines)))
      (should (string-suffix-p "oes_not_fit" (nth 2 lines))))))


;;;-----------------------------------------------------------------------------
;; mock trees are the trees of the real grammar

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--real-tree-text ()
  "Mock tree for the basic text is the tree of the real grammar."
  (should (equal (f90-ts-mode-test--toc-real-tree f90-ts-mode-test--toc-text)
                 f90-ts-mode-test--toc-text-tree)))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--real-tree-iface-text ()
  "Mock tree for the interface text is the tree of the real grammar."
  (should (equal (f90-ts-mode-test--toc-real-tree f90-ts-mode-test--toc-iface-text)
                 f90-ts-mode-test--toc-iface-text-tree)))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--real-tree-long-text ()
  "Mock tree for the text with long names is the tree of the real grammar."
  (should (equal (f90-ts-mode-test--toc-real-tree f90-ts-mode-test--toc-long-text)
                 f90-ts-mode-test--toc-long-text-tree)))


;;;-----------------------------------------------------------------------------
;; real grammar: rendering

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--real-grammar ()
  "Build the toc buffer from a tree-sitter parsed source."
  (f90-ts-mode-test--toc-with-text src
      (concat "module m\n  integer :: a\ncontains\n"
              "  subroutine s\n    real :: x\n  end subroutine\n"
              "end module\n")
    (f90-ts-toc--buffer-update src)
    (let ((lines (f90-ts-mode-test--toc-lines)))
      (should (cl-some (lambda (l) (string-match-p "contains" l)) lines))
      (should (cl-some (lambda (l) (string-match-p "\\`mod.*m\\'" l)) lines))
      (should (cl-some (lambda (l) (string-match-p "\\`\\s-*subr.*s\\'" l)) lines)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--real-grammar-contains-nesting ()
  "Each `contains' separates only the entries of its own structure."
  (f90-ts-mode-test--toc-with-text src
      (concat "module m\n  type t\n    integer :: i\n  contains\n"
              "    procedure :: p\n  end type\n"
              "contains\n  subroutine s\n  contains\n"
              "    subroutine inner\n    end subroutine\n"
              "  end subroutine\nend module\n")
    (f90-ts-toc--buffer-update src)
    ;; module: before s;  s: before inner;  the type: before p, which is a
    ;; line of the type and so belongs to the contains of the type
    (should (= 3 (cl-count-if
                  (lambda (l) (string-match-p "contains" l))
                  (f90-ts-mode-test--toc-lines))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--real-grammar-interfaces ()
  "Interface blocks with real parse trees."
  (f90-ts-mode-test--toc-with-text src
      (concat "module m\n"
              "  type t\n    integer :: i\n  contains\n"
              "    procedure :: p1\n  end type\n"
              "  interface gen\n"
              "    module procedure sub1\n    module procedure sub2, sub3\n"
              "  end interface gen\n"
              "  interface\n"
              "    module subroutine fs()\n    end subroutine\n"
              "  end interface\n"
              "  abstract interface\n"
              "    subroutine ab()\n    end subroutine\n"
              "  end interface\n"
              "  interface operator(+)\n    module procedure add\n  end interface\n"
              "end module\n")
    (f90-ts-toc--buffer-update src)
    (should (equal (f90-ts-mode-test--toc-lines)
                   `("mod: m"
                     "  type: t" "    var: i"
                     "    ---contains---" "    proc: p1"
                     "  ifc: gen"
                     "    proc: sub1" "    proc: sub2" "    proc: sub3"
                     ,(concat "  ifc: " f90-ts-toc--fortran-unnamed-interface-name)
                     "    subr: fs"
                     "  ifc: abstract"
                     "    subr: ab"
                     "  ifc: operator(+)"
                     "    proc: add")))
    ))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--real-grammar-type-bound ()
  "Type-bound procedures, generics and finalizers are listed after contains."
  (f90-ts-mode-test--toc-with-text src f90-ts-mode-test--toc-bound-text
    (f90-ts-toc--buffer-update src)
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m"
                     "  type: t" "    var: i" "    var: j"
                     "    ---contains---"
                     "    proc: d" "    proc: p" "    proc: q" "    proc: r"
                     "    gen: g" "    gen: operator(+)"
                     "    fin: f1" "    fin: f2")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--real-grammar-interfaces-nested ()
  "Generic, unnamed, abstract and nested interfaces all keep their lines."
  (f90-ts-mode-test--toc-with-text src
      (concat "module m\n"
              "  interface gen\n    module procedure sub1\n  end interface gen\n"
              "  interface\n    module subroutine fs()\n    end subroutine\n"
              "  end interface\n"
              "  abstract interface\n    subroutine ab()\n    end subroutine\n"
              "  end interface\n"
              "  interface operator(+)\n    module procedure add\n  end interface\n"
              "contains\n"
              "  subroutine s\n"
              "    interface\n      subroutine ext()\n      end subroutine\n"
              "    end interface\n"
              "  end subroutine\n"
              "end module\n")
    (f90-ts-toc--buffer-update src)
    (should (equal (f90-ts-mode-test--toc-lines)
                   `("mod: m"
                     "  ifc: gen" "    proc: sub1"
                     ,(concat "  ifc: " f90-ts-toc--fortran-unnamed-interface-name) "    subr: fs"
                     "  ifc: abstract" "    subr: ab"
                     "  ifc: operator(+)" "    proc: add"
                     "  ---contains---"
                     "  subr: s"
                     ,(concat "    ifc: " f90-ts-toc--fortran-unnamed-interface-name) "      subr: ext")))))


(defconst f90-ts-mode-test--toc-continued-text
  "module m
  type t
  contains
    procedure :: x, &
                 y
    generic :: g => x, &
                    y
    procedure :: &
                 w
    final :: f1, &
             ! comment
             f2
  end type
end module
"
  "Type-bound statements which continue on following lines.")


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--real-grammar-continued-lines ()
  "A continuation line belongs to the entry of its statement."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-continued-text
    (let ((at (lambda (regexp)
                (with-current-buffer src
                  (f90-ts-mode-test--toc-pos regexp)))))
      ;; names on the line: the one at point, as before
      (should (equal (f90-ts-mode-test--toc-sync-at-pos
                      src (funcall at "procedure :: \\(x\\)"))
                     "proc: x"))
      (should (equal (f90-ts-mode-test--toc-sync-at-pos
                      src (funcall at "^ \\{17\\}\\(y\\)$"))
                     "proc: y"))
      ;; the line of a generic or procedure without a name of its own
      (should (equal (f90-ts-mode-test--toc-sync-at-pos
                      src (funcall at "^ \\{20\\}\\(y\\)$"))
                     "gen: g"))
      (should (equal (f90-ts-mode-test--toc-sync-at-pos
                      src (funcall at "procedure :: \\(&\\)$"))
                     "proc: w"))
      ;; and the line before the name on it
      (should (equal (f90-ts-mode-test--toc-sync-at-pos
                      src (funcall at "^\\( \\{17\\}\\)w$"))
                     "proc: w"))
      ;; a comment inside of a statement: the last name before it
      (should (equal (f90-ts-mode-test--toc-sync-at-pos
                      src (funcall at "\\(! comment\\)"))
                     "fin: f1"))
      (should (equal (f90-ts-mode-test--toc-sync-at-pos
                      src (funcall at "^ \\{13\\}\\(f2\\)$"))
                     "fin: f2")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--real-grammar-between-mark-refs ()
  "The in between mark is below the expanded references of the entry above."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-bound-text
    (let ((pos (with-current-buffer src
                 (f90-ts-mode-test--toc-pos "procedure, nopass")))
          (text (lambda (line)
                  (save-excursion
                    (goto-char line)
                    (string-trim (buffer-substring-no-properties
                                  (line-beginning-position)
                                  (line-end-position)))))))
      (with-current-buffer f90-ts-toc--buffer-name
        ;; only q and its parents are shown, the separator is hidden: the
        ;; position is below the type, which is the line above q
        (f90-ts-toc--set-filter "q" t)
        (should (equal (funcall text (f90-ts-toc--buffer-between-mark-line pos))
                       "type: t"))
        ;; reference lines of the entry above, they have no marker
        (let ((inhibit-read-only t)
              (qline (f90-ts-toc--buffer-position-line pos)))
          (save-excursion
            (goto-char qline)
            (cl-loop
             for name in '("ref1" "ref2")
             do (insert (f90-ts-toc--ref-line '(separator) 3 (concat "L> " name)
                                              'default nil "help" 'item)
                        "\n"))))
        (should (equal (funcall text (f90-ts-toc--buffer-between-mark-line pos))
                       "L> ref2"))))))


(provide 'toc-display)

;;; toc-display.el ends here
