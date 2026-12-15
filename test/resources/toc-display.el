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
(require 'seq)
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


(defun f90-ts-mode-test--toc-pad-displays ()
  "Return (SYMBOL . DISPLAY) for each symbol line of the toc buffer.
DISPLAY is the `display' property of the space behind the symbol, nil if the
space is shown as it is.  Lines without a symbol label, like the separators,
are left out."
  (with-current-buffer f90-ts-toc--buffer-name
    (save-excursion
      (goto-char (f90-ts-toc--buffer-body-start))
      (let (result)
        (while (not (eobp))
          (when-let* ((pad (text-property-any (line-beginning-position)
                                              (line-end-position)
                                              'f90-ts-toc-symbol-pad t)))
            (push (cons (string (char-before pad))
                        (get-text-property pad 'display))
                  result))
          (forward-line 1))
        (nreverse result)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--symbol-width ()
  "On a graphical display symbol and space together are as wide as \"xx\".
The space is stretched by the pixels which the symbol leaves of the width of
\"xx\", at least by the minimal gap.  The widths are mocked, because they depend
on the font.  The text of the lines does not change, and on a text terminal the
space is shown as it is."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (let ((f90-ts-toc-label-style 'symbol)
          ;; the minimal gap is 1/8 of \"xx\", that is 3 pixels
          (widths '(("xx" . 24) ("M" . 14) ("v" . 8) ("S" . 14) ("F" . 40)))
          (lines '("M m" "  v a" "  v b" "  ---contains---"
                   "  S s" "    v x" "  F f")))
      (cl-letf (((symbol-function 'f90-ts-toc--pixel-width)
                 (lambda (string)
                   (alist-get (substring-no-properties string) widths
                              14 nil #'equal))))
        (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t)))
          (with-current-buffer src (f90-ts-toc-buffer-open))
          (should (equal (f90-ts-mode-test--toc-pad-displays)
                         '(("M" . (space :width (10)))  ; 24 - 14
                           ("v" . (space :width (16)))  ; 24 - 8
                           ("v" . (space :width (16)))
                           ("S" . (space :width (10)))
                           ("v" . (space :width (16)))
                           ("F" . (space :width (3)))))) ; wider than "xx"
          (should (equal (f90-ts-mode-test--toc-lines) lines)))
        (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
          (with-current-buffer f90-ts-toc--buffer-name
            (f90-ts-toc--buffer-rerender))
          (should (= (length (f90-ts-mode-test--toc-pad-displays)) 6))
          (should-not (delq nil (mapcar #'cdr
                                        (f90-ts-mode-test--toc-pad-displays))))
          (should (equal (f90-ts-mode-test--toc-lines) lines)))))))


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
                    12 "-- part --" "the part" '(12 . 20))))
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
        (should-not (f90-ts-toc-buffer-node-expanded node))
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
;; separators of the user

(defun f90-ts-mode-test--toc-separator-labels ()
  "Return the trimmed toc lines of the separators, in the order of the toc."
  (with-current-buffer f90-ts-toc--buffer-name
    (save-excursion
      (goto-char (f90-ts-toc--buffer-body-start))
      (cl-loop
       until (eobp)
       when (equal (get-text-property (point) 'f90-ts-toc-kind) "separator")
       collect (string-trim (buffer-substring-no-properties
                             (point) (line-end-position)))
       do (forward-line 1)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-regexp ()
  "A comment which matches a regexp is a separator which shows the template.
Comments of a block are only separators if there is a block function."
  (f90-ts-mode-test--toc-with-separators
      '((comment-single-regexp "!=+ +\\([[:alnum:]_]+\\) +=*" "+++ \\1 +++"))
    (f90-ts-mode-test--toc-with-text src f90-ts-mode-test--toc-separator-text
      (f90-ts-toc--buffer-update src)
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  var: a" "  +++ alpha +++" "  var: b"
                       "  var: c" "  ---contains---" "  subr: s"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-regexp-nil-label ()
  "A nil label is invalid: warned about, and no separator is made."
  (let ((warned nil))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (&rest _)
                 (setq warned t))))
      (should-not
       (f90-ts-toc-treesit-user-separator-spec
        '(comment-single-regexp "!=+ +\\([[:alnum:]_]+\\) +=*" nil)
        "comment"))
      (should warned))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-regexp-label ()
  "The label of a `comment-single-regexp' separator is a template.
\\N is group N of the match, \\& the whole match, and text without either is
shown as it is.  There is no default, the template is required."
  (cl-loop
   for (element expected)
   in '(((comment-single-regexp "!=+ +\\([[:alnum:]_]+\\) +=*"    "\\1")            "alpha")
        ((comment-single-regexp "!=+ +\\(?1:[[:alnum:]_]+\\) +=*" "\\1")            "alpha")
        ((comment-single-regexp "!=+ +\\([[:alnum:]_]+\\) +=*"    "\\&")            "!===== alpha =====")
        ((comment-single-regexp "!=+ +\\([[:alnum:]_]+\\) +=*"    "<\\&>")          "<!===== alpha =====>")
        ((comment-single-regexp "!=+ +\\([[:alnum:]_]+\\) +=*"    "fixed-no-group") "fixed-no-group"))
   do (ert-info ((prin1-to-string element))
        (f90-ts-mode-test--toc-with-separators (list element)
          (f90-ts-mode-test--toc-with-text src
              f90-ts-mode-test--toc-separator-text
            (f90-ts-toc--buffer-update src)
            (should (equal (nth 2 (f90-ts-mode-test--toc-lines))
                           (concat "  " expected))))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-block ()
  "A block function makes a separator of several comment lines.
The comments of the block are not separators on their own."
  (f90-ts-mode-test--toc-with-separators
      '((custom-block f90-ts-mode-test--toc-section-heading))
    (f90-ts-mode-test--toc-with-text src f90-ts-mode-test--toc-separator-text
      (f90-ts-toc--buffer-update src)
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  var: a" "  var: b"
                       "  section: some_name"
                       "  var: c" "  ---contains---"
                       "  section: other_name"
                       "  subr: s"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separators-both ()
  "Both kinds of separators, and the contains separator, are in the order of the source."
  (f90-ts-mode-test--toc-with-separators f90-ts-mode-test--toc-separators
    (f90-ts-mode-test--toc-with-text src f90-ts-mode-test--toc-separator-text
      (f90-ts-toc--buffer-update src)
      (should (equal (f90-ts-mode-test--toc-lines)
                     f90-ts-mode-test--toc-separator-lines))
      ;; all of them are separators of the toc buffer
      (should (equal (f90-ts-mode-test--toc-separator-labels)
                     '("+++ alpha +++" "section: some_name"
                       "---contains---" "section: other_name"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-without-option ()
  "Without the option the heading comments are no separators."
  (f90-ts-mode-test--toc-with-separators nil
    (f90-ts-mode-test--toc-with-text src f90-ts-mode-test--toc-separator-text
      (f90-ts-toc--buffer-update src)
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  var: a" "  var: b" "  var: c"
                       "  ---contains---" "  subr: s"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-invalid-elements ()
  "Elements of the option which are not valid are ignored."
  (f90-ts-mode-test--toc-with-separators
      (list '(comment-single-regexp) '(custom-block 5) '(foo "x") 'bar nil
            '(comment-single-regexp 7 "x") '(comment-single-regexp "[" "x")
            '(comment-block-regexp nil) '(comment-block-regexp ("a" 7))
            '(comment-block-regexp ("["))
            '(custom-block f90-ts-mode-test--toc-section-heading))
    (f90-ts-mode-test--toc-with-text src f90-ts-mode-test--toc-separator-text
      (f90-ts-toc--buffer-update src)
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  var: a" "  var: b"
                       "  section: some_name"
                       "  var: c" "  ---contains---"
                       "  section: other_name"
                       "  subr: s"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-own-line-only ()
  "A comment after a statement is no separator."
  (f90-ts-mode-test--toc-with-separators
      '((comment-single-regexp "!=+ +\\([[:alnum:]_]+\\)" "+++ \\1 +++"))
    (f90-ts-mode-test--toc-with-text src
        "module m\n  integer :: a  !===== t =====\n  !===== u =====\nend module\n"
      (f90-ts-toc--buffer-update src)
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  var: a" "  +++ u +++"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-priority ()
  "The first specification which accepts a comment wins.
A block never takes a comment which is a separator already, it is not used
then."
  (let* ((text    "module m\n  ! A\n  ! B\n  integer :: x\nend module\n")
         (block-a (lambda (_node)
                    ;; a heading of the two lines A and B
                    (when (looking-at "!\\s-*A$")
                      (cons "block A-B"
                            (save-excursion
                              (forward-line 1)
                              (line-end-position))))))
         (regexp-b '(comment-single-regexp "!\\s-*B$" "only B")))
    ;; B is a separator first, so the block would contain a separator
    (f90-ts-mode-test--toc-with-separators (list regexp-b (list 'custom-block block-a))
      (f90-ts-mode-test--toc-with-text src text
        (f90-ts-toc--buffer-update src)
        (should (equal (f90-ts-mode-test--toc-lines)
                       '("mod: m" "  only B" "  var: x")))))
    ;; the block takes A and B, and B is no separator
    (f90-ts-mode-test--toc-with-separators (list (list 'custom-block block-a) regexp-b)
      (f90-ts-mode-test--toc-with-text src text
        (f90-ts-toc--buffer-update src)
        (should (equal (f90-ts-mode-test--toc-lines)
                       '("mod: m" "  block A-B" "  var: x")))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-block-one-line ()
  "A block which ends in the line where it starts is a separator of one comment."
  (f90-ts-mode-test--toc-with-separators
      (list (list 'custom-block (lambda (_node)
                           (when (looking-at "!\\s-*X$")
                             (cons "x-sep" (line-end-position))))))
    (f90-ts-mode-test--toc-with-text src
        "module m\n  ! X\n  integer :: x\nend module\n"
      (f90-ts-toc--buffer-update src)
      (should (equal (f90-ts-mode-test--toc-lines)
                     '("mod: m" "  x-sep" "  var: x"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-comment-block-regexp ()
  "A list of regexps for consecutive comments makes the same heading as a function."
  (f90-ts-mode-test--toc-with-separators
      f90-ts-mode-test--toc-separators-regexps
    (f90-ts-mode-test--toc-with-text src f90-ts-mode-test--toc-separator-text
      (f90-ts-toc--buffer-update src)
      (should (equal (f90-ts-mode-test--toc-lines)
                     f90-ts-mode-test--toc-separator-lines))
      (should (equal (f90-ts-mode-test--toc-separator-labels)
                     '("+++ alpha +++" "section: some_name"
                       "---contains---" "section: other_name"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-block-regexp-groups ()
  "The explicitly numbered groups of a block are the groups of the template.
The number does not depend on the line, groups without a number are not used,
the last line wins if two lines have the same number, and \\& is the whole
match of the first regexp."
  (let ((text "module m\n  ! first: ab\n  ! x\n  ! second: cd\n  ! third: ef\n  integer :: v\nend module\n")
        (default '("!\\s-*first: \\(?1:\\w+\\)" "!\\s-*x$"
                   "!\\s-*second: \\(?2:\\w+\\)" "!\\s-*third: \\(?3:\\w+\\)")))
    (cl-loop
     for (regexps label expected)
     in `((,default "\\3/\\2/\\1 (\\&)" "ef/cd/ab (! first: ab)")
          (,default "\\1\\1"            "abab")
          ;; a group which does not exist is empty
          (,default "[\\4\\9]"          "[]")
          ;; the numbers are free, and not in the order of the lines
          (("!\\s-*first: \\(?3:\\w+\\)" "!\\s-*x$"
            "!\\s-*second: \\(?1:\\w+\\)" "!\\s-*third: \\(?2:\\w+\\)")
           "\\1\\2\\3" "cdefab")
          ;; groups without a number are not used, shy groups are none
          (("!\\s-*first: \\(\\w+\\)" "!\\s-*\\(?:x\\)$"
            "!\\s-*second: \\(?2:\\w+\\)")
           "<\\1\\2>" "<cd>")
          ;; two lines with the same number: the last one counts
          (("!\\s-*first: \\(?1:\\w+\\)" "!\\s-*x$" "!\\s-*second: \\(?1:\\w+\\)")
           "\\1" "cd")
          ;; any number from 1 to 9
          (("!\\s-*first: \\(?5:\\w+\\)" "!\\s-*x$")
           "\\5" "ab")
          ;; the whole match is that of the first regexp, not of the others
          (("!\\s-*first: \\w+" "!\\s-*x$")
           "\\&" "! first: ab"))
     do (ert-info ((prin1-to-string (list regexps label)))
          (f90-ts-mode-test--toc-with-separators
              (list (list 'comment-block-regexp regexps label))
            (f90-ts-mode-test--toc-with-text src text
              (f90-ts-toc--buffer-update src)
              (should (equal (nth 1 (f90-ts-mode-test--toc-lines))
                             (concat "  " expected)))))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--explicit-groups ()
  "Only groups `\\(?N:...\\)' with N from 1 to 9 are explicitly numbered."
  (cl-loop
   for (regexp numbers)
   in '(("a"                              nil)
        ("\\(a\\)"                        nil)
        ("\\(?:a\\)"                      nil)
        ("\\(?1:a\\)"                     (1))
        ("\\(?2:a\\)\\(?5:b\\)"           (2 5))
        ("\\(?5:a\\)\\(?2:b\\)"           (5 2))
        ("\\(?3:a\\)\\(?3:b\\)"           (3))
        ;; nested, and next to each other
        ("\\(?1:\\(?2:a\\)\\)"            (1 2))
        ;; a group without a number in between
        ("\\(?1:a\\)\\(b\\)\\(?4:c\\)"    (1 4))
        ;; out of range
        ("\\(?0:a\\)\\(?10:b\\)\\(?9:c\\)" (9))
        ;; an escaped backslash, then a parenthesis which is a char
        ("\\\\(?1:a)"                     nil)
        ("\\\\\\(?2:a\\)"                 (2))
        ("x\\\\y\\(?7:z\\)"               (7))
        ("")
        ("\\"))
   do (ert-info (regexp)
        (should (equal (f90-ts-toc-treesit--explicit-groups regexp) numbers)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-block-regexp-mismatch ()
  "A heading needs all its lines: one which does not match, or a missing one, is none."
  (let ((text "module m\n  ! first\n  ! second\n  integer :: v\nend module\n"))
    (cl-loop
     for (regexps found)
     in '((("first" "second")          t)
          (("first")                   t)
          (("first" "other")           nil)
          (("second" "first")          nil)
          ;; the third line is no comment
          (("first" "second" "third")  nil)
          ;; a heading may start at any comment
          (("second")                  t))
     do (ert-info ((prin1-to-string regexps))
          (f90-ts-mode-test--toc-with-separators
              (list (list 'comment-block-regexp regexps "H"))
            (f90-ts-mode-test--toc-with-text src text
              (f90-ts-toc--buffer-update src)
              (should (equal (f90-ts-mode-test--toc-lines)
                             (if found
                                 '("mod: m" "  H" "  var: v")
                               '("mod: m" "  var: v"))))))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-block-regexp-blank-line ()
  "An empty line between the comments of a block does not end the block.
The comments are siblings of the tree also across an empty line, so the block
of `comment-block-regexp' spans it.  Only the comments of the block are
affected: an empty line still ends the doc comments, see
`f90-ts-toc--fortran-doc-start'."
  (let ((text "module m\n  ! first: ab\n\n  ! x\n  integer :: v\nend module\n"))
    (f90-ts-mode-test--toc-with-separators
        '((comment-block-regexp ("!\\s-*first: \\(?1:\\w+\\)" "!\\s-*x$") "\\1"))
      (f90-ts-mode-test--toc-with-text src text
        (f90-ts-toc--buffer-update src)
        ;; the block spans the empty line, so both comments belong to it and
        ;; neither shows a label of its own
        (should (equal (f90-ts-mode-test--toc-lines)
                       '("mod: m" "  ab" "  var: v")))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-block-ends-doc-comments ()
  "The comments of a block are no doc comments of the entry below it.
They are in the separator table, and a comment which is a separator ends the
doc comments, so neither the block nor the comment above it are doc comments
of the subroutine, see `f90-ts-toc--fortran-doc-start'.  Only the comment below
the block is one.  Without the separators, all the comments above the
subroutine are its doc comments."
  (cl-labels
      ((entry (name nodes)
         ;; NODES is a list of (entries . children) nodes of the sparse tree
         (cl-loop
          for node in nodes
          for hit = (cl-find name (car node)
                             :key #'f90-ts-toc-entry-name
                             :test #'equal)
          thereis hit
          thereis (entry name (cdr node)))))
    (let ((text f90-ts-mode-test--toc-separator-text))
      (f90-ts-mode-test--toc-with-text src text
        (let ((below (with-current-buffer src
                       (f90-ts-mode-test--toc-pos "! doc2 of s")))
              (above (with-current-buffer src
                       (f90-ts-mode-test--toc-pos "! doc of s"))))
          ;; the doc comments of s start at the comment below the block
          (f90-ts-mode-test--toc-with-separators
              f90-ts-mode-test--toc-separators-regexps
            (should (equal (car (f90-ts-toc-entry-expanded
                                  (entry "s" (cdr (f90-ts-mode-test--toc-real-tree text)))))
                           below)))
          ;; without the separators, the comment above the block is one as well
          (f90-ts-mode-test--toc-with-separators nil
            (should (equal (car (f90-ts-toc-entry-expanded
                                  (entry "s" (cdr (f90-ts-mode-test--toc-real-tree text)))))
                           above))))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-expand-template ()
  "Templates: \\N, \\& and \\\\ are replaced, anything else is text."
  (cl-flet ((expand (regexp text template)
              (should (string-match regexp text))
              (f90-ts-toc-treesit--expand-template template text)))
    (should (equal (expand "\\([a-z]+\\)-\\([0-9]+\\)" "x ab-12 y" "\\2/\\1")
                   "12/ab"))
    (should (equal (expand "b+" "abbc" "<\\&>") "<bb>"))
    (should (equal (expand "b+" "abbc" "<\\0>") "<bb>"))
    ;; a backslash
    (should (equal (expand "b" "b" "a\\\\b") "a\\b"))
    (should (equal (expand "b" "b" "\\\\1") "\\1"))
    ;; a group which did not match, or which does not exist
    (should (equal (expand "\\(a\\)\\(x\\)?" "a" "[\\2]") "[]"))
    (should (equal (expand "a" "a" "[\\3]") "[]"))
    ;; the same group twice
    (should (equal (expand "\\(a\\)" "a" "\\1\\1") "aa"))
    ;; no reference, or a backslash with another char
    (should (equal (expand "a" "a" "plain") "plain"))
    (should (equal (expand "a" "a" "\\n") "\\n"))
    (should (equal (expand "a" "a" "") "")))
  ;; the groups given as a list
  (should (equal (f90-ts-toc-treesit--expand-template-groups
                  "\\2-\\1-\\&-\\5-\\\\" '("w" "a" "b"))
                 "b-a-w--\\"))
  (should (equal (f90-ts-toc-treesit--expand-template-groups "\\1\\2" '("w" nil "b"))
                 "b")))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-specs ()
  "The specifications of the option follow the built in ones, `eq' if unchanged."
  (f90-ts-mode-test--toc-with-separators nil
    (let ((builtin (f90-ts-toc--fortran-separators)))
      (should (eq builtin (f90-ts-toc--fortran-separators)))
      (f90-ts-mode-test--toc-with-separators '((comment-single-regexp "!x" "\\&")
                                               (custom-block ignore))
        (let ((specs (f90-ts-toc--fortran-separators)))
          (should-not (eq specs builtin))
          (should (eq specs (f90-ts-toc--fortran-separators)))
          (should (= (length specs) 3))
          (should (equal (seq-take specs (length builtin)) builtin))
          (let ((user (nthcdr (length builtin) specs)))
            (should (equal (plist-get (nth 0 user) :regexp) "!x"))
            (should (plist-get (nth 0 user) :own-line))
            (should (equal (plist-get (nth 0 user) :label) "\\&"))
            (should (eq (plist-get (nth 1 user) :block) 'ignore)))))
      ;; a list of regexps makes a block function
      (f90-ts-mode-test--toc-with-separators
          '((comment-block-regexp ("a" "\\(b\\)\\(c\\)") "\\2"))
        (let ((spec (car (last (f90-ts-toc--fortran-separators)))))
          (should (functionp (plist-get spec :block)))
          (should-not (plist-get spec :regexp))))
      ;; a template is the label of the specification
      (f90-ts-mode-test--toc-with-separators '((comment-single-regexp "!x" "\\&"))
        (should (equal (plist-get (car (last (f90-ts-toc--fortran-separators)))
                                  :label)
                       "\\&")))
      ;; back to the option nil
      (should (equal builtin (f90-ts-toc--fortran-separators))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--collapsed-group-label ()
  "A collapsed group of variables shows `variables +N' in each label style."
  (let ((f90-ts-mode-test--toc-expand-all nil))
    (cl-loop
     for (style expected)
     in `((short  "variables +2")
          (full   "variables +2")
          (symbol ,(concat (string #x2261) " variables +2")))
     do (ert-info ((symbol-name style))
          (f90-ts-mode-test--toc-with-text src
              "module m\n  integer :: a, b\nend module\n"
            (let ((f90-ts-toc-label-style style))
              (f90-ts-toc--buffer-update src)
              (should (equal (nth 1 (f90-ts-mode-test--toc-lines))
                             (concat "  " expected)))))))))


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
                                  :pos 8 :trimmed '(1 . 192)))
         ((,(make-f90-ts-toc-entry :key "interface" :name "gen"
                                   :pos 22 :trimmed '(12 . 105)))
          ((,(make-f90-ts-toc-entry :key "procedure_statement" :name "sub1"
                                    :pos 48 :trimmed '(31 . 52))))
          ((,(make-f90-ts-toc-entry :key "procedure_statement" :name "sub2"
                                    :pos 75 :trimmed '(58 . 85))
            ,(make-f90-ts-toc-entry :key "procedure_statement" :name "sub3"
                                    :pos 81 :trimmed '(58 . 85)))))
         ((,(make-f90-ts-toc-entry :key "interface" :name f90-ts-toc--fortran-unnamed-interface-name
                                   :pos 108 :trimmed '(108 . 181)))
          ((,(make-f90-ts-toc-entry :key "subroutine" :name "fs"
                                    :pos 141 :trimmed '(123 . 165)))))))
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
                                  :pos 8 :trimmed '(1 . 128)))
         ((,(f90-ts-toc-separator-entry
             34 "---contains---" "contains" '(34 . 42))))
         ((,(make-f90-ts-toc-entry :key "subroutine" :name "very_long_subroutine_name_which_does_not_fit"
                                   :pos 56 :trimmed '(45 . 117))))))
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
