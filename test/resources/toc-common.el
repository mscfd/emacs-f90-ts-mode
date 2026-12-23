;;; toc-common.el --- Shared mocks and helpers for the toc tests of f90-ts-mode -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Martin Stein

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;;; Commentary:

;; The Fortran grammar is assumed to be available: the toc tests only run if the
;; parsers are, which is checked separately.
;;
;; Library for various resource files like `toc-display.el', `toc-nodes.el',
;; and others prefixed with `toc-'.  It holds the mock tree, the macros
;; `f90-ts-mode-test--toc-with-options', `-with-sources', `-with-text'
;; and `-with-real' and the helpers for reading the toc
;; buffer.  It defines no subtests and is not registered itself.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'f90-ts-mode)
(require 'f90-ts-mode-test)
(require 'f90-ts-toc)
(require 'f90-ts-toc-fortran)


;;;-----------------------------------------------------------------------------
;; auxiliary stuff

(defvar f90-ts-mode-test--toc-text
  "module m
  integer :: a, b
contains
  subroutine s
    real :: x
    x = 1
  end subroutine
  function f()
  end function
end module
"
  "Source text matching the mock sparse tree.
Tests may bind this and `f90-ts-mode-test--toc-tree-function'.")


(defconst f90-ts-mode-test--toc-bound-text
  "module m
  type t
    integer :: i, j
  contains
    procedure(iface), deferred :: d
    procedure, nopass :: p, q
    procedure :: r => impl
    generic :: g => p, q
    generic :: operator(+) => p
    final :: f1, f2
  end type
end module
"
  "Source text with a derived type with all kinds of type-bound statements.
The type has two variables, a deferred procedure, two procedures on one line,
a binding with `=>', two generic bindings (one an operator) and two finalizers
on one line.  Used by the tree, display and fold tests.\"")

(defvar f90-ts-mode-test--toc-tree-function #'f90-ts-mode-test--toc-mock-tree
  "Function returning the mock sparse tree for the current buffer.
There is a test which checks that the parser tree and the mock tree are equal.")


(defconst f90-ts-mode-test--toc-labels
  '(("program"                 "prog"  ?P)
    ("module"                  "mod"   ?M)
    ("submodule"               "submod" ?m)
    ("subroutine"              "subr"  ?S)
    ("function"                "fun"   ?F)
    ("module_procedure"        "mproc" ?p)
    ("derived_type_definition" "type"  ?T)
    ("interface"               "ifc"   ?I)
    ("procedure_statement"     "proc"  ?i)
    ("generic_statement"       "gen"   ?g)
    ("final_statement"         "fin"   ?f)
    ("variable_declaration"    "var"   ?v))
  "Value of `f90-ts-toc-fortran-labels' used by the tests.
Elements are (KIND SHORT SYMBOL), independent of user customization and of the
defaults of the backend.  The symbols are plain letters, so that the tests do
not depend on how a font renders a glyph.")


(defvar f90-ts-mode-test--toc-expand-all t
  "Non-nil if the toc tests start with every entry expanded.
This is so that the variable groups, which have no line while they are
expanded, leave the variables at the indentation of their owner, and the
interface blocks show their contents.  The tests of the folds bind it to nil, so
that the kinds say which entries are collapsed initially, see the :collapsed
property in `f90-ts-toc-lang'.")


(defvar f90-ts-mode-test--toc-doc-comments nil
  "Value of `f90-ts-toc-include-doc-comments' in the tests.
It is nil unless a test binds it, see `f90-ts-mode-test--toc-with-real-doc'.
The option decides when the tree is built whether the nodes have doc comments.")


(defvar f90-ts-mode-test--toc-build-count 0
  "Number of mock tree builds, to detect needless refreshes.")


(defconst f90-ts-mode-test--toc-text-tree
  `(nil ((,(make-f90-ts-toc-entry
            :key "module" :name "m" :pos 8
             :trimmed '(1 . 133)))
         ((,(make-f90-ts-toc-entry
             :key "variable_declaration" :name "a" :pos 23
             :trimmed '(12 . 27))
           ,(make-f90-ts-toc-entry
             :key "variable_declaration" :name "b" :pos 26
             :trimmed '(12 . 27))))
         ((,(f90-ts-toc-separator-entry
             28 "---contains---" "contains" '(28 . 36))))
         ((,(make-f90-ts-toc-entry
             :key "subroutine" :name "s" :pos 50
             :trimmed '(39 . 92)))
          ((,(make-f90-ts-toc-entry
              :key "variable_declaration" :name "x" :pos 64
              :trimmed '(56 . 65)))))
         ((,(make-f90-ts-toc-entry
             :key "function" :name "f" :pos 104
             :trimmed '(95 . 122))))))
  "Sparse toc tree of `f90-ts-mode-test--toc-text', built by the real grammar.
A sparse node is (ENTRIES . CHILDREN), the root has no entries.  An entry is
an `f90-ts-toc-entry' struct, see `f90-ts-toc--tree-node-table'.
An entry has its trimmed span, and a structure with doc comments has its
expanded span, which starts at the doc comments.  The line based span is not
part of the entry, the toc derives it.  Keys are strings, as for the real
queries.  The test
`f90-ts-mode-test--toc--real-tree-text' checks that this is the real tree.")


(defun f90-ts-mode-test--toc-mock-tree ()
  "Return the sparse tree for `f90-ts-mode-test--toc-text'.
This is a copy of `f90-ts-mode-test--toc-text-tree'.  Count the build in
`f90-ts-mode-test--toc-build-count'."
  (cl-incf f90-ts-mode-test--toc-build-count)
  (copy-tree f90-ts-mode-test--toc-text-tree))


(defun f90-ts-mode-test--toc-tree-shift (tree offset)
  "Return a copy of the sparse toc TREE with all positions moved by OFFSET.
For tests which change the source text before the tree is built."
  (cl-labels
      ((shift (pos)
         (and pos (+ pos offset)))
       (entry (e)
         (let ((trimmed  (f90-ts-toc-entry-trimmed e))
               (expanded (f90-ts-toc-entry-expanded e)))
           (make-f90-ts-toc-entry
            :key (f90-ts-toc-entry-key e)
            :name (f90-ts-toc-entry-name e)
            :pos (shift (f90-ts-toc-entry-pos e))
            :label (f90-ts-toc-entry-label e)
            :help (f90-ts-toc-entry-help e)
            :trimmed (and trimmed (cons (shift (car trimmed))
                                        (shift (cdr trimmed))))
            :expanded (and expanded (cons (shift (car expanded))
                                          (shift (cdr expanded)))))))
       (node (n)
         (cons (mapcar #'entry (car n)) (mapcar #'node (cdr n)))))
    (node tree)))


(defun f90-ts-mode-test--toc-source (name)
  "Return a new source buffer called NAME."
  (with-current-buffer (generate-new-buffer name)
    (f90-ts-mode)
    (insert f90-ts-mode-test--toc-text)
    (goto-char (point-min))
    (current-buffer)))


(defun f90-ts-mode-test--toc-cleanup (buffers)
  "Kill the toc buffer and BUFFERS, stop the timer, reset windows."
  ;; quitting first, so that no timer or panel refers to a killed buffer
  (f90-ts-toc-buffer-quit)
  (cl-loop
   for b in buffers
   do (when (buffer-live-p b)
        (kill-buffer b)))
  (delete-other-windows)
  (f90-ts-toc--stop))


(defmacro f90-ts-mode-test--toc-with-options (bindings &rest body)
  "Run BODY with all toc display options bound to fixed values.
BINDINGS is a list ((VAR NAME) ...).  Each VAR is bound to a fresh source
buffer NAME, which is cleaned up afterwards.  The tests do not depend on the
user's customization.  All entries are expanded initially unless
`f90-ts-mode-test--toc-expand-all' is nil."
  (declare (indent 1))
  `(let* ((f90-ts-toc-indent                       2)
          (f90-ts-toc-include-doc-comments         f90-ts-mode-test--toc-doc-comments)
          (f90-ts-toc-filter-dim-hide              nil)
          (f90-ts-toc-buffer-side                  'left)
          (f90-ts-toc-buffer-width                 40)
          (f90-ts-toc-name-shortening              'truncate)
          (f90-ts-toc-fortran-labels               f90-ts-mode-test--toc-labels)
          (f90-ts-toc-ellipsis                     "…")
          (f90-ts-toc-label-style                  'short)
          (f90-ts-toc-show-diagnostics             t)
          (f90-ts-toc-buffer-auto-sync             t)
          (f90-ts-toc-buffer-idle-delay            0.5)
          (f90-ts-toc-show-refs                    nil)
          (f90-ts-toc-refs-function                #'f90-ts-toc--refs-fetch)
          (f90-ts-toc-refs-refresh-delay           0.3)
          (f90-ts-toc-ref-internal-prefix          "\u2192") ; →
          (f90-ts-toc-ref-external-prefix          "\u21b3") ; ↳
          (f90-ts-toc-project-function             nil)
          (f90-ts-toc-jump-registers               nil) ; no margin, see toc-jump-registers
          (f90-ts-toc-jump-register-chars          nil)
          (f90-ts-toc--jump-register-next          0)
          (register-alist                          nil) ; global registers mapping
          (f90-ts-toc-project-description-function #'f90-ts-toc--project-description)
          (f90-ts-toc--project-generations         (make-hash-table :test #'equal))
          (f90-ts-toc--project-buffers             (make-hash-table :test #'equal))
          (f90-ts-toc--filter                      "")
          (f90-ts-toc--filter-is-regexp            nil)
          (f90-ts-toc--filter-valid-pattern        nil)
          (f90-ts-toc--filter-history              nil)
          (f90-ts-toc--filter-toc-buffer           nil)
          (f90-ts-toc--filter-typing               nil)
          (f90-ts-mode-test--toc-build-count       0)
          ,@(mapcar (lambda (b)
                      `(,(car b) (f90-ts-mode-test--toc-source ,(cadr b))))
                    bindings))
     (unwind-protect
         ;; see `f90-ts-mode-test--toc-expand-all'
         (cl-letf (((symbol-function 'f90-ts-toc--default-expanded-p)
                    (if f90-ts-mode-test--toc-expand-all
                        (lambda (_node) t)
                      (symbol-function 'f90-ts-toc--default-expanded-p))))
           ,@body)
       (f90-ts-mode-test--toc-cleanup (list ,@(mapcar #'car bindings))))))


(defmacro f90-ts-mode-test--toc-with-sources (bindings &rest body)
  "Run BODY with BINDINGS ((VAR NAME) ...) bound to fresh source buffers.
The first source is shown in the selected window.  Use the mock tree and the
fixed display options of `f90-ts-mode-test--toc-with-options', and clean up
afterwards."
  (declare (indent 1))
  `(f90-ts-mode-test--toc-with-options ,bindings
     ;; replace the tree builder by the function of the current test
     (cl-letf (((symbol-function 'f90-ts-toc--tree-build)
                (lambda () (funcall f90-ts-mode-test--toc-tree-function))))
       (delete-other-windows)
       (switch-to-buffer ,(caar bindings))
       ,@body)))


(defmacro f90-ts-mode-test--toc-with-text (var text &rest body)
  "Run BODY with VAR bound to a source buffer holding TEXT.
The toc is built from the real parse tree, not from the mock tree of
`f90-ts-mode-test--toc-with-sources'.  The fixed display options and the
cleanup are those of `f90-ts-mode-test--toc-with-options'.  The toc buffer is
not opened, tests update it by `f90-ts-toc--buffer-update'.  See
`f90-ts-mode-test--toc-with-real' for a variant with the panel open."
  (declare (indent 2))
  `(let ((f90-ts-mode-test--toc-text ,text))
     (f90-ts-mode-test--toc-with-options ((,var "real.f90"))
       ,@body)))


(defmacro f90-ts-mode-test--toc-with-real (var text &rest body)
  "Run BODY with VAR a real f90-ts-mode buffer holding TEXT and the panel open.
The source is shown in the selected window and point is at its start, see
`f90-ts-mode-test--toc-with-text'."
  (declare (indent 2))
  `(f90-ts-mode-test--toc-with-text ,var ,text
     (let ((transient-mark-mode t))
       (delete-other-windows)
       (switch-to-buffer ,var)
       (with-current-buffer ,var (f90-ts-toc-buffer-open))
       ,@body)))


;; The doc comments are part of the nodes only if the option is set when the
;; tree is built, so the option is set before the panel is opened.
(defmacro f90-ts-mode-test--toc-with-real-doc (var text &rest body)
  "Like `f90-ts-mode-test--toc-with-real', with the doc comments in the nodes.
`f90-ts-toc-include-doc-comments' is set for the whole BODY."
  (declare (indent 2))
  `(let ((f90-ts-mode-test--toc-doc-comments t))
     (f90-ts-mode-test--toc-with-real ,var ,text ,@body)))


(defmacro f90-ts-mode-test--toc-with-other-buffer (var &rest body)
  "Run BODY with VAR bound to a new buffer called \"other\", kill it afterwards.
The buffer is for tests which switch away from the source buffer."
  (declare (indent 1))
  `(let ((,var (generate-new-buffer "other")))
     (unwind-protect
         (progn ,@body)
       (when (buffer-live-p ,var)
         (kill-buffer ,var)))))


(defun f90-ts-mode-test--toc-lines ()
  "Return the lines of the toc buffer below the header as plain strings."
  (with-current-buffer f90-ts-toc--buffer-name
    (split-string (buffer-substring-no-properties
                   (f90-ts-toc--buffer-body-start) (point-max))
                  "\n" t)))


(defun f90-ts-mode-test--toc-header-lines ()
  "Return the header lines of the toc buffer as plain strings."
  (with-current-buffer f90-ts-toc--buffer-name
    (split-string (buffer-substring-no-properties
                   (point-min) (f90-ts-toc--buffer-body-start))
                  "\n" t)))


(defun f90-ts-mode-test--toc-header-name ()
  "Return the first header line of the toc buffer, the name of the source."
  (car (f90-ts-mode-test--toc-header-lines)))


(defun f90-ts-mode-test--toc-current-line ()
  "Return the trimmed toc line shown at the point in the toc window."
  (let ((win (get-buffer-window f90-ts-toc--buffer-name 'visible)))
    (with-current-buffer f90-ts-toc--buffer-name
      (save-excursion
        ;; the window point is where the sync put the cursor, which is not
        ;; necessarily the buffer point
        (goto-char (window-point win))
        (string-trim (buffer-substring-no-properties
                      (line-beginning-position) (line-end-position)))))))


(defun f90-ts-mode-test--toc-pos (regexp &optional group)
  "Start of the first match of REGEXP (or of its GROUP) in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward regexp)
    (match-beginning (or group 0))))


(defun f90-ts-mode-test--toc-sync-at-pos (src pos)
  "Put point of SRC at POS and sync the toc.
This runs the timer function and returns the toc line."
  (with-current-buffer src (goto-char pos))
  ;; the timer function does the sync, so call it directly
  (f90-ts-toc--tick)
  (f90-ts-mode-test--toc-current-line))


(defun f90-ts-mode-test--toc-sync-at-match (src regexp)
  "Put point of SRC at first MATCH of REGEXP and sync the toc.
This runs the timer function and returns the toc line."
  (let ((pos (with-current-buffer src
               (f90-ts-mode-test--toc-pos regexp))))
    (f90-ts-mode-test--toc-sync-at-pos src pos)))


(defun f90-ts-mode-test--toc-goto-line (n)
  "Move point in the toc buffer to line N (1-based) below the header."
  (with-current-buffer f90-ts-toc--buffer-name
    (goto-char (f90-ts-toc--buffer-body-start))
    (forward-line (1- n))))


;;;-----------------------------------------------------------------------------
;; helpers shared by several groups

(defun f90-ts-mode-test--toc-panel-window ()
  "Return the visible window of the toc panel, or nil."
  (get-buffer-window f90-ts-toc--buffer-name 'visible))


(defun f90-ts-mode-test--toc-close-panel-window ()
  "Delete the panel window, keeping the toc buffer.
The window is protected, so the window parameters have to be ignored."
  (let ((ignore-window-parameters t))
    (delete-window (f90-ts-mode-test--toc-panel-window))))

(defun f90-ts-mode-test--toc-confine-dimmed-lines ()
  "Return the trimmed toc lines dimmed due to being outside the confine.
These are the lines of the entries outside the narrowed source region, see
`f90-ts-toc-dimmed-face'.  The dimming overlays are looked at directly, because
other overlays, for example the position mark, hide their face for
`get-char-property'.  Dimming of filtered entries is not included, see
`f90-ts-mode-test--toc-filter-dimmed-lines'."
  (with-current-buffer f90-ts-toc--buffer-name
    (save-excursion
      (goto-char (point-min))
      (cl-loop
       while (not (eobp))
       when (cl-some (lambda (ov)
                       (overlay-get ov 'f90-ts-toc-dim))
                     (overlays-at (line-beginning-position)))
       collect (string-trim
                (buffer-substring-no-properties
                 (line-beginning-position)
                 (line-end-position)))
       do (forward-line 1)))))


(defun f90-ts-mode-test--toc-filter-dimmed-lines ()
  "Return the trimmed toc lines dimmed due to not match the filter regexp.
This applies if `f90-ts-toc-filter-dim-hide' is non-nil.  The lines are found
by the text property `f90-ts-toc-nomatch', and each of them must also have
`f90-ts-toc-filter-dimmed-face' on its label, the suffix has a face of its own.
Dimming outside the confine is not included,
 see `f90-ts-mode-test--toc-confine-dimmed-lines'."
  (with-current-buffer f90-ts-toc--buffer-name
    (save-excursion
      (goto-char (f90-ts-toc--buffer-body-start))
      (cl-loop
       until (eobp)
       when (get-text-property (point) 'f90-ts-toc-nomatch)
       collect (progn
                 ;; the label has the face, not the suffix, which has the
                 ;; face of its own, like the fold count
                 (should (memq 'f90-ts-toc-filter-dimmed-face
                               (ensure-list
                                (get-text-property
                                 (save-excursion
                                   (skip-chars-forward " \t")
                                   (point))
                                 'face))))
                 (string-trim (buffer-substring-no-properties
                               (point) (line-end-position))))
       do (forward-line 1)))))


(defun f90-ts-mode-test--toc-move-line (command &optional event)
  "Run COMMAND in the toc buffer as the command loop does, return the new line.
The hooks which handle dimmed lines are called before and after COMMAND.
EVENT is the event which started COMMAND, default is a key press."
  (with-current-buffer f90-ts-toc--buffer-name
    (let ((this-command       command)
          (last-command-event (or event ?n)))
      (f90-ts-toc--buffer-remember-line)
      (funcall command)
      (f90-ts-toc--buffer-skip-dimmed)
      (string-trim (buffer-substring-no-properties
                    (line-beginning-position) (line-end-position))))))


(defun f90-ts-mode-test--toc-panel-width ()
  "Return the body width of the toc panel window."
  (window-body-width (get-buffer-window f90-ts-toc--buffer-name 'visible)))


(defun f90-ts-mode-test--toc-click-event (line)
  "Return a fake click event on LINE (1-based, below the header) of the toc window."
  ;; the list has the shape of a `mouse-1' event: (POSN-WINDOW POS
  ;; (X . Y) TIMESTAMP ...); only window and buffer position are used
  (let* ((win (get-buffer-window f90-ts-toc--buffer-name 'visible))
         (pos (with-current-buffer f90-ts-toc--buffer-name
                (goto-char (f90-ts-toc--buffer-body-start))
                (forward-line (1- line))
                (point))))
    (list 'mouse-1
          (list win pos '(0 . 0) 0 nil pos '(0 . 0) nil '(0 . 0) '(1 . 1)))))


(defun f90-ts-mode-test--toc-real-tree (text)
  "Return the sparse toc tree which the real grammar builds for TEXT.
TEXT is parsed in a temporary `f90-ts-mode' buffer, the tree is the one of
`f90-ts-toc--tree-build', with the doc comments in the nodes."
  ;; the tree cache would keep the tree of the temporary buffer
  (let ((f90-ts-toc--tree-cache      nil)
        (f90-ts-toc--tree-cache-root nil)
        (f90-ts-toc-include-doc-comments t))
    (with-temp-buffer
      (insert text)
      (f90-ts-mode)
      (f90-ts-toc--tree-build))))


;;;-----------------------------------------------------------------------------
;; separators made of comments, set by the user

(defconst f90-ts-mode-test--toc-separator-text
  "module m
  integer :: a
  !===== alpha =====
  integer :: b
  ! ----------
  !
  ! some_name
  !
  ! ----------
  integer :: c
contains
  ! doc of s
  ! ----------
  !
  ! other_name
  !
  ! ----------
  ! doc2 of s
  subroutine s()
  end subroutine
end module
"
  "Source text with separators made of comments, for `f90-ts-toc-fortran-separators'.
Line 3 is a one line heading, the lines 5 to 9 and 13 to 17 are headings of five
lines, see `f90-ts-mode-test--toc-section-heading'.  The comment of line 12 is
above a heading, the one of line 18 is below, and the heading ends the doc
comments of the subroutine s.  The toc is shown by
`f90-ts-mode-test--toc-separator-lines' with the option
`f90-ts-mode-test--toc-separators'.")


(defun f90-ts-mode-test--toc-section-heading (node)
  "Block function for a heading of five comment lines starting with NODE.
The first and the last line are a rule of dashes, the second and the fourth
one are empty and the third one holds a name.  Return nil if there is no
such heading, else (LABEL . END) with the label `section: NAME' and
the end of the last comment."
  (let ((nodes (cl-loop for i below 5
                        for n = node then (treesit-node-next-sibling n)
                        while n collect n))
        (rule  "^!\\s-*-----+\\s-*$")
        (blank "^!\\s-*$")
        (name  "^!\\s-*\\([[:alnum:]_]+\\)\\s-*$"))
    (when (and (= (length nodes) 5)
               (cl-every (lambda (n)
                           (equal (treesit-node-type n) "comment"))
                         nodes))
      (let ((text (mapcar #'treesit-node-text nodes)))
        (when (and (string-match-p rule (nth 0 text))
                   (string-match-p blank (nth 1 text))
                   (string-match name (nth 2 text))
                   (string-match-p blank (nth 3 text))
                   (string-match-p rule (nth 4 text)))
          (cons (concat "section: " (match-string 1 (nth 2 text)))
                (treesit-node-end (nth 4 nodes))))))))


(defconst f90-ts-mode-test--toc-separators
  '((comment-single-regexp "!=+ +\\([[:alnum:]_]+\\) +=*" "+++ \\1 +++")
    (custom-block f90-ts-mode-test--toc-section-heading))
  "Value of `f90-ts-toc-fortran-separators' for the tests of user separators.")


(defconst f90-ts-mode-test--toc-separators-regexps
  '((comment-single-regexp "!=+ +\\([[:alnum:]_]+\\) +=*" "+++ \\1 +++")
    (comment-block-regexp ("!\\s-*-----+\\s-*$"
                           "!\\s-*$"
                           "!\\s-*\\(?1:[[:alnum:]_]+\\)\\s-*$"
                           "!\\s-*$"
                           "!\\s-*-----+\\s-*$")
                          "section: \\1"))
  "Like `f90-ts-mode-test--toc-separators', with regexps instead of a function.")


(defconst f90-ts-mode-test--toc-separator-lines
  '("mod: m"
    "  var: a"
    "  +++ alpha +++"
    "  var: b"
    "  section: some_name"
    "  var: c"
    "  ---contains---"
    "  section: other_name"
    "  subr: s")
  "Toc lines of `f90-ts-mode-test--toc-separator-text' with all entries expanded.
The separators are those of `f90-ts-mode-test--toc-separators'.")


(defmacro f90-ts-mode-test--toc-with-separators (option &rest body)
  "Run BODY with `f90-ts-toc-fortran-separators' bound to the value of OPTION.
This must be outside of the macros which open the panel, because the toc is
built from the option when it is opened."
  (declare (indent 1))
  `(let ((f90-ts-toc-fortran-separators ,option))
     ,@body))


(provide 'toc-common)

;;; toc-common.el ends here
