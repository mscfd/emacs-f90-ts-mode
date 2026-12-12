;;; f90-ts-toc-lang.el --- Language backend interface of the f90-ts toc panel -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Martin Stein

;; Author: Martin Stein <mscfd@gmx.net>

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 51 Franklin Street, Fifth Floor,
;; Boston, MA 02110-1301, USA.

;;; Commentary:

;; The interface between the toc panel and the language of the source buffers.
;; Everything which depends on the grammar is described by one
;; `f90-ts-toc-lang' struct per major mode family, which is registered with
;; `f90-ts-toc-register-lang'.  See the section "Defining a backend" in
;; `f90-ts-toc.el' for how a backend is defined and installed.
;;
;; This file requires no other file of the package.  A backend requires it, and
;; the toc loads the backend on demand.  The option
;; `f90-ts-toc-backend-features' tells which feature serves which major mode,
;; its default lists the backends of the package.  The optional helper layer
;; for backends which build the tree from tree-sitter, `f90-ts-toc-treesit', is
;; not required by this file either.
;;
;; The panel code (core, render, references, indicators, operations) never
;; names a grammar, a node type or a mode of the language.  It uses the
;; functions of this file, which find the backend of the current context and
;; call its slots.  The context is the source buffer associated with the toc,
;; or the current buffer if that is a source buffer.
;;
;; Part of the f90-ts toc package, see `f90-ts-toc.el'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)


;;;-----------------------------------------------------------------------------
;;; Backend struct and registry


(cl-defstruct f90-ts-toc-lang
  "Description of the language of the source buffers of the toc panel.
NAME is a symbol which identifies the backend, MODES the list of major modes
it serves (derived modes are served too).

KINDS is an alist mapping a kind (a string which names the sort of an entry,
for example \"function\") to a plist,
or a function without arguments which returns such an alist.  The alist must
satisfy `eq' as long as it did not change, so that a function can cache it.
The plist has the properties
  :face      face of the entry, default `f90-ts-toc-variable-face'.
  :short     short label, used if `f90-ts-toc-label-style' is `short'.
  :symbol    character (or string) shown instead of the label if
             `f90-ts-toc-label-style' is `symbol'.  It is followed by one
             space, so the label always has two characters.  In a graphical
             display the space is stretched so that symbol and space together
             are as wide as \"xx\", whatever width the font gives to the
             symbol, also in a proportional font.
  :struct-p  nil for kinds of entries made from a single statement, which
             may yield several entries sharing one span, for example a
             declaration of several names.  Such entries have no body, no
             separator and no doc comments, and are only associated with a
             position on their own line.  Default t.
  :collapsed non-nil if entries of the kind are collapsed initially, or a
             predicate taking the node, see `f90-ts-toc--default-expanded-p'.
             The children of a collapsed entry are not shown.  Entries which
             are not collapsed are expanded.
  :hide-expanded non-nil if an entry of the kind has no line while it is
             expanded: its children are shown at its depth instead, and
             a fold command on one of them collapses the entry again.  A
             collapsed entry has a line with the number of its children,
             see `f90-ts-toc--line-hidden-p'.
  :group     key of a group kind.  Consecutive sibling entries of this kind
             are gathered below one entry of the group kind, see
             `f90-ts-toc--buffer-group-children'.
  :group-p   non-nil for a group kind.  Its entries do not come from a query,
             they only gather others.  A group kind should have :struct-p nil.
  :label     label of the entries of the kind, which shows the name of an entry
             as \"LABEL: NAME\", see `f90-ts-toc--entry-label'.  It is the text
             of the entries of a group kind, see `f90-ts-toc--group-label'.

Separators, like a keyword which divides the body of a structure into
declarations and procedures, are entries of the reserved kind
`f90-ts-toc--separator-kind', which is not part of KINDS.  The tree function
makes them with `f90-ts-toc-separator-entry'.

IDENTIFIER-CHARS is the argument of `skip-chars-forward' which matches the
characters of an identifier.  If nil, which is the default, the identifier is
what the syntax table of the source buffer treats as a symbol, the same as
`forward-symbol' and the `symbol' thing of `thing-at-point'.  Only set it for
a language whose syntax table does not classify the identifier characters as
word or symbol constituents.

The tree slots deliver the sparse toc tree of a buffer:
  TREE-FN (): return the sparse tree of the current buffer, see
    `f90-ts-toc--tree-build' for its shape.  The buffer is widened when it is
    called.  Positions are integers of the widened buffer.  Required.
    A backend which builds the tree from a tree-sitter parse tree can get it
    from `f90-ts-toc-treesit-tree-fn', which belongs to the optional helper
    layer `f90-ts-toc-treesit', another one makes `f90-ts-toc-entry' structs
    from whatever source it has.
  TREE-STAMP (): return a stamp which tells whether the buffer content, as far
    as it matters for the tree, changed.  Default is
    `buffer-chars-modified-tick'.  The buffer is widened when it is called.
  TREE-STAMP-EQUAL (OLD NEW): non-nil if the stamps OLD and NEW belong to the
    same tree.  Default is `equal'.
The panel keeps the last tree together with its stamp, and only calls TREE-FN
if the stamp changed.

The function slots are:
  REF-SKIP-P (FILE LINE): non-nil if the reference at the LINE of FILE is no
  real reference.  Line counting starts at 1.  FILE is not necessarily visited.
  WITH-REF-SESSION (FN): call FN without arguments.  All the REF-SKIP-P calls
    made while FN runs belong to one session, in which the backend may keep
    what it needs between them, for example parsed files, and discard it
    afterwards.  Default is `funcall'.
  REFERENCEABLE-P (KIND NAME): non-nil if an entry can have references.
  MARK-REGION (BEG END): mark the region.
  COMMENT-REGION (BEG END PREFIX): comment or uncomment the region, with the
    default prefix if PREFIX is nil.
  COMMENT-PREFIXES (): list of the comment prefixes to choose from.
Missing function slots disable the feature, or use a default."
  name modes kinds identifier-chars
  tree-fn tree-stamp tree-stamp-equal
  ref-skip-p with-ref-session referenceable-p
  mark-region comment-region comment-prefixes)


(defvar f90-ts-toc--langs nil
  "List of the registered `f90-ts-toc-lang' backends.")


;;;###autoload
(defcustom f90-ts-toc-backend-features
  '((f90-ts-mode    . f90-ts-toc-fortran)
    (python-ts-mode . f90-ts-toc-python))
  "Alist (MODE . FEATURE) of the toc backends which are loaded on demand.
If the toc encounters a buffer whose major mode is not served by any registered
backend, it looks up the mode in this list, requires FEATURE, which registers
the backend with `f90-ts-toc-register-lang', and tries again.  The first entry
whose MODE the major mode is derived from wins.  An entry only maps a mode to
its backend.  The backend itself is only loaded when a toc is opened for a
buffer of its mode, not before.  A feature which cannot be loaded is reported
once.  It must be found on the `load-path'.

To remove a backend, delete its entry, for example
  (use-package f90-ts-toc
    :config
    (setf (alist-get \\='f90-ts-mode f90-ts-toc-backend-features
                     nil \\='remove)
          nil))
or customize the variable.

To add a backend, for example of another package, add its entry:
  (use-package f90-ts-toc
    :config
    (add-to-list \\='f90-ts-toc-backend-features
                 \\='(my-mode . my-toc-backend)))
`add-to-list' puts the entry first, so it takes precedence over the ones which
are there.  Use it to serve a mode by another backend as well, like another
Fortran mode by the Fortran backend, or to replace a backend by your own.

Both forms shown above have to run after this file was loaded, otherwise the
option is not bound yet, or the default list would not be set.  Putting the
statements in the :config section of the `use-package' statements ensures
execution right after the package has been loaded.

This variables contains all backends, there are no other default backends.
If this list does not contain a mode, then toc is not available for files of
the this mode."
  :type '(alist :key-type (symbol :tag "Major mode")
                :value-type (symbol :tag "Feature"))
  :group 'f90-ts-toc)


(defvar f90-ts-toc--backend-failed nil
  "Features of `f90-ts-toc-backend-features' which could not be loaded.
They are not tried again, as the lookup runs for each buffer the toc looks at.")


(defun f90-ts-toc--lang-check-stamps (lang)
  "Signal an error if the stamp slots of LANG do not belong together.
The tree-sitter stamp is the root node, which `equal' does not recognize as the
same node again, so it needs `f90-ts-toc-treesit-stamp-equal' and the other way
round, which fails on any other stamp.  `f90-ts-toc-treesit-lang-slots' gives
the pair, a hand-written backend must give both slots."
  (let ((stamp (f90-ts-toc-lang-tree-stamp lang))
        (same  (f90-ts-toc-lang-tree-stamp-equal lang))
        (name  (f90-ts-toc-lang-name lang)))
    (when (and (eq stamp 'treesit-buffer-root-node)
               (not (eq same 'f90-ts-toc-treesit-stamp-equal)))
      (error "Toc backend %s: stamp treesit-buffer-root-node needs \
tree-stamp-equal f90-ts-toc-treesit-stamp-equal" name))
    (when (and (eq same 'f90-ts-toc-treesit-stamp-equal)
               (not (eq stamp 'treesit-buffer-root-node)))
      (error "Toc backend %s: tree-stamp-equal f90-ts-toc-treesit-stamp-equal \
needs stamp treesit-buffer-root-node" name))))


(defun f90-ts-toc-register-lang (lang)
  "Register the backend LANG, replacing the one with the same name.
Signal an error if its stamp slots do not belong together, see
`f90-ts-toc--lang-check-stamps'."
  (f90-ts-toc--lang-check-stamps lang)
  (setq f90-ts-toc--langs
        (cons lang (cl-remove (f90-ts-toc-lang-name lang)
                              f90-ts-toc--langs
                              :key #'f90-ts-toc-lang-name)))
  lang)


(defvar-local f90-ts-toc--buffer-lang nil
  "The backend of the source buffer shown in the toc buffer, or nil.
This is only set in the toc buffer, see `f90-ts-toc--buffer-update-nodes'.")


(defun f90-ts-toc--lang-find (mode)
  "Return the registered backend which serves major mode MODE, or nil."
  (cl-find-if (lambda (lang)
                (apply #'provided-mode-derived-p
                       mode (f90-ts-toc-lang-modes lang)))
              f90-ts-toc--langs))


(defun f90-ts-toc--lang-load (mode)
  "Load the backend feature `f90-ts-toc-backend-features' gives for MODE.
Return non-nil if a feature was loaded now.  Nothing is done if there is no
entry for MODE, or if its feature is loaded already or failed to load before.
A failure is reported as a warning and not signalled, as this runs from
timers."
  (when-let* ((entry (cl-find-if
                      (lambda (e)
                        (provided-mode-derived-p mode (car e)))
                      f90-ts-toc-backend-features))
              (feature (cdr entry))
              ((not (featurep feature)))
              ((not (memq feature f90-ts-toc--backend-failed))))
    (condition-case err
        (require feature)
      (error
       (push feature f90-ts-toc--backend-failed)
       (display-warning
        'f90-ts-toc
        (format "Cannot load toc backend `%s' for %s: %s"
                feature mode (error-message-string err)))
       nil))))


(defun f90-ts-toc--lang-for-buffer (buffer)
  "Return the backend which serves the major mode of BUFFER, or nil.
If no registered backend does, try to load the one which
`f90-ts-toc-backend-features' gives for the mode, and look again."
  (when (buffer-live-p buffer)
    (let ((mode (buffer-local-value 'major-mode buffer)))
      (or (f90-ts-toc--lang-find mode)
          (and (f90-ts-toc--lang-load mode)
               (f90-ts-toc--lang-find mode))))))


(defun f90-ts-toc--lang (&optional buffer)
  "Return the backend for BUFFER, or nil if there is none.
Without BUFFER use the backend of the toc buffer's source buffer if the current
buffer is the toc buffer, otherwise the one of the current buffer."
  (if buffer
      (f90-ts-toc--lang-for-buffer buffer)
    (or f90-ts-toc--buffer-lang
        (f90-ts-toc--lang-for-buffer (current-buffer)))))


(defun f90-ts-toc--lang-supported-p (&optional buffer)
  "Return non-nil if BUFFER, default the current buffer, has a backend."
  (and (f90-ts-toc--lang-for-buffer (or buffer (current-buffer))) t))


(defun f90-ts-toc--lang-mode-hooks ()
  "Return the mode hooks of all modes served by the registered backends."
  (delete-dups
   (cl-loop
    for lang in f90-ts-toc--langs
    append (mapcar (lambda (mode)
                     (intern (format "%s-hook" mode)))
                   (f90-ts-toc-lang-modes lang)))))


(defun f90-ts-toc--lang-require ()
  "Return the current backend, or signal a `user-error' if there is none."
  (or (f90-ts-toc--lang)
      (user-error "No toc backend for major mode %s, see \
`f90-ts-toc-backend-features'" major-mode)))


;;;-----------------------------------------------------------------------------
;; Tree

(cl-defstruct f90-ts-toc-entry
  "An entry of the sparse toc tree, see `f90-ts-toc--tree-build'.
All positions are integers of the widened source buffer.
KEY is the key of the kind, see `f90-ts-toc-lang'.
NAME is the name of the entry, or nil for an anonymous one or a separator.
POS is the start of the name, or of the structure if there is no name.
TRIMMED is the trimmed span (BEG . END) of the structure, from its first to
its last non-blank character.  It is what the mark, narrow and comment
operations use.  What belongs to the structure itself is part of it, for
example the decorators of a Python function.  The toc derives the line based
span, which the registers and the indicators use, from it: it starts at the
beginning of the line of BEG and ends at the end of the line of END.  For the
non-struct kinds, see `f90-ts-toc--non-struct-kind-p', the line based span is
the trimmed span itself.
EXPANDED is the expanded span (BEG . END) of a structure, or nil.  It contains
TRIMMED and adds what goes with the structure without being part of it, most
often the doc comments before it.  The narrow and association operations and
the command which marks the expanded node use it instead of TRIMMED, if there
is one.  The backend decides which structures have one.  Only structures have
an expanded span, not the non-struct kinds.  If an expanded span is not set,
then the trimmed or line-based span is used.
LABEL is the text of a separator as shown in the toc buffer, and HELP its
tooltip, nil for LABEL.  Both are nil for the entries of all other kinds,
whose text is made of their kind and name.  See `f90-ts-toc-separator-entry'."
  key name pos trimmed expanded label help)


;;;-----------------------------------------------------------------------------
;; Separators

;; A separator divides the children of an entry in sections, for example the
;; declarations and the procedures of a structure at a keyword between them.
;; It is an entry of its own, which sits in the tree among the siblings it
;; separates, in source order.  Like the entries of a single statement it has
;; no body, no doc comments and is no structure, but it has a span. So for
;; example registers show on its line, see `f90-ts-toc--separator-props'.

(defconst f90-ts-toc--separator-kind "separator"
  "The kind of the separator entries, see `f90-ts-toc-separator-entry'.
It is no key of the kind table of a backend, its properties are built in, see
`f90-ts-toc--separator-props'.")


(defconst f90-ts-toc--separator-props
  '(:face f90-ts-toc-separator-face :struct-p nil)
  "The properties of the kind `f90-ts-toc--separator-kind', see `f90-ts-toc-lang'.
A separator is not a structure: it cannot be narrowed to, it does not enclose
references, and it is associated with a position on its own line only.  Its
span is the trimmed span of its node, as for any non-struct kind.")


(defun f90-ts-toc--separator-kind-p (kind)
  "Return non-nil if KIND is the kind of the separators."
  (equal kind f90-ts-toc--separator-kind))


(defun f90-ts-toc-separator-entry (pos label &optional help trimmed)
  "Return the `f90-ts-toc-entry' of a separator.
POS is the position of the separator in the source buffer.  LABEL is the text
shown in the toc buffer, HELP its tooltip, default LABEL.  TRIMMED is the
trimmed span of the separator, which is also its line based span, as for any
non-struct kind.  Without it the separator shows no registers."
  (make-f90-ts-toc-entry :key f90-ts-toc--separator-kind
                         :pos pos
                         :label label
                         :help help
                         :trimmed trimmed))


(defun f90-ts-toc--lang-tree-fn (lang)
  "Return the tree function of LANG, or signal a `user-error' if it has none."
  (or (f90-ts-toc-lang-tree-fn lang)
      (user-error "Toc backend %s has no tree function"
                  (f90-ts-toc-lang-name lang))))


(defun f90-ts-toc--lang-stamp (lang)
  "Return the current stamp of the tree of the current buffer for LANG.
Call the slot `tree-stamp', default `buffer-chars-modified-tick'."
  (funcall (or (f90-ts-toc-lang-tree-stamp lang)
               #'buffer-chars-modified-tick)))


(defun f90-ts-toc--lang-stamp-equal (lang old new)
  "Return non-nil if the stamps OLD and NEW of LANG belong to the same tree.
Call the slot `tree-stamp-equal', default `equal'."
  (funcall (or (f90-ts-toc-lang-tree-stamp-equal lang)
               #'equal)
           old new))


;;;-----------------------------------------------------------------------------
;; Kinds

(defun f90-ts-toc--lang-kinds (lang)
  "Return the kind table of LANG.
The kinds slot can either contain the table (for example defined as a
defconst), or a function providing such a table."
  (let ((kinds (f90-ts-toc-lang-kinds lang)))
    (if (functionp kinds)
        (funcall kinds)
      kinds)))


(defun f90-ts-toc--kind-props (kind)
  "Return the property list of KIND, or nil if it has none.
This is the entry of KIND in the kind table of the current backend, and for the
separator kind the built in `f90-ts-toc--separator-props'."
  (cond
   ((null kind) nil)
   ((f90-ts-toc--separator-kind-p kind) f90-ts-toc--separator-props)
   (t (when-let* ((lang (f90-ts-toc--lang)))
        (cdr (assoc kind (f90-ts-toc--lang-kinds lang)))))))


(defun f90-ts-toc--kind-prop (kind prop)
  "Return property PROP of KIND, see `f90-ts-toc--kind-props'."
  (plist-get (f90-ts-toc--kind-props kind) prop))


(defun f90-ts-toc--entry-face (key)
  "Return the face of the entries of kind KEY.
Default is `f90-ts-toc-variable-face'."
  (or (f90-ts-toc--kind-prop key :face)
      'f90-ts-toc-variable-face))


;;;-----------------------------------------------------------------------------
;; Groups
;;
;; Folding works on the children of an entry: an entry is expanded or
;; collapsed, see `f90-ts-toc--expanded-p'.  To fold some of the children of an
;; entry on their own, for example the variables of a structure without its
;; procedures, they are gathered below an entry of a group kind.  A kind with a
;; :group property, see `f90-ts-toc-lang', names the group kind of its entries.

(defun f90-ts-toc--group-kind-p (kind)
  "Return non-nil if KIND is a group kind, see `f90-ts-toc-lang'."
  (and (f90-ts-toc--kind-prop kind :group-p) t))


(defun f90-ts-toc--kind-group (kind)
  "Return the group kind of the entries of KIND, or nil."
  (f90-ts-toc--kind-prop kind :group))


(defun f90-ts-toc--non-struct-kind-p (kind)
  "Return non-nil if entries of KIND are made from a single statement.
One statement may yield several entries which share one span, for example
\(with different languages):
  integer :: a, b, c       (variable_declaration: entries a, b and c)
  module procedure f, g    (procedure_statement: entries f and g)
  int a, b, c;             (declaration: entries a, b and c)
  import f, g              (import statement: entries f and g)
Such entries have no body and no doc comments, and cannot be narrowed to.  They
are only associated with point on their own line.  A separator is such a kind
too, see `f90-ts-toc--separator-props'."
  (when-let* ((props (f90-ts-toc--kind-props kind)))
    (and (plist-member props :struct-p)
         (not (plist-get props :struct-p)))))


;;;-----------------------------------------------------------------------------
;;; Backend functions

(defmacro f90-ts-toc--lang-call (slot default &rest args)
  "Call function slot SLOT of the current backend with ARGS.
If there is no backend or SLOT is nil, return DEFAULT."
  (declare (indent 2))
  `(let* ((lang (f90-ts-toc--lang))
          (fn   (and lang (,(intern (format "f90-ts-toc-lang-%s" slot)) lang))))
     (if fn
         (funcall fn ,@args)
       ,default)))


(defun f90-ts-toc--referenceable-p (kind name)
  "Return non-nil if an entry of KIND with NAME can have references.
A separator is never referenceable."
  (and (not (f90-ts-toc--separator-kind-p kind))
       (f90-ts-toc--lang-call referenceable-p
           (and name
                (not (string-empty-p name)))
         kind name)))


(defun f90-ts-toc--ref-skip-p (file line)
  "Return non-nil if the reference at the 1-based LINE of FILE is to be skipped.
This is the `ref-skip-p' of the current backend, see `f90-ts-toc-lang'.  If
there is none, no reference is skipped."
  (and (f90-ts-toc--lang-call ref-skip-p nil file line)
       t))


(defun f90-ts-toc--call-with-ref-session (thunk)
  "Call THUNK without arguments, in a reference session of the current backend.
See the `with-ref-session' slot of `f90-ts-toc-lang'.  The backend is looked up
in the current buffer, which has to be the source buffer."
  (f90-ts-toc--lang-call with-ref-session (funcall thunk) thunk))


(defun f90-ts-toc--identifier-range (marker)
  "Return the range (BEG . END) of the identifier at MARKER, or nil.
MARKER is the marker of an entry in the source buffer, which points to the start
of its name.  The restriction of the source buffer is ignored.
The extent of the identifier is given by the `identifier-chars' of the backend
if it has any, otherwise by the syntax table of the source buffer, using word
and symbol constituents."
  (when (and (markerp marker)
             (marker-buffer marker))
    (with-current-buffer (marker-buffer marker)
      (let ((chars (and-let* ((lang (f90-ts-toc--lang)))
                     (f90-ts-toc-lang-identifier-chars lang))))
        (save-excursion
          (save-restriction
            (widen)
            (goto-char marker)
            (let ((beg (point)))
              (if chars
                  (skip-chars-forward chars)
                (skip-syntax-forward "w_"))
              (and (> (point) beg)
                   (cons beg (point))))))))))


(defun f90-ts-toc--mark-region (beg end)
  "Mark the region BEG to END in the current (source) buffer."
  (f90-ts-toc--lang-call mark-region
      (user-error "Marking is not supported for %s" major-mode)
    beg end))


(defun f90-ts-toc--comment-region (beg end prefix)
  "Comment or uncomment BEG to END in the current (source) buffer.
Use the default prefix of the language if PREFIX is nil."
  (f90-ts-toc--lang-call comment-region
      (user-error "Commenting is not supported for %s" major-mode)
    beg end prefix))


(defun f90-ts-toc--comment-prefixes ()
  "Return the list of comment prefixes to choose from."
  (f90-ts-toc--lang-call comment-prefixes nil))


(provide 'f90-ts-toc-lang)

;;; f90-ts-toc-lang.el ends here
