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
;; `f90-ts-toc-register-lang'.  The Fortran backend is in `f90-ts-toc-fortran'.
;;
;; The panel code (core, render, references, indicators, operations) never
;; names a grammar, a node type or a mode of the language.  It uses the
;; functions of this file, which find the backend of the current context and
;; call its slots.  The context is the source buffer associated with the toc,
;; or the current buffer if that is a source buffer.
;;
;; Part of the f90-ts toc panel, see `f90-ts-toc.el'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)


;;;-----------------------------------------------------------------------------
;;; Backend struct and registry


(cl-defstruct f90-ts-toc-lang
  "Description of the language of the source buffers of the toc panel.
NAME is a symbol which identifies the backend, MODES the list of major modes
it serves (derived modes are served too), LANGUAGE the tree-sitter language.

QUERIES are the query specifications, a list of elements (KEY . PLIST).  KEY is
the string which names the kind.  PLIST has the :query (tree-sitter query
string with the struct captured by the outer pattern and the name captured as
:capture), the :label of the kind, and optionally :leaf and :parent.  :parent
is a list of node types, if present an entry is only made if the parent of its
struct node is of one of these types.
QUERIES is a list or a function without arguments which returns a list.  The
list must satisfy `eq' as long as the specifications did not change.

KINDS is an alist mapping a kind (the key of a query specification) to a plist
with the properties
  :face      face of the entry, default `f90-ts-toc-variable-face'.
  :short     short label, used if `f90-ts-toc-label-style' is `short'.
  :symbol    character (or string) shown instead of the label if
             `f90-ts-toc-label-style' is `symbol'.  It is followed by one
             space, so the label always has two characters, whatever width
             the font gives to the symbol.
  :struct-p  nil for kinds of entries made from a single statement, which
             may yield several entries sharing one span, for example a
             declaration of several names.  Such entries have no body, no
             separator and no doc comments, and are only associated with a
             position on their own line.  Default t.
  :anonymous non-nil if the structure is listed even if no name was captured.
  :switch    symbol naming a local switch, for example `sublists'.  Entries
             of the kind are only shown below an entry for which the switch
             is on, see `f90-ts-toc--kind-hidden-p'.  All switches are off
             when the panel is created.

SEPARATOR-NAME is the name of the separator shown in tooltips, for example
\"contains\", default \"separator\".

IDENTIFIER-CHARS is the argument of `skip-chars-forward' which matches the
characters of an identifier.  If nil, which is the default, the identifier is
what the syntax table of the source buffer treats as a symbol, the same as
`forward-symbol' and the `symbol' thing of `thing-at-point'.  Only set it for
a language whose syntax table does not classify the identifier characters as
word or symbol constituents.

The function slots are:
  SEPARATOR-POS (STRUCT-NODE STRUCT-P): position of the keyword which
    separates the declarations of STRUCT-NODE from its procedures, or nil.
  STRUCT-P is a predicate: it is non-nil for the nodes
    which are structures themselves, whose own separator must be ignored.
  ANONYMOUS-NAME (STRUCT-NODE): name for a structure without captured name, or
    nil.
  COMMENT-P (NODE): non-nil if NODE is a comment.
  REF-SKIP-P (NODE): non-nil if a reference inside NODE is no real reference.
    It is called for the leaf node of a reference and its ancestors.
  REFERENCEABLE-P (KIND NAME): non-nil if an entry can have references.
  MARK-REGION (BEG END): mark the region.
  COMMENT-REGION (BEG END PREFIX): comment or uncomment the region, with the
    default prefix if PREFIX is nil.
  COMMENT-PREFIXES (): list of the comment prefixes to choose from.
Missing function slots disable the feature, or use a neutral default.

CACHE is used by the panel for data derived from QUERIES."
  name modes language queries kinds separator-name identifier-chars
  separator-pos anonymous-name comment-p ref-skip-p referenceable-p
  mark-region comment-region comment-prefixes
  cache)


(defvar f90-ts-toc--langs nil
  "List of the registered `f90-ts-toc-lang' backends.")


(defun f90-ts-toc-register-lang (lang)
  "Register the backend LANG, replacing the one with the same name."
  (setq f90-ts-toc--langs
        (cons lang (cl-remove (f90-ts-toc-lang-name lang)
                              f90-ts-toc--langs
                              :key #'f90-ts-toc-lang-name)))
  lang)


(defvar-local f90-ts-toc--buffer-lang nil
  "The backend of the source buffer shown in the toc buffer, or nil.
This is only set in the toc buffer, see `f90-ts-toc--buffer-update-nodes'.")


(defun f90-ts-toc--lang-for-buffer (buffer)
  "Return the backend which serves the major mode of BUFFER, or nil."
  (when (buffer-live-p buffer)
    (let ((mode (buffer-local-value 'major-mode buffer)))
      (cl-find-if (lambda (lang)
                    (apply #'provided-mode-derived-p
                           mode (f90-ts-toc-lang-modes lang)))
                  f90-ts-toc--langs))))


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
      (user-error "No toc backend for major mode %s" major-mode)))


(defun f90-ts-toc--lang-queries (lang)
  "Return the query specifications of LANG."
  (let ((queries (f90-ts-toc-lang-queries lang)))
    (if (functionp queries)
        (funcall queries)
      queries)))


;;;-----------------------------------------------------------------------------
;;; Kinds

(defun f90-ts-toc--kind-prop (kind prop)
  "Return property PROP of KIND in the kind table of the current backend."
  (when-let* ((kind)
              (lang (f90-ts-toc--lang)))
    (plist-get (cdr (assoc kind (f90-ts-toc-lang-kinds lang)))
               prop)))


(defun f90-ts-toc--entry-face (key)
  "Return the face of the entries of kind KEY.
Default is `f90-ts-toc-variable-face'."
  (or (f90-ts-toc--kind-prop key :face)
      'f90-ts-toc-variable-face))


;;; Local switches
;;
;; A kind with a :switch property, see `f90-ts-toc-lang', is shown only below
;; an entry whose switch is on.  The switches are stored per entry, in the
;; source buffer like the reference expansion state, so that they survive the
;; rebuild of the panel.  The table maps the path of an entry, the list of
;; (KIND . NAME) from the root to the entry, to the list of its switches which
;; are on.  Missing means all off.  Overloads with the same kind and name
;; share their switches.

(defvar f90-ts-toc--buffer-source)

(defvar-local f90-ts-toc--switches nil
  "Hash table stored in the source buffer holding the local switches.
It maps the path of an entry to the list of its switches which are on.  It is
created lazily by `f90-ts-toc--switch-set'.")


(defun f90-ts-toc--switches-table ()
  "Return the switches table stored in the source buffer, or nil."
  (and (buffer-live-p f90-ts-toc--buffer-source)
       (buffer-local-value 'f90-ts-toc--switches f90-ts-toc--buffer-source)))


(defun f90-ts-toc--switch-owner-path (switch path)
  "Return the path of the entry which holds SWITCH for the entries below PATH.
PATH is the path of a parent, or of an entry itself.  The owner is the
innermost entry of PATH, PATH included, whose kind is not itself controlled by
SWITCH.  Blocks inside the owner, like interface blocks which are controlled
by the same switch as their contents, therefore share the switch of the entry
which contains them.  The result is nil if there is no such entry."
  (let ((rest (reverse path)))
    (while (and rest
                (eq (f90-ts-toc--kind-prop (car (car rest)) :switch) switch))
      (pop rest))
    (nreverse rest)))


(defun f90-ts-toc--switch-on-p (switch owner-path)
  "Return non-nil if SWITCH is on for the entry OWNER-PATH."
  (when-let* ((table (f90-ts-toc--switches-table)))
    (and (memq switch (gethash owner-path table)) t)))


(defun f90-ts-toc--switch-set (switch owner-path on)
  "Turn SWITCH of the entry OWNER-PATH on if ON is non-nil, otherwise off.
Must be called with the toc buffer as current buffer."
  (with-current-buffer f90-ts-toc--buffer-source
    (unless f90-ts-toc--switches
      (setq f90-ts-toc--switches (make-hash-table :test 'equal)))
    (let ((rest (remq switch (gethash owner-path f90-ts-toc--switches))))
      (if (or on rest)
          (puthash owner-path (if on (cons switch rest) rest)
                   f90-ts-toc--switches)
        (remhash owner-path f90-ts-toc--switches)))))


(defun f90-ts-toc--kind-hidden-p (kind parent-path)
  "Return non-nil if an entry of KIND below PARENT-PATH is hidden.
PARENT-PATH is the path of the parent, nil at the top level.  An entry is
hidden if its kind has a :switch and that switch is off for the entry which
holds it, see `f90-ts-toc--switch-owner-path'."
  (when-let* ((switch (f90-ts-toc--kind-prop kind :switch)))
    (not (f90-ts-toc--switch-on-p
          switch (f90-ts-toc--switch-owner-path switch parent-path)))))


(defun f90-ts-toc--non-struct-kind-p (kind)
  "Return non-nil if entries of KIND are made from a single statement.
One statement may yield several entries which share one span, for example
in fortran
  integer :: a, b, c       (variable_declaration: entries a, b and c)
  module procedure f, g    (procedure_statement: entries f and g)
Such entries have no body, no separator and no doc comments, and cannot be
narrowed to.  They are only associated with point on their own line."
  (when-let* ((kind)
              (lang (f90-ts-toc--lang))
              (props (cdr (assoc kind (f90-ts-toc-lang-kinds lang)))))
    (and (plist-member props :struct-p)
         (not (plist-get props :struct-p)))))


(defun f90-ts-toc--anonymous-kind-p (kind)
  "Return non-nil if the structure of KIND is listed without a name."
  (and (f90-ts-toc--kind-prop kind :anonymous) t))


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


(defun f90-ts-toc--separator-pos (struct-node struct-p)
  "Return the position of the separator keyword of STRUCT-NODE, or nil.
STRUCT-P is a predicate for nodes which are structures, see
`f90-ts-toc-lang'."
  (f90-ts-toc--lang-call separator-pos nil struct-node struct-p))


(defun f90-ts-toc--anonymous-name (struct-node)
  "Return a name for STRUCT-NODE, which has no captured name, or nil."
  (f90-ts-toc--lang-call anonymous-name nil struct-node))


(defun f90-ts-toc--separator-name ()
  "Return the name of the separator of the current backend, for tooltips."
  (or (and-let* ((lang (f90-ts-toc--lang)))
        (f90-ts-toc-lang-separator-name lang))
      "separator"))


(defun f90-ts-toc--comment-node-p (node)
  "Return non-nil if NODE is a comment."
  (and node
       (f90-ts-toc--lang-call comment-p nil node)))


(defun f90-ts-toc--referenceable-p (kind name)
  "Return non-nil if an entry of KIND with NAME can have references.
A separator is never referenceable."
  (and (not (equal kind "separator"))
       (f90-ts-toc--lang-call referenceable-p
           (and name
                (not (string-empty-p name)))
         kind name)))


(defun f90-ts-toc--ref-skip-predicate ()
  "Return the predicate deciding which references to skip.
See `f90-ts-toc-lang'.  It takes a node, and is called for the leaf node
of a reference and its ancestors.  The backend is looked up now, not when
the predicate is called, as that may happen in another buffer, for example
a scratch buffer."
  (or (and-let* ((lang (f90-ts-toc--lang)))
        (f90-ts-toc-lang-ref-skip-p lang))
      #'ignore))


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
