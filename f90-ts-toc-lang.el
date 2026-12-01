;;; f90-ts-toc-lang.el --- Language specific parts (Fortran) of the f90-ts toc panel -*- lexical-binding: t; -*-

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

;; Everything which is specific to the language of the source buffers (currently
;; Fortran): entry kinds, faces, hidden and anonymous kinds, node tests used by
;; the tree builder and the reference filter.
;;
;; Part of the f90-ts toc panel, see `f90-ts-toc.el'.

;;; Code:

(require 'cl-lib)
(require 'treesit)

(require 'f90-ts-auxiliary)

(require 'f90-ts-toc-custom)
(require 'f90-ts-toc-auxiliary)

;; Back references to files later in the load order.  These are only used
;; at run time, after everything is loaded.
(declare-function f90-ts-toc--ref-statement-p "f90-ts-toc-references")


;;;-----------------------------------------------------------------------------
;;; Entry kinds and faces


(defconst f90-ts-toc--faces
  '(("program"                  :face f90-ts-toc-module-face)
    ("module"                   :face f90-ts-toc-module-face)
    ("submodule"                :face f90-ts-toc-module-face)
    ("subroutine"               :face f90-ts-toc-procedure-face)
    ("function"                 :face f90-ts-toc-procedure-face)
    ("module_procedure"         :face f90-ts-toc-procedure-face)
    ("derived_type_definition"  :face f90-ts-toc-type-face)
    ("interface"                :face f90-ts-toc-procedure-face)
    ("procedure_statement"      :face f90-ts-toc-procedure-face)
    ("variable_declaration"     :face f90-ts-toc-variable-face))
  "Face lookup by type key.
This complements `f90-ts-toc--queries'.")


(defconst f90-ts-toc--extra-queries
  '(("procedure_statement"
     :label   "procedure"
     :capture name_iface_proc
     :parent  ("interface")
     :query   "(procedure_statement (procedure_kind) declarator: (method_name) @name_iface_proc)"
     :leaf    t))
  "Query specifications for the toc buffer in addition to `f90-ts--nav-queries'.
Format as in `f90-ts--nav-queries'.  The additional property :parent is a
list of node types.  If present, an entry is only created if the parent of its
struct node is of one of these types.  For example, `procedure_statement' also
occurs for type-bound procedures, which are not listed.")


(defconst f90-ts-toc--anonymous-kinds '("interface")
  "Kinds whose structure is listed even if no name was captured.
This applies to interface blocks without a generic name.")


(defun f90-ts-toc--entry-face (key)
  "Return the face for KEY stored in `f90-ts-toc--faces'.
If no :face property is present, return `f90-ts-toc-variable-face' as default."
  (or (plist-get (alist-get key f90-ts-toc--faces nil nil #'string=) :face)
      'f90-ts-toc-variable-face))


(defun f90-ts-toc--kind-hidden-p (kind)
  "Return non-nil if entries of KIND are hidden by the display options."
  (and kind
       (or (and (not f90-ts-toc-show-variables)
                (string= kind "variable_declaration"))
           (and (not f90-ts-toc-show-interface-blocks)
                (member kind '("interface" "procedure_statement"))))))


(defconst f90-ts-toc--non-struct-kinds
  '("variable_declaration" "procedure_statement")
  "Kinds of entries made from a single statement, not from a block structure.
One statement may yield several entries which share one span, for example
  integer :: a, b, c       (variable_declaration: entries a, b and c)
  module procedure f, g    (procedure_statement: entries f and g)
Such entries have no body, no `contains' and no doc comments, and cannot be
narrowed to.  They are only associated with point on their own line.")


(defun f90-ts-toc--non-struct-kind-p (kind)
  "Return non-nil if KIND is in `f90-ts-toc--non-struct-kinds'."
  (and kind
       (cl-member kind f90-ts-toc--non-struct-kinds :test #'string=)
       t))


;;;-----------------------------------------------------------------------------
;;; Tree-sitter node tests


(defun f90-ts-toc--contains-pos (struct-node groups)
  "Return the position of the keyword separating procedures in STRUCT-NODE.
This is the start of the \"contains\" statement of STRUCT-NODE, or nil.
The statement is either a child of STRUCT-NODE or a child of a wrapper node
which is a child of STRUCT-NODE (like the list of internal procedures).
Children which are struct nodes in GROUPS themselves, see
`f90-ts-toc--tree-entity-groups', are not searched, so that a nested procedure
or type does not contribute its own `contains'."
  (cl-flet ((contains-p (n)
              (f90-ts--node-type-p n "contains_statement")))
    (cl-loop
     for child in (treesit-node-children struct-node)
     for found = (cond
                  ((contains-p child)
                   child)
                  ((gethash child groups)
                   nil)
                  (t
                   (cl-find-if #'contains-p (treesit-node-children child))))
     when found
     return (treesit-node-start found))))


(defun f90-ts-toc--anonymous-name (struct-node)
  "Return a name for STRUCT-NODE, which has no captured name, or nil.
Currently, this is \"abstract\" for an abstract interface."
  (let ((statement (treesit-node-child struct-node 0)))
    (and statement
         (cl-some
          (lambda (child)
            (f90-ts--node-type-p child "abstract_specifier"))
          (treesit-node-children statement))
         "abstract")))


(defun f90-ts-toc--identifier-range (marker)
  "Return the range (BEG . END) of the identifier at MARKER, or nil.
MARKER is the marker of an entry in the source buffer, which points to the start
of its name.  The restriction of the source buffer is ignored."
  (when (and (markerp marker) (marker-buffer marker))
    (with-current-buffer (marker-buffer marker)
      (save-excursion
        (save-restriction
          (widen)
          (goto-char marker)
          (let ((beg (point)))
            (skip-chars-forward "[:alnum:]_")
            (and (> (point) beg)
                 (cons beg (point)))))))))


;;;-----------------------------------------------------------------------------
;;; Reference filtering


(defun f90-ts-toc--referenceable-p (kind name)
  "Return non-nil if an entry of KIND with NAME can have references.
The `contains' separator and unnamed (abstract) interfaces are not
referenceable, since their marker does not sit on an identifier."
  (and name
       (not (string-empty-p name))
       (not (equal kind "contains"))
       (not (and (equal kind "interface")
                 (equal name "abstract")))))


(defun f90-ts-toc--use-statement-p (item)
  "Return non-nil if ITEM refers to a use statement import."
  (f90-ts-toc--ref-statement-p
   item
   (lambda (n) (f90-ts--node-type-p n "use_statement"))))


(defun f90-ts-toc--end-statement-p (item)
  "Return non-nil if ITEM lies in an end statement.
Examples are `end subroutine s' and `end type t', which repeat the name of
the declaration and are no real references."
  (f90-ts-toc--ref-statement-p
   item
   (lambda (n)
     (string-match-p "\\`end_.*_statement\\'" (treesit-node-type n)))))

(provide 'f90-ts-toc-lang)

;;; f90-ts-toc-lang.el ends here
