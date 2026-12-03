;;; f90-ts-toc-fortran.el --- Fortran backend of the f90-ts toc panel -*- lexical-binding: t; -*-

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

;; The Fortran backend of the toc panel provides query specifications,
;; kind table (structure and non-structures), node tests used by the
;; tree builder and the reference filter, and the region operations of
;; `f90-ts-mode'.  It is registered at load time, see `f90-ts-toc-lang'
;; for the interface.
;;
;; This is the only file of the toc panel which uses the grammar and the
;; Fortran mode functions.
;;
;; Part of the f90-ts toc panel, see `f90-ts-toc.el'.

;;; Code:

(require 'cl-lib)
(require 'treesit)

(require 'f90-ts-auxiliary)
(require 'f90-ts-mark-region)
(require 'f90-ts-comment-region)


;;;-----------------------------------------------------------------------------
;; f90-ts-toc functions

(declare-function f90-ts-toc-register-lang "treesit-toc-lang"
                  (lang))
(declare-function make-f90-ts-toc-lang "treesit-toc-lang"
                  (&rest args))

;;;-----------------------------------------------------------------------------
;;; Queries and kinds


(defconst f90-ts-toc--fortran-extra-queries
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


(defvar f90-ts-toc--fortran-queries-cache nil
  "List (NAV EXTRA QUERIES), see `f90-ts-toc--fortran-queries'.")


(defun f90-ts-toc--fortran-queries ()
  "Return `f90-ts--nav-queries' followed by the extra toc queries.
The list is computed once and shared, so it must not be modified.  It is
computed again if one of the two constants was redefined, for example by
evaluating it again.  This keeps the result `eq' as long as nothing changed."
  (let ((cache f90-ts-toc--fortran-queries-cache))
    (if (and cache
             (eq (nth 0 cache) f90-ts--nav-queries)
             (eq (nth 1 cache) f90-ts-toc--fortran-extra-queries))
        (nth 2 cache)
      (let ((queries (append f90-ts--nav-queries
                             f90-ts-toc--fortran-extra-queries)))
        (setq f90-ts-toc--fortran-queries-cache
              (list f90-ts--nav-queries
                    f90-ts-toc--fortran-extra-queries
                    queries))
        queries))))


(defconst f90-ts-toc--fortran-kinds
  '(("program"                 :face f90-ts-toc-module-face    :short "prog" :symbol #x26c3) ; ⛃
    ("module"                  :face f90-ts-toc-module-face    :short "mod"  :symbol #x26c1) ; ⛁
    ("submodule"               :face f90-ts-toc-module-face    :short "smod" :symbol #x26c0) ; ⛀
    ("subroutine"              :face f90-ts-toc-procedure-face :short "sub"  :symbol #x2735) ; ✵
    ("function"                :face f90-ts-toc-procedure-face :short "fun"  :symbol #x03bb) ; λ
    ("module_procedure"        :face f90-ts-toc-procedure-face :short "proc" :symbol #x2699) ; ⚙
    ("derived_type_definition" :face f90-ts-toc-type-face      :short "type" :symbol #x25eb) ; ◫
    ("interface"               :face f90-ts-toc-procedure-face :short "ifc"  :symbol #x21c4  ; ⇄
     :anonymous t
     :switch sublists)
    ("procedure_statement"     :face f90-ts-toc-procedure-face :short "proc" :symbol #x21a3  ; ↣
     :struct-p nil
     :switch sublists)
    ("variable_declaration"    :face f90-ts-toc-variable-face  :short "var"  :symbol #x03b1  ; α
     :struct-p nil
     :switch sublists))
  "Kind table of the Fortran backend, see `f90-ts-toc-lang'.
Interface blocks without a generic name are listed too (abstract interfaces).
Variables, interface blocks and their procedure statements are shown below
the entries for which the local switch `sublists' is on.")


;;;-----------------------------------------------------------------------------
;;; Tree-sitter node tests


(defun f90-ts-toc--fortran-separator-pos (struct-node struct-p)
  "Return the position of the `contain-s' statement of STRUCT-NODE, or nil.
The statement is either a child of STRUCT-NODE or a child of a wrapper node
which is a child of STRUCT-NODE (like the list of internal procedures).
Children for which STRUCT-P is non-nil are not searched, so that a nested
procedure or type does not contribute its own `contains'."
  (cl-flet ((contains-p (n)
              (f90-ts-toc--node-type-p n "contains_statement")))
    (cl-loop
     for child in (treesit-node-children struct-node)
     for found = (cond
                  ((contains-p child)
                   child)
                  ((funcall struct-p child)
                   nil)
                  (t
                   (cl-find-if #'contains-p (treesit-node-children child))))
     when found
     return (treesit-node-start found))))


(defconst f90-ts-toc--fortran-unnamed-interface-name "interface"
  "Display name of an interface block without generic spec and not abstract.
Such a block holds interface bodies, e.g. for external procedures.")


(defun f90-ts-toc--fortran-anonymous-name (struct-node)
  "Return a name for STRUCT-NODE, which has no captured name.
This is \"abstract\" for an abstract interface, and otherwise
`f90-ts-toc--fortran-unnamed-interface-name'."
  (let ((statement (treesit-node-child struct-node 0)))
    (if (and statement
             (cl-some
              (lambda (child)
                (f90-ts-toc--node-type-p child "abstract_specifier"))
              (treesit-node-children statement)))
        "abstract"
      f90-ts-toc--fortran-unnamed-interface-name)))


(defun f90-ts-toc--fortran-comment-p (node)
  "Return non-nil if NODE is a comment."
  (f90-ts-toc--node-type-p node "comment"))


(defun f90-ts-toc--fortran-ref-skip-p (node)
  "Return non-nil if a reference inside NODE is no real reference.
That is the case in a use statement, and in an end statement like
`end subroutine s' or `end type t', which repeat the name of the declaration."
  (or (f90-ts-toc--node-type-p node "use_statement")
      (string-match-p "\\`end_.*_statement\\'" (treesit-node-type node))))


(defun f90-ts-toc--fortran-referenceable-p (kind name)
  "Return non-nil if an entry of KIND with NAME can have references.
Unnamed (abstract or external) interfaces are not referenceable, since their
marker does not sit on an identifier."
  (and name
       (not (string-empty-p name))
       (not (and (equal kind "interface")
                 (member name
                         (list "abstract"
                               f90-ts-toc--fortran-unnamed-interface-name))))))


;;;-----------------------------------------------------------------------------
;;; Region operations


(defun f90-ts-toc--fortran-mark-region (beg end)
  "Mark the region BEG to END as `f90-ts-mark-region' does."
  (f90-ts--mark-region beg end f90-ts-mark-region-order))


(defun f90-ts-toc--fortran-comment-region (beg end prefix)
  "Comment or uncomment the region BEG to END.
With PREFIX use `f90-ts-comment-region-with-prefix', otherwise
`f90-ts-comment-region-default'."
  (if prefix
      (f90-ts-comment-region-with-prefix beg end prefix)
    (f90-ts-comment-region-default beg end)))


(defun f90-ts-toc--fortran-comment-prefixes ()
  "Return the candidates of `f90-ts-comment-region-custom'.
These are `f90-ts-extra-comment-prefixes' and `f90-ts-comment-region-prefix'."
  (append f90-ts-extra-comment-prefixes
          (list f90-ts-comment-region-prefix)))


;;;-----------------------------------------------------------------------------
;;; Registration


(f90-ts-toc-register-lang
 (make-f90-ts-toc-lang
  :name             'fortran
  :modes            '(f90-ts-mode)
  :language         'fortran
  :queries          #'f90-ts-toc--fortran-queries
  :kinds            f90-ts-toc--fortran-kinds
  :separator-name   "contains"
  ;; no :identifier-chars required,
  ;; `f90-ts-mode-syntax-table' provides proper identifier boundaries
  :separator-pos    #'f90-ts-toc--fortran-separator-pos
  :anonymous-name   #'f90-ts-toc--fortran-anonymous-name
  :comment-p        #'f90-ts-toc--fortran-comment-p
  :ref-skip-p       #'f90-ts-toc--fortran-ref-skip-p
  :referenceable-p  #'f90-ts-toc--fortran-referenceable-p
  :mark-region      #'f90-ts-toc--fortran-mark-region
  :comment-region   #'f90-ts-toc--fortran-comment-region
  :comment-prefixes #'f90-ts-toc--fortran-comment-prefixes))

(provide 'f90-ts-toc-fortran)

;;; f90-ts-toc-fortran.el ends here
