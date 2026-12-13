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
;; `f90-ts-mode'.  See `f90-ts-toc-lang' for the interface of a backend and
;; `f90-ts-toc-treesit' for the tree-sitter helper it is built on.
;;
;; This file belongs to `f90-ts-mode', not to the toc package, and it is the
;; only file which uses the grammar and the Fortran mode functions.  The toc
;; package is optional: this file can be loaded, and the customization
;; below used, without it.  It does not require any toc file.  The backend is
;; installed by `f90-ts-toc-fortran-install', which runs as soon as
;; `f90-ts-toc-lang' is loaded, and each toc function it needs is declared
;; below with `declare-function'.  See the section "Defining a backend" in
;; `f90-ts-toc.el' for the general scheme.

;;; Code:

(require 'cl-lib)
(require 'treesit)
(require 'wid-edit)

(require 'f90-ts-auxiliary)
(require 'f90-ts-mark-region)
(require 'f90-ts-comment-region)


;;;-----------------------------------------------------------------------------
;; Toc functions used to install the backend
;;
;; The toc package is optional, so nothing of it is required at load time, see
;; `f90-ts-toc-fortran-install' at the end of this file.

;; the backend interface
(declare-function f90-ts-toc-register-lang "f90-ts-toc-lang"
                  (lang))
(declare-function make-f90-ts-toc-lang "f90-ts-toc-lang"
                  (&rest args))

;; the optional tree-sitter helper
(declare-function make-f90-ts-toc-treesit-spec "f90-ts-toc-treesit"
                  (&rest args))
(declare-function f90-ts-toc-treesit-lang-slots "f90-ts-toc-treesit"
                  (spec))
(declare-function f90-ts-toc-treesit-user-separator-spec "f90-ts-toc-treesit"
                  (element comment-type))
(declare-function f90-ts-toc-treesit--comment-starts-line-p "f90-ts-toc-treesit"
                  (node))

;; defined by the toc, which is optional, see `f90-ts-toc--fortran-expand'
(defvar f90-ts-toc-include-doc-comments)


;;;-----------------------------------------------------------------------------
;; Cache handling
;;
;; Caches are used to avoid frequent computations of various items in the
;; backend.  As long as the KEYS in (KEYS . VALUE) pairs all match exactly,
;; the VALUE from the cache is used, otherwise the cache is updated
;; (same as `f90-ts-toc-treesit-cache')

(defun f90-ts-toc-fortran-cache--valid-p (keys cached)
  "Return non-nil if the list CACHED is `eq' to KEYS, element by element.
Lists of different length are not valid, and so is a CACHED which is no proper
list.  The latter happens if a variable still holds data of another format,
for example after loading a changed file again, as `defvar' does not reset it."
  (and (proper-list-p cached)
       (= (length keys) (length cached))
       (cl-every #'eq keys cached)))


(defmacro f90-ts-toc-fortran-cache (place keys &rest body)
  "Return the value of BODY, kept in PLACE as long as KEYS do not change.
PLACE is a variable representing some cache, or another place for `setf'.
It is evaluated twice, so it must not have side effects.  It holds nil
or (KEYS . VALUE).  KEYS is a list of forms, which are evaluated each time.
If their values are all `eq' to the ones the cache was built with, and in the
same number, the cached VALUE is returned, else BODY is evaluated, its value
is stored with the current keys and returned.  A value of nil is cached as well.

BODY does not see any variable of this macro.  The value is shared, so the
callers must not modify it."
  (declare (indent 2) (debug (form form body)))
  (let ((new-keys (make-symbol "keys"))
        (cell     (make-symbol "cell"))
        (value    (make-symbol "value")))
    `(let* ((,new-keys (list ,@keys))
            (,cell     ,place))
       (if (and (consp ,cell)
                (f90-ts-toc-fortran-cache--valid-p ,new-keys (car ,cell)))
           (cdr ,cell)
         (let ((,value (progn ,@body)))
           (setf ,place (cons ,new-keys ,value))
           ,value)))))


;;;-----------------------------------------------------------------------------
;; Queries and kinds

(defconst f90-ts-toc--fortran-extra-queries
  '(("procedure_statement"
     :label   "procedure"
     :capture name_iface_proc
     :parent  ("interface" "derived_type_procedures")
     :query   "(procedure_statement (procedure_kind)
                 declarator: [(method_name) @name_iface_proc
                              (binding . (binding_name) @name_iface_proc)])"
     :leaf    t)
    ("generic_statement"
     :label   "generic"
     :capture name_tbp_generic
     :query   "(generic_statement declarator: (binding_list . (binding_name) @name_tbp_generic))"
     :leaf    t)
    ("final_statement"
     :label   "final"
     :capture name_tbp_final
     :query   "(final_statement declarator: (method_name) @name_tbp_final)"
     :leaf    t))
  "Query specifications for the toc buffer in addition to `f90-ts--nav-queries'.
Format as in `f90-ts--nav-queries'.  The additional property :parent is a
list of node types.  If present, an entry is only created if the parent of its
struct node is of one of these types.  `procedure_statement' occurs in
interface blocks (`module procedure f, g') and in the `contains' part of a
derived type (type-bound procedures, parent `derived_type_procedures'), which
both are listed.  `generic_statement' and `final_statement' only occur as
type-bound statements.  Like variable declarations, each of the three
statements can declare several names, which yield one entry each.  A type-bound
procedure is either a plain `method_name' or a `binding' `name => impl', in
which case the binding name is listed.")


(defvar f90-ts-toc--fortran-queries-cache nil
  "Cache of `f90-ts-toc--fortran-queries', see `f90-ts-toc-fortran-cache'.")


(defun f90-ts-toc--fortran-queries ()
  "Return `f90-ts--nav-queries' followed by the extra toc queries.
The list is computed once and shared, so it must not be modified.  It is
computed again if one of the two constants was redefined, for example by
evaluating it again.  This keeps the result `eq' as long as nothing changed."
  (f90-ts-toc-fortran-cache f90-ts-toc--fortran-queries-cache
      (f90-ts--nav-queries f90-ts-toc--fortran-extra-queries)
    (append f90-ts--nav-queries
            f90-ts-toc--fortran-extra-queries)))


(defconst f90-ts-toc--fortran-kind-table
  '(("program"                 :face f90-ts-toc-module-face    :short "prog" :symbol #x26c3) ; ⛃
    ("module"                  :face f90-ts-toc-module-face    :short "mod"  :symbol #x26c1) ; ⛁
    ("submodule"               :face f90-ts-toc-module-face    :short "smod" :symbol #x26c0) ; ⛀
    ("subroutine"              :face f90-ts-toc-procedure-face :short "sub"  :symbol #x2735  ; ✵
     :collapsed t)
    ("function"                :face f90-ts-toc-procedure-face :short "fun"  :symbol #x1d453 ; 𝑓 (#x03bb = λ)
     :collapsed t)
    ("module_procedure"        :face f90-ts-toc-procedure-face :short "proc" :symbol #x2699  ; ⚙
     :collapsed t)
    ("derived_type_definition" :face f90-ts-toc-type-face      :short "type" :symbol #x25eb  ; ◫
     :collapsed t)
    ("interface"               :face f90-ts-toc-procedure-face :short "ifc"  :symbol #x21c4  ; ⇄
     :collapsed t)
    ("procedure_statement"     :face f90-ts-toc-procedure-face :short "proc" :symbol #x21a3  ; ↣
     :struct-p nil)
    ("generic_statement"       :face f90-ts-toc-procedure-face :short "gen"  :symbol #x2295  ; ⊕
     :struct-p nil)
    ("final_statement"         :face f90-ts-toc-procedure-face :short "fin"  :symbol #x22a0  ; ⊠
     :struct-p nil)
    ("variable_declaration"    :face f90-ts-toc-variable-face  :short "var"  :symbol #x03be  ; ξ (#x03b1 = α)
     :struct-p nil
     :group "variable_group")
    ("variable_group"          :face f90-ts-toc-variable-face  :symbol #x2261  ; ≡
     :struct-p nil
     :group-p t
     :label "variables"
     :collapsed t
     :hide-expanded t))
  "Kind table of the Fortran backend, see `f90-ts-toc-lang'.
Interface blocks without a generic name are listed too (abstract interfaces).
Consecutive variable declarations are gathered below a group entry.  The
interface blocks, derived types, subroutines, functions, module procedures and
the variable groups are collapsed initially, programs, modules and submodules
are expanded.  A collapsed variable group shows as \"variables +N\".  Expanding
it shows its variables, which, being :hide-expanded, take the place of the group
entry.  The type-bound procedures, generic bindings and finalizers of a derived
type are not grouped and are shown as well.")

;;;-----------------------------------------------------------------------------
;; Customizing the labels of the kinds

;; The :short and :symbol of the kinds are customized with an option of the form
;; ((KIND SHORT SYMBOL) ...), whose `:type' is made by
;; `f90-ts-toc--fortran-labels-type' and which is merged into the kind table by
;; `f90-ts-toc--fortran-labels-merge'.

(defun f90-ts-toc--fortran-symbol-pick (widget &optional _event)
  "Replace the value of the symbol field, the parent of WIDGET.
The character is read with `read-char-by-name', as `insert-char' does, which
completes and searches the Unicode names, or takes a hex code point."
  (let ((field (widget-get widget :parent))
        (char  (read-char-by-name "Symbol (Unicode name or hex code point): ")))
    (when char
      (widget-value-set field char)
      (widget-apply field :notify field)
      (widget-setup))))


(defun f90-ts-toc--fortran-symbol-value-create (widget)
  "Create the field of WIDGET and the button to pick a character by name."
  (widget-field-value-create widget)
  (widget-insert " ")
  (widget-create-child-and-convert
   widget 'push-button
   :tag "Pick"
   :help-echo "Select a character by Unicode name, like `insert-char'"
   :action #'f90-ts-toc--fortran-symbol-pick))


(define-widget 'f90-ts-toc-fortran-symbol 'character
  "A character of the toc buffer.  The button picks it by Unicode name."
  :tag "Symbol"
  :value ?\u2022
  :format "%v\n"
  :value-create #'f90-ts-toc--fortran-symbol-value-create)


(defun f90-ts-toc--fortran-labels-type (kinds)
  "Return the `:type' of an option which lists the labels of KINDS.
KINDS is a list of kind names.  The value of the option is a list with one
element (KIND SHORT SYMBOL) for each kind, in the order of KINDS.  SHORT is a
string and SYMBOL a character, both can be nil, see `f90-ts-toc-lang'."
  `(list
    ,@(mapcar
       (lambda (kind)
         `(group :format "%{%t%}\n%v"
                 :indent 3
                 :tag ,kind
                 (const :format "" ,kind)
                 (choice :tag "Short"
                         (const :tag "None, use full label" nil)
                         (string :tag "Label"))
                 (choice :tag "Symbol"
                         (const :tag "None, use short label" nil)
                         (f90-ts-toc-fortran-symbol))))
       kinds)))


(defun f90-ts-toc--fortran-labels-merge (kinds labels)
  "Return the kind table KINDS with the :short and :symbol of LABELS.
LABELS is an alist with elements (KIND SHORT SYMBOL), see
`f90-ts-toc--fortran-labels-type'.  A kind of KINDS without an element in LABELS
keeps its properties, and an empty SHORT is nil."
  (mapcar
   (lambda (entry)
     (if-let* ((label (assoc (car entry) labels)))
         (let ((short (nth 1 label)))
           (cons (car entry)
                 (append (list :short  (and (stringp short)
                                            (not (string-empty-p short))
                                            short)
                               :symbol (nth 2 label))
                         (cl-loop
                          for (prop value) on (cdr entry) by #'cddr
                          unless (memq prop '(:short :symbol))
                          append (list prop value)))))
       entry))
   kinds))


(defgroup f90-ts-toc-fortran nil
  "Fortran backend of the toc panel."
  :prefix "f90-ts-toc-fortran-"
  :group  'f90-ts-toc)


(defcustom f90-ts-toc-fortran-labels
  (mapcar
   (lambda (kind)
     (list (car kind)
           (plist-get (cdr kind) :short)
           (plist-get (cdr kind) :symbol)))
   f90-ts-toc--fortran-kind-table)
  "Short labels and symbols of the Fortran kinds in the toc buffer.
Alist with an element (KIND SHORT SYMBOL) for each kind.  SHORT is used if
`f90-ts-toc-label-style' is `short', or `symbol' for a kind without symbol.
Use the \"Pick\" button to select it by Unicode name or hex number.  A kind
without SHORT is shown with its full label, and a kind without SYMBOL with
its short label."
  :type (f90-ts-toc--fortran-labels-type
         (mapcar #'car f90-ts-toc--fortran-kind-table))
  :group 'f90-ts-toc-fortran)


(defvar f90-ts-toc--fortran-kinds-cache nil
  "Cache of `f90-ts-toc--fortran-kinds', see `f90-ts-toc-fortran-cache'.
The keys are the value of `f90-ts-toc-fortran-labels' and the list returned by
`f90-ts-toc--fortran-queries'.  The value is the merge of the default
`f90-ts-toc--fortran-kind-table', the :label of the queries and the
customization variable `f90-ts-toc-fortran-labels' to allow overwriting the
default.")


(defun f90-ts-toc--fortran-kinds-add-labels (kinds queries)
  "Return the kind table KINDS with the :label of the query specs QUERIES.
A kind which has a :label already keeps it.  A query without kind in KINDS gets
a kind which has only the :label.  Of several specifications with the same key
the first one is used."
  (let ((result (mapcar
                 (lambda (entry)
                   (let ((label (plist-get (cdr (assoc (car entry) queries))
                                           :label)))
                     (if (or (null label)
                             (plist-member (cdr entry) :label))
                         entry
                       (cons (car entry)
                             (append (cdr entry) (list :label label))))))
                 kinds)))
    (cl-loop
     for (key . plist) in queries
     for label = (plist-get plist :label)
     when (and label
               (not (assoc key result)))
     do (setq result (append result (list (list key :label label)))))
    result))


(defun f90-ts-toc--fortran-kinds ()
  "Return the kind table of the Fortran backend, see `f90-ts-toc-lang'.
This is `f90-ts-toc--fortran-kind-table' with the :label of the queries, see
`f90-ts-toc--fortran-queries', and the :short and :symbol of
`f90-ts-toc-fortran-labels'.
The table is recomputed if defcustom `f90-ts-toc-fortran-labels' is changed, or
if the queries are.  The table must satisfy `eq' as long as neither changed."
  (let ((queries (f90-ts-toc--fortran-queries)))
    (f90-ts-toc-fortran-cache f90-ts-toc--fortran-kinds-cache
        (f90-ts-toc-fortran-labels queries)
      (f90-ts-toc--fortran-labels-merge
       (f90-ts-toc--fortran-kinds-add-labels
        f90-ts-toc--fortran-kind-table queries)
       f90-ts-toc-fortran-labels))))


;;;-----------------------------------------------------------------------------
;; Tree-sitter node tests


(defcustom f90-ts-toc-fortran-contains-label "---contains---"
  "Label of the `contains' separator in the toc buffer, or nil for none.
The `contains' statement divides the declarations of a module, a program, a
procedure or a type from the procedures it holds.  It is shown as a separator
with this label, which is taken literally: it is no template, a backslash is
just a backslash.  With nil the statement is not shown at all.  The change is
used when the toc tree is built again."
  :type '(choice (const :tag "No separator" nil)
                 (string :tag "Label"))
  :safe (lambda (value)
          (or (null value)
              (stringp value)))
  :group 'f90-ts-toc-fortran)


(defun f90-ts-toc--fortran-contains-specs (label)
  "Return the separator specifications of the `contains' statement for LABEL.
See `f90-ts-toc-treesit-spec' and `f90-ts-toc-fortran-contains-label'.  The
list is empty if LABEL is nil.  The nearest entry above the statement holds
it, so a nested procedure or type does not contribute its own."
  (when label
    (list (list :name  "contains"
                :type  "contains_statement"
                :label label
                :help  "contains"))))


(defcustom f90-ts-toc-fortran-separators nil
  "Additional separators of the toc buffer, made of comments.
A separator divides the entries of its owner in sections, like the `contains'
statement, and shows a label in the toc buffer.  Only comments which are the
first thing on their line are considered, and the owner is the nearest entry
above, as for `contains'.  The separators of this list are tried after the
built in ones, in order, and the first one which accepts a comment wins.  A
separator is not a doc comment of the entry below it.

The elements are
  (comment-single-regexp REGEXP LABEL)
      A comment whose text, including the leading `!', matches REGEXP.  LABEL
      is a template for the text shown, in which \\N stands for group N of
      REGEXP, \\& for the whole match and \\\\ for a backslash, as for
      `replace-match'.  Use [[:alnum:]_] in REGEXP for a name to also match `_'.
  (comment-block-regexp REGEXPS LABEL)
      A heading of consecutive comment lines: the first line matches the first
      of REGEXPS, the second line the second one, and so on.  The text for
      LABEL comes from explicitly numbered groups \\(?N:...\\) of REGEXPS, with
      N from 1 to 9.  \\N in LABEL is the text of group N, across all REGEXPS.
      Groups without a number are not used, and if several lines have a
      group N, the last one counts.  \\& is the whole match of the first REGEXP.
  (custom-block FUNCTION)
      A heading of one or several comment lines, found by FUNCTION.  It is
      called for each comment with the node as argument, with point at its
      start and the buffer widened.  It returns nil if no heading starts there.
      Otherwise it returns (LABEL . END), LABEL being the text shown in the toc
      buffer, and END a position in the last line of the heading.  Point may be
      moved, the match data are restored.
The lines of a heading are in the span of its separator, and they are no doc
comments of the entry below.

Example, a comment `!===== name =====' shows `+++ name +++':
  (comment-single-regexp \"!=+ +\\\\([[:alnum:]_]+\\\\) +=*\" \"+++ \\\\1 +++\")

Example, a heading of five lines
  ! ----------
  !
  ! some_name
  !
  ! ----------
shown as `section: some_name':
  (comment-block-regexp
   (\"!\\\\s-*-----+\\\\s-*$\" \"!\\\\s-*$\" \"!\\\\s-*\\\\(?1:[[:alnum:]_]+\\\\)\\\\s-*$\"
    \"!\\\\s-*$\" \"!\\\\s-*-----+\\\\s-*$\")
   \"section: \\\\1\")
The same with a function, which may check anything:
  (defun my-toc-section-heading (node)
    (let ((nodes (cl-loop for i below 5
                          for n = node then (treesit-node-next-sibling n)
                          while n collect n))
          (rule  \"^!\\\\s-*-----+\\\\s-*$\")
          (blank \"^!\\\\s-*$\")
          (name  \"^!\\\\s-*\\\\([[:alnum:]_]+\\\\)\\\\s-*$\"))
      (when (and (= (length nodes) 5)
                 (cl-every (lambda (n)
                             (equal (treesit-node-type n) \"comment\"))
                           nodes))
        (let ((text (mapcar #\\='treesit-node-text nodes)))
          (when (and (string-match-p rule (nth 0 text))
                     (string-match-p blank (nth 1 text))
                     (string-match name (nth 2 text))
                     (string-match-p blank (nth 3 text))
                     (string-match-p rule (nth 4 text)))
            (cons (concat \"section: \"
                          (match-string 1 (nth 2 text)))
                  (treesit-node-end (nth 4 nodes))))))))
The change is used when the toc tree is built again."
  ;; see `f90-ts-toc-treesit-user-separator-spec', where the elements are mapped
  ;; to a separator specification within `f90-ts-toc-treesit-spec'
  :type '(repeat
          (choice
           (list :tag "Comment matching a regexp"
                 (const :format "" comment-single-regexp)
                 (regexp :tag "Regexp")
                 (string :tag "Template (\\N group N, \\& whole match)"))
           (list :tag "Heading of comment lines matching regexps"
                 (const :format "" comment-block-regexp)
                 (repeat :tag "Regexps, one for each line"
                         (regexp :tag "Regexp"))
                 (string :tag "Template (\\N group (?N:...), \\& whole match)"))
           (list :tag "Heading of comment lines found by a function"
                 (const :format "" custom-block)
                 (function :tag "Function"))))
  :group 'f90-ts-toc-fortran)


(defvar f90-ts-toc--fortran-separators-cache nil
  "Cache of `f90-ts-toc--fortran-separators', see `f90-ts-toc-fortran-cache'.")


(defun f90-ts-toc--fortran-separators ()
  "Return the separator specifications of the Fortran backend.
These are the one of the `contains' statement, if any, see
`f90-ts-toc-fortran-contains-label', followed by those made from
`f90-ts-toc-fortran-separators'.  The list is computed again if one of the
options was set, and satisfies `eq' as long as they did not change."
  (f90-ts-toc-fortran-cache f90-ts-toc--fortran-separators-cache
      (f90-ts-toc-fortran-separators f90-ts-toc-fortran-contains-label)
    (append (f90-ts-toc--fortran-contains-specs
             f90-ts-toc-fortran-contains-label)
            (delq nil
                  (mapcar (lambda (element)
                            (f90-ts-toc-treesit-user-separator-spec
                             element "comment"))
                          f90-ts-toc-fortran-separators)))))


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
                (f90-ts--node-type-p child "abstract_specifier"))
              (treesit-node-children statement)))
        "abstract"
      f90-ts-toc--fortran-unnamed-interface-name)))


(defun f90-ts-toc--fortran-comment-p (node)
  "Return non-nil if NODE is a comment."
  (f90-ts--node-type-p node "comment"))


(defun f90-ts-toc--fortran-ref-skip-p (node)
  "Return non-nil if a reference inside NODE is no real reference.
That is the case in a use statement, and in an end statement like
`end subroutine s' or `end type t', which repeat the name of the declaration."
  (or (f90-ts--node-type-p node "use_statement")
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
;; Doc comments
;;
;; The expanded span of a structure starts at its doc comments, see the
;; `expand-fn' of `f90-ts-toc-treesit-spec'.

(defun f90-ts-toc--fortran-prev-sibling (node)
  "Return the previous sibling of NODE, or nil.
If NODE is the first child of a parent which starts at the same position, use
the previous sibling of the parent instead.  Tree-sitter may attach comments
before the first entry of a wrapper node (like a list of declarations) to the
wrapper's parent."
  (cl-loop
   for cur = node then parent
   for parent = (treesit-node-parent cur)
   for prev = (treesit-node-prev-sibling cur)
   when prev
   return prev
   while (and parent
              (= (treesit-node-start parent)
                 (treesit-node-start cur)))))


(defun f90-ts-toc--fortran-comments-adjacent-p (first second)
  "Return non-nil if comment nodes FIRST and SECOND are on adjacent lines.
FIRST is the earlier node.  There must be no empty line in between."
  (save-excursion
    (goto-char (treesit-node-end first))
    (skip-chars-backward " \t\n")
    (forward-line 1)
    (= (point)
       (progn
         (goto-char (treesit-node-start second))
         (line-beginning-position)))))


(defun f90-ts-toc--fortran-doc-start (node &optional separator-p)
  "Return the start of the doc comments before NODE, or nil.
The doc comments are determined by the previous siblings of NODE, see
`f90-ts-toc--fortran-prev-sibling'.  If the previous sibling is a comment, it is
a doc comment, even if there is an empty line between it and NODE.  Further
comments before it are doc comments as well, but only if there is no empty line
between any two of them.  Trailing comments of a statement are not doc comments.
SEPARATOR-P is a function (NODE), or nil.  A comment for which it returns
non-nil is a separator, which ends the doc comments: it is not one itself and
neither are the comments before it.
Return the start of the first (topmost) doc comment.  The restriction of the
buffer is ignored."
  (save-excursion
    (save-restriction
      (widen)
      (cl-loop
       for cur  = (f90-ts-toc--fortran-prev-sibling node)
       then (f90-ts-toc--fortran-prev-sibling cur)
       and last = nil
       then cur
       while (and cur
                  (f90-ts-toc--fortran-comment-p cur)
                  (f90-ts-toc-treesit--comment-starts-line-p cur)
                  (not (and separator-p
                            (funcall separator-p cur)))
                  (or (null last)
                      (f90-ts-toc--fortran-comments-adjacent-p cur last)))
       finally return (when last
                        (treesit-node-start last))))))


(defun f90-ts-toc--fortran-expand (node _key trimmed separator-p)
  "Return the expanded span of the structure NODE with the doc comments.
This is the `expand-fn' of `f90-ts-toc-treesit-spec' for Fortran, see there for
the arguments.  TRIMMED is the trimmed span of NODE, SEPARATOR-P tells the
separators, which end the doc comments.  The span runs from the start of the
doc comments, see `f90-ts-toc--fortran-doc-start', to the end of TRIMMED.  It
is nil if there are no doc comments, or if `f90-ts-toc-include-doc-comments' is
nil: then the doc comments are not part of the node.  A change of the option
is used when the toc tree is built again."
  (when (bound-and-true-p f90-ts-toc-include-doc-comments)
    (when-let* ((beg (f90-ts-toc--fortran-doc-start node separator-p)))
      (cons beg (cdr trimmed)))))


;;;-----------------------------------------------------------------------------
;; Region operations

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
;; Registration

(defvar f90-ts-toc--fortran-spec nil
  "The `f90-ts-toc-treesit-spec' of the Fortran backend.
It is nil until the backend is installed by `f90-ts-toc-fortran-install'.
It holds the query cache of the backend, which tests can reset.")


(defun f90-ts-toc-fortran-install ()
  "Register the Fortran backend with the toc package.
This requires `f90-ts-toc-treesit', the tree-sitter helper of the toc, and
needs `f90-ts-toc-lang' to be loaded already.  It is called when
`f90-ts-toc-lang' is loaded, so it only has to be called by hand to install
the backend again, for example after the spec was changed."
  (require 'f90-ts-toc-treesit)
  (setq f90-ts-toc--fortran-spec
        (make-f90-ts-toc-treesit-spec
         :language       'fortran
         :queries        #'f90-ts-toc--fortran-queries
         ;; interface blocks without a generic name are listed too
         :anonymous      '("interface")
         :separators     #'f90-ts-toc--fortran-separators
         :anonymous-name #'f90-ts-toc--fortran-anonymous-name
         :comment-p      #'f90-ts-toc--fortran-comment-p
         :ref-skip-p     #'f90-ts-toc--fortran-ref-skip-p
         :expand-fn      #'f90-ts-toc--fortran-expand))
  (f90-ts-toc-register-lang
   (apply #'make-f90-ts-toc-lang
          :name             'fortran
          :modes            '(f90-ts-mode)
          :kinds            #'f90-ts-toc--fortran-kinds
          ;; no :identifier-chars required,
          ;; `f90-ts-mode-syntax-table' provides proper identifier boundaries
          :referenceable-p  #'f90-ts-toc--fortran-referenceable-p
          :mark-region      #'f90-ts-toc--fortran-mark-region
          :comment-region   #'f90-ts-toc--fortran-comment-region
          :comment-prefixes #'f90-ts-toc--fortran-comment-prefixes
          ;; tree, stamp and references, all from the spec
          (f90-ts-toc-treesit-lang-slots f90-ts-toc--fortran-spec))))


;; The toc is optional.  Install the backend when it is there, no matter
;; whether it was loaded before this file or is loaded later.
(with-eval-after-load 'f90-ts-toc-lang
  (f90-ts-toc-fortran-install))

(provide 'f90-ts-toc-fortran)

;;; f90-ts-toc-fortran.el ends here
