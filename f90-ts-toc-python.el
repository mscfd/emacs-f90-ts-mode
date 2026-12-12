;;; f90-ts-toc-python.el --- Python backend for the f90-ts toc panel -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Martin Stein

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

;; The Python backend of the toc panel for `python-ts-mode'.  It provides the
;; query specifications, the kind table, the node tests for the reference
;; filter, the doc comments and simple region operations.  See
;; `f90-ts-toc-lang' for the interface of a backend and `f90-ts-toc-treesit'
;; for the tree-sitter helper it is built on.
;;
;; The toc lists
;;   - classes, methods and functions (`async def' as well), at any nesting
;;     level, decorators are part of the entry,
;;   - the variables assigned in the scope of the module and the attributes
;;     assigned in the scope of a class, each gathered in a collapsed group,
;;     including the names of a destructuring or of a chained assignment,
;;   - type aliases (`type X = ...'),
;;   - separators made of comments, see `f90-ts-toc-python-separators'.
;; The comments right above a class, method or function are its doc comments,
;; see `f90-ts-toc-include-doc-comments'.
;;
;; This file belongs to the toc package, but only uses its public interface and
;; requires no file of `f90-ts-mode': it requires the backend interface
;; `f90-ts-toc-lang' and the helpers `f90-ts-toc-treesit', and installs itself
;; with `f90-ts-toc-python-install' when it is loaded.  The toc loads it on
;; demand, when a `python-ts-mode' buffer first needs it.  The entry which
;; tells it is in the default of `f90-ts-toc-backend-features', where it can be
;; removed.  See the section "Defining a backend" in `f90-ts-toc.el' for the
;; general scheme.

;;; Code:

(require 'cl-lib)
(require 'treesit)


;; the toc package: the backend interface and the helpers it is built on
(require 'f90-ts-toc-custom)
(require 'f90-ts-toc-lang)
(require 'f90-ts-toc-treesit)


(defgroup f90-ts-toc-python nil
  "Python backend of the toc panel."
  :prefix "f90-ts-toc-python-"
  :group  'f90-ts-toc)


;;;-----------------------------------------------------------------------------
;; Scopes
;;
;; What a name or a definition is depends on the scope it is in: the nearest
;; enclosing `function_definition', `class_definition' or the `module'.  The
;; parent of a statement is no good for this, as it is a `block' for all of
;; them, and a statement nested in an `if', `try', `for', `with' or `match' of
;; a module, a class or a function has a `block' of that statement as its
;; parent, not the body.  So the scope is found by walking up the tree.
;;
;; The scope decides the kind:
;;   - a function is a method if the scope is a class, else a function,
;;   - an assignment is a variable if the scope is the module, an attribute if
;;     the scope is a class, and local, which is not listed, in a function.

(defun f90-ts-toc--python-scope (node)
  "Return the type of the scope of NODE, a string, or nil.
That is the type of the nearest ancestor of NODE which is a
`function_definition', a `class_definition' or a `module'.  NODE itself does not
count."
  (let ((cur (treesit-node-parent node)))
    (while (and cur
                (not (member (treesit-node-type cur)
                             '("function_definition" "class_definition"
                               "module"))))
      (setq cur (treesit-node-parent cur)))
    (and cur (treesit-node-type cur))))


(defun f90-ts-toc--python-class-scope-p (node)
  "Return non-nil if NODE is in the scope of a class, not of a function in it.
That includes statements in the `if' or `try' blocks of a class body."
  (equal (f90-ts-toc--python-scope node) "class_definition"))


(defun f90-ts-toc--python-module-scope-p (node)
  "Return non-nil if NODE is in the scope of the module.
That includes statements in the `if' or `try' blocks of the module."
  (equal (f90-ts-toc--python-scope node) "module"))


(defun f90-ts-toc--python-outside-class-p (node)
  "Return non-nil if NODE is not in the scope of a class."
  (not (f90-ts-toc--python-class-scope-p node)))


;;;-----------------------------------------------------------------------------
;; Queries and kinds

;; A decorated class or function is the node `decorated_definition', which
;; holds the decorators and the definition.  It is the structure of the entry,
;; so the span and the doc comments start at the first decorator.  The definition
;; node inside of it is no entry of its own, which :parent excludes: the
;; parent of an entry is a `module' or a `block', never a
;; `decorated_definition'.  :parent and :when belong to the key, so the first
;; specification of a key gives them, and the second one repeats nothing.
;;
;; A method is a function in the scope of a class, which neither the query nor
;; :parent can tell, see the section "Scopes".  So the same decorated function
;; is matched by the specifications of "method" and "function", and :when
;; lets exactly one of them through.
;;
;; The names bound by an assignment are found through the targets of the
;; assignment.  A query cannot recurse, so the queries are made by the
;; functions below, which unfold the nesting of the targets to a fixed depth.

(defconst f90-ts-toc--python-pattern-depth 1
  "Depth of the destructuring patterns which are searched for names.
Zero finds the names in `a, *b = ...' and `(a, b) = ...', one finds the names in
`a, (b, c) = ...' as well, and so on.  Each level multiplies the size of the
query of the assignments.  Deeper patterns are rare, their names are missing.")


(defconst f90-ts-toc--python-chain-length 3
  "Number of targets of a chained assignment which are searched for names.
Three finds the names `a', `b' and `c' of `a = b = c = 0'.  The statement is
one entry per name, the further targets are missing.")


(defun f90-ts-toc--python-names-query (capture depth)
  "Return query alternatives which capture the names bound by a pattern.
The alternatives are for the children of a `pattern_list', `tuple_pattern' or
`list_pattern': a name `a' and a starred name `*a', both captured as CAPTURE.
Attributes and subscripts, as in `a.x, b[0] = ...', bind no name and are not
matched.  With DEPTH above zero the alternatives contain nested tuple and list
patterns of DEPTH - 1."
  (let ((cap (format "@%s" capture)))
    (concat (format "(identifier) %s (list_splat_pattern (identifier) %s)"
                    cap cap)
            (when (> depth 0)
              (let ((inner (f90-ts-toc--python-names-query capture (1- depth))))
                (format " (tuple_pattern [%s]) (list_pattern [%s])"
                        inner inner))))))


(defun f90-ts-toc--python-target-query (capture)
  "Return the query alternatives of the left side of an assignment.
Names are captured as CAPTURE.  The left side is a name, or a `pattern_list',
`tuple_pattern' or `list_pattern' holding names, see
`f90-ts-toc--python-names-query'."
  (let ((names (f90-ts-toc--python-names-query
                capture f90-ts-toc--python-pattern-depth)))
    (format "[(identifier) @%s (pattern_list [%s]) (tuple_pattern [%s]) (list_pattern [%s])]"
            capture names names names)))


(defun f90-ts-toc--python-assignment-query (capture)
  "Return the query of an assignment statement which binds names as CAPTURE.
The structure is the `expression_statement'.  `a: int', `a = 1', `a: int = 1',
`a, b = ...' and the other forms of the left side are found, see
`f90-ts-toc--python-target-query'.  A chained assignment `a = b = 1' is parsed
as an assignment whose right side is the assignment `b = 1', so its further
targets are found by looking down the right side, up to
`f90-ts-toc--python-chain-length' targets."
  (let* ((target (f90-ts-toc--python-target-query capture))
         (level  (format "(assignment left: %s)" target))
         (levels (list level)))
    (dotimes (_ (1- f90-ts-toc--python-chain-length))
      (setq level (format "(assignment right: %s)" level))
      (push level levels))
    (format "(expression_statement [%s])"
            (mapconcat #'identity (nreverse levels) " "))))


(defconst f90-ts-toc--python-queries
  `(("class"
     :capture name_class
     :parent  ("module" "block")
     :query   "(class_definition name: (identifier) @name_class)")
    ("class"
     :capture name_class
     :query   "(decorated_definition
                 definition: (class_definition name: (identifier) @name_class))")
    ("method"
     :capture name_method
     :parent  ("block")
     :when    f90-ts-toc--python-class-scope-p
     :query   "(function_definition name: (identifier) @name_method)")
    ("method"
     :capture name_method
     :query   "(decorated_definition
                 definition: (function_definition name: (identifier) @name_method))")
    ("function"
     :capture name_function
     :parent  ("module" "block")
     :when    f90-ts-toc--python-outside-class-p
     :query   "(function_definition name: (identifier) @name_function)")
    ("function"
     :capture name_function
     :query   "(decorated_definition
                 definition: (function_definition name: (identifier) @name_function))")
    ;; `type X = ...' and `type X[T] = ...'
    ("type_alias"
     :capture name_type_alias
     :query   "(type_alias_statement
                 left: (type [(identifier) @name_type_alias
                              (generic_type . (identifier) @name_type_alias)]))")
    ;; `a = 1', `a: int = 1', `a: int', `a, b = ...', `a = b = 1' and so on.
    ;; Each name yields an entry, like the names of a Fortran declaration.  The
    ;; same statement is a variable on module level and an attribute in a class
    ;; body.  The :parent is a `block' for the statements nested in an `if' or a
    ;; `try', the scope is up to :when.
    ("variable"
     :capture name_variable
     :parent  ("module" "block")
     :when    f90-ts-toc--python-module-scope-p
     :query   ,(f90-ts-toc--python-assignment-query 'name_variable))
    ("attribute"
     :capture name_attribute
     :parent  ("block")
     :when    f90-ts-toc--python-class-scope-p
     :query   ,(f90-ts-toc--python-assignment-query 'name_attribute)))
  "Query specifications of the Python backend.
The format is the one of `f90-ts-toc-treesit-spec'.  Classes and functions are
listed wherever they are defined in a `module' or in a `block', which includes
functions nested in functions or in `if' statements, and classes in classes.
Methods are the functions in the scope of a class, which is the body of the
class or the `if', `try' and `with' blocks in it.  Variables are listed in the
scope of the module, attributes in the scope of a class.  Local variables are
not listed: to list them, use `f90-ts-toc--python-outside-class-p' as the :when
of \"variable\", which lists the variables of the module and of the functions.
The queries of \"variable\" and \"attribute\" are made by
`f90-ts-toc--python-assignment-query'.")


(defconst f90-ts-toc--python-kind-table
  '(("class"           :label "class"      :face f90-ts-toc-type-face      :short "cls" :symbol #x25eb  ; ◫
     )
    ("method"          :label "method"     :face f90-ts-toc-procedure-face :short "mth" :symbol #x1d45a ; 𝑚
     :collapsed t)
    ("function"        :label "function"   :face f90-ts-toc-procedure-face :short "def" :symbol #x1d453 ; 𝑓
     :collapsed t)
    ("type_alias"      :label "type"       :face f90-ts-toc-type-face      :short "typ" :symbol #x03c4  ; τ
     :struct-p nil)
    ("attribute"       :label "attribute"  :face f90-ts-toc-variable-face  :short "att" :symbol #x03b1  ; α
     :struct-p nil
     :group "attribute_group")
    ("attribute_group" :label "attributes" :face f90-ts-toc-variable-face  :symbol #x2261             ; ≡
     :struct-p nil
     :group-p t
     :collapsed t
     :hide-expanded t)
    ("variable"        :label "variable"   :face f90-ts-toc-variable-face  :short "var" :symbol #x03be  ; ξ
     :struct-p nil
     :group "variable_group")
    ("variable_group"  :label "variables"  :face f90-ts-toc-variable-face  :symbol #x2261             ; ≡
     :struct-p nil
     :group-p t
     :collapsed t
     :hide-expanded t))
  "Kind table of the Python backend, see `f90-ts-toc-lang'.
Classes are expanded initially, to show their methods, methods and functions
are collapsed, so nested functions are hidden.  Consecutive module variables
and consecutive attributes are gathered below a collapsed group entry, which
shows as \"variables +N\" or \"attributes +N\".  A type alias is a statement of
its own and is not gathered.")


;;;-----------------------------------------------------------------------------
;; Separators

(defcustom f90-ts-toc-python-separators nil
  "Separators of the toc buffer, made of comments.
A separator divides the entries of its owner in sections and shows a label in
the toc buffer.  Only comments which are the first thing on their line are
considered, and the owner is the nearest entry above, or the module.  A
separator is not a doc comment of the entry below it.  The separators of this
list are tried in order, the first one which accepts a comment wins.

The elements are those of `f90-ts-toc-fortran-separators':
  (comment-single-regexp REGEXP LABEL)
  (comment-block-regexp REGEXPS LABEL)
  (custom-block FUNCTION)
See there for the details.  REGEXP is matched against the text of the comment
including the leading `#'.

Example, a comment `# %% name' (a cell of the Python mode of many editors) shows
as `%% name', and `# --- name ---' as `--- name ---':
  ((comment-single-regexp \"#\\\\s-*%%\\\\s-*\\\\(.*\\\\)\" \"%% \\\\1\")
   (comment-single-regexp \"#\\\\s-*---+\\\\s-*\\\\(.*?\\\\)\\\\s-*-*$\" \"--- \\\\1 ---\"))
The change is used when the toc tree is built again."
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
  :group 'f90-ts-toc-python)


(defvar f90-ts-toc--python-separators-cache nil
  "Cache of `f90-ts-toc--python-separators', a cons (OPTION . SPECS).
OPTION is the value of `f90-ts-toc-python-separators' SPECS were made from.")


(defun f90-ts-toc--python-separators ()
  "Return the separator specifications made from `f90-ts-toc-python-separators'.
The list satisfies `eq' as long as the option was not set, as the engine needs.
Invalid elements of the option are warned about and left out.  This is called
by the engine each time the toc tree is built, see `f90-ts-toc-treesit-spec'."
  (unless (eq (car f90-ts-toc--python-separators-cache)
              f90-ts-toc-python-separators)
    (setq f90-ts-toc--python-separators-cache
          (cons f90-ts-toc-python-separators
                (delq nil
                      (mapcar (lambda (element)
                                (f90-ts-toc-treesit-user-separator-spec
                                 element "comment"))
                              f90-ts-toc-python-separators)))))
  (cdr f90-ts-toc--python-separators-cache))


;;;-----------------------------------------------------------------------------
;; Tree-sitter node tests

(defun f90-ts-toc--python-comment-p (node)
  "Return non-nil if NODE is a comment."
  (string= (treesit-node-type node) "comment"))


(defun f90-ts-toc--python-ref-skip-p (node)
  "Return non-nil if a reference inside NODE is no real reference.
That is the case in a comment, in the text of a string (a docstring, say), and
in an import statement, which repeats the name like a Fortran `use' statement.
The engine looks at the first token of the line, so a line which starts inside
an f-string with its opening quote is not skipped, as the quote is no text of
the string, and the string may be code.  The exception is a string which is a
statement on its own, like a docstring: its lines are text, the first and the
last one included."
  (let ((type (treesit-node-type node)))
    (and (or (member type '("comment" "string_content"
                            "import_statement" "import_from_statement"
                            "future_import_statement"))
             (and (equal type "string")
                  (equal (treesit-node-type (treesit-node-parent node))
                         "expression_statement")))
         t)))


;;;-----------------------------------------------------------------------------
;; Doc comments
;;
;; The expanded span of a structure starts at its doc comments, see the
;; `expand-fn' of `f90-ts-toc-treesit-spec'.  The comments of a Python entry are
;; found as for Fortran, by `f90-ts-toc-treesit-doc-start': the previous
;; sibling of the structure, if it is a comment, is a doc comment, even if an
;; empty line is in between, and so are the comments before it, as long as no
;; empty line separates them.  A comment which is the first thing in a body is
;; no sibling of the structure but of the body, as the indent comes after it,
;; so the search leaves a body which starts where its first statement does.
;; The docstring is part of the structure.

(defun f90-ts-toc--python-expand (node _key trimmed separator-p)
  "Return the expanded span of the structure NODE with the doc comments.
This is the `expand-fn' of `f90-ts-toc-treesit-spec' for Python, see there for
the arguments.  TRIMMED is the trimmed span of NODE, SEPARATOR-P tells the
separators, which end the doc comments.  The span runs from the start of the
doc comments, see `f90-ts-toc-treesit-doc-start', to the end of TRIMMED.  It
is nil if there are no doc comments, or if `f90-ts-toc-include-doc-comments' is
nil: then the doc comments are not part of the node.  A change of the option
is used when the toc tree is built again."
  (when (bound-and-true-p f90-ts-toc-include-doc-comments)
    (when-let* ((beg (f90-ts-toc-treesit-doc-start
                      node #'f90-ts-toc--python-comment-p separator-p)))
      (cons beg (cdr trimmed)))))


;;;-----------------------------------------------------------------------------
;; Region operations

(defcustom f90-ts-toc-python-comment-prefixes '("# " "## " "#: ")
  "Prefixes to choose from when commenting a toc entry with a custom prefix."
  :type '(repeat string)
  :group 'f90-ts-toc-python)


(defun f90-ts-toc--python-mark-region (beg end)
  "Mark the region BEG to END with point at BEG."
  (goto-char beg)
  (push-mark end nil t))


(defun f90-ts-toc--python-comment-region (beg end prefix)
  "Comment or uncomment the region BEG to END.
With PREFIX use it as comment starter, otherwise `comment-start' of the mode."
  (let ((comment-start (or prefix comment-start)))
    (comment-or-uncomment-region beg end)))


(defun f90-ts-toc--python-comment-prefixes ()
  "Return the candidates for a custom comment prefix."
  f90-ts-toc-python-comment-prefixes)


;;;-----------------------------------------------------------------------------
;; Registration

(defvar f90-ts-toc--python-spec nil
  "The `f90-ts-toc-treesit-spec' of the Python backend.
It is nil until the backend is installed by `f90-ts-toc-python-install'.")


(defun f90-ts-toc-python-install ()
  "Register the Python backend with the toc package.
This is called when this file is loaded, so it only has to be called by hand to
install the backend again, for example after the spec was changed."
  (setq f90-ts-toc--python-spec
        (make-f90-ts-toc-treesit-spec
         :language   'python
         :queries    f90-ts-toc--python-queries
         :separators #'f90-ts-toc--python-separators
         :comment-p  #'f90-ts-toc--python-comment-p
         :ref-skip-p #'f90-ts-toc--python-ref-skip-p
         :expand-fn  #'f90-ts-toc--python-expand))
  (f90-ts-toc-register-lang
   (apply #'make-f90-ts-toc-lang
          :name             'python
          :modes            '(python-ts-mode)
          :kinds            f90-ts-toc--python-kind-table
          ;; no :identifier-chars required, the syntax table of
          ;; `python-ts-mode' gives proper identifier boundaries
          :mark-region      #'f90-ts-toc--python-mark-region
          :comment-region   #'f90-ts-toc--python-comment-region
          :comment-prefixes #'f90-ts-toc--python-comment-prefixes
          ;; tree, stamp and references, all from the spec
          (f90-ts-toc-treesit-lang-slots f90-ts-toc--python-spec))))


;; `f90-ts-toc-lang' is required above, so the backend can be installed right
;; away.
(f90-ts-toc-python-install)

(provide 'f90-ts-toc-python)

;;; f90-ts-toc-python.el ends here
