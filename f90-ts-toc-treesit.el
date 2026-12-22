;;; f90-ts-toc-treesit.el --- Optional tree-sitter helper layer of the f90-ts toc -*- lexical-binding: t; -*-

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

;; An optional helper layer for the backends which build the toc tree from a
;; tree-sitter parse tree.  Nothing in this file is specific to a language.
;; What is, is given by a `f90-ts-toc-treesit-spec': the grammar, the queries
;; and a few hooks which look at nodes.
;;
;; The layer is optional in two ways.  The toc panel never requires this file,
;; only a backend does, and a backend does not need it: any function which
;; returns the toc tree can be the `tree-fn' of a `f90-ts-toc-lang'.  Only
;; this file needs the tree-sitter library of Emacs.  It requires nothing of
;; the toc package but `f90-ts-toc-lang', whose entry struct it fills.  It also
;; holds a few stateless node helpers, like `f90-ts-toc-treesit-doc-start',
;; which a backend can use as well.
;;
;; The engine turns the captures of the queries into `f90-ts-toc-entry'
;; structs, which only hold positions, and nests them by the structure of the
;; parse tree.  The separators, which divide the children of an entry in
;; sections, are selected from the parse tree the same way, by node type and
;; predicates, see the `separators' slot of the spec.
;;
;; A backend hooks the engine into the toc by splicing the result of
;; `f90-ts-toc-treesit-lang-slots' for its spec SPEC into the arguments of
;; `make-f90-ts-toc-lang':
;;
;;   (apply #'make-f90-ts-toc-lang
;;          :name ... :modes ... :kinds ...
;;          (f90-ts-toc-treesit-lang-slots SPEC))
;;
;; This fills five slots, which belong together:
;;
;;   :tree-fn          (f90-ts-toc-treesit-tree-fn SPEC)
;;   :tree-stamp       #'treesit-buffer-root-node
;;   :tree-stamp-equal #'f90-ts-toc-treesit-stamp-equal
;;   :ref-skip-p       (f90-ts-toc-treesit-ref-skip-p SPEC)
;;   :with-ref-session #'f90-ts-toc-treesit-with-ref-session
;;
;; The first three give the tree and tell the toc when it is outdated.  The
;; last two filter the references of an entry: a hit in a comment or a string
;; is no reference, which the hook `ref-skip-p' of the spec decides, and
;; `f90-ts-toc-treesit-with-ref-session' makes sure that a file is parsed at
;; most once while the references are collected.  The remaining slots, like
;; the kinds or the region operations, are not related to the parse tree and
;; are always given by the backend.  See the section "Defining a backend" in
;; `f90-ts-toc.el' for the interface as a whole.
;;
;; Part of the f90-ts toc package, see `f90-ts-toc.el'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'treesit)

(require 'f90-ts-toc-lang)


;;;-----------------------------------------------------------------------------
;; Cache handling
;;
;; Caches are used to avoid frequent computations of various items in the
;; backend.  As long as the KEYS in (KEYS . VALUE) pairs all match exactly,
;; the VALUE from the cache is used, otherwise the cache is updated.

(defun f90-ts-toc-treesit-cache--valid-p (keys cached)
  "Return non-nil if the list CACHED is `eq' to KEYS, element by element.
Lists of different length are not valid, and so is a CACHED which is no proper
list.  The latter happens if a variable still holds data of another format,
for example after loading a changed file again, as `defvar' does not reset it."
  (and (proper-list-p cached)
       (= (length keys) (length cached))
       (cl-every #'eq keys cached)))


(defmacro f90-ts-toc-treesit-cache (place keys &rest body)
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
                (f90-ts-toc-treesit-cache--valid-p ,new-keys (car ,cell)))
           (cdr ,cell)
         (let ((,value (progn ,@body)))
           (setf ,place (cons ,new-keys ,value))
           ,value)))))


;;;-----------------------------------------------------------------------------
;; Specification and query cache

(cl-defstruct f90-ts-toc-treesit-spec
  "Description of the tree-sitter grammar for the toc engine.
LANGUAGE is the tree-sitter language.

QUERIES are the query specifications, a list of elements (KEY . PLIST).  Each
element is one pattern of the grammar which yields entries of one kind.

KEY is a string which names the kind of the entries.  It connects
  - the entries: each entry made by the specification has KEY as its key,
  - the kind table of the backend, which gives face, symbol, label, folding and
    grouping of the entries by KEY, and
  - the properties :parent and :when, which are looked up by KEY.
KEY need not be a node type.  The engine finds the key of a match through the
name capture: the symbol :capture maps to KEY.  The Fortran backend names
the kinds after the structure node, for example \"procedure_statement\", the
Python backend uses names of its own, for example \"method\".  Only for the
ANONYMOUS structures, which have no name capture, the key is the node type.

PLIST has the properties
  :query    tree-sitter query string, with the structure captured by the outer
            pattern and the name captured as :capture.  The engine wraps it
            as ((QUERY) @struct), so the node the query matches is the
            structure of the entry, with its span.
  :capture  symbol of the capture of the name.
  :parent   optional list of node types.  If present, an entry is only made if
            the parent of its structure node is of one of these types.
  :when     optional function with the structure node as argument.  If present,
            an entry is only made if it returns non-nil.  It sees what the
            query cannot, for example the grandparent of the node.
:parent and :when are properties of the key, not of the single specification:
the first specification of a key gives them for all of its specifications.
Other properties (for example :label) are ignored, but a backend may use them.
If several specifications have the same key, the first one wins for the
properties of the key.  QUERIES is a list or a function without arguments which
returns a list.  The list must satisfy `eq' as long as the specifications did
not change.

Example, Fortran.  The statement `final :: f1, f2' in a derived type gives two
entries `f1' and `f2' of the kind \"final_statement\":
  (\"final_statement\"
   :capture name_dt_final
   :query   \"(final_statement declarator: (method_name) @name_dt_final)\")
The kind table has an element (\"final_statement\" :face ... :struct-p nil).

Example, Python.  A method is found in two ways, as a plain definition or as a
definition with decorators.  The structure of the second is the enclosing
`decorated_definition', so its span starts at the first decorator.  Both make
entries of the kind \"method\", and :parent and :when come from the first one:
  (\"method\"
   :capture name_method
   :parent  (\"block\")
   :when    my-class-member-p
   :query   \"(function_definition name: (identifier) @name_method)\")
  (\"method\"
   :capture name_method
   :query   \"(decorated_definition
               definition: (function_definition
                             name: (identifier) @name_method))\")
The kind table has one element (\"method\" :face ... :collapsed t).

ANONYMOUS is the list of the node types, which are also the keys, of the
structures which are listed even if no name was captured.

SEPARATORS are the specifications of the separators, a list of property lists.
A separator is a node of the parse tree which divides the entries held by the
nearest entry above it in sections, like a keyword between the declarations
and the procedures of a structure, or a comment which is a heading.  The
properties are
  :name       string which names the specification.
  :type       node type, or list of node types, of the separator nodes.
              Without :type the expected type of nodes is \"comment\".
  :query      instead of :type a query with the node captured as @sep.
  :regexp     regexp which, if given, the text of the node must match.
  :predicate  function with the node as argument, which must return non-nil.
              It is called before :regexp is tried.
  :label      text shown in the toc buffer. It is a string or a function
              (mapping the matched node to a string).
              When :regexp is given, a string is used as a template. The \\N is
              group N of the match, \\& refers to the whole match and \\\\ a
              backslash, as for `replace-match'.
              Default is group 1 of :regexp if there is one, else the text.
  :help       the tooltip, default the label.
  :in         list of the keys of the entries which may hold the separator, and
              :root for no entry.  Default is any entry which is a structure.
  :own-line   non-nil: the node must be the first thing on its line.
  :block      function for a separator which spans several comments, like a
              heading of several lines.  It is called for each comment which
              starts its line and which :predicate and :regexp accept (without
              :type or :query the nodes are comments).  The argument is the
              comment node, the buffer is widened and point is at the start of
              the node.  The function returns nil if no block starts here.
              Otherwise it returns (LABEL . END), where LABEL is the text shown
              in the toc buffer, and the block ends at the end of the line of
              the buffer position END.  The comments of the block belong to the
              separator.  Their lines are in its span, they are no separators
              on their own and no doc comments of the entry below.  A block
              which contains another separator is not used.
              It replaces :label.  Point may be moved by the function.
              The further comments of the block are the nodes, which the same
              specification captures, if `comment-p' accepts them and they
              start their line.
The specifications are tried in order, the first one which accepts a node wins.
SEPARATORS is a list or a function without arguments which returns a list.  The
list must satisfy `eq' as long as the specifications did not change.

The hooks, which are given raw nodes, are
  ANONYMOUS-NAME (STRUCT-NODE): name of a structure without captured name, or
    nil.
  COMMENT-P (NODE): non-nil if NODE is a comment.
  REF-SKIP-P (NODE): non-nil if a reference inside NODE is no real reference.
    It is called for the leaf node of a reference and its ancestors.
    For example, this is used to skip fortran end statements and references
    within fortran use statements.
  EXPAND-FN (NODE KEY TRIMMED SEPARATOR-P): the expanded span of a structure,
    see `f90-ts-toc-entry', or nil.  NODE is the structure node, KEY the key of
    its kind and TRIMMED its trimmed span (BEG . END).  The function returns a
    span (BEG . END), which is made to contain TRIMMED, so it can only add to
    the structure.  What belongs to the structure itself, like the decorators of
    a Python function, is not added here but part of the node the query
    captures.  What goes with it, most often the doc comments, is up to the
    backend.  SEPARATOR-P is a function (NODE) which returns non-nil if NODE is
    a separator node or part of a block of separator comments, so that the
    backend can end the doc comments there.  The buffer is widened while the
    function runs.  The function may look at a user option, as long as the tree
    is built again when the option changes.
For a missing hook a default is used (no name, no comment, no reference is
skipped, and no structure has an expanded span).

CACHE is used by the engine for data derived from QUERIES, SEPARATOR-CACHE for
the compiled queries of SEPARATORS.  Both slots are managed by
`f90-ts-toc-treesit-cache' and hold nil or (KEYS . VALUE), not the value
alone."
  language queries anonymous separators
  anonymous-name comment-p ref-skip-p expand-fn
  cache separator-cache)


(cl-defstruct f90-ts-toc-treesit-cache
  "Data derived from the query specifications of a `f90-ts-toc-treesit-spec'.
It is kept as the VALUE of (KEYS . VALUE) in the `cache' slot of the spec by
`f90-ts-toc-treesit-cache', which drops it as soon as the spec returns another
list, for example after a constant was redefined by evaluating it again.
PLISTS is a hash table mapping a key to its plist (the first specification of a
key wins), CAPTURE-KEYS an alist mapping capture symbols to keys.  COMPILED is
the compiled tree query, built on first use by `f90-ts-toc-treesit--query'."
  plists capture-keys compiled)


(defun f90-ts-toc-treesit--queries (spec)
  "Return the query specifications of SPEC."
  (let ((queries (f90-ts-toc-treesit-spec-queries spec)))
    (if (functionp queries)
        (funcall queries)
      queries)))


(defun f90-ts-toc-treesit--cache-build (all)
  "Build a `f90-ts-toc-treesit-cache' from the query specifications ALL."
  (let ((plists (make-hash-table :test 'equal)))
    ;; the first specification of a key wins, as with `alist-get'
    (cl-loop
     for (key . plist) in all
     unless (gethash key plists)
     do (puthash key plist plists))
    (make-f90-ts-toc-treesit-cache
     :plists       plists
     :capture-keys (cl-loop
                    for (key . plist) in all
                    collect (cons (plist-get plist :capture) key)))))


(defun f90-ts-toc-treesit--cache (spec)
  "Return the `f90-ts-toc-treesit-cache' of SPEC, rebuild it if it is stale."
  (let ((all (f90-ts-toc-treesit--queries spec)))
    (f90-ts-toc-treesit-cache (f90-ts-toc-treesit-spec-cache spec) (all)
      (f90-ts-toc-treesit--cache-build all))))


(defun f90-ts-toc-treesit--plist (spec key)
  "Return the plist of the query specification of SPEC for KEY, or nil."
  (gethash key
           (f90-ts-toc-treesit-cache-plists (f90-ts-toc-treesit--cache spec))))


(defun f90-ts-toc-treesit--capture-keys (spec)
  "Return an alist mapping capture symbols to keys for all queries of SPEC.
The alist is computed once and shared, so it must not be modified."
  (f90-ts-toc-treesit-cache-capture-keys (f90-ts-toc-treesit--cache spec)))


(defun f90-ts-toc-treesit--query (spec)
  "Return the compiled query of SPEC, compile it if necessary.
The compiled query is kept in the `f90-ts-toc-treesit-cache', so it is compiled
again when the query specifications were redefined."
  (let ((cache (f90-ts-toc-treesit--cache spec)))
    (or (f90-ts-toc-treesit-cache-compiled cache)
        (setf (f90-ts-toc-treesit-cache-compiled cache)
              (treesit-query-compile
               (f90-ts-toc-treesit-spec-language spec)
               (mapconcat
                (lambda (entry)
                  (let ((query (plist-get (cdr entry) :query)))
                    ;; wrap each original query with @struct on the outer form
                    ;; Example (node-type stands for the type of a structure):
                    ;;   (node-type (...) @name_capture)
                    ;; becomes:
                    ;;   ((node-type (...) @name_capture) @struct)
                    (concat "(" query " @struct)")))
                (f90-ts-toc-treesit--queries spec)
                "\n"))))))


;;;-----------------------------------------------------------------------------
;; Nodes and positions

(defun f90-ts-toc-treesit--node-type-p (node type)
  "Compare type of NODE with TYPE.
If TYPE is nil, return true and ignore NODE.
If NODE is nil and TYPE is non-nil, return nil.
If TYPE is a string, return true if NODE is non-nil and is of type TYPE.
If TYPE is a list of strings, return true if NODE is non-nil and its
type is among the elements of TYPE."
  (or (null type)
      (and node
           (let ((type-n (treesit-node-type node)))
             (if (stringp type)
                 (string= type-n type)
               (member type-n type))))))


(defun f90-ts-toc-treesit--node-type-match-p (node type-rx)
  "Match type of NODE with TYPE-RX.
If TYPE_RX is nil, return non-nil and ignore NODE.
If NODE is nil and TYPE_RX is non-nil, return nil.
If TYPE-RX and NODE are both non-nil return non-nil if the type of NODE
is matched by TYPE-RX."
  (or (null type-rx)
      (and node
           (let ((type-n (treesit-node-type node)))
             (string-match-p type-rx type-n)))))


(defun f90-ts-toc-treesit--node-span-trimmed (node)
  "Return the trimmed span of NODE as cons cell (BEG . END).
The trimmed span starts at the first non-blank character and ends at the last
non-blank character of NODE."
  (save-excursion
    (cons (progn
            (goto-char (treesit-node-start node))
            (skip-chars-forward " \t\n\r\f")
            (point))
          (progn
            (goto-char (treesit-node-end node))
            (skip-chars-backward " \t\n\r\f")
            (point)))))


(defun f90-ts-toc-treesit--comment-p (spec node)
  "Return non-nil if NODE is a comment, according to the hook of SPEC."
  (and node
       (when-let* ((fn (f90-ts-toc-treesit-spec-comment-p spec)))
         (funcall fn node))))


;;;-----------------------------------------------------------------------------
;; Node helpers
;;
;; Small stateless helpers on tree-sitter nodes.  They know nothing of the toc,
;; of a spec or of a language: what depends on the language, like the question
;; what a comment node is, is passed as a function.  They are public, as the
;; backends use them too, `f90-ts-toc-treesit-doc-start' in particular.

(defun f90-ts-toc-treesit-comment-starts-line-p (node)
  "Return non-nil if comment NODE is the first thing on its line.
This excludes trailing comments of a statement."
  (let ((pos (treesit-node-start node)))
    (save-excursion
      (goto-char pos)
      (beginning-of-line)
      (skip-chars-forward " \t")
      (= pos (point)))))


(defun f90-ts-toc-treesit-prev-sibling (node)
  "Return the previous sibling of NODE, or nil.
If NODE is the first child of a parent which starts at the same position, use
the previous sibling of the parent instead, and so on upwards.  The parser may
attach the comments before the first entry of a wrapper node to the wrapper's
parent.  For example in Fortran the wrapper is a list of declarations, in
Python the `block' of a class or function body."
  (cl-loop
   for cur = node then parent
   for parent = (treesit-node-parent cur)
   for prev = (treesit-node-prev-sibling cur)
   when prev
   return prev
   while (and parent
              (= (treesit-node-start parent)
                 (treesit-node-start cur)))))


(defun f90-ts-toc-treesit-comments-adjacent-p (first second)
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


(defun f90-ts-toc-treesit-doc-start (node comment-p &optional separator-p)
  "Return the start of the doc comments before NODE, or nil.
The doc comments are determined by the previous siblings of NODE, see
`f90-ts-toc-treesit-prev-sibling'.  If the previous sibling is a comment,
it is a doc comment, even if there is an empty line between it and NODE.
Further comments before it are doc comments as well, but only if there is no
empty line between any two of them.  Trailing comments of a statement are not
doc comments.
COMMENT-P is a function (NODE) which tells the comment nodes of the language.
SEPARATOR-P is a function (NODE), or nil.  A comment for which it returns
non-nil is a separator, which ends the doc comments: it is not one itself and
neither are the comments before it.
Return the start of the first (topmost) doc comment.  The restriction of the
buffer is ignored."
  (save-excursion
    (save-restriction
      (widen)
      (cl-loop
       for cur  = (f90-ts-toc-treesit-prev-sibling node)
       then (f90-ts-toc-treesit-prev-sibling cur)
       and last = nil
       then cur
       while (and cur
                  (funcall comment-p cur)
                  (f90-ts-toc-treesit-comment-starts-line-p cur)
                  (not (and separator-p
                            (funcall separator-p cur)))
                  (or (null last)
                      (f90-ts-toc-treesit-comments-adjacent-p cur last)))
       finally return (when last
                        (treesit-node-start last))))))


;;;-----------------------------------------------------------------------------
;; Entries

(defun f90-ts-toc-treesit--node-hash-fn (node)
  "Hash function for NODE using its start position."
  (treesit-node-start node))


(define-hash-table-test 'f90-ts-toc-treesit--node-hash-test
  #'treesit-node-eq
  #'f90-ts-toc-treesit--node-hash-fn)


(defun f90-ts-toc-treesit--combine-captures (captures)
  "Pair consecutive (struct name struct name ...) in CAPTURES.
Return a list of triples (name-type struct-node name-node) where name-type
is capture symbol of name and nodes are captured node of struct and name.

In general the captures have exactly one name for a struct.  But in some cases,
it might be possible that there is zero, one or more name captures in the list.
Return a triple for each (struct name_i) pair with name_i being one of the name
nodes after struct.  For a struct without name, return the triple
\(nil struct-node nil), see the `anonymous' slot of `f90-ts-toc-treesit-spec'."
  (cl-loop
   for (cap . rest) on captures
   when (eq (car cap) 'struct)
   append (let ((names (seq-take-while
                        (lambda (c)
                          (not (eq (car c) 'struct)))
                        rest)))
            (if names
                (cl-loop
                 for (sym . node) in names
                 collect (list sym (cdr cap) node))
              (list (list nil (cdr cap) nil))))))


(defun f90-ts-toc-treesit--entity-key (spec cap-sym struct-node capture-keys)
  "Return the query key for an entity of SPEC, or nil if it should not be listed.
CAP-SYM is the capture symbol of the name, or nil if the struct has no name.
STRUCT-NODE is the struct node.  CAPTURE-KEYS maps capture symbols to keys.
A struct without name is only listed if its node type is in the `anonymous' slot
of SPEC.  The :parent property of the query is taken into account.  If present,
the parent of STRUCT-NODE must be of one of these types.  Same with :when.  If
present, it must return non-nil for STRUCT-NODE.  A capture symbol without key
is an error, as the queries and CAPTURE-KEYS are built from the same
specifications."
  (let* ((type   (treesit-node-type struct-node))
         (key    (if cap-sym
                     (or (alist-get cap-sym capture-keys)
                         (error "No toc key for capture symbol %s, struct %s"
                                cap-sym struct-node))
                   (and (member type (f90-ts-toc-treesit-spec-anonymous spec))
                        type)))
         (plist  (and key
                      (f90-ts-toc-treesit--plist spec key)))
         (parent (plist-get plist :parent))
         (when-p (plist-get plist :when)))
    (and key
         (or (null parent)
             (f90-ts-toc-treesit--node-type-p
              (treesit-node-parent struct-node) parent))
         (or (null when-p)
             (funcall when-p struct-node))
         key)))


(defun f90-ts-toc-treesit--anonymous-name (spec struct-node)
  "Return the name of STRUCT-NODE, which has no captured name, or nil.
This is the hook of SPEC."
  (when-let* ((fn (f90-ts-toc-treesit-spec-anonymous-name spec)))
    (funcall fn struct-node)))


(defun f90-ts-toc-treesit--entity-groups (spec root)
  "Group the toc entities for SPEC under ROOT per struct node.
Return a hash table mapping each struct node to its specs, a list
of (KEY NAME POS) without duplicates, in reverse capture order.  The grouping
is done first, as a separator needs to know the entry which holds it.
ROOT must be the root node of the widened buffer, see
`f90-ts-toc-treesit--node-table'."
  (let ((capture-keys (f90-ts-toc-treesit--capture-keys spec))
        (groups (make-hash-table :test 'f90-ts-toc-treesit--node-hash-test)))
    (cl-loop
     for (cap-sym struct-node name-node)
     in (f90-ts-toc-treesit--combine-captures
         (treesit-query-capture root (f90-ts-toc-treesit--query spec)))
     for key = (f90-ts-toc-treesit--entity-key
                spec cap-sym struct-node capture-keys)
     when key
     do (cl-pushnew (list key
                          (if name-node
                              (treesit-node-text name-node t)
                            (f90-ts-toc-treesit--anonymous-name
                             spec struct-node))
                          (treesit-node-start (or name-node struct-node)))
                    (gethash struct-node groups)
                    :test #'equal)
     finally return groups)))


(defun f90-ts-toc-treesit--expanded (spec struct-node key trimmed separators)
  "Return the expanded span of STRUCT-NODE of kind KEY, or nil if it has none.
TRIMMED is the trimmed span of STRUCT-NODE, SEPARATORS the table of
`f90-ts-toc-treesit--separator-table'.  The span is made by the `expand-fn' of
SPEC, which gets a predicate for the separator nodes of SEPARATORS.  Without an
`expand-fn' there is no expanded span.  The span always contains TRIMMED.  A
span which is no larger than TRIMMED is no expanded span.  The buffer is
widened while `expand-fn' runs."
  (when-let* ((fn (f90-ts-toc-treesit-spec-expand-fn spec)))
    (let* ((separator-p (lambda (node)
                          (f90-ts-toc-treesit--separator-node-p
                           node separators)))
           (result      (save-excursion
                          (save-restriction
                            (widen)
                            (funcall fn struct-node key trimmed
                                     separator-p)))))
      (when (and (consp result)
                 (integerp (car result))
                 (integerp (cdr result)))
        (let ((span (cons (min (car result) (car trimmed))
                          (max (cdr result) (cdr trimmed)))))
          (and (not (equal span trimmed))
               span))))))


(defun f90-ts-toc-treesit--make-entries (spec struct-node specs separators)
  "Return the list of `f90-ts-toc-entry' structs for STRUCT-NODE.
SPECS is the list of specs of STRUCT-NODE, in reverse order, see
`f90-ts-toc-treesit--entity-groups'.  The trimmed span and the expanded span
only depend on STRUCT-NODE, so they are computed once and not per entry.  The
kind of an entry selects what it gets: a structure kind has the expanded span,
if there is one, a non-struct kind has none, even if the same node is captured
for both sorts of kinds.  The expanded span is made for the first structure
kind of the node.  SEPARATORS is the table of
`f90-ts-toc-treesit--separator-table', which ends the doc comments.
The buffer must be widened, see `f90-ts-toc-treesit--node-table'.  SPEC is the
`f90-ts-toc-treesit-spec'."
  (let* ((trimmed  (f90-ts-toc-treesit--node-span-trimmed struct-node))
         (key      (cl-loop for (key) in (reverse specs)
                            unless (f90-ts-toc--non-struct-kind-p key)
                            return key))
         (expanded (and key
                        (f90-ts-toc-treesit--expanded
                         spec struct-node key trimmed separators))))
    (cl-loop
     for (key name pos) in (reverse specs)
     collect (make-f90-ts-toc-entry
              :key key
              :name name
              :pos pos
              :trimmed trimmed
              :expanded (and (not (f90-ts-toc--non-struct-kind-p key))
                             expanded)))))


;;;-----------------------------------------------------------------------------
;; Separators
;;
;; A separator is selected from the parse tree by node type and predicates,
;; see the `separators' slot of `f90-ts-toc-treesit-spec'.
;; It becomes an entry of its own, so the sparse tree puts it among the siblings
;; it separates, under the nearest entry above it.
;; The main example are "contains_statement" nodes in fortran, which are visually
;; helpful dividers in a toc.

(defun f90-ts-toc-treesit--separator-specs (spec)
  "Return the separator specifications of SPEC.
See its `separators' slot in `f90-ts-toc-treesit-spec'."
  (let ((specs (f90-ts-toc-treesit-spec-separators spec)))
    (if (functionp specs)
        (funcall specs)
      specs)))


(defun f90-ts-toc-treesit--separator-query-string (sep)
  "Return the query string of the separator specification SEP.
The nodes are captured as @sep."
  (or (plist-get sep :query)
      (let ((types (ensure-list (or (plist-get sep :type)
                                    (and (or (plist-get sep :regexp)
                                             (plist-get sep :block))
                                         "comment")))))
        (unless types
          (error "Toc separator %s has no :type, :regexp, :block or :query"
                 (plist-get sep :name)))
        (format "[%s] @sep"
                (mapconcat (lambda (type)
                             (format "(%s)" type))
                           types " ")))))


(defun f90-ts-toc-treesit--separators-compiled (spec)
  "Return the list of (SEP . QUERY) of the separator specifications of SPEC.
SEP is the specification and QUERY its compiled query.  They are kept in the
`separator-cache' of SPEC, which is stale as soon as the specifications are
another list, see `f90-ts-toc-treesit--cache' and `f90-ts-toc-treesit-spec'."
  (let ((specs (f90-ts-toc-treesit--separator-specs spec)))
    (f90-ts-toc-treesit-cache (f90-ts-toc-treesit-spec-separator-cache spec) (specs)
      (mapcar (lambda (sep)
                (cons sep
                      (treesit-query-compile
                       (f90-ts-toc-treesit-spec-language spec)
                       (f90-ts-toc-treesit--separator-query-string sep))))
              specs))))


(defun f90-ts-toc-treesit--separator-node-p (node table)
  "Return non-nil if NODE is a separator node or part of a block in TABLE.
TABLE is the table of `f90-ts-toc-treesit--separator-table'.  The nodes of a
block after the first one are in the table with the value nil, so `gethash'
alone does not tell.  Nil values do not make an entry, see
`f90-ts-toc-treesit--node-table'."
  (not (eq (gethash node table :absent) :absent)))


(defun f90-ts-toc-treesit--separator-block (sep node)
  "Return (LABEL . END) of the block of SEP which starts at NODE, or nil.
SEP has a :block function, see `f90-ts-toc-treesit-spec'.  END is the buffer
position of the end of the block.  The buffer must be widened.  Point and the
match data are left alone."
  (save-excursion
    (save-match-data
      (goto-char (treesit-node-start node))
      (let ((result (funcall (plist-get sep :block) node)))
        (and (consp result)
             (stringp (car result))
             (integer-or-marker-p (cdr result))
             (>= (cdr result) (treesit-node-start node))
             result)))))


(defun f90-ts-toc-treesit--expand-template-groups (template groups)
  "Return TEMPLATE with the strings in the list GROUPS filled in.
`\\N' is replaced by the Nth element of GROUPS (N from 0 to 9), `\\&' by the
first one, which is the whole match, and `\\\\' is a backslash, as in
`replace-match'.  An element which is nil, or which is missing, is empty."
  (replace-regexp-in-string
   "\\\\\\([0-9&]\\|\\\\\\)"
   (lambda (ref)
     (let ((c (aref ref 1)))
       (cond ((eq c ?\\) "\\")
             ((eq c ?&) (or (nth 0 groups) ""))
             (t         (or (nth (- c ?0) groups) "")))))
   template t t))


(defun f90-ts-toc-treesit--expand-template (template text)
  "Return TEMPLATE with the groups of the last match in TEXT filled in.
See `f90-ts-toc-treesit--expand-template-groups'.  The last match must be a
`string-match' in TEXT.  A group which did not match is empty."
  (f90-ts-toc-treesit--expand-template-groups
   template
   (cl-loop
    for i from 0 to 9
    collect (match-string-no-properties i text))))


(defun f90-ts-toc-treesit--separator-label (sep node)
  "Return the label of NODE as a separator of the specification SEP, or nil.
NODE must be accepted by `f90-ts-toc-treesit--separator-accepts-p' already.
Nil means that no label is found.  A specification with :block does not use the
label here, see `f90-ts-toc-treesit--separator-block'.  The groups of :regexp
are matched here, as the label needs the match data."
  (let ((text   (treesit-node-text node t))
        (regexp (plist-get sep :regexp))
        (label  (plist-get sep :label)))
    (when regexp
      (string-match regexp text))
    (pcase label
      ((pred stringp)   (if regexp
                            (f90-ts-toc-treesit--expand-template label text)
                          label))
      ((pred functionp) (funcall label node))
      (_ (string-trim (or (and regexp (match-string 1 text))
                          text))))))


(defun f90-ts-toc-treesit--separator-allowed-p (sep node groups)
  "Return non-nil if NODE may be a separator of the specification SEP.
The entry which holds NODE is the nearest ancestor which is a struct node in
GROUPS, see `f90-ts-toc-treesit--entity-groups'.  It must be a structure, so
a comment inside of a declaration does not make an entry of the declaration,
and its key must be in :in of SEP, if there is one.  If there is no such entry,
:root must be in :in, or :in missing.  With :own-line NODE must be the first
thing on its line."
  (let* ((owner (treesit-parent-until node (lambda (n)
                                             (gethash n groups))))
         (kinds (and owner
                     (mapcar #'car (gethash owner groups))))
         (in    (plist-get sep :in)))
    (and (if owner
             (and (cl-notevery #'f90-ts-toc--non-struct-kind-p kinds)
                  (or (null in)
                      (cl-intersection kinds in :test #'equal)))
           (or (null in)
               (memq :root in)))
         (or (not (plist-get sep :own-line))
             (f90-ts-toc-treesit-comment-starts-line-p node)))))


(defun f90-ts-toc-treesit--separator-accepts-p (sep node)
  "Return non-nil if :predicate and :regexp of SEP accept NODE.
The match data are left alone."
  (let ((regexp (plist-get sep :regexp))
        (pred   (plist-get sep :predicate)))
    (and (or (null pred)
             (funcall pred node))
         (or (null regexp)
             (string-match-p regexp (treesit-node-text node t))))))


(defun f90-ts-toc-treesit--block-members (spec node following end)
  "Return the comment nodes after NODE which are in the block ending at END.
NODE is the first comment of the block.  FOLLOWING is the list of the nodes
which the specification of the block captured after NODE, sorted by start
position, see `f90-ts-toc-treesit--separator-captures'.  SPEC is the language
specification, see `f90-ts-toc-treesit-spec'.  The block ends at the end of the
line of the position END.  Nodes which are not comments, or which are not the
first thing on their line, are not part of the block.  The nodes are in buffer
order.  The buffer must be widened."
  (let ((limit (save-excursion
                 (goto-char end)
                 (line-end-position)))
        (first-end (treesit-node-end node)))
    (cl-loop
     for cur in following
     while (< (treesit-node-start cur) limit)
     when (and (>= (treesit-node-start cur) first-end)
               (<= (treesit-node-end cur) limit)
               (f90-ts-toc-treesit--comment-p spec cur)
               (f90-ts-toc-treesit-comment-starts-line-p cur))
     collect cur)))


(defun f90-ts-toc-treesit--separator-block-entry (spec sep node following
                                                  table)
  "Make the separator of the :block specification SEP for the comment NODE.
Return the `f90-ts-toc-entry', or nil if no block starts at NODE or if it
contains a node which is a separator already, see
`f90-ts-toc-treesit--separator-node-p'.  The comments of the block after NODE
are put into TABLE with the value nil.  FOLLOWING is the list of the nodes
captured by SEP after NODE, see `f90-ts-toc-treesit--block-members'.  TABLE is
the table of the separators found so far.  SPEC is the language specification,
see `f90-ts-toc-treesit-spec'."
  (when-let* ((block (f90-ts-toc-treesit--separator-block sep node)))
    (let ((nodes (f90-ts-toc-treesit--block-members
                  spec node following (cdr block))))
      (unless (cl-some (lambda (n)
                         (f90-ts-toc-treesit--separator-node-p n table))
                       nodes)
        (let ((span (cons (car (f90-ts-toc-treesit--node-span-trimmed node))
                          (cdr (f90-ts-toc-treesit--node-span-trimmed
                                (or (car (last nodes)) node))))))
          (cl-loop for n in nodes do (puthash n nil table))
          (f90-ts-toc-separator-entry
           (treesit-node-start node) (car block)
           (plist-get sep :help) span))))))


(defun f90-ts-toc-treesit--separator-entry (spec sep node following table)
  "Return the `f90-ts-toc-entry' of NODE as a separator of SEP, or nil.
NODE is accepted by `f90-ts-toc-treesit--separator-accepts-p' and allowed by
`f90-ts-toc-treesit--separator-allowed-p'.  A block must start its line, see
`f90-ts-toc-treesit--separator-block-entry', which also changes TABLE.
FOLLOWING is the list of the nodes captured by SEP after NODE, TABLE the table
of the separators found so far.  SPEC is the language specification, see
`f90-ts-toc-treesit-spec'."
  (if (plist-get sep :block)
      (and (f90-ts-toc-treesit-comment-starts-line-p node)
           (f90-ts-toc-treesit--separator-block-entry
            spec sep node following table))
    (when-let* ((label (f90-ts-toc-treesit--separator-label sep node))
                (span  (f90-ts-toc-treesit--node-span-trimmed node)))
      (f90-ts-toc-separator-entry
       (treesit-node-start node) label (plist-get sep :help) span))))


(defun f90-ts-toc-treesit--separator-captures (root query)
  "Return the nodes captured as @sep by the compiled QUERY under ROOT.
The nodes are sorted by start position, so that the nodes which follow a
node of a block can be taken from the rest of the list."
  (sort (cl-loop
         for (name . node) in (treesit-query-capture root query)
         when (eq name 'sep)
         collect node)
        (lambda (a b)
          (< (treesit-node-start a)
             (treesit-node-start b)))))


(defun f90-ts-toc-treesit--separator-table (spec root groups)
  "Return the separators of SPEC under ROOT as a hash table.
The table maps each separator node to a list of its `f90-ts-toc-entry', which
has one element.  GROUPS is the table of `f90-ts-toc-treesit--entity-groups'.
The first specification which accepts a node wins.  The span of the entry is
the trimmed span of the node, like for any non-struct kind.  The buffer must
be widened, see `f90-ts-toc-treesit--node-table'.
The comments of a block (see :block in `f90-ts-toc-treesit-spec') after the
first one are in the table as well, with the value nil, so that they are
neither separators nor doc comments.  Test a node with
`f90-ts-toc-treesit--separator-node-p'."
  (let ((table (make-hash-table :test 'f90-ts-toc-treesit--node-hash-test)))
    (cl-loop
     for (sep . query) in (f90-ts-toc-treesit--separators-compiled spec)
     do (cl-loop
         for tail on (f90-ts-toc-treesit--separator-captures root query)
         for node = (car tail)
         for entry = (and (not (f90-ts-toc-treesit--separator-node-p node table))
                          (f90-ts-toc-treesit--separator-allowed-p sep node groups)
                          (f90-ts-toc-treesit--separator-accepts-p sep node)
                          (f90-ts-toc-treesit--separator-entry
                           spec sep node (cdr tail) table))
         when entry
         do (puthash node (list entry) table)))
    table))


(defun f90-ts-toc-treesit--node-table (spec root)
  "Capture all toc nodes of SPEC under ROOT using name-struct pairing.
Return a hash table mapping each struct node and each separator node to a list
of `f90-ts-toc-entry' structs in capture order.  Each entry is constructed once,
see `f90-ts-toc-treesit--make-entries' and
`f90-ts-toc-treesit--separator-table'.

The buffer must be widened and ROOT must be its root node, as returned by
`treesit-buffer-root-node' while widened.  The parser follows the restriction,
so with a narrowed buffer the spans and positions would be computed against a
different tree than the one the nodes belong to.  `f90-ts-toc--tree-build' takes
care of this.  Nothing here widens, apart from `f90-ts-toc-treesit--expanded'."
  (let* ((groups     (f90-ts-toc-treesit--entity-groups spec root))
         (separators (f90-ts-toc-treesit--separator-table spec root groups))
         (table      (make-hash-table
                      :test 'f90-ts-toc-treesit--node-hash-test)))
    (cl-loop
     for struct-node being the hash-keys of groups using (hash-values specs)
     do (puthash struct-node
                 (f90-ts-toc-treesit--make-entries
                  spec struct-node specs separators)
                 table))
    ;; a node which is a structure is not a separator
    (maphash (lambda (node entries)
               (when (and entries
                          (not (gethash node table)))
                 (puthash node entries table)))
             separators)
    table))


;;;-----------------------------------------------------------------------------
;; References
;;
;; A reference is given by a file and a line, and the file is not necessarily
;; visited.  So the file is parsed in a hidden scratch buffer, which is kept
;; for the duration of a session, so that each file is parsed at most once while
;; the references of an entry are collected.


(defvar f90-ts-toc-treesit--scratch-cache nil
  "Hash table mapping (LANGUAGE . FILE) to parsed scratch buffers, or nil.
Bound by `f90-ts-toc-treesit-with-ref-session' so that each file is read and
parsed at most once per reference collection.  A value of `:none' records a
file that could not be read or parsed.")


(defun f90-ts-toc-treesit-with-ref-session (fn)
  "Call FN with a scratch cache bound, and kill its buffers afterwards.
If a cache is already bound, just call FN.  This is the `with-ref-session' of a
`f90-ts-toc-lang' for the backends which use `f90-ts-toc-treesit-ref-skip-p'."
  (if f90-ts-toc-treesit--scratch-cache
      (funcall fn)
    (let ((f90-ts-toc-treesit--scratch-cache (make-hash-table :test #'equal)))
      (unwind-protect (funcall fn)
        ;; FN may be left by `while-no-input', do not let further input
        ;; interrupt the cleanup
        (let ((inhibit-quit t))
          (maphash (lambda (_key buf)
                     (when (buffer-live-p buf) (kill-buffer buf)))
                   f90-ts-toc-treesit--scratch-cache))))))


(defun f90-ts-toc-treesit--scratch-buffer (spec file)
  "Return a hidden buffer with a parser holding the contents of FILE.
The language is the one of SPEC.
Return nil if FILE cannot be read or parsed; no buffer is left behind then.
The buffer runs no mode hooks.  The caller has to kill it."
  (when-let* ((language (f90-ts-toc-treesit-spec-language spec))
              ((treesit-language-available-p language))
              ((file-readable-p file)))
    (let ((buf (generate-new-buffer " *f90-ts-toc-scratch*" t)))
      (condition-case nil
          (with-current-buffer buf
            (insert-file-contents file)
            (treesit-parser-create language)
            buf)
        (error (kill-buffer buf)
               nil)))))


(defun f90-ts-toc-treesit--parsed-buffer (spec file)
  "Return a buffer with a parser holding the contents of FILE, or nil.
Prefer a buffer that already visits FILE.  Otherwise read FILE into a hidden
scratch buffer, which runs no mode hooks (thus no eglot, lsp-mode, etc.), and
never leaves a buffer behind in the buffer list; it is cached in
`f90-ts-toc-treesit--scratch-cache' and killed by
`f90-ts-toc-treesit-with-ref-session'.  The language is the one of SPEC."
  (let ((visiting (find-buffer-visiting file)))
    (if (and visiting
             (with-current-buffer visiting (treesit-parser-list)))
        visiting
      (let* ((key    (cons (f90-ts-toc-treesit-spec-language spec) file))
             (cached (and f90-ts-toc-treesit--scratch-cache
                          (gethash key f90-ts-toc-treesit--scratch-cache))))
        (cond
         ((eq cached :none) nil)
         (cached cached)
         (t
          ;; an interrupt between creating the buffer and caching it would
          ;; leave the buffer behind
          (let* ((inhibit-quit t)
                 (buf (f90-ts-toc-treesit--scratch-buffer spec file)))
            (when f90-ts-toc-treesit--scratch-cache
              (puthash key (or buf :none) f90-ts-toc-treesit--scratch-cache))
            buf)))))))


(defun f90-ts-toc-treesit--ref-skip-p (spec file line)
  "Return non-nil if a reference at LINE of FILE is to be skipped.
The line is 1-based.  That is the case if the line lies in a node which
satisfies the `ref-skip-p' hook of SPEC.  The hook is called with the leaf node
at the first non-blank character of the line and each of its ancestors.  The
first non-blank character is used because `treesit-node-at' returns the node
before point in leading whitespace, which is the previous line.  FILE is not
visited, see `f90-ts-toc-treesit--parsed-buffer'."
  (when-let* ((pred (f90-ts-toc-treesit-spec-ref-skip-p spec))
              ((> line 0))
              (buf  (f90-ts-toc-treesit--parsed-buffer spec file)))
    (with-current-buffer buf
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (point-min))
          (forward-line (1- line))
          (back-to-indentation)
          (let ((node (treesit-node-at (point))))
            (and node
                 (treesit-parent-until node pred t)
                 t)))))))


(defun f90-ts-toc-treesit-ref-skip-p (spec)
  "Return the `ref-skip-p' of a `f90-ts-toc-lang' for the grammar SPEC.
The function takes FILE and LINE."
  (lambda (file line)
    (f90-ts-toc-treesit--ref-skip-p spec file line)))


;;;-----------------------------------------------------------------------------
;; Interface of the engine

(defun f90-ts-toc-treesit--sparse (spec root)
  "Return the sparse toc tree of SPEC under ROOT, see `f90-ts-toc--tree-build'.
ROOT must be the root node of the widened buffer, see
`f90-ts-toc-treesit--node-table'."
  (let* ((node-table (f90-ts-toc-treesit--node-table spec root))
         ;; accepts the nodes of NODE-TABLE and replaces a raw node by its
         ;; entry list, thus it is predicate and process function
         (entries    (lambda (node)
                       (gethash node node-table))))
    (treesit-induce-sparse-tree root entries entries)))


(defun f90-ts-toc-treesit-tree-fn (spec)
  "Return the `tree-fn' of a `f90-ts-toc-lang' for the grammar SPEC.
The function builds the sparse toc tree of the current buffer, which must be
widened, see `f90-ts-toc--tree-build'."
  (lambda ()
    (f90-ts-toc-treesit--sparse spec (treesit-buffer-root-node))))


(defun f90-ts-toc-treesit-stamp-equal (old new)
  "Return non-nil if the root nodes OLD and NEW belong to the same parse tree.
This is the `tree-stamp-equal' for the `tree-stamp' `treesit-buffer-root-node'.
A root node which is outdated, because the buffer changed, is not equal."
  (and (treesit-node-eq new old)
       (not (treesit-node-check old 'outdated))))


(defun f90-ts-toc-treesit-lang-slots (spec)
  "Return the slots of a `f90-ts-toc-lang' which the engine fills for SPEC.
The value is a property list to be spliced into the arguments of
`make-f90-ts-toc-lang':
  :tree-fn          `f90-ts-toc-treesit-tree-fn'
  :tree-stamp       `treesit-buffer-root-node'
  :tree-stamp-equal `f90-ts-toc-treesit-stamp-equal'
  :ref-skip-p       `f90-ts-toc-treesit-ref-skip-p'
  :with-ref-session `f90-ts-toc-treesit-with-ref-session'
They belong together: the stamp must be the root node for the comparison of
the stamps to be right.  A backend gives all other slots itself."
  (list :tree-fn          (f90-ts-toc-treesit-tree-fn spec)
        :tree-stamp       #'treesit-buffer-root-node
        :tree-stamp-equal #'f90-ts-toc-treesit-stamp-equal
        :ref-skip-p       (f90-ts-toc-treesit-ref-skip-p spec)
        :with-ref-session #'f90-ts-toc-treesit-with-ref-session))


;;;-----------------------------------------------------------------------------
;; separators made of comments, set by the user

(defun f90-ts-toc-treesit--valid-regexp-p (regexp)
  "Return non-nil if REGEXP is a string which is a valid regexp."
  (and (stringp regexp)
       (condition-case nil
           (progn (string-match-p regexp "") t)
         (invalid-regexp nil))))


(defun f90-ts-toc-treesit--explicit-groups (regexp)
  "Return the numbers of the explicitly numbered groups of REGEXP.
These are the N of the groups `\\(?N:...\\)' with N from 1 to 9, in the order
of REGEXP and without duplicates.  A group without a number, a shy group and
an escaped backslash before the parenthesis are no such group."
  (let ((i 0)
        (n (length regexp))
        numbers)
    (while (< i n)
      (if (not (eq (aref regexp i) ?\\))
          (setq i (1+ i))
        (when (and (string-match "(\\?\\([0-9]+\\):" regexp (1+ i))
                   (= (match-beginning 0) (1+ i)))
          (let ((number (string-to-number (match-string 1 regexp))))
            (when (<= 1 number 9)
              (cl-pushnew number numbers))))
        ;; skip the escaped char
        (setq i (+ i 2))))
    (nreverse numbers)))


(defun f90-ts-toc-treesit--block-regexp-function (regexps template comment-type)
  "Return the block function for the comment lines which match REGEXPS.
The function is for `:block' of a separator specification, see
`f90-ts-toc-treesit-spec'.  The first comment must match the first of REGEXPS,
the next comment the second one and so on.

COMMENT-TYPE is the node type of a comment.  TEMPLATE is the label, a string,
see `f90-ts-toc-treesit-user-separator-spec'.  Its \\N are the explicitly
numbered groups of REGEXPS, see `f90-ts-toc-treesit--explicit-groups', and its
\\& is the whole match of the first REGEXP.  There is no default template.
Without \\N or \\& in it the label is the same for all headings."
  (let* ((numbers  (mapcar #'f90-ts-toc-treesit--explicit-groups regexps))
         (count    (length regexps)))
    (lambda (node)
      (let ((nodes (cl-loop
                    for i below count
                    for cur = node then (treesit-node-next-sibling cur)
                    while cur collect cur)))
        (when (and (= (length nodes) count)
                   (cl-every (lambda (cur)
                               (equal (treesit-node-type cur) comment-type))
                             nodes))
          (let ((groups  (make-list 10 nil))
                (first-p t)
                (ok      t))
            (cl-loop
             for cur in nodes
             for regexp in regexps
             for numbers-of-line in numbers
             while ok
             do (let ((text (treesit-node-text cur t)))
                  (if (not (string-match regexp text))
                      (setq ok nil)
                    (when first-p
                      (setcar groups (match-string-no-properties 0 text))
                      (setq first-p nil))
                    (dolist (number numbers-of-line)
                      (let ((string (match-string-no-properties number text)))
                        (when string
                          (setcar (nthcdr number groups) string)))))))
            (when ok
              (cons (f90-ts-toc-treesit--expand-template-groups
                     template groups)
                    (treesit-node-end (car (last nodes)))))))))))


(defun f90-ts-toc-treesit-user-separator-spec (element comment-type)
  "Return the separator specification for ELEMENT of a user option, or nil.
The specification is for `f90-ts-toc-treesit-spec'.  Its separators are comments
which are the first thing on their line.  The string COMMENT-TYPE is the name
of the node type of a comment in the grammar.  ELEMENT is a list.  If it is
not valid, a warning is displayed and nil is returned.  It is one of

  (comment-single-regexp REGEXP LABEL)
      A comment whose text matches REGEXP.  LABEL is a template for the text
      shown: \\N is group N of the match, \\& the whole match and \\\\ a
      backslash, as for `replace-match'.  LABEL must be a string.  There is no
      default, the whole match is only part of the label if \\& is written.
  (comment-block-regexp REGEXPS LABEL)
      Consecutive comments, the first matches the first of REGEXPS, the second
      the second one and so on.  Only groups with an explicit number
      \\(?N:...\\), N from 1 to 9, are used, \\N in LABEL is the text of group
      N of any line, the last one counts.  \\& is the whole match of the first
      REGEXP.  LABEL must be a string, and there is no default, as above.
  (custom-block FUNCTION)
      FUNCTION is the `:block' function of the specification, see
      `f90-ts-toc-treesit-spec'.

Invalid regexps, a LABEL which is no string, and elements of any other form,
are not valid.  The warning is in the group `f90-ts-toc', so users who set the
option without Customize, where the type is checked, are told about it."
  (or (f90-ts-toc-treesit--user-separator-spec-1 element comment-type)
      (progn
        (display-warning
         'f90-ts-toc
         (format-message "Invalid separator element ignored: %S" element)
         :warning)
        nil)))


(defun f90-ts-toc-treesit--user-separator-spec-1 (element comment-type)
  "Return the separator specification of ELEMENT, or nil if it is not valid.
See `f90-ts-toc-treesit-user-separator-spec', ELEMENT and COMMENT-TYPE are the
same."
  (pcase element
    (`(comment-single-regexp
       ,(and regexp (pred f90-ts-toc-treesit--valid-regexp-p))
       ,(and template (pred stringp)))
     (list :name "comment-single-regexp" :regexp regexp :own-line t
           :type comment-type :label template))
    (`(comment-block-regexp
       ,(and regexps
             (pred consp)
             (pred proper-list-p)
             (guard (cl-every #'f90-ts-toc-treesit--valid-regexp-p regexps)))
       ,(and template (pred stringp)))
     (list :name "comment-block-regexp" :type comment-type
           :block (f90-ts-toc-treesit--block-regexp-function
                   regexps template comment-type)))
    (`(custom-block ,(and fn (pred functionp)))
     (list :name "custom-block" :block fn :type comment-type))))


(provide 'f90-ts-toc-treesit)

;;; f90-ts-toc-treesit.el ends here
