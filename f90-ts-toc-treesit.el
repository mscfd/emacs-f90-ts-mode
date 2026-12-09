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
;; the toc package but `f90-ts-toc-lang', whose entry struct it fills.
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
;;; Spec and query cache


(cl-defstruct f90-ts-toc-treesit-spec
  "Description of the tree-sitter grammar for the toc engine.
LANGUAGE is the tree-sitter language.

QUERIES are the query specifications, a list of elements (KEY . PLIST).  KEY is
the string which names the kind of the entries.  PLIST has the properties
  :query    tree-sitter query string, with the structure captured by the outer
            pattern and the name captured as :capture.
  :capture  symbol of the capture of the name.
  :parent   optional list of node types.  If present, an entry is only made if
            the parent of its structure node is of one of these types.
Other properties are ignored.  If several specifications have the same key, the
first one wins.  QUERIES is a list or a function without arguments which returns
a list.  The list must satisfy `eq' as long as the specifications did not
change.

ANONYMOUS is the list of the node types, which are also the keys, of the
structures which are listed even if no name was captured.

SEPARATORS are the specifications of the separators, a list of property lists.
A separator is a node of the parse tree which divides the entries held by the
nearest entry above it in sections, like the `contains' statement of Fortran,
or a comment which is a heading.  The properties are
  :name       string which names the specification.
  :type       node type, or list of node types, of the separator nodes.
  :query      instead of :type a query with the node captured as @sep.
  :regexp     regexp which the text of the node must match.  Without :type the
              nodes are comments.
  :predicate  function with the node as argument, which must return non-nil.
              It is called before :regexp is tried.
  :label      what is shown in the toc buffer: a string, an integer for a group
              of :regexp, a function with the node which returns the string.
              Default is group 1 of :regexp if there is one, else the text.
  :help       the tooltip, default the label.
  :in         list of the keys of the entries which may hold the separator, and
              :root for no entry.  Default is any entry which is a structure.
  :own-line   non-nil: the node must be the first thing on its line.
The specifications are tried in order, the first one which accepts a node wins.
SEPARATORS is a list or a function without arguments which returns a list.  The
list must satisfy `eq' as long as the specifications did not change.

The hooks, which are given raw nodes, are
  ANONYMOUS-NAME (STRUCT-NODE): name of a structure without captured name, or
    nil.
  COMMENT-P (NODE): non-nil if NODE is a comment.
  REF-SKIP-P (NODE): non-nil if a reference inside NODE is no real reference.
    It is called for the leaf node of a reference and its ancestors.
A missing hook is a neutral default: no name, no comment, no reference is
skipped.

CACHE is used by the engine for data derived from QUERIES, SEPARATOR-CACHE for
the compiled queries of SEPARATORS."
  language queries anonymous separators
  anonymous-name comment-p ref-skip-p
  cache separator-cache)


(cl-defstruct f90-ts-toc-treesit-cache
  "Data derived from the query specifications of a `f90-ts-toc-treesit-spec'.
SOURCE is the list of specifications which the data was derived from.  The
cache is stale as soon as the spec returns another list, for example after a
constant was redefined by evaluating it again.
PLISTS is a hash table mapping a key to its plist (the first specification of a
key wins), CAPTURE-KEYS an alist mapping capture symbols to keys.  COMPILED is
the compiled tree query, built on first use by `f90-ts-toc-treesit--query'."
  source plists capture-keys compiled)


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
     :source       all
     :plists       plists
     :capture-keys (cl-loop
                    for (key . plist) in all
                    collect (cons (plist-get plist :capture) key)))))


(defun f90-ts-toc-treesit--cache (spec)
  "Return the `f90-ts-toc-treesit-cache' of SPEC, rebuild it if it is stale."
  (let ((all   (f90-ts-toc-treesit--queries spec))
        (cache (f90-ts-toc-treesit-spec-cache spec)))
    (if (and cache
             (eq (f90-ts-toc-treesit-cache-source cache) all))
        cache
      (setf (f90-ts-toc-treesit-spec-cache spec)
            (f90-ts-toc-treesit--cache-build all)))))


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
                    ;; Example (in fortran kind is something like subroutine):
                    ;;   (kind (...) @name_kind)
                    ;; becomes:
                    ;;   ((kind (...) @name_kind) @struct)
                    (concat "(" query " @struct)")))
                (f90-ts-toc-treesit--queries spec)
                "\n"))))))


;;;-----------------------------------------------------------------------------
;;; Nodes and positions


(defun f90-ts-toc-treesit--node-type-p (node type)
  "Compare the type of NODE with TYPE.
If TYPE is nil, return non-nil and ignore NODE.  If NODE is nil and TYPE is
non-nil, return nil.  If TYPE is a string, return non-nil if the type of NODE is
TYPE.  If TYPE is a list of strings, return non-nil if the type of NODE is
among them."
  (or (null type)
      (and node
           (let ((type-n (treesit-node-type node)))
             (if (stringp type)
                 (string= type-n type)
               (and (member type-n type) t))))))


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


(defun f90-ts-toc-treesit--node-span-line-bounds (node)
  "Return the line based span of NODE as cons cell (BEG . END).
This is the trimmed span extended to the start of the line of BEG and the end
of the line of END, see `f90-ts-toc-treesit--node-span-trimmed'."
  (save-excursion
    (cons (progn
            (goto-char (treesit-node-start node))
            (skip-chars-forward " \t\n\r\f")
            (beginning-of-line)
            (point))
          (progn
            (goto-char (treesit-node-end node))
            (skip-chars-backward " \t\n\r\f")
            (end-of-line)
            (point)))))


(defun f90-ts-toc-treesit--comment-p (spec node)
  "Return non-nil if NODE is a comment, according to the hook of SPEC."
  (and node
       (when-let* ((fn (f90-ts-toc-treesit-spec-comment-p spec)))
         (funcall fn node))))


(defun f90-ts-toc-treesit--prev-sibling (node)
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


(defun f90-ts-toc-treesit--comment-starts-line-p (node)
  "Return non-nil if comment NODE is the first thing on its line.
This excludes trailing comments of a statement."
  (let ((pos (treesit-node-start node)))
    (save-excursion
      (goto-char pos)
      (beginning-of-line)
      (skip-chars-forward " \t")
      (= pos (point)))))


(defun f90-ts-toc-treesit--comments-adjacent-p (first second)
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


(defun f90-ts-toc-treesit--doc-start (spec node &optional separators)
  "Return the start of the doc comments before NODE, or nil.
The comments are recognized by the hook of SPEC.  The doc comments are
determined by the previous siblings of NODE, see
`f90-ts-toc-treesit--prev-sibling'.  If the previous sibling is a comment, it is
a doc comment, even if there is an empty line between it and NODE.  Further
comments before it are doc comments as well, but only if there is no empty line
between any two of them.  Trailing comments of a statement are not doc comments.
A comment which is a separator ends the doc comments, it is not one itself and
neither are the comments before it.  SEPARATORS is the table of
`f90-ts-toc-treesit--separator-table', or nil.
Return the start of the first (topmost) doc comment.  The restriction of the
buffer is ignored."
  (save-excursion
    (save-restriction
      (widen)
      (cl-loop
       for cur  = (f90-ts-toc-treesit--prev-sibling node)
       then (f90-ts-toc-treesit--prev-sibling cur)
       and last = nil
       then cur
       while (and cur
                  (f90-ts-toc-treesit--comment-p spec cur)
                  (f90-ts-toc-treesit--comment-starts-line-p cur)
                  (not (and separators
                            (gethash cur separators)))
                  (or (null last)
                      (f90-ts-toc-treesit--comments-adjacent-p cur last)))
       finally return (when last
                        (treesit-node-start last))))))


;;;-----------------------------------------------------------------------------
;;; Entries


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
of SPEC.  The :parent property of the query is taken into account: if present,
the parent of STRUCT-NODE must be of one of these types.  A capture symbol
without key is an error, as the queries and CAPTURE-KEYS are built from the same
specifications."
  (let* ((type   (treesit-node-type struct-node))
         (key    (if cap-sym
                     (or (alist-get cap-sym capture-keys)
                         (error "No toc key for capture symbol %s, struct %s"
                                cap-sym struct-node))
                   (and (member type (f90-ts-toc-treesit-spec-anonymous spec))
                        type)))
         (parent (plist-get (and key
                                 (f90-ts-toc-treesit--plist spec key))
                            :parent)))
    (and key
         (or (null parent)
             (f90-ts-toc-treesit--node-type-p
              (treesit-node-parent struct-node) parent))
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


(defun f90-ts-toc-treesit--make-entries (spec struct-node specs separators)
  "Return the list of `f90-ts-toc-entry' structs for STRUCT-NODE.
SPECS is the list of specs of STRUCT-NODE, in reverse order, see
`f90-ts-toc-treesit--entity-groups'.  Span and start of doc comment only depend
on STRUCT-NODE, so they are computed once and not per entry.  Only structures,
not non-struct kinds, can have doc comments, so those are skipped for non-struct
kinds.  SEPARATORS is the table of `f90-ts-toc-treesit--separator-table', which
ends the doc comments.
The buffer must be widened, see `f90-ts-toc-treesit--node-table'.  SPEC is the
`f90-ts-toc-treesit-spec'."
  (let* ((structure-p (cl-notevery
                       (lambda (entry-spec)
                         (f90-ts-toc--non-struct-kind-p (car entry-spec)))
                       specs))
         (doc-beg   (and structure-p
                         (f90-ts-toc-treesit--doc-start
                          spec struct-node separators)))
         (trimmed   (f90-ts-toc-treesit--node-span-trimmed struct-node))
         (span      (if structure-p
                        (f90-ts-toc-treesit--node-span-line-bounds struct-node)
                      trimmed)))
    (cl-loop
     for (key name pos) in (reverse specs)
     collect (make-f90-ts-toc-entry
              :key key
              :name name
              :pos pos
              :span span
              :trimmed trimmed
              :doc-beg (and (not (f90-ts-toc--non-struct-kind-p key))
                            doc-beg)))))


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
  "Return the separator specifications of SPEC, see its `separators' slot."
  (let ((specs (f90-ts-toc-treesit-spec-separators spec)))
    (if (functionp specs)
        (funcall specs)
      specs)))


(defun f90-ts-toc-treesit--separator-query-string (sep)
  "Return the query string of the separator specification SEP.
The nodes are captured as @sep."
  (or (plist-get sep :query)
      (let ((types (ensure-list (or (plist-get sep :type)
                                    (and (plist-get sep :regexp)
                                         "comment")))))
        (unless types
          (error "Toc separator %s has no :type, :regexp or :query"
                 (plist-get sep :name)))
        (format "[%s] @sep"
                (mapconcat (lambda (type)
                             (format "(%s)" type))
                           types " ")))))


(defun f90-ts-toc-treesit--separators-compiled (spec)
  "Return the list of (SEP . QUERY) of the separator specifications of SPEC.
SEP is the specification and QUERY its compiled query.  They are kept in the
`separator-cache' of SPEC, which is stale as soon as the specifications are
another list, see `f90-ts-toc-treesit--cache'."
  (let ((specs (f90-ts-toc-treesit--separator-specs spec))
        (cache (f90-ts-toc-treesit-spec-separator-cache spec)))
    (if (and cache
             (eq (car cache) specs))
        (cdr cache)
      (let ((compiled
             (mapcar (lambda (sep)
                       (cons sep
                             (treesit-query-compile
                              (f90-ts-toc-treesit-spec-language spec)
                              (f90-ts-toc-treesit--separator-query-string sep))))
                     specs)))
        (setf (f90-ts-toc-treesit-spec-separator-cache spec)
              (cons specs compiled))
        compiled))))


(defun f90-ts-toc-treesit--separator-label (sep node)
  "Return the label of NODE as a separator of the specification SEP, or nil.
Nil means that NODE is no separator of SEP: :predicate or :regexp do not accept
it, or no label is found."
  (let ((text   (treesit-node-text node t))
        (regexp (plist-get sep :regexp))
        (pred   (plist-get sep :predicate))
        (label  (plist-get sep :label)))
    (and (or (null pred)
             (funcall pred node))
         (or (null regexp)
             (string-match regexp text))
         (pcase label
           ((pred stringp)   label)
           ((pred integerp)  (match-string label text))
           ((pred functionp) (funcall label node))
           (_ (string-trim (or (and regexp (match-string 1 text))
                               text)))))))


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
             (f90-ts-toc-treesit--comment-starts-line-p node)))))


(defun f90-ts-toc-treesit--separator-table (spec root groups)
  "Return the separators of SPEC under ROOT as a hash table.
The table maps each separator node to a list of its `f90-ts-toc-entry', which
has one element.  GROUPS is the table of `f90-ts-toc-treesit--entity-groups'.
The first specification which accepts a node wins.  The span of the entry is the
trimmed span of the node, like for any non-struct kind.  The buffer must be
widened, see `f90-ts-toc-treesit--node-table'."
  (let ((table (make-hash-table :test 'f90-ts-toc-treesit--node-hash-test)))
    (cl-loop
     for (sep . query) in (f90-ts-toc-treesit--separators-compiled spec)
     do (cl-loop
         for (name . node) in (treesit-query-capture root query)
         for label = (and (eq name 'sep)
                          (not (gethash node table))
                          (f90-ts-toc-treesit--separator-label sep node))
         when (and label
                   (f90-ts-toc-treesit--separator-allowed-p sep node groups))
         do (let ((span (f90-ts-toc-treesit--node-span-trimmed node)))
              (puthash node
                       (list (f90-ts-toc-separator-entry
                              (treesit-node-start node) label
                              (plist-get sep :help) span span))
                       table))))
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
care of this.  Nothing here widens, apart from `f90-ts-toc-treesit--doc-start'."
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
               (unless (gethash node table)
                 (puthash node entries table)))
             separators)
    table))


;;;-----------------------------------------------------------------------------
;;; References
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
        (maphash (lambda (_key buf)
                   (when (buffer-live-p buf) (kill-buffer buf)))
                 f90-ts-toc-treesit--scratch-cache)))))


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
scratch buffer, which runs no mode hooks, so no eglot, and never leaves a
buffer behind in the buffer list; it is cached in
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
          (let ((buf (f90-ts-toc-treesit--scratch-buffer spec file)))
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
;;; Interface of the engine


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


(provide 'f90-ts-toc-treesit)

;;; f90-ts-toc-treesit.el ends here
