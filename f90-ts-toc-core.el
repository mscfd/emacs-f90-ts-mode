;;; f90-ts-toc-core.el --- Core of the f90-ts toc panel: project tracking, toc tree, filter -*- lexical-binding: t; -*-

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

;; The core data structures of the panel, without any window or display code:
;; project identity and change generations, the sparse toc tree, mapping to
;; buffer nodes, filter matching and the association of a source position
;; with a toc entry.
;;
;; Part of the f90-ts toc panel, see `f90-ts-toc.el'.

;;; Code:

(require 'cl-lib)
(require 'treesit)
(require 'project)

(require 'f90-ts-toc-custom)
(require 'f90-ts-toc-auxiliary)
(require 'f90-ts-toc-lang)


;;;-----------------------------------------------------------------------------
;;; Toc query specifications and labels


(cl-defstruct f90-ts-toc-queries-cache
  "Data derived from the toc query specifications of a backend.
SOURCE is the list of specifications, see `f90-ts-toc-lang', which the data was
derived from.  The cache is stale as soon as the backend returns another list,
for example after a constant was redefined by evaluating it again.
ALL is the list of all specifications, PLISTS a hash table mapping a key to its
plist (the first specification of a key wins), and CAPTURE-KEYS an alist
mapping capture symbols to keys.  COMPILED is the compiled tree query, built on
first use by `f90-ts-toc--tree-query'.  The cache is kept in the backend."
  source all plists capture-keys compiled)


(defun f90-ts-toc--queries-cache-build (all)
  "Build a `f90-ts-toc-queries-cache' from the query specifications ALL."
  (let ((plists (make-hash-table :test 'equal)))
    ;; the first specification of a key wins, as with `alist-get'
    (cl-loop
     for (key . plist) in all
     unless (gethash key plists)
     do (puthash key plist plists))
    (make-f90-ts-toc-queries-cache
     :source       all
     :all          all
     :plists       plists
     :capture-keys (cl-loop
                    for (key . plist) in all
                    collect (cons (plist-get plist :capture) key)))))


(defun f90-ts-toc--queries-cache-get ()
  "Return the `f90-ts-toc-queries-cache' of the current backend.
Rebuild it if it is stale."
  (let* ((lang  (f90-ts-toc--lang-require))
         (all   (f90-ts-toc--lang-queries lang))
         (cache (f90-ts-toc-lang-cache lang)))
    (if (and cache
             (eq (f90-ts-toc-queries-cache-source cache) all))
        cache
      (setf (f90-ts-toc-lang-cache lang)
            (f90-ts-toc--queries-cache-build all)))))


(defun f90-ts-toc--queries ()
  "Return the query specifications of the current backend.
The list is shared, so it must not be modified."
  (f90-ts-toc-queries-cache-all (f90-ts-toc--queries-cache-get)))


(defun f90-ts-toc--query-plist (key)
  "Return the plist of the query specification for KEY, or nil.
KEY is a string from `f90-ts-toc--queries'.  If several specifications have the
same key, the first one is used."
  (gethash key
           (f90-ts-toc-queries-cache-plists (f90-ts-toc--queries-cache-get))))


(defun f90-ts-toc--capture-keys ()
  "Return an alist mapping capture symbols to keys for all toc queries.
The alist is computed once and shared, so it must not be modified."
  (f90-ts-toc-queries-cache-capture-keys (f90-ts-toc--queries-cache-get)))


(defun f90-ts-toc--entry-label (key name)
  "Return the display label string for KEY and NAME.
KEY is a string from `f90-ts-toc--queries'.  NAME is the identifier or name
of the entry.
The base label is looked up via :label in the query plist.  If NAME is
non-nil and non-empty it is appended as \"LABEL: NAME\"."
  (let ((label-base (plist-get (f90-ts-toc--query-plist key) :label)))
    (if (and name (not (string-empty-p name)))
        (format "%s: %s" label-base name)
      label-base)))


(defun f90-ts-toc--kind-symbol-label (key)
  "Return the symbol label of kind KEY, or nil if it has no symbol.
This is the symbol of the backend, followed by one space.  The label always has
two characters, independent of the width the font gives to the symbol, so that
the name never touches a symbol which is rendered double width."
  (when-let* ((symbol (f90-ts-toc--kind-prop key :symbol)))
    (concat (if (characterp symbol)
                (char-to-string symbol)
              symbol)
            " ")))


(defun f90-ts-toc--entry-short-label (key name)
  "Return the label for KEY and NAME as used in the toc buffer.
This depends on `f90-ts-toc-label-style':
  `full'   the same as `f90-ts-toc--entry-label'.
  `short'  the short label of the backend, followed by \": NAME\".
  `symbol' the symbol label, see `f90-ts-toc--kind-symbol-label', followed by
           NAME.
A kind without symbol is shown as with `short', a kind without short label as
with `full'."
  (let* ((symbol (and (eq f90-ts-toc-label-style 'symbol)
                      (f90-ts-toc--kind-symbol-label key)))
         (short  (and (not symbol)
                      (memq f90-ts-toc-label-style '(short symbol))
                      (f90-ts-toc--kind-prop key :short)))
         (named  (and name (not (string-empty-p name)))))
    (cond
     (symbol (concat symbol (and named name)))
     ((null short) (f90-ts-toc--entry-label key name))
     (named  (format "%s: %s" short name))
     (t      short))))


;;;-----------------------------------------------------------------------------
;;; Project identity and change generations


(defvar f90-ts-toc--project-generations (make-hash-table :test #'equal)
  "Hash table mapping project keys to their change generation.
Keys are project roots or (:buffer . BUFFER) fallbacks, hence `equal'.")


(cl-defstruct f90-ts-toc-project-cache
  "Result of the last project resolution of a buffer.
RESOLVER is the value of `f90-ts-toc-project-function' and DIRECTORY the
`default-directory' for which PROJECT was resolved.  PROJECT is the project
identifier, or the fallback key (:buffer . BUFFER)."
  resolver directory project)


(defvar-local f90-ts-toc--project-cache nil
  "The `f90-ts-toc-project-cache' of this buffer, or nil.")


(defvar f90-ts-toc--project-buffers (make-hash-table :test #'equal)
  "Hash table mapping each active project-key to a list of tracked buffers.")


(defvar-local f90-ts-toc--tracked-project-key nil
  "The project-key currently registered for this buffer.
The buffer is registered with this key in `f90-ts-toc--project-buffers'.")


(defun f90-ts-toc--register-project-buffer (buf project-key)
  "Register BUF under PROJECT-KEY, moving it if its project-key changed."
  (let ((prev (buffer-local-value 'f90-ts-toc--tracked-project-key buf)))
    (unless (equal prev project-key)
      (when prev
        (f90-ts-toc--unregister-project-buffer buf prev))
      (when project-key
        (puthash project-key
                 (cl-adjoin buf (gethash project-key f90-ts-toc--project-buffers)
                            :test #'eq)
                 f90-ts-toc--project-buffers)
        (with-current-buffer buf
          (setq f90-ts-toc--tracked-project-key project-key))))))


(defun f90-ts-toc--unregister-project-buffer (buf &optional explicit-key)
  "Unregister BUF from EXPLICIT-KEY (or its tracked key) and prune if empty."
  (let* ((key (or explicit-key
                  (buffer-local-value 'f90-ts-toc--tracked-project-key buf)))
         (remaining (and key
                         (delq buf (gethash key f90-ts-toc--project-buffers)))))
    (when key
      (if remaining
          (puthash key remaining f90-ts-toc--project-buffers)
        (remhash key f90-ts-toc--project-buffers)
        (remhash key f90-ts-toc--project-generations)))
    (when (and (buffer-live-p buf)
               (null explicit-key))
      (with-current-buffer buf
        (setq f90-ts-toc--tracked-project-key nil)))))


(defun f90-ts-toc--project (buffer)
  "Return the project identifier of BUFFER, or nil if none is found."
  (pcase f90-ts-toc-project-function
    ('nil nil)
    ('project
     (with-current-buffer buffer
       (when (require 'project nil t)
         (when-let* ((project (project-current nil)))
           (project-root project)))))
    ('projectile
     (with-current-buffer buffer
       (when (require 'projectile nil t)
         (when (fboundp 'projectile-project-root)
           (ignore-errors (projectile-project-root))))))
    ((pred functionp)
     (funcall f90-ts-toc-project-function buffer))
    (_ nil)))


(defun f90-ts-toc--project-key (buffer)
  "Return the generation key for BUFFER.
Resolve the project only once per buffer and per resolver and default
directory pair, so project discovery does not run on every keystroke.  The
result is cached in `f90-ts-toc--project-cache'.  If no project can be
identified, use BUFFER itself as the key.  This does not register BUFFER, see
`f90-ts-toc--register-project-buffer'."
  (if (null f90-ts-toc-project-function)
      (cons :buffer buffer)
    (with-current-buffer buffer
      (let ((resolver f90-ts-toc-project-function)
            (cache    f90-ts-toc--project-cache))
        (if (and cache
                 (eq (f90-ts-toc-project-cache-resolver cache) resolver)
                 (equal (f90-ts-toc-project-cache-directory cache)
                        default-directory))
            (f90-ts-toc-project-cache-project cache)
          (let ((resolved (or (f90-ts-toc--project buffer)
                              (cons :buffer buffer))))
            (setq f90-ts-toc--project-cache
                  (make-f90-ts-toc-project-cache
                   :resolver  resolver
                   :directory default-directory
                   :project   resolved))
            resolved))))))


(defun f90-ts-toc--project-description (project)
  "Return a readable description of PROJECT."
  (if (stringp project) project (format "%s" project)))


(defun f90-ts-toc--project-generation (project-key)
  "Return the change generation for PROJECT-KEY."
  (gethash project-key f90-ts-toc--project-generations 0))


(defun f90-ts-toc--project-changed (project-key)
  "Increment the change generation for PROJECT-KEY."
  (cl-incf (gethash project-key f90-ts-toc--project-generations 0)))


(defun f90-ts-toc--project-cleanup ()
  "Unregister the current buffer from its project key.
The generation of the key is dropped as well if no tracked buffer is left,
which includes the fallback keys of buffers without a project."
  (f90-ts-toc--unregister-project-buffer (current-buffer)))


(defun f90-ts-toc--after-change (&rest _)
  "Increment the project generation after a source edit.
The buffer is registered under its project key, see
`f90-ts-toc--register-project-buffer'."
  (let ((key (f90-ts-toc--project-key (current-buffer))))
    (f90-ts-toc--register-project-buffer (current-buffer) key)
    (f90-ts-toc--project-changed key)))


(defun f90-ts-toc--project-setup ()
  "Initialise project tracking for the current buffer.
The project is resolved lazily, on the first edit or render."
  (add-hook 'after-change-functions
            #'f90-ts-toc--after-change nil t)
  (add-hook 'kill-buffer-hook
            #'f90-ts-toc--project-cleanup nil t))


(defun f90-ts-toc--project-dispose ()
  "Remove project tracking hooks and local cache for the current buffer."
  (remove-hook 'after-change-functions
               #'f90-ts-toc--after-change t)
  (remove-hook 'kill-buffer-hook
               #'f90-ts-toc--project-cleanup t)
  (f90-ts-toc--project-cleanup)
  (setq f90-ts-toc--project-cache nil))


(defun f90-ts-toc--call-in-source-buffers (fn)
  "Call FN without arguments in every source buffer, with it as current buffer.
Source buffers are the ones with a toc backend, see `f90-ts-toc-lang'."
  (cl-loop
   for buf in (buffer-list)
   do (with-current-buffer buf
        (when (f90-ts-toc--lang-supported-p)
          (funcall fn)))))


(defun f90-ts-toc--tracking-enable ()
  "Track edits in all source buffers, existing and future ones.
This is internal and driven by the panel, see `f90-ts-toc--start'.
It is undone by `f90-ts-toc--tracking-disable'."
  (cl-loop
   for hook in (f90-ts-toc--lang-mode-hooks)
   do (add-hook hook #'f90-ts-toc--project-setup))
  (f90-ts-toc--call-in-source-buffers #'f90-ts-toc--project-setup))


(defun f90-ts-toc--tracking-disable ()
  "Stop tracking edits in all source buffers, see `f90-ts-toc--stop'."
  (cl-loop
   for hook in (f90-ts-toc--lang-mode-hooks)
   do (remove-hook hook #'f90-ts-toc--project-setup))
  (f90-ts-toc--call-in-source-buffers #'f90-ts-toc--project-dispose))


;;;-----------------------------------------------------------------------------
;;; TOC tree builder (for use with the toc buffer)


(defvar-local f90-ts-toc--tree-cache-root nil
  "The treesit root node at the time of the last toc tree build.
Used to verify via `treesit-node-eq' whether the cache is still valid.")


(defvar-local f90-ts-toc--tree-cache nil
  "The last generated sparse toc tree.")


(defun f90-ts-toc--tree-query ()
  "Return the compiled query for menu generation, compile it if necessary.
The compiled query is kept in the `f90-ts-toc-queries-cache', so it is
compiled again when the query specifications were redefined."
  (let ((cache (f90-ts-toc--queries-cache-get)))
    (or (f90-ts-toc-queries-cache-compiled cache)
        (setf (f90-ts-toc-queries-cache-compiled cache)
              (treesit-query-compile
               (f90-ts-toc-lang-language (f90-ts-toc--lang-require))
               (mapconcat
                (lambda (entry)
                  (let ((query (plist-get (cdr entry) :query)))
                    ;; wrap each original query with @struct on the outer form
                    ;; Example (in fortran kind is something like subroutine):
                    ;;   (kind (...) @name_kind)
                    ;; becomes:
                    ;;   ((kind (...) @name_kind) @struct)
                    (concat "(" query " @struct)")))
                (f90-ts-toc-queries-cache-all cache)
                "\n"))))))


(defun f90-ts-toc--tree-combine-captures (captures)
  "Pair consecutive (struct name struct name ...) in CAPTURES.
Return a list of triples (name-type struct-node name-node) where name-type
is capture symbol of name and nodes are captured node of struct and name.

In general the captures have exactly one name for a struct.  But in some cases,
it might be possible that there is zero, one or more name captures in the list.
Return a triple for each (struct name_i) pair with name_i being one of the name
nodes after struct.  For a struct without name, return the triple
\(nil struct-node nil), see `f90-ts-toc--anonymous-kind-p'."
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


(defun f90-ts-toc--tree-node-hash-fn (node)
  "Hash function for NODE using its start position."
  (treesit-node-start node))


(define-hash-table-test 'f90-ts-toc--tree-node-hash-test
  #'treesit-node-eq
  #'f90-ts-toc--tree-node-hash-fn)


(defun f90-ts-toc--entity-key (cap-sym struct-node capture-keys)
  "Return the query key for an entity, or nil if it should not be listed.
CAP-SYM is the capture symbol of the name, or nil if the struct has no name.
STRUCT-NODE is the struct node.  CAPTURE-KEYS maps capture symbols to keys.
A struct without name is only listed for an anonymous kind, see
`f90-ts-toc--anonymous-kind-p'.  The :parent property of the query is taken
into account: if present, the parent of STRUCT-NODE must be of one of these
types.  A capture symbol without key is an error, as the queries and
CAPTURE-KEYS are built from the same specifications."
  (let* ((type   (treesit-node-type struct-node))
         (key    (if cap-sym
                     (or (alist-get cap-sym capture-keys)
                         (error "No toc key for capture symbol %s, struct %s"
                                cap-sym struct-node))
                   (and (f90-ts-toc--anonymous-kind-p type)
                        type)))
         (parent (plist-get (and key
                                 (f90-ts-toc--query-plist key))
                            :parent)))
    (and key
         (or (null parent)
             (f90-ts-toc--node-type-p (treesit-node-parent struct-node) parent))
         key)))


(defun f90-ts-toc--prev-sibling (node)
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


(defun f90-ts-toc--comment-starts-line-p (node)
  "Return non-nil if comment NODE is the first thing on its line.
This excludes trailing comments of a statement."
  (let ((pos (treesit-node-start node)))
    (= pos (f90-ts-toc--pos-first-nonspace pos))))


(defun f90-ts-toc--comments-adjacent-p (first second)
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


(defun f90-ts-toc--doc-start (node)
  "Return the start of the doc comments before NODE, or nil.
The doc comments are determined by the previous siblings of NODE, see
`f90-ts-toc--prev-sibling'.  If the previous sibling is a comment, it is a doc
comment, even if there is an empty line between it and NODE.  Further comments
before it are doc comments as well, but only if there is no empty line between
any two of them.  Trailing comments of a statement are not doc comments.
Return the start of the first (topmost) doc comment.  The restriction of the
buffer is ignored."
  (save-excursion
    (save-restriction
      (widen)
      (cl-loop
       for cur  = (f90-ts-toc--prev-sibling node)
       then (f90-ts-toc--prev-sibling cur)
       and last = nil
       then cur
       while (and cur
                  (f90-ts-toc--comment-node-p cur)
                  (f90-ts-toc--comment-starts-line-p cur)
                  (or (null last)
                      (f90-ts-toc--comments-adjacent-p cur last)))
       finally return (when last
                        (treesit-node-start last))))))


(cl-defstruct f90-ts-toc-entry
  "An entry of the sparse toc tree, see `f90-ts-toc--tree-node-table'.
KEY is a type name from `f90-ts-toc--queries'.
NAME is the name of the entry, or nil for an anonymous one.
POS is the start of the name node, or of the struct node if there is no name.
SEPARATOR is the position of the keyword of the struct which separates its
declarations from its procedures, or nil if there is none, see
`f90-ts-toc--separator-pos'.
SPAN is the span (BEG . END) of the struct node used for the registers, see
`f90-ts-toc--node-span-line-bounds'.  For non-struct kinds, see
`f90-ts-toc--non-struct-kind-p', it is the trimmed span.
TRIMMED is the trimmed span of the struct node, see
`f90-ts-toc--node-span-trimmed', which the mark operations use.  An entry
without TRIMMED, for example one made by hand, is treated as if TRIMMED
were SPAN.  DOC-BEG is the start of the doc comments before the struct, see
`f90-ts-toc--doc-start', or nil.  Only structures have DOC-BEG, not the
non-struct kinds."
  key name pos separator span trimmed doc-beg)


(defun f90-ts-toc--tree-entity-groups (root)
  "Group the toc entities under ROOT per struct node.
Return a hash table mapping each struct node to its specs, a list
of (KEY NAME POS) without duplicates, in reverse capture order.  The grouping
is done first, as `f90-ts-toc--separator-pos' needs to know all struct nodes.
ROOT must be the root node of the widened buffer, see
`f90-ts-toc--tree-node-table'."
  (let ((capture-keys (f90-ts-toc--capture-keys))
        (groups (make-hash-table :test 'f90-ts-toc--tree-node-hash-test)))
    (cl-loop
     for (cap-sym struct-node name-node)
     in (f90-ts-toc--tree-combine-captures
         (treesit-query-capture root (f90-ts-toc--tree-query)))
     for key = (f90-ts-toc--entity-key cap-sym struct-node capture-keys)
     when key
     do (cl-pushnew (list key
                          (if name-node
                              (treesit-node-text name-node t)
                            (f90-ts-toc--anonymous-name struct-node))
                          (treesit-node-start (or name-node struct-node)))
                    (gethash struct-node groups)
                    :test #'equal)
     finally return groups)))


(defun f90-ts-toc--tree-make-entries (struct-node specs groups)
  "Return the list of `f90-ts-toc-entry' structs for STRUCT-NODE.
SPECS is the list of specs of STRUCT-NODE in GROUPS, in reverse order, see
`f90-ts-toc--tree-entity-groups'.  Span, separator position and start of doc
comment only depend on STRUCT-NODE, so they are computed once and not per
entry.  Only structures, not non-struct kinds, can have a separator or doc
comments, so those are skipped for non-struct kinds.
The buffer must be widened, see `f90-ts-toc--tree-node-table'."
  (let* ((structure-p (cl-notevery
                       (lambda (spec)
                         (f90-ts-toc--non-struct-kind-p (car spec)))
                       specs))
         (separator (and structure-p
                        (f90-ts-toc--separator-pos
                           struct-node
                           (lambda (node) (gethash node groups)))))
         (doc-beg  (and structure-p
                        (f90-ts-toc--doc-start struct-node)))
         (trimmed  (f90-ts-toc--node-span-trimmed struct-node))
         (span     (if structure-p
                       (f90-ts-toc--node-span-line-bounds struct-node)
                     trimmed)))
    (cl-loop
     for (key name pos) in (reverse specs)
     collect (make-f90-ts-toc-entry
              :key key
              :name name
              :pos pos
              :separator separator
              :span span
              :trimmed trimmed
              :doc-beg (and (not (f90-ts-toc--non-struct-kind-p key))
                            doc-beg)))))


(defun f90-ts-toc--tree-node-table (root)
  "Capture all toc nodes under ROOT using name-struct pairing.
Return a hash table mapping each struct node to a list of `f90-ts-toc-entry'
structs in capture order.  Each entry is constructed once, with its separator
position already set, see `f90-ts-toc--tree-make-entries'.

The buffer must be widened and ROOT must be its root node, as returned by
`treesit-buffer-root-node' while widened.  The parser follows the restriction,
so with a narrowed buffer the spans and positions would be computed against a
different tree than the one the nodes belong to.  `f90-ts-toc--tree-build' takes
care of this.  Nothing here widens, apart from `f90-ts-toc--doc-start'."
  (let ((groups (f90-ts-toc--tree-entity-groups root))
        (table  (make-hash-table :test 'f90-ts-toc--tree-node-hash-test)))
    (cl-loop
     for struct-node being the hash-keys of groups using (hash-values specs)
     do (puthash struct-node
                 (f90-ts-toc--tree-make-entries struct-node specs groups)
                 table))
    table))


(defun f90-ts-toc--tree-cache-valid-p (root)
  "Return non-nil if the cached toc tree was built for ROOT and is current.
ROOT is the root node of the widened buffer.  The cache is in
`f90-ts-toc--tree-cache' and `f90-ts-toc--tree-cache-root'."
  (and f90-ts-toc--tree-cache-root
       f90-ts-toc--tree-cache
       (treesit-node-eq root f90-ts-toc--tree-cache-root)
       (not (treesit-node-check f90-ts-toc--tree-cache-root 'outdated))))


(defun f90-ts-toc--tree-sparse (root)
  "Return the sparse toc tree under ROOT, see `f90-ts-toc--tree-build'.
ROOT must be the root node of the widened buffer, see
`f90-ts-toc--tree-node-table'."
  (let* ((node-table (f90-ts-toc--tree-node-table root))
         ;; accepts the nodes of NODE-TABLE and replaces a raw node by its
         ;; entry list, thus it is predicate and process function
         (entries    (lambda (node)
                       (gethash node node-table))))
    (treesit-induce-sparse-tree root entries entries)))


(defun f90-ts-toc--tree-build ()
  "Build the sparse toc tree for the current buffer.
If the cached tree is still valid, return this.
Otherwise build the tree and cache it along with its root node in
`f90-ts-toc--tree-cache' and `f90-ts-toc--tree-cache-root'.

A sparse node in the tree is a pair (ENTRIES . CHILDREN),
where ENTRIES is a list of `f90-ts-toc-entry' structs as produced by
`f90-ts-toc--tree-node-table'.  CHILDREN is a list of sparse nodes which are
children of the sparse node.
A sparse node with children normally has exactly one entry.  Should it have
more, only the first entry gets the children and the others are shown as
siblings without children, see `f90-ts-toc--buffer-from-sparse-tree'.
For example, the root node usually is not interesting itself but has a list of
children, so ENTRIES=nil but CHILDREN is non-empty."
  ;; always build the tree for the whole buffer, also if it is narrowed.  The
  ;; parser follows the restriction, and widening while nodes of the narrowed
  ;; tree are in use makes them outdated
  (save-restriction
    (widen)
    (let ((root (treesit-buffer-root-node)))
      (unless (f90-ts-toc--tree-cache-valid-p root)
        ;; compute first: if this fails, root and tree of the cache stay paired
        (let ((tree (f90-ts-toc--tree-sparse root)))
          (setq f90-ts-toc--tree-cache-root root)
          (setq f90-ts-toc--tree-cache      tree)))
      f90-ts-toc--tree-cache)))


;;;-----------------------------------------------------------------------------
;;; Model state of the toc buffer


(defvar-local f90-ts-toc--buffer-source nil
  "The source buffer this toc panel was spawned from.")


(defvar-local f90-ts-toc--buffer-nodes nil
  "The toc buffer nodes of the last render, before filtering.
This is used to find out whether the filter hides the section of a position.")


(defvar f90-ts-toc--filter ""
  "The filter string of the toc buffer.
Only entries whose name contains it (or matches it, see
`f90-ts-toc--filter-is-regexp') are shown, besides their parents.  The
empty string shows all entries.  This is the filter for the current source
buffer of the toc buffer.  Each source buffer has its own filter state, see
`f90-ts-toc--source-filter'.")


(defvar f90-ts-toc--filter-is-regexp nil
  "If non-nil, `f90-ts-toc--filter' is an Emacs regexp, otherwise a substring.")


(defvar f90-ts-toc--filter-valid-pattern nil
  "The regexp of the last valid filter, see `f90-ts-toc--filter-pattern'.")


(defvar-local f90-ts-toc--source-filter nil
  "The filter of the toc buffer for this source buffer, or nil if there is none.
It is the cons (STRING . IS-REGEXP) of `f90-ts-toc--filter' and
`f90-ts-toc--filter-is-regexp'.  It is stored here whenever the filter changes,
see `f90-ts-toc--store-filter', and loaded if the toc buffer switches to this
source buffer, see `f90-ts-toc--load-filter'.  So the filter of a buffer is
preserved while another buffer is shown in the toc buffer.")


;;;-----------------------------------------------------------------------------
;;; toc buffer: map sparse tree to toc buffer tree


(cl-defstruct f90-ts-toc-buffer-node
  "A node in the toc buffer tree.
KIND is the type key of the query specification, see `f90-ts-toc--queries',
or \"separator\", which serves as a key.
LABEL is the display string, HELP the (long) tooltip string.
MARKER points into the source buffer.
SPAN is the line based span (BEG . END) of the node in the source buffer, or
nil, see `f90-ts-toc-entry'.  TRIMMED is its trimmed span, or nil.  Both are
valid as long as the source buffer is not modified.
DOC-BEG is the start of the doc comments before the node, or nil.
NAME is the name part of LABEL, which may be shortened, or nil.
CHILDREN is a (possibly empty) list of child nodes.
FOLD is `expanded' or `collapsed' if the user folded the node, nil for the
default of its kind, see `f90-ts-toc--expanded-p'.  It is set from the fold
records when the tree is built, see `f90-ts-toc--fold-restore'."
  kind label marker face children help name span trimmed doc-beg fold)


(defun f90-ts-toc--buffer-node-from-entry (entry &optional children)
  "Build a `f90-ts-toc-buffer-node' from ENTRY and CHILDREN.
ENTRY is a `f90-ts-toc-entry'.
The marker is created in the current buffer, which must be the source buffer."
  (let* ((key  (f90-ts-toc-entry-key entry))
         (name (f90-ts-toc-entry-name entry))
         (pos  (f90-ts-toc-entry-pos entry)))
    (make-f90-ts-toc-buffer-node
     :kind     key
     :label    (f90-ts-toc--entry-short-label key name)
     :name     name
     :help     (f90-ts-toc--entry-label key name)
     :marker   (set-marker (make-marker) pos)
     :span     (f90-ts-toc-entry-span entry)
     :trimmed  (or (f90-ts-toc-entry-trimmed entry)
                   (f90-ts-toc-entry-span entry))
     :doc-beg  (f90-ts-toc-entry-doc-beg entry)
     :face     (f90-ts-toc--entry-face key)
     :children (or children '()))))


(defun f90-ts-toc--buffer-add-separator (entry child-nodes)
  "Return CHILD-NODES of ENTRY, with a separator inserted at the keyword.
The separator is placed before the first child located after the separator
keyword of ENTRY.  Without separator, without a child after it, or if
`f90-ts-toc-contains-label' is nil, return CHILD-NODES unchanged.
The marker is created in the current buffer, which must be the source buffer."
  (let* ((separator (f90-ts-toc-entry-separator entry))
         (index    (and separator f90-ts-toc-contains-label
                        (cl-position-if
                         (lambda (node)
                           (> (marker-position (f90-ts-toc-buffer-node-marker node))
                              separator))
                         child-nodes))))
    (if (null index)
        child-nodes
      (append (cl-subseq child-nodes 0 index)
              (list (make-f90-ts-toc-buffer-node
                     :kind     "separator"
                     :label    f90-ts-toc-contains-label
                     :help     (f90-ts-toc--separator-name)
                     :marker   (set-marker (make-marker) separator)
                     :face     'f90-ts-toc-separator-face
                     :children '()))
              (nthcdr index child-nodes)))))


(defun f90-ts-toc--group-label (kind)
  "Return the label of the entries of the group kind KIND.
It depends on `f90-ts-toc-label-style': the symbol label of KIND followed by
the :label of KIND for `symbol', the short label if there is one for `short',
otherwise the :label.  A group has no name, so there is nothing to append."
  (let* ((label  (f90-ts-toc--kind-prop kind :label))
         (symbol (and (eq f90-ts-toc-label-style 'symbol)
                      (f90-ts-toc--kind-symbol-label kind)))
         (short  (and (not symbol)
                      (memq f90-ts-toc-label-style '(short symbol))
                      (f90-ts-toc--kind-prop kind :short))))
    (cond (symbol (concat symbol label))
          (short  short)
          (t      label))))


(defun f90-ts-toc--buffer-make-group-node (group-kind children)
  "Return a node of GROUP-KIND with the nodes CHILDREN.
Its marker is a copy of the one of the first child.  It has no span, like the
separator, so the commands which need the extent of an entry do not apply.
The marker is created in the source buffer, which is the one of the children."
  (let ((label (f90-ts-toc--group-label group-kind)))
    (make-f90-ts-toc-buffer-node
     :kind     group-kind
     :label    label
     :help     label
     :marker   (copy-marker (f90-ts-toc-buffer-node-marker (car children)))
     :face     (f90-ts-toc--entry-face group-kind)
     :children children)))


(defun f90-ts-toc--partition-runs (items key-fn)
  "Split ITEMS into maximal series of consecutive items with equal KEY-FN value.
Items whose key is nil never join a run: each forms a singleton run.
Return a list of runs, each a non-empty list in original order."
  (let ((runs (seq-reduce
               (lambda (acc item)
                 (let ((key (funcall key-fn item)))
                   (if (and key acc
                            (equal key (funcall key-fn (caar acc))))
                       (cons (cons item (car acc)) (cdr acc))
                     (cons (list item) acc))))
               items nil)))
    (nreverse (mapcar #'reverse runs))))


(defun f90-ts-toc--buffer-group-children (child-nodes)
  "Return CHILD-NODES with grouped entries gathered in group nodes.
A kind with a :group property, see `f90-ts-toc-lang', names the group kind of
its entries.  Each run of consecutive nodes of kinds with the same group kind
becomes the children of one node of that kind, at the place of the run.  Runs
are used rather than all nodes of the group kind, so the nodes stay in source
order, which the association of source positions relies on."
  (let ((group-of (lambda (node)
                    (f90-ts-toc--kind-group
                     (f90-ts-toc-buffer-node-kind node)))))
    (mapcan
     (lambda (run)
       (let ((group (funcall group-of (car run))))
         (if group
             (list (f90-ts-toc--buffer-make-group-node group run))
           run)))
     (f90-ts-toc--partition-runs child-nodes group-of))))


(defun f90-ts-toc--buffer-from-sparse-tree (sparse-node)
  "Convert SPARSE-NODE into a list of toc buffer nodes.
SPARSE-NODE is from `f90-ts-toc--tree-build' and originates in
`f90-ts-toc--tree-node-table'.  It is a pair (ENTRIES . CHILDREN),
where each ENTRY in the list of ENTRIES is a `f90-ts-toc-entry'.
CHILDREN are further sparse nodes of the same shape.

Return a tree of `f90-ts-toc-buffer-node' structs."
  (let* ((entries  (car sparse-node))
         (children (cdr sparse-node)))
    (cond
     ;; root sentinel: no entries, just walk the forest
     ((null entries)
      (cl-mapcan #'f90-ts-toc--buffer-from-sparse-tree children))

     ;; leaf node: one toc buffer node per entry, no children
     ((null children)
      (mapcar #'f90-ts-toc--buffer-node-from-entry entries))

     ;; branch: build the parent node(s) with converted children
     (t
      (let ((child-nodes (cl-mapcan #'f90-ts-toc--buffer-from-sparse-tree
                                    children)))
        ;; there should only be exactly one entry for a non-leaf node,
        ;; be defensive: only the first gets the children
        (cons (f90-ts-toc--buffer-node-from-entry
               (car entries)
               (f90-ts-toc--buffer-add-separator
                (car entries)
                (f90-ts-toc--buffer-group-children child-nodes)))
              (mapcar #'f90-ts-toc--buffer-node-from-entry (cdr entries))))))))


(defun f90-ts-toc--source-tree-nodes (src)
  "Return the toc buffer nodes for the whole content of the source buffer SRC.
That is the sparse tree of SRC mapped to toc buffer nodes, ignoring a
narrowing of SRC."
  (with-current-buffer src
    (save-restriction
      (widen)
      (f90-ts-toc--buffer-from-sparse-tree
       (f90-ts-toc--tree-build)))))



;;;-----------------------------------------------------------------------------
;;; toc buffer: folding

;; An entry with children is expanded or collapsed.  The children of a
;; collapsed entry are not shown, and neither are their descendants, but the
;; state of the descendants is kept, so they look as before when the entry is
;; expanded again.  Without a state set by the user, an entry is expanded
;; unless its kind says otherwise, see `f90-ts-toc--default-expanded-p'.
;;
;; The state of a node is the slot `fold' of the node.  The tree is rebuilt
;; after every change of the source buffer, so the state is also kept in
;; records in the source buffer, one for each node whose state differs from the
;; default.  A record identifies its node by kind and source position: a marker
;; follows the edits, and a rename or a transient parse error does not move the
;; start of a node.  A group node is identified by the position of the entry
;; which holds it and its number among the groups of that kind, since its own
;; position is the one of its first child, which changes if one is inserted
;; before it.  A record without a node is not dropped at once, but kept for
;; `f90-ts-toc-fold-keep-time' seconds: if a node of the same kind appears at
;; its position in that time, it gets the state back.  This covers code which
;; is rewritten in several steps.  After the grace period its marker is
;; released.

(cl-defstruct f90-ts-toc--fold-rec
  "The fold state of a node, kept in the source buffer.
KIND and MARKER identify the node, EXTRA tells apart the group nodes of one
entry, STATE is `expanded' or `collapsed'.  LOST is the time (`float-time')
at which the record had no node for the first time, or nil."
  kind marker state extra lost)


(defvar-local f90-ts-toc--fold-records nil
  "List of the `f90-ts-toc--fold-rec' of this source buffer.")


(defun f90-ts-toc--default-expanded-p (node)
  "Return non-nil if NODE is expanded unless the user folded it.
The :collapsed property of its kind is non-nil, or a predicate that is non-nil
for NODE, if the node is collapsed by default."
  (let ((collapsed (f90-ts-toc--kind-prop
                    (f90-ts-toc-buffer-node-kind node) :collapsed)))
    (not (if (functionp collapsed)
             (funcall collapsed node)
           collapsed))))


(defun f90-ts-toc--expanded-p (node)
  "Return non-nil if NODE is expanded, that is if its children are shown."
  (pcase (f90-ts-toc-buffer-node-fold node)
    ('expanded  t)
    ('collapsed nil)
    (_ (f90-ts-toc--default-expanded-p node))))


(defun f90-ts-toc--visible-children (node)
  "Return the children of NODE which are shown.
These are all children if NODE is expanded, and none otherwise.  An active
filter suspends the folds, so that no match is hidden in a collapsed entry."
  (and (or (f90-ts-toc--filter-pattern)
           (f90-ts-toc--expanded-p node))
       (f90-ts-toc-buffer-node-children node)))


(defun f90-ts-toc--line-hidden-p (node)
  "Return non-nil if NODE has no line of its own in the toc buffer.
That is the case for a node of a kind with the property :hide-expanded, see
`f90-ts-toc-lang', while it is expanded and has children: only its children are
shown, at its own depth.  A collapsed node has a line, which shows the number
of its children.  An active filter suspends the folds, so there the node is
always expanded."
  (and (f90-ts-toc-buffer-node-children node)
       (f90-ts-toc--kind-prop (f90-ts-toc-buffer-node-kind node) :hide-expanded)
       (or (f90-ts-toc--filter-pattern)
           (f90-ts-toc--expanded-p node))
       t))


(defun f90-ts-toc--fold-id (node owner run)
  "Return the identity (KIND POSITION EXTRA) of NODE, see the section above.
OWNER is the node which has NODE as child, or nil.  RUN is the number of NODE
among the group nodes of its kind below OWNER, or nil if it is no group."
  (let* ((group  (and run t))
         (marker (f90-ts-toc-buffer-node-marker
                  (if (and group owner) owner node))))
    (list (f90-ts-toc-buffer-node-kind node)
          (and (markerp marker) (marker-position marker))
          run)))


(defun f90-ts-toc--fold-walk (fn nodes &optional owner)
  "Call FN with each node of NODES and below, parents first.
The arguments are the node, its identity (see `f90-ts-toc--fold-id') and its
owner, the node which has it as child.  OWNER is the owner of NODES."
  (let ((runs (make-hash-table :test #'equal)))
    (cl-loop
     for node in nodes
     do (let* ((kind (f90-ts-toc-buffer-node-kind node))
               (run  (and (f90-ts-toc--group-kind-p kind)
                          (1- (puthash kind (1+ (gethash kind runs 0)) runs)))))
          (funcall fn node (f90-ts-toc--fold-id node owner run) owner)
          (f90-ts-toc--fold-walk
           fn (f90-ts-toc-buffer-node-children node) node)))))


(defun f90-ts-toc--fold-find (marker)
  "Return (NODE ID OWNER OWNER-ID) for the node of `f90-ts-toc--buffer-nodes'.
MARKER is the marker of NODE.  ID and OWNER-ID are the identities of NODE and of
its owner, OWNER is nil for a top level node.  Return nil if there is no such
node.  Must be called with the toc buffer as current buffer.  All nodes are
searched, including those below collapsed ones."
  (let ((ids (make-hash-table :test #'eq)))
    (catch 'found
      (f90-ts-toc--fold-walk
       (lambda (node id owner)
         (puthash node id ids)
         (when (eq (f90-ts-toc-buffer-node-marker node) marker)
           (throw 'found (list node id owner
                               (and owner (gethash owner ids))))))
       f90-ts-toc--buffer-nodes)
      nil)))


(defun f90-ts-toc--fold-rec-matches-p (rec id)
  "Return non-nil if the record REC belongs to the node identity ID."
  (and (equal (f90-ts-toc--fold-rec-kind rec) (nth 0 id))
       (eql (marker-position (f90-ts-toc--fold-rec-marker rec)) (nth 1 id))
       (equal (f90-ts-toc--fold-rec-extra rec) (nth 2 id))))


(defun f90-ts-toc--fold-set (node id expanded)
  "Make NODE, whose identity is ID, expanded if EXPANDED, otherwise collapsed.
The state is kept in the slot of NODE and in the records of the source buffer.
A state which equals the default is not kept, so the node follows its kind
again.  Must be called with the toc buffer as current buffer."
  (let ((state (unless (eq (and expanded t)
                           (and (f90-ts-toc--default-expanded-p node) t))
                 (if expanded 'expanded 'collapsed))))
    (setf (f90-ts-toc-buffer-node-fold node) state)
    (with-current-buffer f90-ts-toc--buffer-source
      (let ((rec (cl-find-if (lambda (r) (f90-ts-toc--fold-rec-matches-p r id))
                             f90-ts-toc--fold-records)))
        (cond
         ((and rec state)
          (setf (f90-ts-toc--fold-rec-state rec) state
                (f90-ts-toc--fold-rec-lost rec) nil))
         (rec
          (set-marker (f90-ts-toc--fold-rec-marker rec) nil)
          (setq f90-ts-toc--fold-records (delq rec f90-ts-toc--fold-records)))
         ((and state (nth 1 id))
          (push (make-f90-ts-toc--fold-rec
                 :kind   (nth 0 id)
                 :marker (copy-marker (nth 1 id))
                 :state  state
                 :extra  (nth 2 id))
                f90-ts-toc--fold-records)))))))


(defun f90-ts-toc--fold-subtree (node id expanded)
  "Expand or collapse NODE, whose identity is ID, and all its descendants.
EXPANDED non-nil expands them.  Only nodes with children have a state."
  (when (f90-ts-toc-buffer-node-children node)
    (f90-ts-toc--fold-set node id expanded))
  (f90-ts-toc--fold-walk
   (lambda (n nid _owner)
     (when (f90-ts-toc-buffer-node-children n)
       (f90-ts-toc--fold-set n nid expanded)))
   (f90-ts-toc-buffer-node-children node)
   node))


(defun f90-ts-toc--fold-reset ()
  "Forget all folds, so every node has the default of its kind again.
Must be called with the toc buffer as current buffer."
  (when (buffer-live-p f90-ts-toc--buffer-source)
    (with-current-buffer f90-ts-toc--buffer-source
      (cl-loop
       for rec in f90-ts-toc--fold-records
       do (set-marker (f90-ts-toc--fold-rec-marker rec) nil))
      (setq f90-ts-toc--fold-records nil)))
  (f90-ts-toc--fold-walk
   (lambda (node _id _owner)
     (setf (f90-ts-toc-buffer-node-fold node) nil))
   f90-ts-toc--buffer-nodes))


(defun f90-ts-toc--fold-rec-id (rec)
  "Return the identity (KIND POS EXTRA) of fold record REC.
Return nil if the marker of REC no longer points anywhere."
  (when-let* ((pos (marker-position (f90-ts-toc--fold-rec-marker rec))))
    (list (f90-ts-toc--fold-rec-kind rec)
          pos
          (f90-ts-toc--fold-rec-extra rec))))


(defun f90-ts-toc--fold-index (records)
  "Return a hash table mapping record identity to the list of RECORDS having it."
  (cl-loop
   with index = (make-hash-table :test #'equal)
   for rec in records
   for id = (f90-ts-toc--fold-rec-id rec)
   when id
   do (push rec (gethash id index))
   finally return index))


(defun f90-ts-toc--fold-rec-age (rec now)
  "Age the unclaimed fold record REC at time NOW.
Return REC, stamped as lost at NOW if it was not yet, as long as it is within
`f90-ts-toc-fold-keep-time'.  Otherwise release its marker and return nil."
  (let ((lost (f90-ts-toc--fold-rec-lost rec)))
    (cond
     ((null lost)
      (setf (f90-ts-toc--fold-rec-lost rec) now)
      rec)
     ((< (- now lost) f90-ts-toc-fold-keep-time)
      rec)
     (t
      (set-marker (f90-ts-toc--fold-rec-marker rec) nil)
      nil))))


(defun f90-ts-toc--fold-claim (node rec)
  "Let NODE take over the fold state of REC, and mark REC as found.
Return REC."
  (setf (f90-ts-toc-buffer-node-fold node) (f90-ts-toc--fold-rec-state rec)
        (f90-ts-toc--fold-rec-lost rec) nil)
  rec)


(defun f90-ts-toc--fold-restore (tree)
  "Give the nodes of the fresh TREE their fold state, and expire old records.
A record is used by the node with its kind and position.  A record without such
a node is kept until `f90-ts-toc-fold-keep-time' seconds have passed since it
was first noticed, so that it can be used again, and then released.  Must be
called with the toc buffer as current buffer.  This is a function of
`f90-ts-toc--nodes-changed-functions'."
  (when (buffer-live-p f90-ts-toc--buffer-source)
    (let* ((now   (float-time))
           (index (f90-ts-toc--fold-index
                   (buffer-local-value 'f90-ts-toc--fold-records
                                       f90-ts-toc--buffer-source)))
           (claimed nil))
      ;; each node claims at most one record of its identity
      (f90-ts-toc--fold-walk
       (lambda (node id _owner)
         (when-let* ((rec (pop (gethash id index))))
           (push (f90-ts-toc--fold-claim node rec) claimed)))
       tree)
      ;; what is left in the index found no node
      (let ((survivors
             (cl-loop
              for bucket being the hash-values of index
              nconc (cl-loop
                     for rec in bucket
                     for kept = (f90-ts-toc--fold-rec-age rec now)
                     when kept
                     collect kept))))
        (with-current-buffer f90-ts-toc--buffer-source
          (setq f90-ts-toc--fold-records
                (nconc claimed survivors)))))))


;;;-----------------------------------------------------------------------------
;;; toc buffer: filter


;; The filter restricts the nodes before they are rendered.  An entry is shown
;; if its name matches the filter, or if one of its descendants is shown, so
;; that the parents of a match give the context.  While a filter is active the
;; folds are suspended, see `f90-ts-toc--visible-children', so a match in a
;; collapsed entry is shown.  The separator is shown if at least one other entry
;; of its parent is shown, before or after it.
(defun f90-ts-toc--regexp-error (text)
  "Return the error message if TEXT is an invalid regexp, otherwise nil.
This is only a question if the filter is a regexp, see
`f90-ts-toc--filter-is-regexp', a substring is always valid."
  (when (and f90-ts-toc--filter-is-regexp
             (not (string-empty-p text)))
    (condition-case err
        (progn (string-match-p text "") nil)
      (invalid-regexp (format "%s" (cadr err))))))


(defun f90-ts-toc--filter-error ()
  "Return the error message if the filter is an invalid regexp, otherwise nil."
  (f90-ts-toc--regexp-error f90-ts-toc--filter))


(defun f90-ts-toc--update-filter-pattern ()
  "Recompute `f90-ts-toc--filter-valid-pattern' from the current filter.
A substring filter is quoted.  While the filter is not a valid regexp, which
is normal while it is being typed, the last valid pattern stays in effect, so
that the panel does not jump between filtered and unfiltered.  The invalid
filter is signalled in the filter line and in the minibuffer, see
`f90-ts-toc--filter-error'.
Call this whenever `f90-ts-toc--filter' or `f90-ts-toc--filter-is-regexp'
changes."
  (cond
   ((string-empty-p f90-ts-toc--filter)
    (setq f90-ts-toc--filter-valid-pattern nil))
   ((f90-ts-toc--filter-error)
    ;; keep the last valid pattern
    nil)
   (t
    (setq f90-ts-toc--filter-valid-pattern
          (if f90-ts-toc--filter-is-regexp
              f90-ts-toc--filter
            (regexp-quote f90-ts-toc--filter))))))


(defun f90-ts-toc--filter-pattern ()
  "Return the regexp which the entries must match, or nil if there is no filter.
This is a pure getter, the pattern is updated by
`f90-ts-toc--update-filter-pattern'."
  f90-ts-toc--filter-valid-pattern)


(defun f90-ts-toc--filter-match-p (node regexp)
  "Return non-nil if the name of toc buffer NODE matches REGEXP.
Case is ignored.  A node without name does not match."
  (let ((name (f90-ts-toc-buffer-node-name node))
        (case-fold-search t))
    (and name
         (condition-case nil
             (string-match-p regexp name)
           (error nil))        ; e.g. regexp stack overflow
         t)))


(defun f90-ts-toc--node-path (node parent-path)
  "Return the path of toc buffer NODE below PARENT-PATH."
  (append parent-path
          (list (cons (f90-ts-toc-buffer-node-kind node)
                      (f90-ts-toc-buffer-node-name node)))))


(defun f90-ts-toc--filter-nodes (nodes regexp)
  "Return the list NODES of toc buffer nodes restricted to matches of REGEXP.
A node is kept if its name matches or if it has a kept child.  Kept nodes are
copies, with their children restricted in the same way, and the nodes of NODES
are not changed.  The folds do not matter, see `f90-ts-toc--visible-children'.
The separator is kept if there is at least one other kept node in NODES, before
or after it, and dropped otherwise.  The copies share the markers of the
original nodes.  A group node has no name, so it is only kept for its children."
  (let ((kept
         (cl-loop
          for node in nodes
          for kind = (f90-ts-toc-buffer-node-kind node)
          for children = (f90-ts-toc--filter-nodes
                          (f90-ts-toc-buffer-node-children node) regexp)
          when (or children
                   (equal kind "separator")
                   (f90-ts-toc--filter-match-p node regexp))
          collect (let ((copy (copy-f90-ts-toc-buffer-node node)))
                    (setf (f90-ts-toc-buffer-node-children copy) children)
                    copy))))
    ;; a separator on its own tells nothing
    (if (cl-every (lambda (node)
                    (equal (f90-ts-toc-buffer-node-kind node) "separator"))
                  kept)
        nil
      kept)))


(defun f90-ts-toc--flatten-nodes (nodes)
  "Return the list of the nodes in NODES and their descendants in source order.
The children of collapsed nodes are left out, as they are not rendered, see
`f90-ts-toc--visible-children'.  So are the nodes without a line, see
`f90-ts-toc--line-hidden-p'.  Only their children are in the list."
  (seq-mapcat
   (lambda (node)
     (let ((children (f90-ts-toc--flatten-nodes
                      (f90-ts-toc--visible-children node))))
       ;; the node followed by its flattened children
       (if (f90-ts-toc--line-hidden-p node)
           children
         (cons node children))))
   nodes))


(defun f90-ts-toc--buffer-hidden-position-p (pos)
  "Return non-nil if the filter hides the entry of source position POS.
The entry of POS is the one which is associated with POS without filter, see
`f90-ts-toc--associated-entry'.  It may be a structure, a single statement
entry or a separator, and it is hidden if the filter does not show it, whether
its parent is shown or not.  So the position of a hidden variable or of the gap
behind a hidden procedure is hidden, too.  Without filter, nothing is hidden by
it.  Nothing is hidden if filtered entries are dimmed, see
`f90-ts-toc-filter-dim'.  Must be called with the toc buffer as current
buffer."
  (when-let* (((not f90-ts-toc-filter-dim))
              (regexp (f90-ts-toc--filter-pattern))
              (nodes  (f90-ts-toc--flatten-nodes f90-ts-toc--buffer-nodes))
              (owner  (f90-ts-toc--associated-entry
                       (mapcar
                        (lambda (node)
                          (f90-ts-toc--association-item
                           node
                           (f90-ts-toc-buffer-node-marker node)
                           (f90-ts-toc-buffer-node-doc-beg node)
                           (f90-ts-toc-buffer-node-kind node)
                           (f90-ts-toc-buffer-node-span node)))
                        nodes)
                       pos)))
    ;; the copies of the filter share the markers of the original nodes
    (not (cl-find (f90-ts-toc-buffer-node-marker owner)
                  (f90-ts-toc--flatten-nodes
                   (f90-ts-toc--filter-nodes f90-ts-toc--buffer-nodes regexp))
                  :key #'f90-ts-toc-buffer-node-marker
                  :test #'eq))))


;;;-----------------------------------------------------------------------------
;;; Source position to toc entry association


(defun f90-ts-toc--source-line-bounds (pos)
  "Return (BOL . EOL) of the line of POS in the source buffer of the toc buffer.
Must be called with the toc buffer as current buffer."
  (with-current-buffer f90-ts-toc--buffer-source
    (save-excursion
      (goto-char pos)
      (cons (line-beginning-position) (line-end-position)))))


(defun f90-ts-toc--association-item (id marker doc kind &optional span)
  "Return the element for `f90-ts-toc--associated-entry' of an entry.
ID identifies the entry, MARKER is its marker, DOC the start of its doc
comments or nil, and KIND its kind.  SPAN is the span (BEG . END) of the
entry, or nil, see `f90-ts-toc-buffer-node'.  It is used for the entries of
non-struct kinds, which share the span of their statement.  The element is
\(ID MPOS DOC KIND SPAN), where MPOS is the position of MARKER, or nil if
MARKER does not point anywhere."
  (list id (and marker (marker-position marker)) doc kind span))


(defun f90-ts-toc--associated-entry (entries pos)
  "Find the entry in ENTRIES which is associated with source position POS.
ENTRIES is a list in the order of the source of elements made by
`f90-ts-toc--association-item', that is (ID MPOS DOC KIND SPAN), where MPOS is
the marker position of the entry or nil, DOC the start of its doc comments or
nil, KIND its kind and SPAN its span or nil.  Entries without MPOS are
ignored.  Return the ID of the associated entry, or nil if ENTRIES is empty.
The rules are described in `f90-ts-toc--buffer-associated-line'.  An entry of
kind \"separator\" is only associated with a position on its own line, behind
it the entry which holds it is.
Must be called with the toc buffer as current buffer."
  (pcase-let* ((`(,bol . ,eol) (f90-ts-toc--source-line-bounds pos))
               ;; entries with a live marker, up to the line of POS.  Doc
               ;; comments are part of the entry, so it starts before its name.
               (eligible
                (seq-take-while
                 (pcase-lambda (`(,_ ,mpos ,doc . ,_))
                   (<= (or (and f90-ts-toc-include-doc-comments
                                doc)
                           mpos)
                       eol))
                 (seq-filter #'cadr entries)))
               ;; non-struct entries only count on the line of POS
               (on-line
                (seq-filter
                 (pcase-lambda (`(,_ ,mpos ,_ ,kind . ,_))
                   (and (f90-ts-toc--non-struct-kind-p kind) (>= mpos bol)))
                 eligible))
               ;; A line of POS without a name of its own, which continues a
               ;; statement (after `&', before the name, or a comment line
               ;; inside of it), belongs to the entries of that statement.
               ;; The last of them before POS is used, or the first one if the
               ;; names all come later.
               (statement
                (and (null on-line)
                     (seq-filter
                      (pcase-lambda (`(,_ ,_ ,_ ,kind ,span))
                        (and span
                             (f90-ts-toc--non-struct-kind-p kind)
                             (<= (car span) eol)
                             (>= (cdr span) bol)))
                      (seq-filter #'cadr entries))))
               (continued
                (and statement
                     (or (car (last (seq-filter (lambda (e) (<= (nth 1 e) pos))
                                                statement)))
                         (car statement))))
               ;; the first one on the line also captures positions before it
               (winners
                (append (take 1 on-line)
                        (seq-filter (lambda (e) (<= (nth 1 e) pos))
                                    (cdr on-line)))))
    ;; The last eligible entry wins.  Point before the first entry: use it.
    ;; A separator is only associated with positions on its own line.  Behind
    ;; it, up to the next entry, the position belongs to the entry which holds
    ;; the separator, that is the innermost entry before it whose span covers it.
    (let ((winner (car (last (seq-filter
                              (pcase-lambda ((and entry `(,_ ,_ ,_ ,kind . ,_)))
                                (or (not (f90-ts-toc--non-struct-kind-p kind))
                                    (memq entry winners)))
                              eligible)))))
      (or (car continued)
          (when winner
            (pcase-let ((`(,id ,mpos ,_ ,kind . ,_) winner))
              (if (and (equal kind "separator")
                       (not (<= bol mpos eol)))
                  (or (car (car (last
                                 (seq-filter
                                  (pcase-lambda (`(,_ ,epos ,_ ,ekind ,span))
                                    (and span
                                         (not (equal ekind "separator"))
                                         (< epos mpos)
                                         (<= (car span) mpos)
                                         (>= (cdr span) mpos)))
                                  eligible))))
                      id)
                id)))
          (caar entries)))))


;;;-----------------------------------------------------------------------------
;;; toc buffer: filter per source buffer


(defun f90-ts-toc--store-filter ()
  "Store the current filter in the source buffer of the toc buffer.
Must be called with the toc buffer as current buffer."
  (when (buffer-live-p f90-ts-toc--buffer-source)
    (let ((state (cons f90-ts-toc--filter f90-ts-toc--filter-is-regexp)))
      (with-current-buffer f90-ts-toc--buffer-source
        (setq f90-ts-toc--source-filter state)))))


(defun f90-ts-toc--load-filter (src)
  "Load the filter stored in the source buffer SRC into the TOC state."
  (let ((state (buffer-local-value 'f90-ts-toc--source-filter src)))
    (setq f90-ts-toc--filter               (or (car state) "")
          f90-ts-toc--filter-is-regexp     (cdr state)
          f90-ts-toc--filter-valid-pattern nil)))


(provide 'f90-ts-toc-core)

;;; f90-ts-toc-core.el ends here
