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
This is the symbol from `f90-ts-toc-symbol-labels' or else the one of the
backend, followed by one space.  The label always has two characters,
independent of the width the font gives to the symbol, so that the name never
touches a symbol which is rendered double width."
  (when-let* ((symbol (or (alist-get key f90-ts-toc-symbol-labels nil nil
                                     #'string=)
                          (f90-ts-toc--kind-prop key :symbol))))
    (concat (if (characterp symbol) (char-to-string symbol) symbol) " ")))


(defun f90-ts-toc--entry-short-label (key name)
  "Return the label for KEY and NAME as used in the toc buffer.
This depends on `f90-ts-toc-label-style':
  `full'   the same as `f90-ts-toc--entry-label'.
  `short'  the short label from `f90-ts-toc-short-labels' or else the one of
           the backend, followed by \": NAME\".
  `symbol' the symbol label, see `f90-ts-toc--kind-symbol-label', followed by
           NAME.
A kind without symbol is shown as with `short', a kind without short label as
with `full'."
  (let* ((symbol (and (eq f90-ts-toc-label-style 'symbol)
                      (f90-ts-toc--kind-symbol-label key)))
         (short  (and (not symbol)
                      (memq f90-ts-toc-label-style '(short symbol))
                      (or (alist-get key f90-ts-toc-short-labels nil nil
                                     #'string=)
                          (f90-ts-toc--kind-prop key :short))))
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
CHILDREN is a (possibly empty) list of child nodes."
  kind label marker face children help name span trimmed doc-beg)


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
               (f90-ts-toc--buffer-add-separator (car entries) child-nodes))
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
;;; toc buffer: filter


;; The filter restricts the nodes before they are rendered.  An entry is shown
;; if its name matches the filter, or if one of its descendants is shown, so
;; that the parents of a match give the context.  Entries hidden by a local
;; switch, see `:switch' in `f90-ts-toc-lang', stay hidden.  The separator is
;; shown if at least one other entry of its parent is shown, before or after it.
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


(defun f90-ts-toc--filter-nodes (nodes regexp &optional path)
  "Return the list NODES of toc buffer nodes restricted to matches of REGEXP.
PATH is the path of the parent of NODES, nil at the top level.
A node is kept if its name matches or if it has a kept child.  Kept nodes are
copies, with their children restricted in the same way, and the nodes of NODES
are not changed.  The separator is kept if there is at least one
other kept node in NODES, before or after it, and dropped otherwise.  The
copies share the markers of the original nodes."
  (let ((kept
         (cl-loop
          for node in nodes
          for kind = (f90-ts-toc-buffer-node-kind node)
          for hidden = (f90-ts-toc--kind-hidden-p kind path)
          for children = (and (not hidden)
                              (f90-ts-toc--filter-nodes
                               (f90-ts-toc-buffer-node-children node) regexp
                               (f90-ts-toc--node-path node path)))
          when (and (not hidden)
                    (or children
                        (equal kind "separator")
                        (f90-ts-toc--filter-match-p node regexp)))
          collect (let ((copy (copy-f90-ts-toc-buffer-node node)))
                    (setf (f90-ts-toc-buffer-node-children copy) children)
                    copy))))
    ;; a separator on its own tells nothing
    (if (cl-every (lambda (node)
                    (equal (f90-ts-toc-buffer-node-kind node) "separator"))
                  kept)
        nil
      kept)))


(defun f90-ts-toc--flatten-nodes (nodes &optional path)
  "Return the list of the nodes in NODES and their descendants in source order.
PATH is the path of the parent of NODES, nil at the top level.  Nodes hidden
by a local switch are left out together with their children, as they are not
rendered, see `f90-ts-toc--buffer-render-nodes'."
  (seq-mapcat
   (lambda (node)
     (unless (f90-ts-toc--kind-hidden-p
              (f90-ts-toc-buffer-node-kind node) path)
       ;; if visible, return a list containing the node followed by its
       ;; flattened children
       (cons node
             (f90-ts-toc--flatten-nodes
              (f90-ts-toc-buffer-node-children node)
              (f90-ts-toc--node-path node path)))))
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
                           (f90-ts-toc-buffer-node-kind node)))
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


(defun f90-ts-toc--association-item (id marker doc kind)
  "Return the element for `f90-ts-toc--associated-entry' of an entry.
ID identifies the entry, MARKER is its marker, DOC the start of its doc
comments or nil, and KIND its kind.  The element is (ID MPOS DOC KIND), where
MPOS is the position of MARKER, or nil if MARKER does not point anywhere."
  (list id (and marker (marker-position marker)) doc kind))


(defun f90-ts-toc--associated-entry (entries pos)
  "Find the entry in ENTRIES which is associated with source position POS.
ENTRIES is a list in the order of the source of elements made by
`f90-ts-toc--association-item', that is (ID MPOS DOC KIND), where MPOS is the
marker position of the entry or nil, DOC the start of its doc comments or nil,
and KIND its kind.  Entries without MPOS are ignored.  Return the ID of the
associated entry, or nil if ENTRIES is empty.  The rules are described in
`f90-ts-toc--buffer-associated-line'.
Must be called with the toc buffer as current buffer."
  (pcase-let* ((`(,bol . ,eol) (f90-ts-toc--source-line-bounds pos))
               ;; entries with a live marker, up to the line of POS.  Doc
               ;; comments are part of the entry, so it starts before its name.
               (eligible
                (seq-take-while
                 (pcase-lambda (`(,_ ,mpos ,doc ,_))
                   (<= (or (and f90-ts-toc-include-doc-comments doc) mpos) eol))
                 (seq-filter #'cadr entries)))
               ;; non-struct entries only count on the line of POS
               (on-line
                (seq-filter
                 (pcase-lambda (`(,_ ,mpos ,_ ,kind))
                   (and (f90-ts-toc--non-struct-kind-p kind) (>= mpos bol)))
                 eligible))
               ;; the first one on the line also captures positions before it
               (winners
                (append (take 1 on-line)
                        (seq-filter (lambda (e) (<= (nth 1 e) pos))
                                    (cdr on-line)))))
    ;; The last eligible entry wins.  Point before the first entry: use it.
    (or (caar (last (seq-filter
                     (pcase-lambda ((and entry `(,_ ,_ ,_ ,kind)))
                       (or (not (f90-ts-toc--non-struct-kind-p kind))
                           (memq entry winners)))
                     eligible)))
        (caar entries))))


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
