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
(require 'project)

(require 'f90-ts-toc-custom)
(require 'f90-ts-toc-auxiliary)
(require 'f90-ts-toc-lang)


;;;-----------------------------------------------------------------------------
;;; Labels


(defun f90-ts-toc--entry-label (key name)
  "Return the display label string for KEY and NAME.
KEY is a kind, see `f90-ts-toc-lang'.  NAME is the identifier or name
of the entry.
The base label is the :label of the kind.  If NAME is
non-nil and non-empty it is appended as \"LABEL: NAME\"."
  (let ((label-base (f90-ts-toc--kind-prop key :label)))
    (if (and name (not (string-empty-p name)))
        (format "%s: %s" label-base name)
      label-base)))


(defun f90-ts-toc--kind-symbol-label (key)
  "Return the symbol label of kind KEY, or nil if it has no symbol.
This is the symbol of the backend, followed by one space.  The label always has
two characters, independent of the width the font gives to the symbol.  The
space carries the property `f90-ts-toc-symbol-pad', which makes the renderer
stretch it so that symbol and space together are as wide as \"xx\", see
`f90-ts-toc--fix-symbol-width'.  This keeps a small gap between the symbol and
the name, whatever the width of the symbol glyph and the font is."
  (when-let* ((symbol (f90-ts-toc--kind-prop key :symbol)))
    (concat (if (characterp symbol)
                (char-to-string symbol)
              symbol)
            (propertize " " 'f90-ts-toc-symbol-pad t))))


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


(defvar-local f90-ts-toc--tree-cache nil
  "The last sparse toc tree of this buffer with its stamp, or nil.
This is the cons (STAMP . TREE).  STAMP is the stamp of the backend at the time
the tree was built, see `f90-ts-toc-lang'.  Set it to nil to drop the tree.")


(defun f90-ts-toc--tree-build ()
  "Build the sparse toc tree for the current buffer.
If the cached tree is still valid, return this.
Otherwise call the tree function of the backend, see `f90-ts-toc-lang', and
cache the tree along with the stamp of the backend in `f90-ts-toc--tree-cache'.

A sparse node in the tree is a pair (ENTRIES . CHILDREN),
where ENTRIES is a list of `f90-ts-toc-entry' structs.  CHILDREN is a list of
sparse nodes which are children of the sparse node.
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
    (let* ((lang  (f90-ts-toc--lang-require))
           (stamp (f90-ts-toc--lang-stamp lang)))
      (if (and f90-ts-toc--tree-cache
               (f90-ts-toc--lang-stamp-equal
                lang (car f90-ts-toc--tree-cache) stamp))
          (cdr f90-ts-toc--tree-cache)
        ;; build first: if this fails, stamp and tree of the cache stay paired
        (let ((tree (funcall (f90-ts-toc--lang-tree-fn lang))))
          (setq f90-ts-toc--tree-cache (cons stamp tree))
          tree)))))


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
KIND is the key of the kind, see `f90-ts-toc-lang',
or `f90-ts-toc--separator-kind', which serves as a key.
LABEL is the display string, HELP the (long) tooltip string.
MARKER points into the source buffer.
TRIMMED is the trimmed span (BEG . END) of the node in the source buffer, or
nil, and EXPANDED its expanded span, or nil, see `f90-ts-toc-entry'.  SPAN is
the line based span, derived from TRIMMED when the node is made, see
`f90-ts-toc--line-span'.  All three are valid as long as the source buffer is
not modified.
NAME is the name part of LABEL, which may be shortened, or nil.
CHILDREN is a (possibly empty) list of child nodes.
FOLD is `expanded' or `collapsed' if the user folded the node, nil for the
default of its kind, see `f90-ts-toc--expanded-p'.  It is set from the fold
records when the tree is built, see `f90-ts-toc--fold-restore'."
  kind label marker face children help name span trimmed expanded fold)


(defun f90-ts-toc--line-span (trimmed)
  "Return the line based span (BEG . END) of the structure span TRIMMED, or nil.
The span starts at the beginning of the line of the start of TRIMMED and ends at
the end of the line of its end.  The current buffer must be the source buffer,
the restriction is ignored."
  (when trimmed
    (save-excursion
      (save-restriction
        (widen)
        (cons (progn (goto-char (car trimmed))
                     (line-beginning-position))
              (progn (goto-char (cdr trimmed))
                     (line-end-position)))))))


(defun f90-ts-toc--buffer-node-from-entry (entry &optional children)
  "Build a `f90-ts-toc-buffer-node' from ENTRY and CHILDREN.
ENTRY is a `f90-ts-toc-entry'.  The text of a separator is the label of ENTRY,
the one of any other entry is made of its kind and name.
The marker is created in the current buffer, which must be the source buffer."
  (let* ((key   (f90-ts-toc-entry-key entry))
         (name  (f90-ts-toc-entry-name entry))
         (pos   (f90-ts-toc-entry-pos entry))
         (label (f90-ts-toc-entry-label entry))
         (trimmed (f90-ts-toc-entry-trimmed entry))
         (separator (f90-ts-toc--separator-kind-p key)))
    (make-f90-ts-toc-buffer-node
     :kind     key
     :label    (if separator
                   label
                 (f90-ts-toc--entry-short-label key name))
     :name     name
     :help     (if separator
                   (or (f90-ts-toc-entry-help entry) label)
                 (f90-ts-toc--entry-label key name))
     :marker   (set-marker (make-marker) pos)
     ;; the registers and indicators see whole lines of a structure, but only
     ;; the statement itself for the kinds made from a single statement
     :span     (if (f90-ts-toc--non-struct-kind-p key)
                   trimmed
                 (f90-ts-toc--line-span trimmed))
     :trimmed  trimmed
     :expanded (f90-ts-toc-entry-expanded entry)
     :face     (f90-ts-toc--entry-face key)
     :children (or children '()))))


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
Its marker is a copy of the one of the first child.  It has no span, so the
commands which need the extent of an entry do not apply.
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
SPARSE-NODE is from `f90-ts-toc--tree-build'.  It is a pair
\(ENTRIES . CHILDREN), where each ENTRY in the list of ENTRIES is a
`f90-ts-toc-entry'.  CHILDREN are further sparse nodes of the same shape.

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
               (f90-ts-toc--buffer-group-children child-nodes))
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
These are all children if NODE is expanded, and none otherwise.  The folds
matter with an active filter as well.  For these, only a visible entry can
match, see `f90-ts-toc--filter-nodes'."
  (and (f90-ts-toc--expanded-p node)
       (f90-ts-toc-buffer-node-children node)))


(defun f90-ts-toc--line-hidden-p (node)
  "Return non-nil if NODE has no line of its own in the toc buffer.
That is the case for a node of a kind with the property :hide-expanded, see
`f90-ts-toc-lang', while it is expanded and has children: only its children are
shown, at its own depth.  A collapsed node has a line, which shows the number
of its children."
  (and (f90-ts-toc-buffer-node-children node)
       (f90-ts-toc--kind-prop (f90-ts-toc-buffer-node-kind node) :hide-expanded)
       (f90-ts-toc--expanded-p node)
       t))


(defun f90-ts-toc--fold-id (node owner run)
  "Return the identity (KIND POSITION EXTRA) of NODE, see the section above.
OWNER is the node which has NODE as child, or nil.  RUN is the number of NODE
among the group nodes of its kind below OWNER, or nil if it is no group.
The position of a group is the one of its owner, never its own, which is the
one of its first child and moves if a child is inserted before it.  A group
without owner has no position, so no record is kept for it."
  (let* ((group  (and run t))
         (marker (cond ((not group) (f90-ts-toc-buffer-node-marker node))
                       (owner       (f90-ts-toc-buffer-node-marker owner)))))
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
;; toc buffer: filter

;; The filter restricts the nodes before they are rendered, or, with
;; `f90-ts-toc-filter-dim-hide', decides which lines are dimmed.  An entry is
;; shown if its line matches the filter, see `f90-ts-toc--filter-line-match-p'.
;; Either its name matches, or (for a collapsed entry) an entry below it.  An
;; entry is shown as well if one of its descendants is shown, so that the
;; parents of a match give the context.  The folds stay in effect, see
;; `f90-ts-toc--visible-children'.  A separator is an entry like any other, but
;; it has no name: it is shown only if its label matches, and never because
;; of its neighbours.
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
  "Return non-nil if toc buffer NODE matches REGEXP.
Case is ignored.  A node matches through its name, a separator, which has no
name, through its label.  A node without a name does not match."
  (let ((name (if (f90-ts-toc--separator-kind-p
                   (f90-ts-toc-buffer-node-kind node))
                  (f90-ts-toc-buffer-node-label node)
                (f90-ts-toc-buffer-node-name node)))
        (case-fold-search t))
    (and name
         (condition-case nil
             (string-match-p regexp name)
           (error nil))        ; e.g. regexp stack overflow
         t)))


(defun f90-ts-toc--filter-subtree-match-p (nodes regexp)
  "Return non-nil if a node of NODES or below matches REGEXP.
The folds do not matter: a match below a collapsed entry is found, too, since
the entry stands for what is below it."
  (cl-loop
   for node in nodes
   thereis (or (f90-ts-toc--filter-match-p node regexp)
               (f90-ts-toc--filter-subtree-match-p
                (f90-ts-toc-buffer-node-children node) regexp))))


(defun f90-ts-toc--filter-line-match-p (node regexp)
  "Return non-nil if the line of toc buffer NODE matches REGEXP.
That is so if the name of NODE matches.  A collapsed node with children stands
for the entries below it, since their lines are not shown, so its line matches
if any of them matches: it is kept by the filter and not dimmed, see
`f90-ts-toc-filter-dim-hide'.  An expanded node matches only through its name;
its children are filtered on their own."
  (or (f90-ts-toc--filter-match-p node regexp)
      (and (f90-ts-toc-buffer-node-children node)
           (not (f90-ts-toc--expanded-p node))
           (f90-ts-toc--filter-subtree-match-p
            (f90-ts-toc-buffer-node-children node) regexp))))


(defun f90-ts-toc--node-path (node parent-path)
  "Return the path of toc buffer NODE below PARENT-PATH."
  (append parent-path
          (list (cons (f90-ts-toc-buffer-node-kind node)
                      (f90-ts-toc-buffer-node-name node)))))


(defun f90-ts-toc--filter-nodes (nodes regexp)
  "Return the list NODES of toc buffer nodes restricted to matches of REGEXP.
A node is kept if its line matches, see `f90-ts-toc--filter-line-match-p': the
name matches, or, for a collapsed node with children, an entry below it, since
its line stands for them.  A node is kept as well if one of its visible
children is kept, so the parents of a match give the context.  The folds stay
in effect: the children of a collapsed node are not looked at, so a match
below a collapsed entry is only shown through the line of the entry, see
`f90-ts-toc--visible-children'.  Kept nodes are copies, the visible children
of an expanded one restricted in the same way, and the nodes of NODES are not
changed.  The children of a collapsed copy are the original ones, since they
are not shown anyway and the fold indicator counts them, see
`f90-ts-toc--fold-count'.  A separator is kept only if its label matches, see
`f90-ts-toc--filter-match-p'.  The copies share the markers of the original
nodes.  A group node has no name, so it is only kept for its children."
  (cl-loop
   for node in nodes
   for expanded = (f90-ts-toc--expanded-p node)
   for children = (if expanded
                      (f90-ts-toc--filter-nodes
                       (f90-ts-toc--visible-children node) regexp)
                    ;; a collapsed node shows the count of all its
                    ;; entries, its children stay as they are
                    (f90-ts-toc-buffer-node-children node))
   when (or (and expanded children)
            (f90-ts-toc--filter-line-match-p node regexp))
   collect (let ((copy (copy-f90-ts-toc-buffer-node node)))
             (setf (f90-ts-toc-buffer-node-children copy) children)
             copy)))


(defun f90-ts-toc--filter-shown-markers (nodes regexp)
  "Return a hash table telling which lines the filter shows for REGEXP.
These are the lines which `f90-ts-toc--filter-nodes' keeps, namely
the matching entries, including the separators whose label matches, and their
ancestors.  All lines associated with NODES and their descendents are
filtered.  The keys of the table, indexed by marker, are the lines of the
panel with REGEXP as filter and without `f90-ts-toc-filter-dim-hide'.
The table is empty if the filter shows no lines.  See
`f90-ts-toc--buffer-render', which dims the other lines instead of
removing them."
  (let ((markers (make-hash-table :test #'eq)))
    (cl-loop
     for node in (f90-ts-toc--flatten-nodes
                  (f90-ts-toc--filter-nodes nodes regexp))
     do (puthash (f90-ts-toc-buffer-node-marker node) t markers))
    markers))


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
it.  Dimmed entries, see `f90-ts-toc-filter-dim-hide', are hidden as well.  The
point in the panel never stays on them.  Must be called with the toc buffer as
current buffer."
  (when-let* ((regexp (f90-ts-toc--filter-pattern))
              (nodes  (f90-ts-toc--flatten-nodes f90-ts-toc--buffer-nodes))
              (owner  (f90-ts-toc--associated-entry
                       (mapcar
                        (lambda (node)
                          (f90-ts-toc--association-item
                           node
                           (f90-ts-toc-buffer-node-marker node)
                           (f90-ts-toc--structure-beg
                            (f90-ts-toc-buffer-node-kind node)
                            (f90-ts-toc-buffer-node-trimmed node)
                            (f90-ts-toc-buffer-node-expanded node))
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


(defun f90-ts-toc--structure-beg (kind trimmed expanded)
  "Return the start of the structure of KIND for the association, or nil.
A structure starts where its trimmed span TRIMMED starts, which is before its
name if the structure has more in front of it, like the decorators of a Python
function.  It starts at the start of its expanded span EXPANDED, if there is
one, so a doc comment belongs to the entry below it.  The backend decides
whether there is one, see `f90-ts-toc-include-doc-comments'.  The entries of
non-struct kinds, which are associated by their position on a line, have no
such start, and neither has an entry without a trimmed span."
  (and trimmed
       (not (f90-ts-toc--non-struct-kind-p kind))
       (car (or expanded trimmed))))


(defun f90-ts-toc--association-item (id marker beg kind &optional span)
  "Return the element for `f90-ts-toc--associated-entry' of an entry.
ID identifies the entry, MARKER is its marker, BEG the start of its structure
or nil, see `f90-ts-toc--structure-beg', and KIND its kind.  SPAN is the span
\(BEG . END) of the entry, or nil, see `f90-ts-toc-buffer-node'.  It is used
for the entries of non-struct kinds, which share the span of their statement.
The element is (ID MPOS BEG KIND SPAN), where MPOS is the position of MARKER, or
nil if MARKER does not point anywhere.  An entry without BEG starts at MPOS."
  (list id (and marker (marker-position marker)) beg kind span))


(defun f90-ts-toc--associated-entry (entries pos)
  "Find the entry in ENTRIES which is associated with source position POS.
ENTRIES is a list in the order of the source of elements made by
`f90-ts-toc--association-item', that is (ID MPOS BEG KIND SPAN), where MPOS is
the marker position of the entry or nil, BEG the start of its structure or
nil, KIND its kind and SPAN its span or nil.  Entries without MPOS are
ignored.  Return the ID of the associated entry, or nil if ENTRIES is empty.
The rules are described in `f90-ts-toc--buffer-associated-line'.  A separator is
only associated with a position on its own line, behind it the entry which
holds it is.
Must be called with the toc buffer as current buffer."
  (pcase-let* ((`(,bol . ,eol) (f90-ts-toc--source-line-bounds pos))
               ;; entries with a live marker, up to the line of POS.  What
               ;; goes with a structure, like decorators and doc comments, is
               ;; part of the entry, so it starts before its name.
               (eligible
                (seq-take-while
                 (pcase-lambda (`(,_ ,mpos ,beg . ,_))
                   (<= (or beg mpos) eol))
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
    ;; So a separator is a candidate even if it is not on the line, to hide the
    ;; entries before it, which would else win, but it is not a winner then.
    (let ((winner (car (last (seq-filter
                              (pcase-lambda ((and entry `(,_ ,_ ,_ ,kind . ,_)))
                                (or (not (f90-ts-toc--non-struct-kind-p kind))
                                    (f90-ts-toc--separator-kind-p kind)
                                    (memq entry winners)))
                              eligible)))))
      (or (car continued)
          (when winner
            (pcase-let ((`(,id ,mpos ,_ ,kind . ,_) winner))
              (if (and (f90-ts-toc--separator-kind-p kind)
                       (not (<= bol mpos eol)))
                  (or (caar (last
                             (seq-filter
                              (pcase-lambda (`(,_ ,epos ,_ ,ekind ,span))
                                (and span
                                     (not (f90-ts-toc--non-struct-kind-p
                                           ekind))
                                     (< epos mpos)
                                     (<= (car span) mpos)
                                     (>= (cdr span) mpos)))
                              eligible)))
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
          f90-ts-toc--filter-valid-pattern nil)
    ;; the filter string is shown in the header, so it has to take effect
    (f90-ts-toc--update-filter-pattern)))


(provide 'f90-ts-toc-core)

;;; f90-ts-toc-core.el ends here
