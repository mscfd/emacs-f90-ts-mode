;;; f90-ts-toc.el --- Table of content tree for f90-ts-mode -*- lexical-binding: t; -*-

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

;; Table of content buffer based on an induced sparse tree.  This shows the
;; main structures in a buffer as a table of content tree, and allows some
;; navigation and operations on the structure.
;;
;; The panel follows the selected window.  A single idle timer switches the
;; panel to the current source buffer, refreshes it after edits, and moves
;; point in the panel to the entry belonging to point in the source.
;; From the panel, entries under point can be viewed or jumped to.  Besides
;; this core navigation facility, the panel offers operations like folding,
;; filtering, narrowing, mark and comment region based on toc entry span and
;; xref reference lists.  It also can show and record jump registers and
;; show diagnostic indicators.
;;
;; The package is split into several files:
;;   f90-ts-toc-custom      group, faces and options
;;   f90-ts-toc-auxiliary   stateless helpers
;;   f90-ts-toc-lang        language backend interface, loads backends on demand
;;   f90-ts-toc-core        model: project, toc tree, filter
;;   f90-ts-toc-render      panel buffer state and rendering
;;   f90-ts-toc-indicators  registers and diagnostic marks
;;   f90-ts-toc-references  xref reference expansion
;;   f90-ts-toc-operations  entry commands, toggles, filter commands
;;   f90-ts-toc             transient menu, timer, mode and entry points
;;
;; Optional helper of the package, the toolbox of the backends, which the panel
;; never requires:
;;   f90-ts-toc-treesit      tree-sitter helper layer for backends, language
;;                           neutral, requires only f90-ts-toc-lang.  It holds
;;                           stateless helpers on tree-sitter nodes too, for
;;                           example the search for doc comments.
;;
;; Available backends are lists in `f90-ts-toc-backend-features':
;;   f90-ts-toc-fortran      the Fortran backend, for f90-ts-mode

;;; Code:

(require 'cl-lib)
(require 'hl-line)
(require 'eldoc)
(require 'transient)

(require 'f90-ts-toc-custom)
(require 'f90-ts-toc-auxiliary)
(require 'f90-ts-toc-lang)
(require 'f90-ts-toc-core)
(require 'f90-ts-toc-render)
(require 'f90-ts-toc-indicators)
(require 'f90-ts-toc-references)
(require 'f90-ts-toc-operations)


;;;-----------------------------------------------------------------------------
;; TOC package modules overview (mostly omitting `f90-ts-' prefix)
;;
;;                 +------------------------------------+
;;                 |  f90-ts-toc:                       |
;;                 |  mode, keymap, transient, commands |
;;                 +----+--------------------+----------+
;;                      |                    |
;;                      v                    |
;;   +--------------------+                  |
;;   | toc-operations:    |                  +--------------+
;;   | mark, comment,     |                                 |
;;   | jump, narrow,      |                                 |
;;   | filter             |                                 |
;;   +---+-------+-----+--+                                 |
;;       |       |     |                                    |
;;       |       |     +------------------+                 |
;;       |       |                        |                 |
;;       |       v                        v                 |
;;       |    +-------------------+   +---+-------------+   |
;;       |    | toc-indicators:   |   | toc-references: |   |
;;       |    | jumpo registers   |   | xref references |   |
;;       |    | diagnostics,      |   +--------+--------+   |
;;       |    | (flymake)         |            |            |
;;       |    +---------+---------+            |            |
;;       |              |                      |            |
;;       |              +----------+-----------+            |
;;       |                         |                        |
;;       |                         v                        |
;;       |               +--------------------+             |
;;       |               | toc-render:        |             |
;;       |               | draw buffer        |<------------+
;;       |               | properties         |
;;       |               +----------+---------+
;;       |                          |
;;       |                          v
;;       |               +--------------------+
;;       |               | toc-core:          |
;;       |               | tree, entries,     |
;;       |               | tree cache,        |
;;       |               | labels             |
;;       |               +---+-------+----+---+
;;       |                   |       |    |
;;       v                   v       |    v
;;    +-------------------------+    |  +--------------------------------+
;;    | toc-auxiliary:          |<---+  |  toc-lang:                     |
;;    | spans, positions,       |<------+  backend struct and registry   |
;;    | ranges                  |       |  generic hook dispatchers      |
;;    +-----------+-------------+       +--------------------------------+
;;                                                                      ^
;;                                                                      |
;;    +-------------------------+       +--------------------------------+
;;    | toc-custom:             |       | toc-treesit: OPTIONAL HELPER   |
;;    | defcustoms, faces       |       | spec, queries, node table,     |
;;    +-------------------------+       | sparse tree, stamp, ref-skip,  |
;;                                      | node and comment utilities;    |
;;    required by toc-auxiliary,        | requires toc-lang and          |
;;    toc-core and toc                  | treesit.el; the panel never    |
;;                                      | requires it                    |
;;                                      +--------------------------------+
;;
;;    panel and helper above, backends below, loaded by the toc on demand
;;    -------------------------------------------------------------------
;;
;;    A backend requires toc-lang, toc-treesit and toc-custom and registers
;;    itself with toc-lang when loaded.  The toc loads it when a buffer needs
;;    it, see `f90-ts-toc-backend-features', whose default lists both backends.
;;
;;    +---------------------------------+
;;    | toc-fortran: FORTRAN BACKEND    |
;;    | queries, kinds, hook functions, |
;;    | install function; declares      |
;;    | functions of f90-ts-mode and    |
;;    | asserts that it is loaded       |
;;    +---------------------------------+
;;
;;
;; additionally: workarounds for tree-sitter core library bugs with the Fortran
;; grammar via f90-ts-workaround (installed by f90-ts-mode)
;;
;;
;;;-----------------------------------------------------------------------------
;; Defining a backend
;;
;; A backend provides support for one language.  It is a `f90-ts-toc-lang'
;; struct, made with `make-f90-ts-toc-lang' and passed to
;; `f90-ts-toc-register-lang'.  All slots are documented in f90-ts-toc-lang.el.
;; The toc serves a buffer with the first registered backend whose `modes'
;; contain the major mode of the buffer.
;;
;; A backend has to provide:
;;   - `name' and `modes';
;;   - `kinds', the table of the sorts of entries, an alist from the kind (a
;;     string like "module", "function", "class", etc.) to a plist with its
;;     label, short label, symbol, face, and whether it is a structure which
;;     can hold other entries;
;;   - `tree-fn', a function without arguments which returns the sparse toc
;;     tree of the current buffer.  The tree consists of `f90-ts-toc-entry'
;;     structs, which only hold positions and the kind, see
;;     `f90-ts-toc--tree-build' for the shape.  Separators (like fortran
;;     "contains" or customizable special comments) are made with
;;     `f90-ts-toc-separator-entry'.
;; Everything else is optional and a missing slot resolves to a default or
;; disables a feature.  `tree-stamp' and `tree-stamp-equal' tell the panel when
;; the tree is stale, by default the modification tick of the buffer is used.
;; `referenceable-p', `ref-skip-p' and `with-ref-session' serve the xref
;; references, `mark-region', `comment-region' and `comment-prefixes' serve the
;; operations.  Nothing here asks for tree-sitter: `tree-fn' may build the
;; entries from a regexp scan, or from any other source.  The panel never
;; names a mode, a grammar or a node type, it only calls the slots.
;;
;; A tree-sitter backend does not have to write the tree builder.  The helper
;; layer in f90-ts-toc-treesit does it for any grammar.  The backend describes
;; its grammar in a `f90-ts-toc-treesit-spec': the tree-sitter language, the
;; queries (one per kind, and the keys are the kinds of `kinds'), the node
;; types which are listed even without a name, the separators which divide an
;; entry into sections, and a few hooks which look at nodes.  The helper turns
;; the captures of the queries into entries, nests them by the structure of the
;; parse tree and returns the sparse tree.  The backend splices
;; `f90-ts-toc-treesit-lang-slots' of its spec SPEC into the arguments of
;; `make-f90-ts-toc-lang' and gives all other slots itself.  This fills five
;; slots, which belong together:
;;
;;   :tree-fn          (f90-ts-toc-treesit-tree-fn SPEC)
;;   :tree-stamp       #'treesit-buffer-root-node
;;   :tree-stamp-equal #'f90-ts-toc-treesit-stamp-equal
;;   :ref-skip-p       (f90-ts-toc-treesit-ref-skip-p SPEC)
;;   :with-ref-session #'f90-ts-toc-treesit-with-ref-session
;;
;; The root node is the stamp, because it stays the same object as long as the
;; parse tree does, and a root node which became outdated by an edit is not
;; equal to the new one.  The reference filter looks up the line of a
;; reference in the parse tree of the file, parsing files which are not visited
;; in a hidden buffer, at most once per session.
;;
;; The backend file requires what it needs of the toc, as the file is only
;; loaded by the toc, or by a user who has it.  It collects the registration in
;; an install function and runs that function when the file is loaded:
;;
;;   (require 'f90-ts-toc-lang)
;;
;;   (defun my-mode-toc-install ()
;;     (f90-ts-toc-register-lang
;;      (make-f90-ts-toc-lang :name 'my :modes '(my-mode)
;;                            :kinds #'my-mode-toc-kinds
;;                            :tree-fn #'my-mode-toc-tree)))
;;
;;   (my-mode-toc-install)
;;
;; A tree-sitter based language backend also requires `f90-ts-toc-treesit'.
;;
;; To get the file loaded, there needs to be an entry (MODE . FEATURE) in the
;; option `f90-ts-toc-backend-features'.  If the toc meets a buffer without
;; backend, it looks the mode up there, requires the feature, which registers
;; the backend, and tries again.  A backend is thus loaded only when it is
;; needed first.
;; A user can add (or remove for that matter) additional language backend in
;; the `:config' of `use-package' for the toc, see the documentation of the
;; option.  Entries added with `add-to-list' come first and take precedence.

;; Language backend structure:
;;
;; cl-defstruct f90-ts-toc-lang:  registered by the backend, for example
;;                                f90-ts-toc-fortran.el
;;
;;  data slots:
;;      name             name of the backed
;;      modes            associated modes (like f90-ts-mode)
;;      ...              other language specific stuff
;;
;;  tree slots:
;;      tree-fn ()                          f90-ts-toc--tree-build             core
;;      tree-stamp ()                       f90-ts-toc--tree-build             core
;;      tree-stamp-equal (old new)          f90-ts-toc--tree-build             core
;;
;;  hook functions:
;;      ref-skip-p (file line)              f90-ts-toc--ref-skip-p             references
;;      with-ref-session (fn)               f90-ts-toc--call-with-ref-session  references
;;      referenceable-p (kind name)         f90-ts-toc--referenceable-p        references
;;      mark-region (beg end)               f90-ts-toc--mark-region            operations
;;      comment-region (beg end prefix)     f90-ts-toc--comment-region         operations
;;      comment-prefixes ()                 f90-ts-toc--comment-prefixes       operations
;;
;;
;; runtime: from backend registering to rendering
;;     source buffer (major-mode = f90-ts-mode)
;;            |
;;            |
;;            v
;;     f90-ts-toc--lang-for-buffer          --scans-->  f90-ts-toc--langs
;;            |   (no match: requires the               (list of registered backends)
;;            |   feature of f90-ts-toc-
;;            |   backend-features, scans again)
;;            |                                         ^
;;            | f90-ts-toc-lang struct                  | f90-ts-toc-register-lang
;;            |                                         | (by the install function of the backend)
;;            v                                         |
;;     generic API in toc-lang.el / toc-core.el:      --+
;;       (can signal "No toc backend for major mode X")
;;            |
;;            v
;;     core: tree-build --tree-fn--> sparse tree -> buffer nodes
;;           (tree-fn of a treesit backend: f90-ts-toc-treesit, which turns
;;            captures of the queries into node table and sparse tree)
;;            |
;;            |
;;            v
;;     render: text properties (f90-ts-toc-kind etc.)
;;             operations, filter, references, indicators
;;
;;
;; Remark: fortran specific behaviour is decoupled but some parts of the toc are
;; still very much tailored towards prog modes (and driven by fortran specific
;; structure, like the "contains" separator)


;;;-----------------------------------------------------------------------------
;; Timer and keymaps

;; There is exactly one toc buffer, with two global timers.
;; The idle timer follows the selected window: whenever Emacs is idle and the
;; selected window shows a source buffer, the toc buffer is switched to that
;; buffer, refreshed if the buffer was modified and synced to point.
;; If the toc buffer itself is selected, the source window selected last is
;; followed instead, see `f90-ts-toc--followed-window'.
;; Polling is used to discover changes or point movement in the source buffer.
;; The timer is cancelled when the toc buffer is killed.
;; A second refresh timer is used to lazily update stale references when those
;; are enabled.
(defvar f90-ts-toc--timer nil
  "The idle timer driving switch, refresh and sync of the toc buffer.
It only exists while the toc buffer is live, see `f90-ts-toc--start'
and `f90-ts-toc--stop'.")


(defconst f90-ts-toc--tick-max-failures 5
  "Number of consecutive failed ticks after which the timer is stopped.")


(defvar f90-ts-toc--tick-failures 0
  "Number of consecutive failed runs of `f90-ts-toc--tick'.")


;;;-----------------------------------------------------------------------------
;; toc buffer: keymaps and menu

(defvar-keymap f90-ts-toc-mode-map
  :doc "Keymap for `f90-ts-toc-mode'."
  "RET"              #'f90-ts-toc-buffer-jump
  "SPC"              #'f90-ts-toc-buffer-preview
  "p"                #'previous-line
  "n"                #'next-line
  "g"                #'f90-ts-toc-buffer-refresh
  "m"                #'f90-ts-toc-buffer-mark-node
  "M"                #'f90-ts-toc-buffer-mark-node-expanded
  "c"                #'f90-ts-toc-buffer-comment-node
  "C"                #'f90-ts-toc-buffer-comment-node-custom
  "w"                #'f90-ts-toc-buffer-narrow-node
  "D"                #'f90-ts-toc-buffer-delete-registers
  "j"                #'f90-ts-toc-buffer-cycle-jump-registers
  "F"                #'f90-ts-toc-buffer-toggle-diagnostics
  "TAB"              #'f90-ts-toc-buffer-toggle-fold
  ">"                #'f90-ts-toc-buffer-expand-subtree
  "<"                #'f90-ts-toc-buffer-collapse-subtree
  "Z"                #'f90-ts-toc-buffer-reset-folds
  "a"                #'f90-ts-toc-buffer-cycle-label-style
  "s"                #'f90-ts-toc-buffer-toggle-side
  "t"                #'f90-ts-toc-buffer-cycle-shortening
  "/"                #'f90-ts-toc-buffer-filter
  "r"                #'f90-ts-toc-buffer-toggle-regexp
  "x"                #'f90-ts-toc-buffer-filter-clear
  "f"                #'f90-ts-toc-buffer-toggle-filter-dim-hide
  "."                #'f90-ts-toc-buffer-toggle-refs
  ","                #'f90-ts-toc-buffer-collapse-all-refs
  "R"                #'f90-ts-toc-buffer-toggle-refs-show
  "q"                #'f90-ts-toc-buffer-quit
  "?"                #'f90-ts-toc-transient
  "C-g"              #'f90-ts-toc-buffer-quit
  "<mouse-1>"        #'f90-ts-toc-buffer-mouse-preview
  "<double-mouse-1>" #'f90-ts-toc-buffer-mouse-jump
  "<mouse-2>"        #'f90-ts-toc-buffer-mouse-jump
  "<mouse-3>"        #'f90-ts-toc-buffer-context-menu)


(easy-menu-define f90-ts-toc-mode-menu f90-ts-toc-mode-map
  "Menu for the F90-TS TOC side panel."
  '("f90-ts-toc"
    ["Jump to entry"     f90-ts-toc-buffer-jump    :active t]
    ["Preview entry"     f90-ts-toc-buffer-preview :active t]
    ["Mark/unmark node"  f90-ts-toc-buffer-mark-node :active t]
    ["Mark/unmark node with expanded span"
     f90-ts-toc-buffer-mark-node-expanded :active t]
    ["Comment/uncomment node" f90-ts-toc-buffer-comment-node :active t]
    ["Comment/uncomment node (custom prefix)"
     f90-ts-toc-buffer-comment-node-custom :active t]
    ["Narrow/widen to node" f90-ts-toc-buffer-narrow-node :active t]
    ["Delete registers in node" f90-ts-toc-buffer-delete-registers :active t]
    "---"
    ["Entry expanded" f90-ts-toc-buffer-toggle-fold
     :style toggle :selected (f90-ts-toc--fold-at-point-p)]
    ["Expand subtree" f90-ts-toc-buffer-expand-subtree :active t]
    ["Collapse subtree" f90-ts-toc-buffer-collapse-subtree :active t]
    ["Reset folds" f90-ts-toc-buffer-reset-folds :active t]
    ("Label style"
     ["Full labels"  (f90-ts-toc-buffer-set-label-style 'full)
      :style radio :selected (eq f90-ts-toc-label-style 'full)]
     ["Short labels" (f90-ts-toc-buffer-set-label-style 'short)
      :style radio :selected (eq f90-ts-toc-label-style 'short)]
     ["Symbols"      (f90-ts-toc-buffer-set-label-style 'symbol)
      :style radio :selected (eq f90-ts-toc-label-style 'symbol)]
     "---"
     ["Cycle" f90-ts-toc-buffer-cycle-label-style])
    ["Show reference indicators" f90-ts-toc-buffer-toggle-refs-show
     :style toggle :selected f90-ts-toc-show-refs]
    ("Registers"
     ["Off"                        (f90-ts-toc-buffer-set-jump-registers nil)
      :style radio :selected (null f90-ts-toc-jump-registers)]
     ["Show only"                  (f90-ts-toc-buffer-set-jump-registers 'show)
      :style radio :selected (eq f90-ts-toc-jump-registers 'show)]
     ["Record on jump"             (f90-ts-toc-buffer-set-jump-registers 'jump)
      :style radio :selected (eq f90-ts-toc-jump-registers 'jump)]
     ["Record on jump and preview" (f90-ts-toc-buffer-set-jump-registers 'jump-and-preview)
      :style radio :selected (eq f90-ts-toc-jump-registers 'jump-and-preview)]
     "---"
     ["Cycle" f90-ts-toc-buffer-cycle-jump-registers])
    ["Show diagnostics" f90-ts-toc-buffer-toggle-diagnostics
     :style toggle :selected f90-ts-toc-show-diagnostics]
    ("Shorten long names"
     ["Truncate at window edge" (f90-ts-toc-buffer-set-shortening 'truncate)
      :style radio :selected (eq f90-ts-toc-name-shortening 'truncate)]
     ["Shorten from the left"   (f90-ts-toc-buffer-set-shortening 'left)
      :style radio :selected (eq f90-ts-toc-name-shortening 'left)]
     ["Shorten from the right"  (f90-ts-toc-buffer-set-shortening 'right)
      :style radio :selected (eq f90-ts-toc-name-shortening 'right)]
     "---"
     ["Cycle" f90-ts-toc-buffer-cycle-shortening])
    ["Panel on right side" f90-ts-toc-buffer-toggle-side
     :style toggle :selected (eq f90-ts-toc-buffer-side 'right)]
    "---"
    ["Filter entries..." f90-ts-toc-buffer-filter :active t]
    ["Filter is regexp" f90-ts-toc-buffer-toggle-regexp
     :style toggle :selected f90-ts-toc--filter-is-regexp]
    ["Hide filtered entries" f90-ts-toc-buffer-toggle-filter-dim-hide
     :style toggle :selected (not f90-ts-toc-filter-dim-hide)]
    ["Clear filter" f90-ts-toc-buffer-filter-clear
     :active (not (string-empty-p f90-ts-toc--filter))]
    "---"
    ["Refresh"           f90-ts-toc-buffer-refresh :active t]
    "---"
    ["Quit"              f90-ts-toc-buffer-quit    :active t]))


;; the keymap of the reference indicators is not a keymap of the mode, but it
;; inherits from it
(set-keymap-parent f90-ts-toc--indicator-map f90-ts-toc-mode-map)


;;;-----------------------------------------------------------------------------
;; toc buffer: update

(defun f90-ts-toc--buffer-update (src)
  "Rebuild the toc buffer from the f90-ts source buffer SRC and return it.
This only fills the buffer, and might adjust point.  It does not display it."
  (let* ((tree-nodes (f90-ts-toc--source-tree-nodes src))
         (tick       (buffer-chars-modified-tick src))
         (toc-buf    (get-buffer-create f90-ts-toc--buffer-name)))
    (with-current-buffer toc-buf
      ;; only on first creation, otherwise defvar-local variables are deleted
      (unless (derived-mode-p 'f90-ts-toc-mode)
        (f90-ts-toc-mode))
      (f90-ts-toc--buffer-update-nodes src tree-nodes tick))
    toc-buf))


(defun f90-ts-toc--buffer-text-scale-changed ()
  "Fold a text scale change of the toc buffer into the text size ratio.
The mouse wheel and `text-scale-adjust' scale the buffer with
`text-scale-mode'.  Its factor is multiplied into
`f90-ts-toc-text-scale-ratio' and the text scale is reset, so that the ratio
is the only text size state of the panel.  Resetting runs this hook again,
now with an amount of zero, which does nothing."
  (when (and (bound-and-true-p text-scale-mode)
             (/= text-scale-mode-amount 0))
    (setq f90-ts-toc-text-scale-ratio
          (/ (round (* 100 f90-ts-toc-text-scale-ratio
                       (expt text-scale-mode-step text-scale-mode-amount)))
             100.0))
    (text-scale-set 0)
    (f90-ts-toc--buffer-refresh-text-ratio)))


;;;-----------------------------------------------------------------------------
;; toc buffer: transient menu

(defun f90-ts-toc--transient-state (label state)
  "Return LABEL followed by the indicator STATE, for a suffix description.
STATE is a boolean, shown as on or off, or a string shown as it is."
  (concat label " "
          (if (stringp state)
              (propertize state 'face 'transient-value)
            (propertize (if state "[on]" "[off]")
                        'face (if state
                                  'transient-value
                                'transient-inactive-value)))))


;; The keys are the ones of `f90-ts-toc-mode-map'.  Commands which only change
;; what is shown in the panel keep the menu open (:transient t), commands
;; which leave the panel or act on the source buffer close it.
(transient-define-prefix f90-ts-toc-transient ()
  "Transient menu for the F90-TS TOC side panel.
The keys are the same as in `f90-ts-toc-mode-map'."
  [["Navigation"
    ("RET" "Jump to entry"     f90-ts-toc-buffer-jump)
    ("SPC" "Preview entry"     f90-ts-toc-buffer-preview :transient t)
    ("p"   "Previous line"     previous-line :transient t)
    ("n"   "Next line"         next-line :transient t)]
   ["Tree"
    ("TAB" "Toggle node children"    f90-ts-toc-buffer-toggle-fold :transient t)
    (">"   "Expand subtree"    f90-ts-toc-buffer-expand-subtree :transient t)
    ("<"   "Collapse subtree"  f90-ts-toc-buffer-collapse-subtree :transient t)
    ("Z"   "Reset folds"       f90-ts-toc-buffer-reset-folds :transient t)
    ("."   "Toggle references" f90-ts-toc-buffer-toggle-refs :transient t)
    (","   "Collapse all references" f90-ts-toc-buffer-collapse-all-refs :transient t)]
   ["Node"
    ("m"   "Mark/unmark"      f90-ts-toc-buffer-mark-node)
    ("M"   "Mark/unmark expanded"
     f90-ts-toc-buffer-mark-node-expanded)
    ("c"   "Comment/uncomment" f90-ts-toc-buffer-comment-node)
    ("C"   "Comment/uncomment (custom prefix)"
     f90-ts-toc-buffer-comment-node-custom)
    ("w"   "Narrow/widen"     f90-ts-toc-buffer-narrow-node)
    ("D"   "Delete registers in span"
     f90-ts-toc-buffer-delete-registers :transient t)]]
  [["Options"
    ("a" (lambda ()
           (f90-ts-toc--transient-state
            "Label style" (format "[%s]" f90-ts-toc-label-style)))
     f90-ts-toc-buffer-cycle-label-style :transient t)
    ("t" (lambda ()
           (f90-ts-toc--transient-state
            "Shorten long names"
            (format "[%s]" f90-ts-toc-name-shortening)))
     f90-ts-toc-buffer-cycle-shortening :transient t)]
   ["Locations"
    ("R" (lambda ()
           (f90-ts-toc--transient-state "References" f90-ts-toc-show-refs))
     f90-ts-toc-buffer-toggle-refs-show :transient t)
    ("j" (lambda ()
           (f90-ts-toc--transient-state
            "Registers"
            (and f90-ts-toc-jump-registers
                 (symbol-name f90-ts-toc-jump-registers))))
     f90-ts-toc-buffer-cycle-jump-registers :transient t)
    ("F" (lambda ()
           (f90-ts-toc--transient-state
            "Diagnostics" f90-ts-toc-show-diagnostics))
     f90-ts-toc-buffer-toggle-diagnostics :transient t)]
   ["Filter"
    ("/" (lambda ()
           (f90-ts-toc--transient-state
            "Filter"
            (if (string-empty-p f90-ts-toc--filter)
                "[none]"
              (format "[%s]" f90-ts-toc--filter))))
     f90-ts-toc-buffer-filter)
    ("r" (lambda ()
           (f90-ts-toc--transient-state "Regexp" f90-ts-toc--filter-is-regexp))
     f90-ts-toc-buffer-toggle-regexp :transient t)
    ("f" (lambda ()
           (f90-ts-toc--transient-state "Hide filtered" (not f90-ts-toc-filter-dim-hide)))
     f90-ts-toc-buffer-toggle-filter-dim-hide :transient t)
    ("x"   "Clear filter"     f90-ts-toc-buffer-filter-clear :transient t)]
   ["Panel"
    ;; moving the panel deletes and recreates its window: close the menu
    ("s" (lambda ()
           (f90-ts-toc--transient-state
            "Side" (format "[%s]" f90-ts-toc-buffer-side)))
     f90-ts-toc-buffer-toggle-side)
    ("S" (lambda ()
           (f90-ts-toc--transient-state
            "Text scale" (format "[%.2f]" f90-ts-toc-text-scale-ratio)))
     f90-ts-toc-buffer-set-text-ratio :transient t)
    ("g"   "Refresh"          f90-ts-toc-buffer-refresh :transient t)
    ("q"   "Quit panel"       f90-ts-toc-buffer-quit)]])


;;;-----------------------------------------------------------------------------
;; toc buffer: background timer

(defun f90-ts-toc--cancel-timers ()
  "Cancel the idle timers of the toc buffer.
The main timer drives switching, refreshing and syncing; the ref refresh
timer lazily refetches stale expanded reference lists.  Also close the
peek window used for other-file reference previews, so it does not
outlive the panel."
  (when (timerp f90-ts-toc--timer)
    (cancel-timer f90-ts-toc--timer))
  (setq f90-ts-toc--timer nil)
  (when (timerp f90-ts-toc--refs-refresh-timer)
    (cancel-timer f90-ts-toc--refs-refresh-timer))
  (setq f90-ts-toc--refs-refresh-timer nil)
  (when-let* ((toc-buf (get-buffer f90-ts-toc--buffer-name)))
    (with-current-buffer toc-buf
      ;; an interrupted cycle must not carry its keys into the next one:
      ;; they would be skipped as already refreshed although they are stale
      (setq f90-ts-toc--refs-refresh-seen nil)
      (f90-ts-toc--buffer-show-busy)))
  (f90-ts-toc--refs-close-peek-window))


(defun f90-ts-toc--stop ()
  "Stop all background activity of the toc buffer.
Cancel the timers and stop tracking edits in source buffers."
  (f90-ts-toc--cancel-timers)
  (f90-ts-toc--tracking-disable))


(defun f90-ts-toc--start ()
  "Start or restart the background activity of the toc buffer.
The idle timer drives switching, refreshing and syncing of the toc buffer.
Edits of all source buffers are tracked to detect stale reference lists."
  (f90-ts-toc--cancel-timers)
  (setq f90-ts-toc--tick-failures 0)
  (f90-ts-toc--tracking-enable)
  (setq f90-ts-toc--timer
        (run-with-idle-timer f90-ts-toc-buffer-idle-delay t
                             #'f90-ts-toc--tick)))


(defun f90-ts-toc--followed-window (toc-buf)
  "Return window showing the source buffer, which panel TOC-BUF should follow.
That is the selected window if it shows a source buffer.  If the selected window
is the panel itself, it is the source window which was selected last.  Without
this, a quick switch from one source buffer to another and then to the panel
leaves the panel with the first buffer, because the timer only ever saw the
panel selected.  Return nil in all other cases, for example for the minibuffer
or other modes, which leave the panel as it is."
  (let* ((win (selected-window))
         (buf (window-buffer win)))
    (cond
     ((eq buf toc-buf)
      (car (sort (cl-remove-if-not
                  (lambda (w)
                    (and (not (f90-ts-toc--peek-window-p w))
                         (f90-ts-toc--lang-supported-p
                          (window-buffer w))))
                  (window-list nil 'no-minibuf))
                 (lambda (w1 w2)
                   (> (window-use-time w1)
                      (window-use-time w2))))))
     ((and (not (f90-ts-toc--peek-window-p win))
           (f90-ts-toc--lang-supported-p buf))
      win))))


(defun f90-ts-toc--source-stale-p (toc-buf buf)
  "Return non-nil if TOC-BUF does not reflect BUF."
  (or (not (eq buf (buffer-local-value
                    'f90-ts-toc--buffer-source toc-buf)))
      (not (eql (buffer-chars-modified-tick buf)
                (buffer-local-value
                 'f90-ts-toc--buffer-source-tick toc-buf)))
      (not (equal (buffer-name buf)
                  (buffer-local-value
                   'f90-ts-toc--buffer-rendered-name toc-buf)))))


(defun f90-ts-toc--project-stale-p (toc-buf buf)
  "Return non-nil if the project shown by TOC-BUF is not the one of BUF.
That is the case if `f90-ts-toc-project-function' changed since the last render,
or if BUF resolves to another project key."
  (or (not (eq f90-ts-toc-project-function
               (buffer-local-value
                'f90-ts-toc--buffer-project-function toc-buf)))
      (not (equal (f90-ts-toc--project-key buf)
                  (buffer-local-value
                   'f90-ts-toc--buffer-project-key toc-buf)))))


(defun f90-ts-toc--source-restriction-stale-p (toc-buf buf)
  "Return non-nil if TOC-BUF has a different restriction than BUF."
  (not (equal (f90-ts-toc--source-restriction buf)
              (buffer-local-value
               'f90-ts-toc--buffer-restriction toc-buf))))


(defun f90-ts-toc--sync-needed-p (toc-buf pos stale in-panel)
  "Return non-nil if TOC-BUF should synchronize to POS.
STALE indicates whether the TOC needs refreshing.
IN-PANEL indicates whether the TOC buffer is currently selected."
  (and f90-ts-toc-buffer-auto-sync
       (or stale
           (and (not in-panel)
                (not (eql pos
                          (buffer-local-value
                           'f90-ts-toc--buffer-last-sync-pos
                           toc-buf)))))))


(defun f90-ts-toc--sync-to-source (toc-buf pos)
  "Synchronize TOC-BUF to source position POS."
  (f90-ts-toc--buffer-sync-now pos)
  (with-current-buffer toc-buf
    (setq f90-ts-toc--buffer-last-sync-pos pos)))


(defun f90-ts-toc--clear-killed-source (toc-buf)
  "Clear TOC-BUF if its source buffer was killed, so no dead entries stay."
  (unless (buffer-live-p
           (buffer-local-value 'f90-ts-toc--buffer-source toc-buf))
    (with-current-buffer toc-buf
      (f90-ts-toc--buffer-clear))))


(defun f90-ts-toc--refresh-from-source (toc-buf buf)
  "Bring TOC-BUF up to date with BUF, doing only the first applicable step.
A source edit rebuilds the tree, a changed project resolver or key re-renders
the header.  Both end in `f90-ts-toc--buffer-apply-confine', so narrowing or
widening only needs to be applied on its own if neither happened.
The predicates are evaluated lazily and in this order, because
`f90-ts-toc--project-stale-p' may run the project resolver.
Return non-nil if point in TOC-BUF should be synced to the source."
  (cond
   ((f90-ts-toc--source-stale-p toc-buf buf)
    (f90-ts-toc--buffer-update buf)
    t)
   ((f90-ts-toc--project-stale-p toc-buf buf)
    ;; Must be read before the re-render: apply-confine resets the stored
    ;; restriction.
    (let ((restriction-stale
           (f90-ts-toc--source-restriction-stale-p toc-buf buf)))
      (with-current-buffer toc-buf
        (f90-ts-toc--buffer-rerender t))
      restriction-stale))
   ((f90-ts-toc--source-restriction-stale-p toc-buf buf)
    (with-current-buffer toc-buf
      (f90-ts-toc--buffer-apply-confine))
    t)))


(defun f90-ts-toc--follow-window (toc-buf)
  "Refresh and sync TOC-BUF to the f90-ts window it should follow.
Point in the panel is only synced if the panel is not selected, so that it
does not move, unless the source buffer was switched or rebuilt."
  (when-let* ((src-win (f90-ts-toc--followed-window toc-buf)))
    (let* ((buf      (window-buffer src-win))
           (pos      (window-point src-win))
           (in-panel (eq (window-buffer (selected-window)) toc-buf))
           (changed  (f90-ts-toc--refresh-from-source toc-buf buf)))
      ;; lazily refetch stale expanded reference lists, e.g. after another
      ;; buffer hosting a reference was edited, after switching back to a
      ;; source whose references were fetched earlier, or after the xref
      ;; backend changed (like eglot connected).  This is also done while point
      ;; is in the panel: the refresh runs from timers, one step at a time.
      (when (buffer-live-p buf)
        (with-current-buffer toc-buf
          (f90-ts-toc--refs-schedule-refresh-if-stale)))
      (when (f90-ts-toc--sync-needed-p toc-buf pos changed in-panel)
        (f90-ts-toc--sync-to-source toc-buf pos)))))


(defun f90-ts-toc--update-visible (toc-buf)
  "Switch, refresh and sync the visible TOC-BUF as needed."
  (f90-ts-toc--clear-killed-source toc-buf)
  (f90-ts-toc--rerender-if-width-stale toc-buf)
  (f90-ts-toc--follow-window toc-buf))


(defun f90-ts-toc--eldoc (callback &rest _)
  "Eldoc function of the toc buffer: describe the reference on the current line.
CALLBACK is called with the description of the reference, see
`f90-ts-toc--refs-description'.  Return nil on lines which are no references,
so that eldoc stays quiet there."
  (when-let* ((item (get-text-property (line-beginning-position)
                                       'f90-ts-toc-ref))
              (src  f90-ts-toc--buffer-source)
              ((buffer-live-p src)))
    (funcall callback (f90-ts-toc--refs-description item src)
             :thing "reference")
    t))


(defun f90-ts-toc--tick ()
  "Idle timer function of the toc buffer.
Nothing is done unless the toc buffer is visible, so this never pops the panel
up on its own.  The timer cancels itself once the toc buffer is gone.  An error
does not stop it at once, since it may be transient, for example a parse error
in the middle of an edit.  Only `f90-ts-toc--tick-max-failures' failed ticks
in a row stop it."
  (condition-case-unless-debug err
      (let ((toc-buf (get-buffer f90-ts-toc--buffer-name)))
        (if (not (buffer-live-p toc-buf))
            (f90-ts-toc--stop)
          (when (get-buffer-window toc-buf 'visible)
            (f90-ts-toc--update-visible toc-buf)
            (f90-ts-toc--refresh-register-marks toc-buf)
            (f90-ts-toc--refresh-diagnostic-marks toc-buf))
          (setq f90-ts-toc--tick-failures 0)))
    (error
     (message "f90-ts-toc: background update failed: %s"
              (error-message-string err))
     (when (>= (cl-incf f90-ts-toc--tick-failures)
               f90-ts-toc--tick-max-failures)
       (f90-ts-toc--stop)
       (message "f90-ts-toc: background update stopped after repeated errors")))))


;;;-----------------------------------------------------------------------------
;; toc buffer: mode and entry points

(define-derived-mode f90-ts-toc-mode special-mode "F90-TS-TOC"
  "Major mode for the F90-TS TOC side panel."
  (setq truncate-lines t)
  ;; summary of the reference at point in the echo area
  (add-hook 'eldoc-documentation-functions #'f90-ts-toc--eldoc nil t)
  (eldoc-mode 1)
  ;; keep the highlight in the panel while it is not the selected window
  (setq-local hl-line-sticky-flag t)
  ;; no highlight of an entry while the in between mark stands for point
  (setq-local hl-line-range-function #'f90-ts-toc--buffer-hl-range)
  (hl-line-mode 1)
  ;; re-protect the panel if its window was rebuilt
  ;; (for example applying `window-toggle-side-windows' twice needs this to
  ;; restore the delete-window related window parameters)
  (add-hook 'window-buffer-change-functions
            #'f90-ts-toc--buffer-protect-window nil t)
  ;; no background activity without a toc buffer
  (add-hook 'kill-buffer-hook #'f90-ts-toc--stop nil t)
  ;; the protected panel window must be removed explicitly
  (add-hook 'kill-buffer-hook #'f90-ts-toc--buffer-delete-windows nil t)
  ;; walking: moving point to a dimmed line narrows to its structure
  (add-hook 'post-command-hook #'f90-ts-toc--buffer-walk nil t)
  ;; the header is not selectable; this must run before walking
  (add-hook 'post-command-hook #'f90-ts-toc--buffer-keep-off-header -50 t)
  ;; dimmed filtered entries are skipped by motion, this must also run
  ;; before walking
  (add-hook 'pre-command-hook #'f90-ts-toc--buffer-remember-line nil t)
  (add-hook 'post-command-hook #'f90-ts-toc--buffer-skip-dimmed -40 t)
  (f90-ts-toc--buffer-apply-jump-margin)
  ;; handle text scaling within toc buffer
  (f90-ts-toc--buffer-apply-text-ratio)
  (add-hook 'text-scale-mode-hook #'f90-ts-toc--buffer-text-scale-changed nil t))


(defun f90-ts-toc--buffer-protect-window (win)
  "Protect the side window WIN of the toc panel against deletion.
`delete-window' and `delete-other-windows' do nothing if applied to WIN, and
`delete-other-windows' applied to any other window keeps WIN.  Windows which
are no side windows are left alone."
  (when (window-parameter win 'window-side)
    ;; strongly dedicated: no other buffer can take over the protected window
    (set-window-dedicated-p win t)
    (set-window-parameter win 'delete-window #'ignore)
    (set-window-parameter win 'delete-other-windows #'ignore)
    (set-window-parameter win 'no-delete-other-windows t)))


(defun f90-ts-toc--buffer-delete-windows ()
  "Delete all side windows showing the current buffer, ignoring protection."
  (cl-loop
   for win in (get-buffer-window-list (current-buffer) 'nomini t)
   when (window-parameter win 'window-side)
   do (let ((ignore-window-parameters t))
        (delete-window win))))


(defun f90-ts-toc--buffer-show (toc-buf)
  "Display TOC-BUF in a side window unless it is visible already.
The side is given by `f90-ts-toc-buffer-side'.  Return the window."
  (let ((win
         (or (get-buffer-window toc-buf 'visible)
             (display-buffer
              toc-buf
              `(display-buffer-in-side-window
                (side . ,f90-ts-toc-buffer-side)
                (window-width . ,f90-ts-toc-buffer-width)
                (preserve-size . (t . nil)))))))
    (when (window-live-p win)
      (f90-ts-toc--buffer-protect-window win))
    win))


;;;###autoload
(defun f90-ts-toc-buffer-open ()
  "Open (or refresh) the F90-TS TOC side panel for the current buffer."
  (interactive)
  (unless (f90-ts-toc--lang-supported-p)
    (user-error "No toc backend for major mode %s, toc buffer not available"
                major-mode))
  (let ((toc-buf (f90-ts-toc--buffer-update (current-buffer))))
    (when-let* ((win (f90-ts-toc--buffer-show toc-buf))
                ((f90-ts-toc--width-stale-p toc-buf win)))
      ;; the window width is only known now
      (with-current-buffer toc-buf
        (f90-ts-toc--buffer-rerender)))
    (f90-ts-toc--start)
    (f90-ts-toc--buffer-sync-now)))


;;;###autoload
(defun f90-ts-toc-buffer-focus ()
  "Focus the TOC side panel, opening it first if necessary."
  (interactive)
  (unless (get-buffer-window f90-ts-toc--buffer-name 'visible)
    (f90-ts-toc-buffer-open))
  (when-let* ((toc-win (get-buffer-window f90-ts-toc--buffer-name 'visible)))
    (select-window toc-win)))


(defun f90-ts-toc-buffer-quit ()
  "Close the toc panel, kill its buffer and stop all background activity.
Reference peek windows opened by previews are closed as well."
  (interactive)
  ;; close peek windows created by reference previews
  (mapc #'delete-window (f90-ts-toc--peek-windows))

  ;; the kill hook of the toc buffer removes the panel window
  (when-let* ((toc-buf (get-buffer f90-ts-toc--buffer-name)))
    (kill-buffer toc-buf))
  ;; the filter belongs to the source buffer and stays there
  (f90-ts-toc--stop))


(provide 'f90-ts-toc)

;;; f90-ts-toc.el ends here
