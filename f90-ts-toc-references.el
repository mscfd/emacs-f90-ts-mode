;;; f90-ts-toc-references.el --- Reference (xref) expansion of the f90-ts toc panel -*- lexical-binding: t; -*-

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

;; Expansion of entries to the list of their references, based on xref,
;; including the lazy refresh and the reference peek windows.
;;
;; Part of the f90-ts toc panel, see `f90-ts-toc.el'.

;;; Code:

(require 'cl-lib)
(require 'treesit)
(require 'hl-line)
(require 'pulse)
(require 'xref)

(require 'f90-ts-toc-render)


;;;-----------------------------------------------------------------------------
;;; toc buffer: references (xref)


(defun f90-ts-toc--buffer-refs-prune (nodes)
  "Remove stale entries from the refs table of the source buffer.
An entry is stale if its path key no longer corresponds to an entry in
NODES, which happens when an entry is removed or renamed.  Must be
called with the toc buffer as current buffer."
  (when-let* ((table (f90-ts-toc--refs-table)))
    (let ((valid (f90-ts-toc--refs-collect-paths nodes)))
      (cl-loop
       for key in (hash-table-keys table)
       unless (member key valid)
       do (remhash key table)))))


;; The reference expansion state lives in the source buffer, not in the toc
;; buffer: the panel is rebuilt from scratch on every render, so a state keyed
;; by a marker or a line would not survive.  It is keyed by the path of the
;; entry, the list of (KIND . NAME) from the root to the entry, which is stable
;; across renders as long as the names do not change.  Each value is a
;; `f90-ts-toc-refs-state', where TICK is `buffer-chars-modified-tick' of the
;; source buffer at the time ITEMS were fetched, and GENERATION is the project
;; change generation at that time, see `f90-ts-toc--project-generation'.  If TICK differs from the current tick,
;; the items are stale (the declaration may have moved); if GENERATION differs
;; from the current generation, the items are stale too, since an edit in any
;; buffer of the same project may have shifted a reference line or added a new
;; one.  Stale items are shown dimmed and are lazily refetched by
;; `f90-ts-toc--refs-refresh-step' once the panel is idle, or reloaded manually
;; with `C-u TAB'.  Duplicate kind+name siblings (overloads) collide in the
;; key; this is accepted for now.
(cl-defstruct f90-ts-toc-refs-state
  "The reference state of one entry of the toc.
EXPANDED is non-nil if the references are shown.  ITEMS are the cached xref
items.  TICK is `buffer-chars-modified-tick' of the source buffer and
GENERATION the project change generation when ITEMS were fetched, or nil for
TICK if they were never fetched.  BACKEND is the xref backend of the source
buffer that provided ITEMS: if another backend becomes active later on, ITEMS
are stale.  This particular happens on larger project, where startup of the
LSP server takes awhile and the TOC starts with using the simple xref backend."
  expanded tick items generation backend)


(defvar-local f90-ts-toc--refs nil
  "Hash table stored in the source buffer providing references.
It maps PATH to a `f90-ts-toc-refs-state' to help fetching refs only
when necessary.  PATH is the list of (KIND NAME) from the root to the entry.
It is created lazily by `f90-ts-toc--refs-set'.")


(defvar f90-ts-toc--refs-refresh-timer nil
  "Idle timer for lazily refreshing stale expanded reference lists.
Nil when no refresh cycle is running.  Started by
`f90-ts-toc--refs-schedule-refresh-if-stale'; self-cancels once every
displayed expanded entry whose references are stale has been refetched,
see `f90-ts-toc--refs-refresh-step'.")


(defvar-local f90-ts-toc--refs-refresh-seen nil
  "List of keys refreshed in the current lazy refresh cycle.
Prevents a key from being refetched more than once per cycle.  Extended by
`f90-ts-toc--refs-refresh-step' and reset when the cycle finishes, so a later
staleness starts a fresh cycle.")


(defvar-keymap f90-ts-toc--indicator-map
  :doc "Keymap of the reference indicator of an entry in the toc buffer.
Clicks on the indicator toggle the references instead of previewing the entry.
It inherits from `f90-ts-toc-mode-map' so that other events still work.
The corresponding :parent slot is set in `f90-ts-toc.el', where the parent mode
map is defined.
The double-click is bound to `ignore' on purpose: `<mouse-1>' fires first and
toggles, and the following `<double-mouse-1>' would toggle back, so the net
effect of a double-click would be no change."
  "<mouse-1>"        #'f90-ts-toc-buffer-mouse-toggle-refs
  "<double-mouse-1>" #'ignore
  "<mouse-2>"        #'f90-ts-toc-buffer-mouse-toggle-refs)


(defun f90-ts-toc--refs-available-p (&optional src)
  "Return non-nil if reference expansion is available for the source buffer.
That is the case if `f90-ts-toc-show-refs' is non-nil and SRC (default
`f90-ts-toc--buffer-source') has an xref backend which is not etags."
  (and f90-ts-toc-show-refs
       (let ((buf (or src f90-ts-toc--buffer-source)))
         (and (buffer-live-p buf)
              (with-current-buffer buf
                (let ((backend (xref-find-backend)))
                  (and backend (not (eq backend 'etags)))))))))


(defun f90-ts-toc--refs-backend (&optional src)
  "Return the xref backend currently active in SRC (default the source buffer)."
  (let ((buf (or src f90-ts-toc--buffer-source)))
    (and (buffer-live-p buf)
         (with-current-buffer buf (xref-find-backend)))))


(defun f90-ts-toc--refs-table ()
  "Return the refs hash table stored in the source buffer, or nil."
  (and (buffer-live-p f90-ts-toc--buffer-source)
       (buffer-local-value 'f90-ts-toc--refs f90-ts-toc--buffer-source)))


(defun f90-ts-toc--refs-collect-paths (nodes &optional path)
  "Return the list of all valid entry paths in NODES.
PATH is the list of (KIND . NAME) pairs from the root to NODES, nil at
the top level.  All entries are collected, including those hidden by the
display options, since refs may be cached for any of them.  A parent precedes
its descendants."
  (cl-mapcan
   (lambda (node)
     (let ((node-path (append path
                              (list (cons (f90-ts-toc-buffer-node-kind node)
                                          (f90-ts-toc-buffer-node-name node))))))
       (cons node-path
             (f90-ts-toc--refs-collect-paths
              (f90-ts-toc-buffer-node-children node) node-path))))
   nodes))


(defun f90-ts-toc--refs-state (key)
  "Return the cached refs state for KEY, or nil.
The state is a `f90-ts-toc-refs-state'."
  (and key
       (let ((table (f90-ts-toc--refs-table)))
         (and table (gethash key table)))))


(defun f90-ts-toc--refs-set (key expanded items &optional tick generation)
  "Set the refs state for KEY to a new `f90-ts-toc-refs-state'.
EXPANDED signals whether  references are shown.  TICK defaults to the current
`buffer-chars-modified-tick' of the source buffer.  GENERATION defaults to
the current project change generation of the source buffer, see
`f90-ts-toc--project-generation'.  Pass TICK and GENERATION explicitly when
carrying over cached ITEMS unchanged (collapse, or expand from cache), so a
stale entry does not become fresh by being toggled.  Must be called with the
toc buffer as current buffer."
  (let ((src f90-ts-toc--buffer-source))
    (with-current-buffer src
      (unless f90-ts-toc--refs
        (setq f90-ts-toc--refs (make-hash-table :test 'equal)))
      (puthash key
               (make-f90-ts-toc-refs-state
                :expanded   expanded
                :tick       (or tick (buffer-chars-modified-tick))
                :items      items
                :generation (or generation
                                (f90-ts-toc--project-generation
                                 (f90-ts-toc--project-key src)))
                :backend    (xref-find-backend))
               f90-ts-toc--refs))))


(defun f90-ts-toc--refs-expanded-p (key)
  "Return non-nil if the references of KEY are expanded."
  (and key
       (let ((state (f90-ts-toc--refs-state key)))
         (and state (f90-ts-toc-refs-state-expanded state)))))


(defun f90-ts-toc--refs-stale-p (key)
  "Return non-nil if the cached references for KEY are stale.
That is the case if references have been fetched at least once (a state
with a tick exists, including the empty-result case) and either the
source buffer was modified since then (the declaration may have moved),
or the project change generation advanced since then (an edit in any
buffer of the same project may have shifted a reference line or added a
new one), see `f90-ts-toc--project-generation', or the xref backend of the
source buffer is another one than the one which provided the items (like if
eglot connected only after references were fetched from a simpler backend)."
  (and key
       (let ((state (f90-ts-toc--refs-state key)))
         (and state
              (f90-ts-toc-refs-state-tick state)
              (or (not (eql (f90-ts-toc-refs-state-tick state)
                            (buffer-chars-modified-tick
                             f90-ts-toc--buffer-source)))
                  (not (eql (f90-ts-toc-refs-state-generation state)
                            (f90-ts-toc--project-generation
                             (f90-ts-toc--project-key
                              f90-ts-toc--buffer-source))))
                  (not (eq (f90-ts-toc-refs-state-backend state)
                           (f90-ts-toc--refs-backend))))))))


(defun f90-ts-toc--refs-indicator (key)
  "Return the indicator string for the entry with path KEY.
The glyph is a down-pointing triangle if the references are expanded and an
right-pointing one otherwise.  If the references have been fetched at least
once, the cached count is appended."
  (let ((state (f90-ts-toc--refs-state key)))
    (if state
        (let ((expanded (f90-ts-toc-refs-state-expanded state))
              (items    (f90-ts-toc-refs-state-items state)))
          (format "%s %d" (if expanded "▾" "▸") (length items)))
      "▸")))


(defun f90-ts-toc--refs-indicator-help (key)
  "Return the help-echo text for the reference indicator of KEY."
  (let ((state (f90-ts-toc--refs-state key)))
    (if state
        (let ((n (length (f90-ts-toc-refs-state-items state))))
          (if (f90-ts-toc--refs-stale-p key)
              (format "%d reference%s (stale, C-u TAB to reload)"
                      n (if (= n 1) "" "s"))
            (format "%d reference%s" n (if (= n 1) "" "s"))))
      "mouse-1: show references")))


(defun f90-ts-toc--refs-indicator-text (indicator key)
  "Return the text to append to the line of KEY for the reference INDICATOR.
That is INDICATOR after a space.  It gets its own keymap and face so that
clicks on it toggle the references instead of previewing the entry.  It is
dimmed if the cached references are stale."
  (propertize
   (concat " " indicator)
   'keymap               f90-ts-toc--indicator-map
   'mouse-face           'highlight
   'face                 (if (f90-ts-toc--refs-stale-p key)
                             'f90-ts-toc-dimmed-face
                           'f90-ts-toc-indicator-face)
   'help-echo            (f90-ts-toc--refs-indicator-help key)
   'f90-ts-toc-indicator t
   'f90-ts-toc-key       key))


(defun f90-ts-toc--refs-add-indicator (line indicator key)
  "Return LINE with the reference INDICATOR appended for KEY.
See `f90-ts-toc--refs-indicator-text'."
  (concat line (f90-ts-toc--refs-indicator-text indicator key)))


(defvar f90-ts-toc--loc-info-cache (make-hash-table :test #'eq :weakness 'key)
  "Maps xref locations to their (FILE LINE COLUMN) via a hash-table.
See `f90-ts-toc--refs-loc-info'.")


(defun f90-ts-toc--refs-loc-info (loc)
  "Return (FILE LINE COLUMN) of the xref location LOC.
Any element can be nil.  File locations are read directly.  Other kinds of
locations, as made by simple backends which refer to buffers, have no file and
line slots, so they are resolved through their marker, which is cheap for a live
buffer.  The result is cached, since it is needed several times per item."
  (or (gethash loc f90-ts-toc--loc-info-cache)
      (puthash
       loc
       (if (cl-typep loc 'xref-file-location)
           (list (xref-file-location-file loc)
                 (xref-file-location-line loc)
                 (xref-file-location-column loc))
         (let ((m (ignore-errors (xref-location-marker loc))))
           (if (and (markerp m)
                    (marker-position m)
                    (buffer-live-p (marker-buffer m)))
               (with-current-buffer (marker-buffer m)
                 (save-restriction
                   (widen)
                   (save-excursion
                     (goto-char m)
                     (list (buffer-file-name)
                           (line-number-at-pos)
                           (current-column)))))
             (list nil (ignore-errors (xref-location-line loc)) nil))))
       f90-ts-toc--loc-info-cache)))


(defun f90-ts-toc--refs-file (loc)
  "Return the file name of xref location LOC, or nil."
  (nth 0 (f90-ts-toc--refs-loc-info loc)))


(defun f90-ts-toc--refs-line (loc)
  "Return the line number of xref location LOC, or 0 if it has none."
  (or (nth 1 (f90-ts-toc--refs-loc-info loc))
      0))


(defun f90-ts-toc--refs-column (loc)
  "Return the column of xref location LOC, or 0 if it has none."
  (or (nth 2 (f90-ts-toc--refs-loc-info loc))
      0))


(defun f90-ts-toc--better-enclosing-ref (a b)
  "Return the better of two enclosing references A and B.
A and B are cons cells of the form (NAME . SIZE)."
  (cond
   ((null a) b)
   ((null b) a)
   ((< (cdr a) (cdr b)) a)
   (t b)))


(defun f90-ts-toc--refs-enclosing-pos-aux (nodes pos &optional path)
  "Return the best enclosing reference among NODES at POS.
PATH is the path of the parent of NODES, nil at the top level."
  (cl-reduce
   (lambda (best n)
     (if (f90-ts-toc--kind-hidden-p
          (f90-ts-toc-buffer-node-kind n) path)
         best
       (let* ((span (f90-ts-toc-buffer-node-span n))
              ;; in the toc context, references should refer to structures,
              ;; so the structure they are appear in is determined instead
              (size (and span
                         (not (f90-ts-toc--non-struct-kind-p
                               (f90-ts-toc-buffer-node-kind n)))
                         (<= (car span) pos)
                         (<= pos (cdr span))
                         (- (cdr span) (car span))))
              (candidate
               (and size
                    (cons (f90-ts-toc-buffer-node-name n) size))))
         (f90-ts-toc--better-enclosing-ref
          best
          (f90-ts-toc--better-enclosing-ref
           candidate
           (f90-ts-toc--refs-enclosing-pos-aux
            (f90-ts-toc-buffer-node-children n) pos
            (f90-ts-toc--node-path n path)))))))
   nodes
   :initial-value nil))


(defun f90-ts-toc--refs-enclosing-pos (nodes pos)
  "Return the name of the innermost node in NODES whose span encloses POS.
Return nil if no such node exists.  Nodes hidden by a local switch
are skipped, since the innermost visible structure gives the label we want.
Entries made from a single statement, like variables, are skipped as well: a
reference in the declaration of an argument belongs to the procedure."
  (car (f90-ts-toc--refs-enclosing-pos-aux nodes pos)))


(defun f90-ts-toc--refs-enclosing (nodes src line &optional column)
  "Return the name of the innermost node in NODES enclosing source LINE/COLUMN.
SRC is the source buffer.  COLUMN (default 0) is added to the start of the
line before the span check, since node spans are trimmed to the actual
definition text and a reference at the start of an indented procedure line (for
example a return type before the name) would otherwise resolve to its parent.
Return nil if LINE is zero or no node encloses it."
  (when (> line 0)
    (let ((pos (with-current-buffer src
                 (save-restriction
                   (widen)
                   (save-excursion
                     (goto-char (point-min))
                     (forward-line (1- line))
                     (forward-char (or column 0))
                     (point))))))
      (f90-ts-toc--refs-enclosing-pos nodes pos))))


(defun f90-ts-toc--refs-internal-p (item src)
  "Return non-nil if the xref-item ITEM refers to a position in buffer SRC."
  (let ((file     (f90-ts-toc--refs-file (xref-item-location item)))
        (src-file (buffer-file-name src)))
    (and file src-file (file-equal-p file src-file))))


(defun f90-ts-toc--refs-description (item src)
  "Return a one line description of the xref-item ITEM, relative to SRC.
It has the form \"FILE:LINE: SUMMARY\" for references in other files and
\"line LINE: SUMMARY\" for references in the buffer SRC.  This is the
information which the reference lines leave out, see
`f90-ts-toc--refs-render-text'.  It is shown as tooltip and by eldoc."
  (let* ((loc      (xref-item-location item))
         (file     (f90-ts-toc--refs-file loc))
         (line     (f90-ts-toc--refs-line loc))
         (internal (f90-ts-toc--refs-internal-p item src))
         (summary  (string-trim (or (xref-item-summary item) "")))
         (where    (cond (internal    (and (> line 0) (format "line %d" line)))
                         ((null file) nil)
                         ((> line 0)  (format "%s:%d"
                                              (abbreviate-file-name file) line))
                         (t           (abbreviate-file-name file)))))
    (mapconcat #'identity
               (seq-remove #'string-empty-p (list (or where "") summary))
               ": ")))


(defun f90-ts-toc--ref-arrow (prefix)
  "Return PREFIX marked as the arrow of a reference line.
The mark is the property `f90-ts-toc-ref-arrow', which `f90-ts-toc--ref-line'
uses to draw the arrow in `f90-ts-toc-ref-face' only."
  (propertize prefix 'f90-ts-toc-ref-arrow t))


(defun f90-ts-toc--refs-render-text (item nodes src depth)
  "Return the display text for the reference ITEM.
References in the source buffer SRC are labelled \"L> NAME\" (see
`f90-ts-toc-ref-internal-prefix') with the innermost enclosing entry of NODES,
falling back to the summary if there is none.  References in other files are
labelled \"L>> FILE:LINE\" (see `f90-ts-toc-ref-external-prefix'), with FILE
without its directory.  The summary and the line number of internal
references are not part of the text, see `f90-ts-toc--refs-description'.
The text is truncated to the available width at DEPTH."
  (let* ((loc   (xref-item-location item))
         (file  (f90-ts-toc--refs-file loc))
         (line  (f90-ts-toc--refs-line loc))
         (avail (and f90-ts-toc--render-width
                     (max 10 (- f90-ts-toc--render-width
                                (f90-ts-toc--indent-width depth)))))
         (limit (or avail 40)))
    (truncate-string-to-width
     (if (f90-ts-toc--refs-internal-p item src)
         (let ((enc (f90-ts-toc--refs-enclosing
                     nodes src line (f90-ts-toc--refs-column loc))))
           (if (and enc (not (string-empty-p enc)))
               (concat (f90-ts-toc--ref-arrow f90-ts-toc-ref-internal-prefix)
                       " " enc)
             (string-trim (or (xref-item-summary item) ""))))
       (cond
        ((and file (> line 0))
         (format "%s %s:%d"
                 (f90-ts-toc--ref-arrow f90-ts-toc-ref-external-prefix)
                 (file-name-nondirectory file) line))
        (file (format "%s %s"
                      (f90-ts-toc--ref-arrow f90-ts-toc-ref-external-prefix)
                      (file-name-nondirectory file)))
        (t    (string-trim (or (xref-item-summary item) "")))))
     limit)))


(defun f90-ts-toc--ref-line (owner-path depth text face dimmed help item)
  "Return a reference line of the entry OWNER-PATH at DEPTH, without newline.
TEXT is shown indented by DEPTH, in FACE, with the tooltip HELP.  DIMMED is
non-nil if the filter dims the owner entry.  The xref-item ITEM is highlighted
by the mouse and carries ITEM as `f90-ts-toc-ref'.  The line has no marker, see
`f90-ts-toc--buffer-render-refs'.  This only builds the string."
  (let ((line (apply #'propertize
                     (concat (make-string (f90-ts-toc--indent-width depth)
                                          ?\s)
                             text)
                     'f90-ts-toc-key     owner-path
                     'f90-ts-toc-depth   depth
                     'f90-ts-toc-nomatch dimmed
                     'face               face
                     'help-echo          help
                     (list 'f90-ts-toc-ref item
                           'mouse-face     'highlight)))
        ;; the arrow uses the plain ref face, so that for example a slant of
        ;; the external face does not distort it; dimming faces stay
        (arrow-face (if (memq face '(f90-ts-toc-ref-internal-face
                                     f90-ts-toc-ref-external-face))
                        'f90-ts-toc-ref-face
                      face))
        (pos 0))
    (while-let ((beg (text-property-any pos (length line)
                                        'f90-ts-toc-ref-arrow t line)))
      (let ((end (or (next-single-property-change
                      beg 'f90-ts-toc-ref-arrow line)
                     (length line))))
        (put-text-property beg end 'face arrow-face line)
        (setq pos end)))
    line))


(defun f90-ts-toc--buffer-render-refs (owner-path depth owner-dimmed)
  "Insert the reference lines of the entry with path OWNER-PATH below its line.
OWNER-PATH is the path key of the entry, DEPTH the indentation depth (one more
than the entry), OWNER-DIMMED non-nil if the owner entry is dimmed by the
filter.  The items are read from the refs cache of the source buffer; if they
are stale, the lines are dimmed with `f90-ts-toc-dimmed-face'.  Reference lines
do not carry `f90-ts-toc-marker', so they are not entries: they are not
associated with a source position, they are not confined on their own (they
inherit the confinement of the entry above), and the entry commands signal
\"No node on this line\" on them."
  (when-let* ((state (f90-ts-toc--refs-state owner-path))
              ((f90-ts-toc-refs-state-expanded state))
              (src   f90-ts-toc--buffer-source)
              ((buffer-live-p src)))
    (let* ((items (f90-ts-toc-refs-state-items state))
           (stale (f90-ts-toc--refs-stale-p owner-path))
           (nodes f90-ts-toc--buffer-nodes)
           (face-for
            (lambda (item)
              (cond (stale        'f90-ts-toc-dimmed-face)
                    (owner-dimmed 'f90-ts-toc-filter-dimmed-face)
                    ((f90-ts-toc--refs-internal-p item src)
                     'f90-ts-toc-ref-internal-face)
                    (t            'f90-ts-toc-ref-external-face))))
           (lines
            (mapcar
             (lambda (item)
               (f90-ts-toc--ref-line
                owner-path depth
                (f90-ts-toc--refs-render-text item nodes src depth)
                (funcall face-for item) owner-dimmed
                (f90-ts-toc--refs-description item src)
                item))
             items)))
      (insert (mapconcat (lambda (line) (concat line "\n")) lines)))))


(defvar f90-ts-toc--scratch-cache nil
  "Hash table mapping file names to parsed scratch buffers, or nil.
Bound by `f90-ts-toc--call-with-scratch-cache' so that each file is read and
parsed at most once per reference collection.  A value of `:none' records a
file that could not be read or parsed.")


(defun f90-ts-toc--call-with-scratch-cache (fn)
  "Call FN with a scratch cache bound, and kill its buffers afterwards.
If a cache is already bound, just call FN."
  (if f90-ts-toc--scratch-cache
      (funcall fn)
    (let ((f90-ts-toc--scratch-cache (make-hash-table :test #'equal)))
      (unwind-protect (funcall fn)
        (maphash (lambda (_file buf)
                   (when (buffer-live-p buf) (kill-buffer buf)))
                 f90-ts-toc--scratch-cache)))))


(defun f90-ts-toc--scratch-buffer (file)
  "Return a hidden buffer with a parser holding the contents of FILE.
The language is the one of the current backend.
Return nil if FILE cannot be read or parsed; no buffer is left behind then.
The buffer runs no mode hooks.  The caller has to kill it."
  (when-let* ((lang     (f90-ts-toc--lang))
              (language (f90-ts-toc-lang-language lang))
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


(defun f90-ts-toc--parsed-buffer (file)
  "Return a buffer with a parser holding the contents of FILE, or nil.
Prefer a buffer that already visits FILE.  Otherwise read FILE into a hidden
scratch buffer, which runs no mode hooks, so no eglot, and never leaves a
buffer behind in the buffer list; it is cached in `f90-ts-toc--scratch-cache'
and killed by `f90-ts-toc--call-with-scratch-cache'."
  (let ((visiting (find-buffer-visiting file)))
    (if (and visiting
             (with-current-buffer visiting (treesit-parser-list)))
        visiting
      (let ((cached (and f90-ts-toc--scratch-cache
                         (gethash file f90-ts-toc--scratch-cache))))
        (cond
         ((eq cached :none) nil)
         (cached cached)
         (t
          (let ((buf (f90-ts-toc--scratch-buffer file)))
            (when f90-ts-toc--scratch-cache
              (puthash file (or buf :none) f90-ts-toc--scratch-cache))
            buf)))))))


(defun f90-ts-toc--ref-statement-p (item pred)
  "Return non-nil if the line of reference ITEM lies in a node satisfying PRED.
PRED is called with the leaf node at the first non-blank character of the line
and each of its ancestors.  The first non-blank character is used because
`treesit-node-at' returns the node before point in leading whitespace, which
is the previous line.  The file of ITEM is not visited: see
`f90-ts-toc--parsed-buffer'."
  (let* ((loc (xref-item-location item))
         (file (f90-ts-toc--refs-file loc))
         (line (and file
                    (f90-ts-toc--refs-line loc)))
         (buf  (and line
                    (> line 0)
                    (f90-ts-toc--parsed-buffer file))))
    (when buf
      (with-current-buffer buf
        (save-excursion
          (save-restriction
            (widen)
            (goto-char (point-min))
            (forward-line (1- line))
            (back-to-indentation)
            (let ((node (treesit-node-at (point))))
              (and node
                   (treesit-parent-until node pred t)))))))))


(defun f90-ts-toc--ref-valid-p (item entry-line src-file)
  "Return non-nil if ITEM is a valid reference.

ENTRY-LINE and SRC-FILE identify the declaration to exclude."
  (let* ((loc (xref-item-location item))
         (line (f90-ts-toc--refs-line loc))
         (file (f90-ts-toc--refs-file loc)))
    (and (not (and (> line 0)
                   (= line entry-line)
                   (or (null src-file)
                       (null file)
                       (file-equal-p file src-file))))
         (not (f90-ts-toc--ref-statement-p
               item (f90-ts-toc--ref-skip-predicate))))))


(defun f90-ts-toc--ref-lessp (ref-a ref-b)
  "Return non-nil if reference REF-A should precede reference REF-B."
  (let* ((loc-a (xref-item-location ref-a))
         (loc-b (xref-item-location ref-b))
         (group-a (or (xref-location-group loc-a) ""))
         (group-b (or (xref-location-group loc-b) ""))
         (line-a (f90-ts-toc--refs-line loc-a))
         (line-b (f90-ts-toc--refs-line loc-b)))
    (or (string-lessp group-a group-b)
        (and (string-equal group-a group-b)
             (< line-a line-b)))))


(defun f90-ts-toc--refs-collect (backend id entry-line &optional src-file)
  "Return filtered, sorted xref-items referencing ID under BACKEND.
Drop the declaration itself and the references which the backend skips, see
`f90-ts-toc--ref-skip-predicate'.
Sort by `xref-location-group' and the line, see `f90-ts-toc--refs-line'."
  (let ((items (xref-backend-references backend id)))
    (seq-sort
     #'f90-ts-toc--ref-lessp
     (f90-ts-toc--call-with-scratch-cache
      (lambda ()
        (seq-filter
         (lambda (item)
           (f90-ts-toc--ref-valid-p item entry-line src-file))
         items))))))


(defun f90-ts-toc--refs-fetch (marker)
  "Return xref-items referencing the identifier at MARKER.
Widens the source buffer first (the panel may have narrowed it),
refuses to run under the etags backend.
Reference collecting, filtering and sorting is done by
`f90-ts-toc--refs-collect'."
  (let ((src-buf (marker-buffer marker))
        (inhibit-redisplay t))
    (with-current-buffer src-buf
      (save-restriction
        (widen)
        (save-excursion
          (goto-char marker)
          (let ((backend (xref-find-backend)))
            (when (eq backend 'etags)
              (user-error "No xref backend (etags not supported)"))
            (let ((id (or (xref-backend-identifier-at-point backend)
                          (user-error "No identifier at entry"))))
              (f90-ts-toc--refs-collect backend id (line-number-at-pos)
                                        (buffer-file-name)))))))))


(defun f90-ts-toc--refs-find-key (key)
  "Return the start of the entry line whose `f90-ts-toc-key' equals KEY.
Reference lines carry the key of their owner, but the owner entry line is
rendered before its references, so the first match is the entry.  Return nil
if KEY is nil or not found."
  (when key
    (car (cl-find
          key (f90-ts-toc--lines (f90-ts-toc--buffer-body-start))
          :key (lambda (line) (f90-ts-toc--line-get line 'f90-ts-toc-key))
          :test #'equal))))


(defun f90-ts-toc--refs-goto-key (key)
  "Move point in the toc buffer to the entry line with `f90-ts-toc-key' KEY."
  (when-let* ((pos (f90-ts-toc--refs-find-key key))
              (win (get-buffer-window (current-buffer) 'visible)))
    (goto-char pos)
    (set-window-point win pos)
    (unless (pos-visible-in-window-p pos win)
      (with-selected-window win (recenter)))))


(defun f90-ts-toc--refs-jump-to-item (item)
  "Jump to the location of the xref-item ITEM in the source."
  (let* ((loc (xref-item-location item))
         (m   (xref-location-marker loc)))
    (unless (and m (buffer-live-p (marker-buffer m)))
      (user-error "Reference location no longer live"))
    (select-window (f90-ts-toc--buffer-source-window (marker-buffer m)))
    (push-mark nil t)
    (unless (<= (point-min)
                (marker-position m)
                (point-max))
      (widen))
    (goto-char m)
    (recenter)))


(defun f90-ts-toc--peek-window-p (window)
  "Return non-nil if WINDOW is a peek window.
That is a window marked with the window parameter `f90-ts-toc-peek', see
`f90-ts-toc--make-peek-window'."
  (window-parameter window 'f90-ts-toc-peek))


(defun f90-ts-toc--peek-windows ()
  "Return the list of all peek windows, which is usually one or none."
  (cl-remove-if-not #'f90-ts-toc--peek-window-p
                    (window-list nil 'no-minibuf)))


(defun f90-ts-toc--find-peek-window ()
  "Return the peek window, or nil if there is none."
  (car (f90-ts-toc--peek-windows)))


(defun f90-ts-toc--make-peek-window (buf)
  "Create a peek window for BUF, mark it and return it, or nil on failure.
The window is made by splitting the source window of the toc buffer to the
right.  If that fails (for example, because the window is too small), fall back
to `display-buffer', which picks another window or pops one up.  The window is
marked with the window parameter `f90-ts-toc-peek'.  It does not show BUF yet if
it was made by splitting."
  (let* ((src-win (f90-ts-toc--buffer-source-window
                   f90-ts-toc--buffer-source))
         (win (or (condition-case nil
                      (split-window src-win nil 'right)
                    (error nil))
                  (display-buffer
                   buf '((display-buffer-use-some-window
                          display-buffer-pop-up-window)
                         (inhibit-same-window . t))))))
    (when win
      (set-window-parameter win 'f90-ts-toc-peek t))
    win))


(defun f90-ts-toc--refs-peek-window (buf)
  "Return a peek window displaying BUF, creating one if necessary.
The peek window is marked with the window parameter `f90-ts-toc-peek' and is
excluded from `f90-ts-toc--followed-window', so previewing references in
another file does not make the panel switch to that file's tree.  A single
peek window is reused for all other-file references, see
`f90-ts-toc--find-peek-window' and `f90-ts-toc--make-peek-window'."
  (let ((peek (or (f90-ts-toc--find-peek-window)
                  (f90-ts-toc--make-peek-window buf))))
    (when (and (window-live-p peek)
               (not (eq (window-buffer peek) buf)))
      (set-window-buffer peek buf))
    peek))


(defun f90-ts-toc--refs-close-peek-window ()
  "Delete the peek window of the toc buffer, if any.
Called when the toc buffer is killed, so the peek window does not
outlive the panel."
  (when-let* ((peek (f90-ts-toc--find-peek-window)))
    (delete-window peek)))


(defun f90-ts-toc--refs-preview-item (item)
  "Preview the location of the xref-item ITEM without leaving the toc buffer.
References in the panel's own source buffer use the normal source window;
references in other files use a peek window, so the panel keeps following the
current source buffer."
  (let* ((loc (xref-item-location item))
         (m   (xref-location-marker loc)))
    (unless (and m (buffer-live-p (marker-buffer m)))
      (user-error "Reference location no longer live"))
    (let ((same-src (eq (marker-buffer m) f90-ts-toc--buffer-source)))
      (with-selected-window (if same-src
                                (f90-ts-toc--buffer-source-window (marker-buffer m))
                              (f90-ts-toc--refs-peek-window (marker-buffer m)))
        (unless (<= (point-min)
                    (marker-position m)
                    (point-max))
          (widen))
        (goto-char m)
        (recenter)
        (pulse-momentary-highlight-one-line (point)))
      (when same-src
        ;; point in the source buffer moved to POS, so the panel's
        ;; associated mark must follow it
        (let ((pos (marker-position m)))
          (f90-ts-toc--buffer-update-position-mark pos)
          (setq f90-ts-toc--buffer-last-sync-pos  pos
                f90-ts-toc--buffer-hl-hidden-line nil)
          (hl-line-highlight))))))


(defun f90-ts-toc--refs-collapse (key)
  "Collapse the references of the entry KEY.
Keep the cached items together with their tick and generation, so expanding
again later still shows them as stale until they are reloaded.  Do nothing if
KEY has no state.  This only changes the stored state and does not render, see
`f90-ts-toc--refs-expanded-p' to find out if there is anything to collapse."
  (when-let* ((state (f90-ts-toc--refs-state key)))
    (setf (f90-ts-toc-refs-state-expanded state) nil)))


(defun f90-ts-toc--refs-reload (key marker)
  "Fetch the references of the entry KEY at MARKER again and expand it.
The cache is ignored.  Must be called with the toc buffer as current buffer."
  (f90-ts-toc--refs-set key t (funcall f90-ts-toc-refs-function marker)))


(defun f90-ts-toc--refs-expand (key marker)
  "Expand the references of the entry KEY at MARKER.
Reuse the cached items, and their tick and generation unchanged, unless they
are stale or were never fetched.  A state with a tick counts as fetched, also
if the result was empty, so such an entry is not fetched again on every
expand.  Xref locations are line-based and may have shifted, so stale items
are fetched again, see `f90-ts-toc--refs-reload'.
Must be called with the toc buffer as current buffer."
  (let ((state (f90-ts-toc--refs-state key)))
    (if (and state
             (f90-ts-toc-refs-state-tick state)
             (not (f90-ts-toc--refs-stale-p key)))
        (f90-ts-toc--refs-set key t (f90-ts-toc-refs-state-items state)
                              (f90-ts-toc-refs-state-tick state)
                              (f90-ts-toc-refs-state-generation state))
      (f90-ts-toc--refs-reload key marker))))


(defun f90-ts-toc-buffer-toggle-refs (&optional reload)
  "Toggle the references of the entry at point.
With a prefix argument RELOAD, the references are fetched again even if they
are already cached, and the entry is expanded.  On a reference or placeholder
line, the owner entry is collapsed and point moves to it.  Signal a
`user-error' if reference expansion is not available or the line has no
referenceable entry."
  (interactive "P")
  (unless (f90-ts-toc--refs-available-p)
    (user-error "Reference expansion is not available"))
  (let ((bol (line-beginning-position)))
    (cond
     ((get-text-property bol 'f90-ts-toc-marker)
      ;; entry line: toggle, reload or expand
      (let* ((key    (get-text-property bol 'f90-ts-toc-key))
             (marker (f90-ts-toc--buffer-marker-at-point))
             (kind   (get-text-property bol 'f90-ts-toc-kind))
             ;; the entry name is the cdr of the last (KIND . NAME) pair of key
             (name   (and key (cdr (car (last key))))))
        (unless (and key marker)
          (user-error "No node on this line"))
        (unless (f90-ts-toc--referenceable-p kind name)
          (user-error "This entry has no references"))
        (cond
         (reload                              (f90-ts-toc--refs-reload key marker))
         ((f90-ts-toc--refs-expanded-p key)   (f90-ts-toc--refs-collapse key))
         (t                                   (f90-ts-toc--refs-expand key marker)))
        (f90-ts-toc--buffer-rerender t)
        (f90-ts-toc--refs-goto-key key)))
     ((get-text-property bol 'f90-ts-toc-key)
      ;; reference or placeholder line: collapse the owner, move to it
      (let ((owner-key (get-text-property bol 'f90-ts-toc-key)))
        (f90-ts-toc--refs-collapse owner-key)
        (f90-ts-toc--buffer-rerender t)
        (f90-ts-toc--refs-goto-key owner-key)))
     (t
      (user-error "No node on this line")))))


(defun f90-ts-toc-buffer-collapse-all-refs ()
  "Collapse all expanded reference lists in the toc buffer."
  (interactive)
  (when-let* ((table    (f90-ts-toc--refs-table))
              (expanded (seq-filter #'f90-ts-toc--refs-expanded-p
                                    (hash-table-keys table))))
    (mapc #'f90-ts-toc--refs-collapse expanded)
    (f90-ts-toc--buffer-rerender t)))


(defun f90-ts-toc-buffer-mouse-toggle-refs (event)
  "Toggle the references of the entry clicked in EVENT."
  (interactive "e")
  (mouse-set-point event)
  (f90-ts-toc-buffer-toggle-refs))


(defun f90-ts-toc-buffer-toggle-refs-show ()
  "Toggle whether reference indicators are shown in the toc buffer."
  (interactive)
  (setq f90-ts-toc-show-refs (not f90-ts-toc-show-refs))
  (f90-ts-toc--buffer-rerender t)
  (message "F90-TS-TOC: reference indicators %s"
           (if f90-ts-toc-show-refs "shown" "hidden")))


(defun f90-ts-toc--refs-search-find-stale (seen)
  "Find the first TOC entry with expanded, stale references.
Entries whose key is in the list SEEN, the ones already refreshed in the
current cycle, are skipped, see `f90-ts-toc--refs-refresh-seen'.
Return (KEY . MARKER), or nil if no such entry exists."
  (when-let* ((line (cl-find-if
                     (lambda (line)
                       (let ((key (f90-ts-toc--line-get line 'f90-ts-toc-key)))
                         (and key
                              (f90-ts-toc--line-get line 'f90-ts-toc-marker)
                              (f90-ts-toc--refs-expanded-p key)
                              (f90-ts-toc--refs-stale-p key)
                              (not (member key seen)))))
                     (f90-ts-toc--lines (f90-ts-toc--buffer-body-start)))))
    (cons (f90-ts-toc--line-get line 'f90-ts-toc-key)
          (f90-ts-toc--line-get line 'f90-ts-toc-marker))))


(defvar-local f90-ts-toc--busy-overlay nil
  "Overlay showing the star of `f90-ts-toc--buffer-show-busy', or nil.")


(defun f90-ts-toc--refs-busy-p ()
  "Return non-nil while the lazy reference refresh cycle is running.
That is, from the moment stale expanded references are found until the last of
them is fetched, see `f90-ts-toc--refs-schedule-refresh-if-stale'."
  (timerp f90-ts-toc--refs-refresh-timer))


(defun f90-ts-toc--buffer-show-busy ()
  "Show or hide the star at the end of the first line of the toc buffer.
The star is shown if `f90-ts-toc--refs-busy-p' holds, so one sees that the
references are updated and the lists below may still change.  It is an overlay
and not buffer text, so it needs no rendering and the layout of the header does
not depend on it.  It is set again after every render, since erasing the buffer
collapses it.  If the name of the source buffer fills the whole panel width, the
star may be clipped.  Must be called with the toc buffer as current buffer."
  (when (overlayp f90-ts-toc--busy-overlay)
    (delete-overlay f90-ts-toc--busy-overlay))
  (setq f90-ts-toc--busy-overlay nil)
  (when (and (f90-ts-toc--refs-busy-p)
             (> (point-max) (point-min)))
    (let* ((eol (save-excursion
                  (goto-char (point-min))
                  (line-end-position)))
           (ov  (make-overlay (point-min) eol nil t)))
      (overlay-put ov 'after-string
                   (propertize "*"
                               'face      'f90-ts-toc-busy-face
                               'help-echo "References are being updated"))
      (setq f90-ts-toc--busy-overlay ov))))


(defun f90-ts-toc--refs-refresh-finish ()
  "End the lazy ref refresh cycle.
Clear the timer and the list of the keys refreshed in this cycle, so the panel
does not poll the backend while idle and a later staleness starts a fresh cycle,
see `f90-ts-toc--refs-schedule-refresh-if-stale'.  This does not cancel a
pending timer.  Must be called with the toc buffer as current buffer, since the
list is buffer-local."
  (setq f90-ts-toc--refs-refresh-timer nil
        f90-ts-toc--refs-refresh-seen  nil)
  (f90-ts-toc--buffer-show-busy))


(defun f90-ts-toc--refs-refresh-step ()
  "Refetch one displayed stale expanded reference list, then reschedule.
It runs in the toc buffer and finds the first entry line whose references are
expanded and stale and that has not been refreshed in the current cycle.
When no such entry remains the cycle ends and the timer is cleared, so the
panel does not poll the backend while idle.
An error during a single refetch is reported as a message and does not stop
the cycle.  Any other error in the step (finding the stale entry, re-rendering)
is reported as a message and ends the cycle via
`f90-ts-toc--refs-refresh-finish'."
  (let ((toc-buf (get-buffer f90-ts-toc--buffer-name)))
    (when (buffer-live-p toc-buf)
      (with-current-buffer toc-buf
        (condition-case err
            (let ((src f90-ts-toc--buffer-source))
              (if (not (and (buffer-live-p src)
                            (f90-ts-toc--refs-available-p src)
                            (f90-ts-toc--refs-table)))
                  (f90-ts-toc--refs-refresh-finish)
                (pcase-let ((`(,key . ,marker)
                             (f90-ts-toc--refs-search-find-stale
                              f90-ts-toc--refs-refresh-seen)))
                  (cond
                   ((and key marker)
                    (push key f90-ts-toc--refs-refresh-seen)
                    (condition-case err
                        (let ((items (funcall f90-ts-toc-refs-function marker)))
                          (f90-ts-toc--refs-set key t items))
                      (error
                       (message "f90-ts-toc: ref refresh failed for %S: %s"
                                key (error-message-string err))))
                    (f90-ts-toc--buffer-rerender t)
                    (setq f90-ts-toc--refs-refresh-timer
                          (run-with-idle-timer f90-ts-toc-refs-refresh-delay nil
                                               #'f90-ts-toc--refs-refresh-step)))
                   (t
                    (f90-ts-toc--refs-refresh-finish))))))
          (error
           ;; always end the cycle, otherwise the timer variable stays
           ;; non-nil and no new cycle can be started
           (f90-ts-toc--refs-refresh-finish)
           (message "f90-ts-toc: ref refresh step failed: %s"
                    (error-message-string err))))))))


(defun f90-ts-toc--refs-schedule-refresh-if-stale ()
  "Start the lazy ref refresh cycle if some displayed entry is stale.
Cheap sweep over the panel lines: if any entry line is expanded and its
cached references are stale (typically because the project generation
advanced after an edit in another buffer of the same project, or because
the panel just switched back to a source whose references were fetched
earlier), a single idle timer is started that refetches one entry at a
time, see `f90-ts-toc--refs-refresh-step'.  Does nothing if a cycle is
already running or no displayed entry is stale, so the cost on every idle
tick of the main timer is just this sweep.  Must be called with the toc
buffer as current buffer."
  (unless f90-ts-toc--refs-refresh-timer
    (let ((src f90-ts-toc--buffer-source))
      (when (and (buffer-live-p src)
                 (f90-ts-toc--refs-available-p src)
                 (f90-ts-toc--refs-table)
                 (f90-ts-toc--refs-search-find-stale
                  f90-ts-toc--refs-refresh-seen))
        (setq f90-ts-toc--refs-refresh-timer
              (run-with-idle-timer f90-ts-toc-refs-refresh-delay nil
                                   #'f90-ts-toc--refs-refresh-step))
        (f90-ts-toc--buffer-show-busy)))))


;;;-----------------------------------------------------------------------------
;;; toc buffer: rendering hooks


(defun f90-ts-toc--refs-render-start ()
  "Remember if reference expansion is available for the render in progress.
This is a function of `f90-ts-toc--render-start-hook'.  The backend is asked
once per render and not once per entry."
  (setf (alist-get 'refs f90-ts-toc--render-state)
        (f90-ts-toc--refs-available-p)))


(defun f90-ts-toc--refs-line-suffix (kind name node-path)
  "Return the reference indicator for the entry NODE-PATH, or nil.
This is a function of `f90-ts-toc--line-suffix-functions'.  There is an
indicator if reference expansion is available and an entry of KIND and NAME is
referenceable.  It starts with a space."
  (when (and (alist-get 'refs f90-ts-toc--render-state)
             (f90-ts-toc--referenceable-p kind name))
    (f90-ts-toc--refs-indicator-text
     (f90-ts-toc--refs-indicator node-path) node-path)))


(defun f90-ts-toc--refs-node-lines (node-path depth dimmed)
  "Insert the reference lines below the entry NODE-PATH if they are expanded.
This is a function of `f90-ts-toc--node-lines-functions'.  See
`f90-ts-toc--buffer-render-refs' for DEPTH and DIMMED."
  (when (and (alist-get 'refs f90-ts-toc--render-state)
             (f90-ts-toc--refs-expanded-p node-path))
    (f90-ts-toc--buffer-render-refs node-path depth dimmed)))


(add-hook 'f90-ts-toc--nodes-changed-functions #'f90-ts-toc--buffer-refs-prune)
(add-hook 'f90-ts-toc--render-start-hook #'f90-ts-toc--refs-render-start)
(add-hook 'f90-ts-toc--line-suffix-functions #'f90-ts-toc--refs-line-suffix)
(add-hook 'f90-ts-toc--node-lines-functions #'f90-ts-toc--refs-node-lines)
;; the busy star is drawn after the indicators
(add-hook 'f90-ts-toc--render-end-hook #'f90-ts-toc--buffer-show-busy 50)

(provide 'f90-ts-toc-references)

;;; f90-ts-toc-references.el ends here
