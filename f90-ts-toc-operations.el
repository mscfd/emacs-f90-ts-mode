;;; f90-ts-toc-operations.el --- Commands and operations on entries of the f90-ts toc panel -*- lexical-binding: t; -*-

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

;; Commands acting on entries (jump, preview, mark, comment, narrow, walk),
;; the display toggles and the filter commands.
;;
;; Part of the f90-ts toc panel, see `f90-ts-toc.el'.

;;; Code:

(require 'cl-lib)
(require 'hl-line)
(require 'pulse)

(require 'f90-ts-toc-auxiliary)
(require 'f90-ts-toc-lang)
(require 'f90-ts-toc-indicators)
(require 'f90-ts-toc-references)

;; Back references to files later in the load order.  These are only used
;; at run time, after everything is loaded.
(declare-function f90-ts-toc--buffer-show "f90-ts-toc")


;;;-----------------------------------------------------------------------------
;; Filter and menu state

(defvar f90-ts-toc-mode-menu)


(defvar f90-ts-toc--filter-history nil
  "Minibuffer history of the filter strings of the toc buffer.
Each element is a string carrying the text property `f90-ts-toc-regexp', whose
value is `regexp' or `substring', the regexp option the filter was used with.
Inserting an element into the minibuffer as a whole, as
`previous-history-element' does, restores that option,
see `f90-ts-toc--filter-history-restore-option'.
The property is plain text property data, so `savehist' keeps it.")


(defun f90-ts-toc--filter-history-add (text is-regexp)
  "Add the filter TEXT with its regexp option IS-REGEXP to the filter history.
An element with the same string and option is moved to the front.  An empty
TEXT is not added."
  (unless (string-empty-p text)
    (let ((item (propertize text 'f90-ts-toc-regexp
                            (if is-regexp 'regexp 'substring)))
          (max  (or (get 'f90-ts-toc--filter-history 'history-length)
                    history-length)))
      (setq f90-ts-toc--filter-history
            (cons item
                  (cl-remove-if
                   (lambda (old)
                     (and (equal old text)
                          (eq (get-text-property 0 'f90-ts-toc-regexp old)
                              (get-text-property 0 'f90-ts-toc-regexp item))))
                   f90-ts-toc--filter-history)))
      (when (and (natnump max)
                 (> (length f90-ts-toc--filter-history) max))
        (setcdr (nthcdr (1- max) f90-ts-toc--filter-history) nil)))))


(defvar f90-ts-toc--filter-toc-buffer nil
  "The toc buffer while its filter is read in the minibuffer.")


(defvar-keymap f90-ts-toc--filter-minibuffer-map
  :doc "Keymap for reading the filter of the toc buffer in the minibuffer."
  :parent minibuffer-local-map
  "M-r"              #'f90-ts-toc--filter-minibuffer-toggle-regexp
  "RET"              #'f90-ts-toc--filter-minibuffer-exit
  "C-j"              #'f90-ts-toc--filter-minibuffer-exit)


;;;-----------------------------------------------------------------------------
;; toc buffer: interaction

(defun f90-ts-toc--buffer-target-pos (marker)
  "Return the position in the source buffer to show for the entry at point.
MARKER is the marker of the entry, see `f90-ts-toc--buffer-entry-marker'.
For a structure that is the beginning of its line based span, see
the `span' of `f90-ts-toc-entry'.  Entries of the kinds in
non-struct kinds, for example variables, keep the position of
MARKER, since several of them can share one span."
  (let ((span (get-text-property (line-beginning-position) 'f90-ts-toc-span))
        (kind (get-text-property (line-beginning-position) 'f90-ts-toc-kind)))
    (if (and span
             kind
             (not (f90-ts-toc--non-struct-kind-p kind)))
        (car span)
      (marker-position marker))))


(defun f90-ts-toc-buffer-jump ()
  "Jump to the entry or reference on the current line in the source buffer.
On a reference line, jump to the location of the reference; otherwise jump to
the entry's identifier.  Jumping to a reference in another file makes the
panel follow that file on the next tick, which is correct for a real jump."
  (interactive)
  (if-let* ((item (get-text-property (line-beginning-position) 'f90-ts-toc-ref)))
      (f90-ts-toc--refs-jump-to-item item)
    (when-let* ((marker (f90-ts-toc--buffer-entry-marker)))
      (let ((ranges (f90-ts-toc--buffer-line-ranges))
            (pos    (f90-ts-toc--buffer-target-pos marker)))
        (select-window
         (f90-ts-toc--buffer-source-window (marker-buffer marker)))
        (push-mark nil t)
        (goto-char pos)
        (recenter)
        (f90-ts-toc--buffer-record-jump marker ranges)))))


(defun f90-ts-toc-buffer-preview ()
  "Preview the entry or reference at point without leaving the toc buffer.
On a reference line, preview the location of the reference.  References, which
refer to positions in other files are shown in a dedicated peek window so the
panel keeps following the current source buffer instead of switching to that
file's tree.
Previewing an entry moves point in the source buffer, so the entry-of-point
mark in the panel by `f90-ts-toc-position-face' is moved to that entry too."
  (interactive)
  (if-let* ((item (get-text-property (line-beginning-position) 'f90-ts-toc-ref)))
      (f90-ts-toc--refs-preview-item item)
    (when-let* ((marker (f90-ts-toc--buffer-entry-marker)))
      (let ((ranges (f90-ts-toc--buffer-line-ranges))
            (pos    (f90-ts-toc--buffer-target-pos marker)))
        (with-selected-window
            (f90-ts-toc--buffer-source-window (marker-buffer marker))
          (goto-char pos)
          (recenter)
          (pulse-momentary-highlight-one-line (point))
          (when (eq f90-ts-toc-jump-registers 'jump-and-preview)
            (f90-ts-toc--buffer-record-jump marker ranges)))
        ;; point in the source buffer moved to POS, so the panel's
        ;; associated mark must follow it
        (f90-ts-toc--buffer-update-position-mark pos)
        (setq f90-ts-toc--buffer-last-sync-pos pos
              f90-ts-toc--buffer-hl-hidden-line nil)
        (hl-line-highlight)))))


(defun f90-ts-toc--buffer-entry-span (&optional trimmed)
  "Return the span (BEG . END) of the entry on the current line.
The span refers to the source buffer.  It is the line based span, see
the `span' of `f90-ts-toc-entry', which is what the registers use.
If TRIMMED is non-nil return the trimmed span instead, see
the `trimmed' of `f90-ts-toc-entry', which is what the mark, narrow and
comment operations use, consistent with the mark operation of the language.
Signal a `user-error' if the line has no node, or if the source buffer was
modified since the toc buffer was rendered, since then the span might be
wrong."
  (let ((span (get-text-property (line-beginning-position)
                                 (if trimmed
                                     'f90-ts-toc-trimmed
                                   'f90-ts-toc-span))))
    (unless (and span (f90-ts-toc--buffer-entry-marker))
      (user-error "No node on this line"))
    (unless (eql (buffer-chars-modified-tick f90-ts-toc--buffer-source)
                 f90-ts-toc--buffer-source-tick)
      (user-error "Source buffer was modified, refresh the panel first"))
    span))


(defun f90-ts-toc--buffer-delete-ranges ()
  "Return the source ranges whose registers the entry at point deletes.
A list of (BEG . END).  For a structure that is its whole line based span, so
the registers in all of its sub-entries are included, unlike the own span which
decides what a line shows, see `f90-ts-toc--own-ranges'.  Entries of the kinds
in non-struct kinds share the span of their statement, for example
the variables of `integer :: x, y, z'.  They only get their own share of it, so
deleting at `y' does not touch a register at `x' or `z', see
`f90-ts-toc--entry-share-span'.  Signal a `user-error' as
`f90-ts-toc--buffer-entry-span'.  Must be called with the toc buffer current."
  (let ((span (f90-ts-toc--buffer-entry-span))
        (kind (get-text-property (line-beginning-position) 'f90-ts-toc-kind)))
    (or (and (f90-ts-toc--non-struct-kind-p kind)
             (f90-ts-toc--buffer-line-ranges))
        (list span))))


(defun f90-ts-toc-buffer-delete-registers ()
  "Delete all registers with a position in the span of the entry at point.
The span is the whole span of the entry, so the registers in all of its
sub-entries are deleted as well, unlike the own span which decides what a line
shows, see `f90-ts-toc--own-ranges'.  The exception are entries which share the
span of one statement, like the variables of `integer :: x, y, z': they delete
the registers of their own share of the statement only, which is the part that
shows a register on their line, see `f90-ts-toc--buffer-delete-ranges'.  Every
register with a position in the source buffer is deleted, whether its char is in
`f90-ts-toc-jump-register-chars' or not.  Registers with other contents are
not touched.  The chars in the margin of the panel are updated.  Signal a
`user-error' as `f90-ts-toc--buffer-entry-span'."
  (interactive)
  (let* ((ranges (f90-ts-toc--buffer-delete-ranges))
         (src    f90-ts-toc--buffer-source)
         (chars  (cl-loop
                  for (char . val) in register-alist
                  for marker = (f90-ts-toc--register-marker val)
                  when (and (characterp char)
                            marker
                            (eq (marker-buffer marker) src)
                            (f90-ts-toc--ranges-contain-p
                             ranges (marker-position marker)))
                  collect char)))
    (if (null chars)
        (message "No registers in this entry")
      (setq register-alist
            (cl-remove-if (lambda (elem) (memq (car elem) chars))
                          register-alist))
      (f90-ts-toc--refresh-register-marks)
      (message "Deleted register%s %s"
               (if (cdr chars) "s" "")
               (mapconcat #'char-to-string (sort chars #'<) " ")))))


(defun f90-ts-toc--buffer-entry-extent (expanded-p)
  "Return the span (BEG . END) of the entry at point in the source buffer.
If EXPANDED-P is non-nil and the entry has an expanded span, that is the span.
The backend decides which entries have one, for example the doc comments before
a structure, see `f90-ts-toc-include-doc-comments'.  Otherwise it is the
trimmed span of the node, which is what the comment operations use, see
`f90-ts-toc--buffer-entry-span'.  Signal a `user-error' as
`f90-ts-toc--buffer-entry-span'."
  (let ((span     (f90-ts-toc--buffer-entry-span t))
        (expanded (get-text-property (line-beginning-position)
                                     'f90-ts-toc-expanded)))
    (if (and expanded-p expanded)
        expanded
      span)))


(defun f90-ts-toc--buffer-check-accessible (extent)
  "Signal a `user-error' if EXTENT = (BEG . END) is not accessible.
That is the case if the source buffer is narrowed and EXTENT is not completely
inside the restriction.  Operations on such a region would silently clamp to
the restriction and act on the wrong text."
  (with-current-buffer f90-ts-toc--buffer-source
    (unless (and (<= (point-min) (car extent))
                 (<= (cdr extent) (point-max)))
      (user-error
       "Node is outside of the narrowed region of the source buffer"))))


(defun f90-ts-toc--buffer-mark-extent (extent)
  "Mark or unmark the source buffer region EXTENT = (BEG . END).
If EXTENT is already the active region in the source buffer, deactivate it.
Otherwise mark it and select the source window, since the region is only
visible there."
  (f90-ts-toc--buffer-check-accessible extent)
  (let* ((src f90-ts-toc--buffer-source)
         (win (f90-ts-toc--buffer-source-window src)))
    (if (with-current-buffer src
          (and (use-region-p)
               (equal (f90-ts-toc--region-trimmed) extent)))
        (with-current-buffer src
          (deactivate-mark))
      (select-window win)
      (with-current-buffer src
        (f90-ts-toc--mark-region (car extent) (cdr extent))))))


(defun f90-ts-toc-buffer-mark-node ()
  "Mark or unmark the node of the entry at point in the source buffer.
The region is the trimmed span of the node, without comment lines before it.
If this region is already active in the source buffer, deactivate it instead.
Marking selects the source window, since the region is only visible there.
See `f90-ts-toc-buffer-mark-node-expanded' for the variant with the expanded
span."
  (interactive)
  (f90-ts-toc--buffer-mark-extent (f90-ts-toc--buffer-entry-extent nil)))


(defun f90-ts-toc-buffer-mark-node-expanded ()
  "Mark or unmark the node of the entry at point with its expanded span.
This is like `f90-ts-toc-buffer-mark-node', but the region is the expanded
span of the node, if it has one: it adds what the backend says goes with the
node, for example the doc comments before it.  Without an expanded span, for
example while `f90-ts-toc-include-doc-comments' is nil, the region is the
trimmed span, as for `f90-ts-toc-buffer-mark-node'."
  (interactive)
  (f90-ts-toc--buffer-mark-extent (f90-ts-toc--buffer-entry-extent t)))


(defun f90-ts-toc--line-structure-p (line)
  "Return non-nil if LINE of the toc buffer show(s) a structure.
LINE is an element of the list returned by `f90-ts-toc--lines', or nil.
Only structures can be narrowed to, not entries made from a single statement
and not separators."
  (and (f90-ts-toc--line-get line 'f90-ts-toc-span)
       (not (f90-ts-toc--non-struct-kind-p
             (f90-ts-toc--line-get line 'f90-ts-toc-kind)))))


(defun f90-ts-toc--buffer-structure-line ()
  "Return the start of the toc buffer line of the structure at point.
That is the line at point if it shows a structure, see
`f90-ts-toc--line-structure-p'.  Otherwise it is the closest line above
with a smaller depth showing a structure, which is for example the procedure
a declaration belongs to."
  (let* ((bol  (line-beginning-position))
         (here (car (f90-ts-toc--lines bol (line-beginning-position 2)))))
    (if (f90-ts-toc--line-structure-p here)
        bol
      (when-let* ((depth (f90-ts-toc--line-get here 'f90-ts-toc-depth)))
        (car (cl-find-if
              (lambda (line)
                (let ((above (f90-ts-toc--line-get line 'f90-ts-toc-depth)))
                  (and above
                       (< above depth)
                       (f90-ts-toc--line-structure-p line))))
              (f90-ts-toc--lines nil bol)
              :from-end t))))))


(defun f90-ts-toc--buffer-narrow-source (beg end)
  "Widen the source buffer, narrow it to BEG..END and show it from BEG.
The source window is the one selected last, see
`f90-ts-toc--buffer-source-window'."
  (let ((src f90-ts-toc--buffer-source))
    (with-selected-window (f90-ts-toc--buffer-source-window src)
      (widen)
      (narrow-to-region beg end)
      (goto-char beg)
      (recenter 0))
    ;; a window which is not selected is not necessarily redisplayed
    ;; after the restriction changed
    (force-window-update src)))


(defun f90-ts-toc--buffer-walk ()
  "Narrow the source buffer to the structure of the line at point, if necessary.
This lets point walk through the panel while the source buffer is narrowed.
Nothing happens if the source buffer is not narrowed or if the line is inside
the narrowed region, that is, not dimmed.  Otherwise the source buffer is
widened and narrowed to the structure of the line, see
`f90-ts-toc--buffer-structure-line', and the dimming follows.  Point stays on
its line.  This is a `post-command-hook' function of the toc buffer, so errors
are reported as messages."
  (when-let* ((confine (f90-ts-toc--buffer-confine))
              ((not (<= (car confine)
                        (point)
                        (cdr confine)))))
    (condition-case err
        (when-let* ((line (f90-ts-toc--buffer-structure-line))
                    (extent (save-excursion
                              (goto-char line)
                              (f90-ts-toc--buffer-entry-extent t))))
          (f90-ts-toc--buffer-narrow-source (car extent) (cdr extent))
          (f90-ts-toc--buffer-apply-confine)
          ;; the source point moved, but point in the panel must stay where
          ;; it is, so the background sync has nothing to do
          (setq f90-ts-toc--buffer-last-sync-pos
                (with-current-buffer f90-ts-toc--buffer-source (point))))
      (user-error
       (message "%s" (error-message-string err))))))


(defun f90-ts-toc-buffer-narrow-node ()
  "Narrow the source buffer to the node of the entry at point, or widen it.
Narrow to the expanded span of the node if it has one, otherwise to its
trimmed span, and put point at its start.  The expanded span includes the doc
comments before the node, see `f90-ts-toc-include-doc-comments'.  If the
source buffer is already narrowed to exactly this span, widen it instead.  On
a variable (or any other entry which is no structure) use the structure it
belongs to, see `f90-ts-toc--buffer-structure-line'.  Narrowing to a structure
inside the narrowed region narrows further.  While the source buffer is
narrowed, the entries outside the narrowed region are dimmed and walking to one
of them narrows the source buffer to its structure, see
`f90-ts-toc--buffer-walk'."
  (interactive)
  (let* ((line   (or (f90-ts-toc--buffer-structure-line)
                     (user-error "No node on this line")))
         (extent (save-excursion
                   (goto-char line)
                   (f90-ts-toc--buffer-entry-extent t)))
         (beg    (car extent))
         (end    (cdr extent))
         (src    f90-ts-toc--buffer-source))
    (if (with-current-buffer src
          (and (buffer-narrowed-p)
               (= (point-min) beg)
               (= (point-max) end)))
        (progn
          (with-current-buffer src
            (widen))
          ;; widening in a window which is not selected does not necessarily
          ;; redisplay it, the source window would look narrowed until selected
          (force-window-update src))
      (f90-ts-toc--buffer-narrow-source beg end))
    ;; dim the entries outside of the narrowed region
    (f90-ts-toc--buffer-apply-confine)
    (f90-ts-toc--buffer-sync-now)))


(defun f90-ts-toc--buffer-comment-node-with (prefix)
  "Comment or uncomment the node of the entry at point using PREFIX.
If PREFIX is nil, use the default comment prefix of the language, otherwise
PREFIX.  The panel keeps the focus,
and point in the source buffer does not move.  This is the common part of
`f90-ts-toc-buffer-comment-node' and `f90-ts-toc-buffer-comment-node-custom'."
  (let* ((span (f90-ts-toc--buffer-entry-span t))
         (src  f90-ts-toc--buffer-source))
    (f90-ts-toc--buffer-check-accessible span)
    (with-selected-window (f90-ts-toc--buffer-source-window src)
      (barf-if-buffer-read-only)
      (save-excursion
        (f90-ts-toc--comment-region (car span) (cdr span) prefix)))))


(defun f90-ts-toc-buffer-comment-node ()
  "Comment or uncomment the node of the entry at point in the source buffer.
Use the trimmed span of the node and the default comment prefix of the
language, which comments or uncomments each line of the span.  The panel
keeps the focus, and point in the source buffer does not move.
See `f90-ts-toc-buffer-comment-node-custom' to choose another prefix."
  (interactive)
  (f90-ts-toc--buffer-comment-node-with nil))


(defun f90-ts-toc--buffer-read-comment-prefix ()
  "Read a comment prefix from the candidates of the language backend.
Signal a `user-error' if the entry at point cannot be commented, before the
user is asked."
  (f90-ts-toc--buffer-check-accessible (f90-ts-toc--buffer-entry-span t))
  (let ((prefixes (f90-ts-toc--comment-prefixes)))
    (completing-read "choose comment prefix: "
                     prefixes nil t nil nil (car prefixes))))


(defun f90-ts-toc-buffer-comment-node-custom (prefix)
  "Comment or uncomment the node of the entry at point using comment PREFIX.
Like `f90-ts-toc-buffer-comment-node', but the prefix is not the default one.
If called interactively, prompt for a prefix from the candidates of the
language.
The panel keeps the focus, and point in the source buffer does not move."
  (interactive (list (f90-ts-toc--buffer-read-comment-prefix)))
  (f90-ts-toc--buffer-comment-node-with prefix))


(defun f90-ts-toc-buffer-mouse-preview (event)
  "Move point to the entry clicked in EVENT and preview it."
  (interactive "e")
  (mouse-set-point event)
  (f90-ts-toc--buffer-walk)
  (f90-ts-toc-buffer-preview))


(defun f90-ts-toc-buffer-mouse-jump (event)
  "Move point to the entry clicked in EVENT and jump to it."
  (interactive "e")
  (mouse-set-point event)
  (f90-ts-toc--buffer-walk)
  (f90-ts-toc-buffer-jump))


(defun f90-ts-toc-buffer-context-menu (event)
  "Pop up the toc buffer menu at the entry clicked in EVENT."
  (interactive "e")
  (mouse-set-point event)
  (f90-ts-toc--buffer-walk)
  (popup-menu f90-ts-toc-mode-menu))


;;;-----------------------------------------------------------------------------
;; toc buffer: toggle commands

;; Folding, see `f90-ts-toc--expanded-p'.  The state of the nodes and the records
;; which keep it across rebuilds are in `f90-ts-toc-core'.

(add-hook 'f90-ts-toc--nodes-changed-functions #'f90-ts-toc--fold-restore)


(defun f90-ts-toc--fold-count (node)
  "Return the number of entries which count for the fold suffix of NODE.
These are the direct children without the separator.  A group node, which
gathers a run of consecutive variables, is not an entry of its own but counts
as the entries it holds.  So the count does not depend on whether the
variables are adjacent, and is the number of lines shown if NODE is expanded."
  (cl-loop
   for child in (f90-ts-toc-buffer-node-children node)
   for kind = (f90-ts-toc-buffer-node-kind child)
   unless (f90-ts-toc--separator-kind-p kind)
   sum (if (f90-ts-toc--group-kind-p kind)
           (length (f90-ts-toc-buffer-node-children child))
         1)))


(defun f90-ts-toc--fold-line-suffix (_kind _name _node-path node)
  "Return the count of the entries of NODE if it is collapsed, or nil.
This is a function of `f90-ts-toc--line-suffix-functions'.  The count is the
number of the direct children, the separator not included and the members of
a group counted individually, see `f90-ts-toc--fold-count'.  It starts with a
space.  The count is shown with an active filter as well."
  (when (and (f90-ts-toc-buffer-node-children node)
             (not (f90-ts-toc--expanded-p node)))
    (let ((n (f90-ts-toc--fold-count node)))
      (when (> n 0)
        (propertize (format " +%d" n)
                    'face      'f90-ts-toc-indicator-face
                    'help-echo (format "%d collapsed entries" n))))))


;; the fold indicator comes before the reference indicator
(add-hook 'f90-ts-toc--line-suffix-functions #'f90-ts-toc--fold-line-suffix -50)


(defun f90-ts-toc--fold-target ()
  "Return (NODE . ID) of the entry which the fold commands change at point.
That is the entry of the line at point, or the entry above for one of its
reference lines, if it has children.  An entry without children is only folded
through the entry which holds it if that has no line of its own while it is
expanded, see `f90-ts-toc--line-hidden-p': the group of a variable, for example.
Any other entry without children, like a procedure inside a structure, has
nothing to fold, and the entry which holds it is left alone.  ID is the
identity of NODE, see `f90-ts-toc--fold-id'.  Signal a `user-error' if there is
no such entry."
  (let ((marker (save-excursion
                  (beginning-of-line)
                  (let (found)
                    (while (and (not (setq found
                                           (f90-ts-toc--buffer-marker-at-point)))
                                (> (point) (f90-ts-toc--buffer-body-start))
                                (zerop (forward-line -1))))
                    found))))
    (unless marker
      (user-error "No entry here"))
    (pcase (f90-ts-toc--fold-find marker)
      (`(,node ,id ,owner ,owner-id)
       (cond ((f90-ts-toc-buffer-node-children node) (cons node id))
             ((and owner
                   (f90-ts-toc--kind-prop
                    (f90-ts-toc-buffer-node-kind owner) :hide-expanded))
              (cons owner owner-id))
             (t (user-error "This entry has nothing to fold"))))
      (_ (user-error "No entry here")))))


(defun f90-ts-toc--fold-at-point-p ()
  "Return non-nil if the entry which folds at point is expanded.
See `f90-ts-toc--fold-target'.  Used for the menus."
  (ignore-errors
    (f90-ts-toc--expanded-p (car (f90-ts-toc--fold-target)))))


(defun f90-ts-toc--buffer-goto-node (node)
  "Move point to the line of NODE, if it is shown.  Must be in the toc buffer.
If NODE has no line, see `f90-ts-toc--line-hidden-p', use its first child."
  (while (and (f90-ts-toc--line-hidden-p node)
              (f90-ts-toc-buffer-node-children node))
    (setq node (car (f90-ts-toc-buffer-node-children node))))
  (when-let* ((marker (f90-ts-toc-buffer-node-marker node))
              (line   (cl-find marker
                               (f90-ts-toc--lines (f90-ts-toc--buffer-body-start))
                               :key (lambda (line)
                                      (f90-ts-toc--line-get
                                       line 'f90-ts-toc-marker))
                               :test #'eq)))
    (goto-char (car line))
    (when-let* ((win (get-buffer-window (current-buffer) 'visible)))
      (set-window-point win (point)))))


(defun f90-ts-toc--buffer-fold-done (node what)
  "Show the result of a fold command for NODE.
WHAT says what was done.  Render again, then put point on the line of NODE,
which may be the only one left of what point was on, and tell the user."
  (f90-ts-toc--buffer-rerender t)
  (f90-ts-toc--buffer-goto-node node)
  (message "F90-TS-TOC: %s %s"
           (string-trim (f90-ts-toc-buffer-node-label node)) what))


(defun f90-ts-toc-buffer-toggle-fold ()
  "Expand the entry at point if it is collapsed, otherwise collapse it.
The children of a collapsed entry are not shown, with everything below them,
but they keep their own state.  On a variable, the group which holds it is
collapsed, since an expanded group has no line of its own.  On any other entry
without children nothing is folded.  Initially entries are expanded
or collapsed as their kind says, see `:collapsed' in `f90-ts-toc-lang'.  The
folds stay in effect while a filter is active, so an entry can be expanded to
look for matches below it."
  (interactive)
  (pcase-let ((`(,node . ,id) (f90-ts-toc--fold-target)))
    (let ((expand (not (f90-ts-toc--expanded-p node))))
      (f90-ts-toc--fold-set node id expand)
      (f90-ts-toc--buffer-fold-done node (if expand
                                             "expanded"
                                           "collapsed")))))


(defun f90-ts-toc-buffer-expand-subtree ()
  "Expand the entry at point and everything below it.
See `f90-ts-toc-buffer-toggle-fold' for the entry which is used."
  (interactive)
  (pcase-let ((`(,node . ,id) (f90-ts-toc--fold-target)))
    (f90-ts-toc--fold-subtree node id t)
    (f90-ts-toc--buffer-fold-done node "expanded with all below")))


(defun f90-ts-toc-buffer-collapse-subtree ()
  "Collapse the entry at point and everything below it.
So when it is expanded again, all its children with children are collapsed.
See `f90-ts-toc-buffer-toggle-fold' for the entry which is used."
  (interactive)
  (pcase-let ((`(,node . ,id) (f90-ts-toc--fold-target)))
    (f90-ts-toc--fold-subtree node id nil)
    (f90-ts-toc--buffer-fold-done node "collapsed with all below")))


(defun f90-ts-toc-buffer-reset-folds ()
  "Forget all folds: every entry is expanded or collapsed depending on kind.
This also releases the markers which keep the folds, see
`f90-ts-toc-fold-keep-time'."
  (interactive)
  (f90-ts-toc--fold-reset)
  (f90-ts-toc--buffer-rerender t)
  (message "F90-TS-TOC: folds reset"))


(defun f90-ts-toc-buffer-set-jump-registers (mode)
  "Set the jump register option to MODE.
It determines whether the toc buffer shows registers and when it records them
to MODE, which is one of nil, `show', `jump' and `jump-and-preview', see
`f90-ts-toc-jump-registers'.  The registers stay as they are."
  (interactive
   (list (let ((name (completing-read
                      "Registers (off, show, jump, jump-and-preview): "
                      '("off" "show" "jump" "jump-and-preview") nil t)))
           (unless (equal name "off") (intern name)))))
  (unless (memq mode f90-ts-toc--jump-registers-modes)
    (user-error "Invalid mode %s" mode))
  (setopt f90-ts-toc-jump-registers mode)
  (message "F90-TS-TOC: registers %s%s"
           (pcase mode
             ('nil              "off")
             ('show             "shown, not recorded")
             ('jump             "shown, recorded on jump")
             ('jump-and-preview "shown, recorded on jump and preview"))
           (if (and (memq mode '(jump jump-and-preview))
                    (null (f90-ts-toc--jump-register-chars)))
               ", but `f90-ts-toc-jump-register-chars' has no chars"
             "")))


(defun f90-ts-toc-buffer-cycle-jump-registers ()
  "Cycle the registers: off, show only, record on jump, on jump and preview.
See `f90-ts-toc-jump-registers'.  The registers stay as they are."
  (interactive)
  (f90-ts-toc-buffer-set-jump-registers
   (if-let* ((tail (memq f90-ts-toc-jump-registers
                         f90-ts-toc--jump-registers-modes)))
       ;; nil after the last options, start with first option off/nil
       (cadr tail)
     (car f90-ts-toc--jump-registers-modes))))


(defun f90-ts-toc-buffer-toggle-diagnostics ()
  "Toggle whether Flymake diagnostics are shown in the margin.
See `f90-ts-toc-show-diagnostics'."
  (interactive)
  (setq f90-ts-toc-show-diagnostics (not f90-ts-toc-show-diagnostics))
  (f90-ts-toc--diagnostics-changed)
  (message "F90-TS-TOC: diagnostics %s"
           (if f90-ts-toc-show-diagnostics
               "on"
             "off")))


(defun f90-ts-toc-buffer-toggle-side ()
  "Toggle the toc panel between the left and the right side of the frame.
A visible panel is moved immediately.  If it was selected, it stays selected."
  (interactive)
  (setq f90-ts-toc-buffer-side
        (if (eq f90-ts-toc-buffer-side 'right) 'left 'right))
  (when-let* ((toc-buf (get-buffer f90-ts-toc--buffer-name))
              (win     (get-buffer-window toc-buf 'visible)))
    (let ((selected (eq win (selected-window))))
      ;; the panel window is protected against plain `delete-window'
      (let ((ignore-window-parameters t))
        (delete-window win))
      (let ((new-win (f90-ts-toc--buffer-show toc-buf)))
        (f90-ts-toc--buffer-sync-now)
        (when (and selected new-win)
          (select-window new-win)))))
  (message "F90-TS-TOC: panel on the %s side" f90-ts-toc-buffer-side))


(defun f90-ts-toc-buffer-set-shortening (mode)
  "Set how long names are shown in the toc buffer to MODE.
MODE is one of `truncate', `left' and `right', see
`f90-ts-toc-name-shortening'."
  (interactive
   (list (intern (completing-read
                  "Shorten long names from (truncate, left, right): "
                  (mapcar #'symbol-name f90-ts-toc--shortening-modes)
                  nil t))))
  (unless (memq mode f90-ts-toc--shortening-modes)
    (user-error "Invalid mode %s" mode))
  (setq f90-ts-toc-name-shortening mode)
  (when-let* ((toc-buf (get-buffer f90-ts-toc--buffer-name)))
    (with-current-buffer toc-buf
      (f90-ts-toc--buffer-rerender)))
  (message "F90-TS-TOC: long names %s"
           (pcase mode
             ('truncate "truncated by the window")
             ('left     "shortened from the left")
             ('right    "shortened from the right"))))


(defun f90-ts-toc-buffer-cycle-shortening ()
  "Cycle how long names are shown: truncated, shortened left or right."
  (interactive)
  (f90-ts-toc-buffer-set-shortening
   (or (cadr (memq f90-ts-toc-name-shortening f90-ts-toc--shortening-modes))
       (car f90-ts-toc--shortening-modes))))


(defun f90-ts-toc-buffer-set-label-style (style)
  "Set how the kind of an entry is shown in the toc buffer to STYLE.
STYLE is one of `full', `short' and `symbol', see `f90-ts-toc-label-style'."
  (interactive
   (list (intern (completing-read
                  "Label style (full, short, symbol): "
                  (mapcar #'symbol-name f90-ts-toc--label-styles)
                  nil t))))
  (unless (memq style f90-ts-toc--label-styles)
    (user-error "Invalid label style %s" style))
  (setq f90-ts-toc-label-style style)
  (when-let* ((toc-buf (get-buffer f90-ts-toc--buffer-name)))
    (with-current-buffer toc-buf
      (f90-ts-toc--buffer-rerender)))
  (message "F90-TS-TOC: labels shown %s"
           (pcase style
             ('full   "in full")
             ('short  "shortened")
             ('symbol "as symbols"))))


(defun f90-ts-toc-buffer-cycle-label-style ()
  "Cycle how the kind of an entry is shown: full, abbreviated, as symbol."
  (interactive)
  (f90-ts-toc-buffer-set-label-style
   (or (cadr (memq f90-ts-toc-label-style f90-ts-toc--label-styles))
       (car f90-ts-toc--label-styles))))


;;;-----------------------------------------------------------------------------
;; toc buffer: filter commands

(defun f90-ts-toc--buffer-refilter ()
  "Render the toc buffer again after the filter changed.
The filter is stored in the source buffer.  The panel is shown from the top, so
that the filter line stays visible."
  (when-let* ((toc-buf (get-buffer f90-ts-toc--buffer-name)))
    (with-current-buffer toc-buf
      (f90-ts-toc--store-filter)
      (f90-ts-toc--buffer-rerender t)
      (when-let* ((win (get-buffer-window toc-buf 'visible)))
        (set-window-start win (point-min))
        (unless (pos-visible-in-window-p (window-point win) win)
          (with-selected-window win
            (recenter)))))))


(defun f90-ts-toc--set-filter (text &optional force)
  "Set the filter string to TEXT and render the toc buffer again.
Render also if TEXT is the filter string already and FORCE is non-nil."
  (when (or force
            (not (equal text f90-ts-toc--filter)))
    (setq f90-ts-toc--filter text)
    (f90-ts-toc--update-filter-pattern)
    (f90-ts-toc--buffer-refilter)))


(defun f90-ts-toc--set-filter-is-regexp (flag)
  "Set whether the filter string is a regexp to FLAG and render again."
  (unless (eq flag f90-ts-toc--filter-is-regexp)
    (setq f90-ts-toc--filter-is-regexp flag)
    (f90-ts-toc--update-filter-pattern)
    (f90-ts-toc--buffer-refilter)))


(defun f90-ts-toc--filter-mark-input ()
  "Colour the input in the minibuffer if the filter is an invalid regexp.
Do nothing else, there is no error message while typing."
  (remove-overlays (minibuffer-prompt-end) (point-max)
                   'f90-ts-toc-filter-input t)
  (when (f90-ts-toc--filter-error)
    (let ((ov (make-overlay (minibuffer-prompt-end) (point-max) nil nil t)))
      (overlay-put ov 'f90-ts-toc-filter-input t)
      (overlay-put ov 'face 'f90-ts-toc-filter-invalid-face))))


(defun f90-ts-toc--filter-history-restore-option (beg end len)
  "Set the regexp option from a history element inserted as a whole.
BEG, END and LEN are the arguments of `after-change-functions'.  This is the
case if the whole contents of the minibuffer are new, and are inserted with
the text property `f90-ts-toc-regexp', see `f90-ts-toc--filter-history'.
Return non-nil if the option changed.  Typing and editing never change the
option, so `f90-ts-toc-buffer-toggle-regexp' stays in charge afterwards."
  (when (and (= len 0)
             (= beg (minibuffer-prompt-end))
             (= end (point-max)))
    (let ((kind (get-text-property beg 'f90-ts-toc-regexp)))
      (when (and kind
                 (not (eq (eq kind 'regexp) f90-ts-toc--filter-is-regexp)))
        (setq f90-ts-toc--filter-is-regexp (eq kind 'regexp))
        t))))


(defun f90-ts-toc--filter-live (beg end len)
  "Apply the filter string typed so far in the minibuffer.
This is an `after-change-functions' function of the minibuffer which reads the
filter, see `f90-ts-toc-buffer-filter'; BEG, END and LEN are the arguments of
such functions.  A history element also sets the regexp option, see
`f90-ts-toc--filter-history-restore-option'.  An invalid regexp is only
coloured."
  (when (buffer-live-p f90-ts-toc--filter-toc-buffer)
    (let ((option-changed (f90-ts-toc--filter-history-restore-option
                           beg end len)))
      (f90-ts-toc--set-filter (minibuffer-contents-no-properties)
                              option-changed))
    (f90-ts-toc--filter-mark-input)))


(defun f90-ts-toc--filter-minibuffer-toggle-regexp ()
  "Toggle regexp matching while the filter is read in the minibuffer."
  (interactive)
  (f90-ts-toc--set-filter-is-regexp (not f90-ts-toc--filter-is-regexp))
  (f90-ts-toc--filter-mark-input))


(defun f90-ts-toc--filter-minibuffer-exit ()
  "Accept the filter in the minibuffer, unless it is an invalid regexp.
In that case stay in the minibuffer and show the error."
  (interactive)
  (when-let* ((msg (f90-ts-toc--regexp-error
                    (minibuffer-contents-no-properties))))
    (user-error "Invalid regexp: %s" msg))
  (exit-minibuffer))


(defun f90-ts-toc-buffer-filter ()
  "Restrict the entries of the toc buffer to the ones matching a filter string.
Read the filter in the minibuffer, starting with the current one.  The panel is
updated while typing, \\<f90-ts-toc--filter-minibuffer-map>\\[f90-ts-toc--filter-minibuffer-toggle-regexp] toggles regexp matching, `C-g' restores
the old filter, and an empty string shows all entries again.
The history of the minibuffer (`M-p', `M-n' or the history commands of your
completion framework) brings back an earlier filter together with its regexp
option.  The parts of the names matching the filter are highlighted while
typing, and no more after RET.
While the regexp is invalid, the text is coloured and the panel keeps the last
valid filter; \\[f90-ts-toc--filter-minibuffer-exit] on an invalid regexp is refused with an error message.
The names of the entries are compared ignoring case.  The parents of matching
entries are shown as well.  The folds stay in effect: an entry below a
collapsed one matches only through the line of the entry which holds it, and
an entry has to be expanded to see the matches below it.  If
`f90-ts-toc-filter-dim-hide' is non-nil, the other entries are dimmed instead
of removed.  The filter string is a regexp if the checkbox in the filter line
is set, see `f90-ts-toc-buffer-toggle-regexp'.  Every source buffer has its
own filter, which is saved while the toc buffer shows another buffer."
  (interactive)
  (let ((toc-buf    (current-buffer))
        (old        f90-ts-toc--filter)
        (old-regexp f90-ts-toc--filter-is-regexp)
        (new        nil))
    (unwind-protect
        (let ((f90-ts-toc--filter-toc-buffer toc-buf)
              (f90-ts-toc--filter-typing     t))
          (setq new (minibuffer-with-setup-hook
                        (lambda ()
                          (add-hook 'after-change-functions
                                    #'f90-ts-toc--filter-live nil t))
                      ;; the history is maintained here, because its elements
                      ;; carry the regexp option
                      (let ((history-add-new-input nil))
                        (read-from-minibuffer
                         "Filter (M-r: toggle regexp): " old
                         f90-ts-toc--filter-minibuffer-map
                         nil 'f90-ts-toc--filter-history)))))
      ;; After C-g there is no new string: restore the old filter together
      ;; with its regexp flag, which M-r may have toggled.  The flag has to be
      ;; back before the pattern is recomputed, otherwise the old filter could
      ;; be invalid for the toggled flag and a pattern of the typed filter
      ;; would stay in effect.  After RET the flag stays as it is.
      ;; The filter is done, so render again, now without highlighted matches.
      (unless new
        (setq f90-ts-toc--filter-is-regexp old-regexp))
      (when new
        (f90-ts-toc--filter-history-add new f90-ts-toc--filter-is-regexp))
      (f90-ts-toc--set-filter (or new old) t))))


(defun f90-ts-toc-buffer-toggle-regexp ()
  "Toggle whether the filter string of the toc buffer is a regexp.
Otherwise the entries have to contain it as substring."
  (interactive)
  (f90-ts-toc--set-filter-is-regexp (not f90-ts-toc--filter-is-regexp))
  (message "F90-TS-TOC: filter is %s"
           (if f90-ts-toc--filter-is-regexp "a regexp" "a plain substring")))


(defun f90-ts-toc-buffer-toggle-filter-dim-hide ()
  "Toggle whether entries not matching the filter are dimmed or removed.
If dimmed, the panel looks as without filter, and moving point with the
keyboard jumps from one matching line to the next one.
See `f90-ts-toc-filter-dim-hide'."
  (interactive)
  (setq f90-ts-toc-filter-dim-hide (not f90-ts-toc-filter-dim-hide))
  (f90-ts-toc--buffer-refilter)
  (message "F90-TS-TOC: filtered entries are %s"
           (if f90-ts-toc-filter-dim-hide "dimmed" "removed")))


(defun f90-ts-toc-buffer-filter-clear ()
  "Remove the filter of the toc buffer, so that all entries are shown.
The filter is added to the history first, see `f90-ts-toc-buffer-filter', so
it can be brought back with its regexp option."
  (interactive)
  (f90-ts-toc--filter-history-add f90-ts-toc--filter
                                  f90-ts-toc--filter-is-regexp)
  (f90-ts-toc--set-filter "")
  (message "F90-TS-TOC: filter cleared"))


(defun f90-ts-toc-buffer-mouse-filter (event)
  "Edit the filter of the toc buffer, see `f90-ts-toc-buffer-filter'.
EVENT is the click on the filter line."
  (interactive "e")
  (select-window (posn-window (event-start event)))
  (f90-ts-toc-buffer-filter))


(defun f90-ts-toc-buffer-mouse-toggle-regexp (event)
  "Toggle regexp matching of the filter with a click EVENT on the checkbox."
  (interactive "e")
  (select-window (posn-window (event-start event)))
  (f90-ts-toc-buffer-toggle-regexp))


;;;-----------------------------------------------------------------------------
;; toc buffer: text ratio

(defun f90-ts-toc-buffer-set-text-ratio (ratio)
  "Set the size of the toc text relative to the normal text size to RATIO.
See `f90-ts-toc-text-scale-ratio'.  The panel keeps its window width and is
rendered again for the number of columns which now fit."
  (interactive
   (list (read-number "Toc text size relative to normal text: "
                      f90-ts-toc-text-scale-ratio)))
  (unless (> ratio 0)
    (user-error "The ratio must be positive (usually between 0.5 and 2.0)"))
  (setq f90-ts-toc-text-scale-ratio (float ratio))
  (f90-ts-toc--buffer-refresh-text-ratio)
  (message "F90-TS-TOC: text size ratio %.2f" f90-ts-toc-text-scale-ratio))


;;;-----------------------------------------------------------------------------
;; toc buffer: refresh

(defun f90-ts-toc-buffer-refresh ()
  "Rebuild the toc buffer from the source buffer.
All cached references become stale, and the expanded ones are fetched again."
  (interactive)
  (let ((src (or f90-ts-toc--buffer-source
                 (user-error "Not linked to a F90-TS source buffer"))))
    (unless (buffer-live-p src)
      (user-error "Linked source buffer no longer live"))
    ;; invalidate the shared cache
    (with-current-buffer src
      (setq f90-ts-toc--tree-cache nil))
    ;; stale references are refetched lazily, see
    ;; `f90-ts-toc--refs-schedule-refresh-if-stale'
    (f90-ts-toc--project-changed (f90-ts-toc--project-key src))
    (f90-ts-toc--buffer-rerender)
    (f90-ts-toc--refs-schedule-refresh-if-stale)))


(defun f90-ts-toc--doc-comments-changed ()
  "Build the toc tree again after `f90-ts-toc-include-doc-comments' changed.
The option decides when the tree is built whether the backend gives structures
an expanded span, and the tree is cached, so drop the cached tree of every
source buffer and render the toc buffer again, if there is one.
This is the `:set' function of `f90-ts-toc-include-doc-comments'."
  (f90-ts-toc--call-in-source-buffers
   (lambda () (setq f90-ts-toc--tree-cache nil)))
  (when-let* ((toc (get-buffer f90-ts-toc--buffer-name)))
    (with-current-buffer toc
      (when (buffer-live-p f90-ts-toc--buffer-source)
        (f90-ts-toc--buffer-rerender)))))


(provide 'f90-ts-toc-operations)

;;; f90-ts-toc-operations.el ends here
