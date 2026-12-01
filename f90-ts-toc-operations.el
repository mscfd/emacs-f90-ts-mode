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

(require 'f90-ts-auxiliary)
(require 'f90-ts-mark-region)
(require 'f90-ts-comment-region)

(require 'f90-ts-toc-indicators)
(require 'f90-ts-toc-references)

;; Back references to files later in the load order.  These are only used
;; at run time, after everything is loaded.
(declare-function f90-ts-toc--buffer-show "f90-ts-toc")


;;;-----------------------------------------------------------------------------
;;; Filter and menu state


(defvar f90-ts-toc-mode-menu)


(defvar-local f90-ts-toc--source-filter nil
  "The filter of the toc buffer for this source buffer, or nil if there is none.
It is the cons (STRING . IS-REGEXP) of `f90-ts-toc--filter' and
`f90-ts-toc--filter-is-regexp'.  It is stored here whenever the filter changes,
see `f90-ts-toc--store-filter', and loaded if the toc buffer switches to this
source buffer, see `f90-ts-toc--load-filter'.  So the filter of a buffer is
kept while another buffer is shown in the toc buffer.")


(defvar f90-ts-toc--filter-history nil
  "Minibuffer history of the filter strings of the toc buffer.")


(defvar f90-ts-toc--filter-toc-buffer nil
  "The toc buffer while its filter is read in the minibuffer.")


(defvar-keymap f90-ts-toc--filter-minibuffer-map
  :doc "Keymap for reading the filter of the toc buffer in the minibuffer."
  :parent minibuffer-local-map
  "M-r"              #'f90-ts-toc--filter-minibuffer-toggle-regexp
  "RET"              #'f90-ts-toc--filter-minibuffer-exit
  "C-j"              #'f90-ts-toc--filter-minibuffer-exit)


;;;-----------------------------------------------------------------------------
;;; toc buffer: interaction


(defun f90-ts-toc--buffer-target-pos (marker)
  "Return the position in the source buffer to show for the entry at point.
MARKER is the marker of the entry, see `f90-ts-toc--buffer-entry-marker'.
For a structure that is the beginning of its line based span, see
`f90-ts--node-span-line-bounds'.  Entries of the kinds in
`f90-ts-toc--non-struct-kinds', for example variables, keep the position of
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
          (when f90-ts-toc-preview-saves-position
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
`f90-ts--node-span-line-bounds', which is what the registers use.  If TRIMMED
is non-nil return the trimmed span instead, see `f90-ts--node-span-trimmed',
which is what the mark, narrow and comment operations use, consistent with
`f90-ts-mark-region'.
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
in `f90-ts-toc--non-struct-kinds' share the span of their statement, for example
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


(defun f90-ts-toc--buffer-entry-extent (with-doc)
  "Return the span (BEG . END) of the entry at point in the source buffer.
If WITH-DOC is non-nil and the entry has doc comments before it,
the span starts at the first of these comments.  Otherwise it is the trimmed
span of the node, which is what the mark, narrow and comment operations use,
see `f90-ts-toc--buffer-entry-span'.  Signal a `user-error' as
`f90-ts-toc--buffer-entry-span'."
  (let ((span (f90-ts-toc--buffer-entry-span t))
        (doc  (get-text-property (line-beginning-position) 'f90-ts-toc-doc)))
    (if (and with-doc doc)
        (cons doc (cdr span))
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
               (equal (f90-ts--region-trimmed) extent)))
        (with-current-buffer src
          (deactivate-mark))
      (select-window win)
      (f90-ts--mark-region (car extent) (cdr extent) f90-ts-mark-region-order))))


(defun f90-ts-toc-buffer-mark-node ()
  "Mark or unmark the node of the entry at point in the source buffer.
The region is the trimmed span of the node, without comment lines before it.
If this region is already active in the source buffer, deactivate it instead.
Marking selects the source window, since the region is only visible there.
See `f90-ts-toc-buffer-mark-node-with-doc' for the variant including comments."
  (interactive)
  (f90-ts-toc--buffer-mark-extent (f90-ts-toc--buffer-entry-extent nil)))


(defun f90-ts-toc-buffer-mark-node-with-doc ()
  "Mark or unmark the node of the entry at point including its doc comments.
This is like `f90-ts-toc-buffer-mark-node', but the region starts at the
doc comments before the node, if there are any.  This does not depend
on `f90-ts-toc-include-doc-comments'."
  (interactive)
  (f90-ts-toc--buffer-mark-extent (f90-ts-toc--buffer-entry-extent t)))


(defun f90-ts-toc--line-structure-p (line)
  "Return non-nil if LINE of the toc buffer show(s) a structure.
LINE is an element of the list returned by `f90-ts-toc--lines', or nil.
Only structures such as modules, subroutines and types can be narrowed to.
Variables, procedure statements and the separator before the contained
procedures are no structures."
  (and (f90-ts-toc--line-get line 'f90-ts-toc-span)
       (not (f90-ts-toc--non-struct-kind-p
             (f90-ts-toc--line-get line 'f90-ts-toc-kind)))))


(defun f90-ts-toc--buffer-structure-line ()
  "Return the start of the toc buffer line of the structure at point.
That is the line at point if it shows a structure, see
`f90-ts-toc--line-structure-p'.  Otherwise it is the closest line above
with a smaller depth showing a structure, which is for example the subroutine
a variable is declared in."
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
                              (f90-ts-toc--buffer-entry-extent
                               f90-ts-toc-include-doc-comments))))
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
Narrow to the trimmed span of the node and put point at its start.  If
`f90-ts-toc-include-doc-comments' is non-nil, the doc comments before
the node are included.  If the source buffer is already narrowed to exactly
this span, widen it instead.  On a variable (or any other entry which is no
structure) use the structure it belongs to, see
`f90-ts-toc--buffer-structure-line'.  Narrowing to a structure inside the
narrowed region narrows further.  While the source buffer is narrowed, the
entries outside the narrowed region are dimmed and walking to one of them
narrows the source buffer to its structure, see `f90-ts-toc--buffer-walk'."
  (interactive)
  (let* ((line   (or (f90-ts-toc--buffer-structure-line)
                     (user-error "No node on this line")))
         (extent (save-excursion
                   (goto-char line)
                   (f90-ts-toc--buffer-entry-extent
                    f90-ts-toc-include-doc-comments)))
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
If PREFIX is nil, use `f90-ts-comment-region-default', otherwise
`f90-ts-comment-region-with-prefix' with PREFIX.  The panel keeps the focus,
and point in the source buffer does not move.  This is the common part of
`f90-ts-toc-buffer-comment-node' and `f90-ts-toc-buffer-comment-node-custom'."
  (let* ((span (f90-ts-toc--buffer-entry-span t))
         (src  f90-ts-toc--buffer-source))
    (f90-ts-toc--buffer-check-accessible span)
    (with-selected-window (f90-ts-toc--buffer-source-window src)
      (barf-if-buffer-read-only)
      (save-excursion
        (if prefix
            (f90-ts-comment-region-with-prefix (car span) (cdr span) prefix)
          (f90-ts-comment-region-default (car span) (cdr span)))))))


(defun f90-ts-toc-buffer-comment-node ()
  "Comment or uncomment the node of the entry at point in the source buffer.
Use the trimmed span of the node and `f90-ts-comment-region-default', which
comments or uncomments each line of the span.  The panel keeps the focus,
and point in the source buffer does not move.
See `f90-ts-toc-buffer-comment-node-custom' to choose another prefix."
  (interactive)
  (f90-ts-toc--buffer-comment-node-with nil))


(defun f90-ts-toc--buffer-read-comment-prefix ()
  "Read a comment prefix from the candidates of `f90-ts-comment-region-custom'.
These are `f90-ts-extra-comment-prefixes' and `f90-ts-comment-region-prefix'.
Signal a `user-error' if the entry at point cannot be commented, before the
user is asked."
  (f90-ts-toc--buffer-check-accessible (f90-ts-toc--buffer-entry-span t))
  (completing-read "choose comment prefix: "
                   (append f90-ts-extra-comment-prefixes
                           (list f90-ts-comment-region-prefix))
                   nil t nil nil (car f90-ts-extra-comment-prefixes)))


(defun f90-ts-toc-buffer-comment-node-custom (prefix)
  "Comment or uncomment the node of the entry at point using comment PREFIX.
Like `f90-ts-toc-buffer-comment-node', but the prefix is not the default one.
If called interactively, prompt for a prefix from
`f90-ts-extra-comment-prefixes' and `f90-ts-comment-region-prefix', as
`f90-ts-comment-region-custom' does.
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
;;; toc buffer: toggle commands


(defun f90-ts-toc-buffer-toggle-variables ()
  "Toggle display of variable entries in the toc buffer."
  (interactive)
  (setq f90-ts-toc-show-variables (not f90-ts-toc-show-variables))
  (f90-ts-toc--buffer-rerender)
  (message "F90-TS-TOC: variables %s"
           (if f90-ts-toc-show-variables "shown" "hidden")))


(defun f90-ts-toc-buffer-toggle-interface-blocks ()
  "Toggle display of interface blocks in the toc buffer.
This applies to all interface blocks: generic, general (without a name), and
abstract ones, together with their contents."
  (interactive)
  (setq f90-ts-toc-show-interface-blocks
        (not f90-ts-toc-show-interface-blocks))
  (f90-ts-toc--buffer-rerender)
  (message "F90-TS-TOC: interfaces %s"
           (if f90-ts-toc-show-interface-blocks "shown" "hidden")))


(defun f90-ts-toc-buffer-toggle-doc-comments ()
  "Toggle whether doc comments before a structure belong to its entry.
See `f90-ts-toc-include-doc-comments'."
  (interactive)
  (setq f90-ts-toc-include-doc-comments
        (not f90-ts-toc-include-doc-comments))
  (f90-ts-toc--buffer-sync-now)
  (message "F90-TS-TOC: doc comments %s"
           (if f90-ts-toc-include-doc-comments "included" "not included")))


(defun f90-ts-toc-buffer-toggle-registers ()
  "Toggle whether the registers are recorded and shown in the margin.
See `f90-ts-toc-use-jump-registers'.  The registers stay as they are."
  (interactive)
  (setq f90-ts-toc-use-jump-registers (not f90-ts-toc-use-jump-registers))
  (f90-ts-toc--jump-chars-changed)
  (message "F90-TS-TOC: registers %s%s"
           (if f90-ts-toc-use-jump-registers "on" "off")
           (if (and f90-ts-toc-use-jump-registers
                    (null (f90-ts-toc--jump-register-chars)))
               ", but `f90-ts-toc-jump-register-chars' has no chars"
             "")))


(defun f90-ts-toc-buffer-toggle-diagnostics ()
  "Toggle whether Flymake diagnostics are shown in the margin.
See `f90-ts-toc-show-diagnostics'."
  (interactive)
  (setq f90-ts-toc-show-diagnostics (not f90-ts-toc-show-diagnostics))
  (f90-ts-toc--diagnostics-changed)
  (message "F90-TS-TOC: diagnostics %s"
           (if f90-ts-toc-show-diagnostics "on" "off")))


(defun f90-ts-toc-buffer-toggle-side ()
  "Toggle the toc panel between the left and the right side of the frame.
A visible panel is moved immediately.  If it was selected, it stays selected."
  (interactive)
  (setq f90-ts-toc-buffer-side
        (if (eq f90-ts-toc-buffer-side 'right) 'left 'right))
  (when-let* ((toc-buf (get-buffer f90-ts-toc--buffer-name))
              (win     (get-buffer-window toc-buf 'visible)))
    (let ((selected (eq win (selected-window))))
      (delete-window win)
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


(defun f90-ts-toc-buffer-toggle-abbreviations ()
  "Toggle abbreviated labels in the toc buffer."
  (interactive)
  (setq f90-ts-toc-abbreviate-labels (not f90-ts-toc-abbreviate-labels))
  (f90-ts-toc--buffer-rerender)
  (message "F90-TS-TOC: abbreviated labels %s"
           (if f90-ts-toc-abbreviate-labels "on" "off")))


;;;-----------------------------------------------------------------------------
;;; toc buffer: filter commands


(defun f90-ts-toc--store-filter ()
  "Store the current filter in the source buffer of the toc buffer.
Must be called with the toc buffer as current buffer."
  (when (buffer-live-p f90-ts-toc--buffer-source)
    (let ((state (cons f90-ts-toc--filter f90-ts-toc--filter-is-regexp)))
      (with-current-buffer f90-ts-toc--buffer-source
        (setq f90-ts-toc--source-filter state)))))


(defun f90-ts-toc--load-filter (src)
  "Make the filter stored in the source buffer SRC the current filter.
A buffer without stored filter has the empty one."
  (let ((state (buffer-local-value 'f90-ts-toc--source-filter src)))
    (setq f90-ts-toc--filter               (or (car state) "")
          f90-ts-toc--filter-is-regexp     (cdr state)
          f90-ts-toc--filter-valid-pattern nil)))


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


(defun f90-ts-toc--filter-live (&rest _)
  "Apply the filter string typed so far in the minibuffer.
This is an `after-change-functions' function of the minibuffer which reads the
filter, see `f90-ts-toc-buffer-filter', so it is called with the arguments of
such functions, which it ignores.  An invalid regexp is only coloured."
  (when (buffer-live-p f90-ts-toc--filter-toc-buffer)
    (f90-ts-toc--set-filter (minibuffer-contents-no-properties))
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
The parts of the names matching the filter are highlighted while typing, and
no more after RET.
While the regexp is invalid, the text is coloured and the panel keeps the last
valid filter; \\[f90-ts-toc--filter-minibuffer-exit] on an invalid regexp is refused with an error message.
The names of the entries are compared ignoring case.  The parents of matching
entries are shown as well.  If `f90-ts-toc-filter-dim' is non-nil, the other
entries are dimmed instead of removed.  The filter string is a regexp if the
checkbox in the filter line is set, see `f90-ts-toc-buffer-toggle-regexp'.
Every source buffer has its own filter, which is saved while the toc buffer
shows another buffer."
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
                      (read-from-minibuffer
                       "Filter (M-r: toggle regexp): " old
                       f90-ts-toc--filter-minibuffer-map
                       nil 'f90-ts-toc--filter-history))))
      ;; After C-g there is no new string: restore the old filter together
      ;; with its regexp flag, which M-r may have toggled.  The flag has to be
      ;; back before the pattern is recomputed, otherwise the old filter could
      ;; be invalid for the toggled flag and a pattern of the typed filter
      ;; would stay in effect.  After RET the flag stays as it is.
      ;; The filter is done, so render again, now without highlighted matches.
      (unless new
        (setq f90-ts-toc--filter-is-regexp old-regexp))
      (f90-ts-toc--set-filter (or new old) t))))


(defun f90-ts-toc-buffer-toggle-regexp ()
  "Toggle whether the filter string of the toc buffer is a regexp.
Otherwise the entries have to contain it as substring."
  (interactive)
  (f90-ts-toc--set-filter-is-regexp (not f90-ts-toc--filter-is-regexp))
  (message "F90-TS-TOC: filter is %s"
           (if f90-ts-toc--filter-is-regexp "a regexp" "a plain substring")))


(defun f90-ts-toc-buffer-toggle-filter-dim ()
  "Toggle whether entries not matching the filter are dimmed or removed.
If dimmed, the panel looks as without filter, and moving point with the keyboard
jumps from one matching line to the next one.  See `f90-ts-toc-filter-dim'."
  (interactive)
  (setq f90-ts-toc-filter-dim (not f90-ts-toc-filter-dim))
  (f90-ts-toc--buffer-refilter)
  (message "F90-TS-TOC: filtered entries are %s"
           (if f90-ts-toc-filter-dim "dimmed" "removed")))


(defun f90-ts-toc-buffer-filter-clear ()
  "Remove the filter of the toc buffer, so that all entries are shown."
  (interactive)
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
;;; toc buffer: mode and entry points


(easy-menu-define f90-ts-toc-mode-menu f90-ts-toc-mode-map
  "Menu for the F90-TS TOC side panel."
  '("f90-ts-toc"
    ["Jump to entry"     f90-ts-toc-buffer-jump    :active t]
    ["Preview entry"     f90-ts-toc-buffer-preview :active t]
    ["Mark/unmark node"  f90-ts-toc-buffer-mark-node :active t]
    ["Mark/unmark node with doc comments"
     f90-ts-toc-buffer-mark-node-with-doc :active t]
    ["Comment/uncomment node" f90-ts-toc-buffer-comment-node :active t]
    ["Comment/uncomment node (custom prefix)"
     f90-ts-toc-buffer-comment-node-custom :active t]
    ["Narrow/widen to node" f90-ts-toc-buffer-narrow-node :active t]
    ["Delete registers in node" f90-ts-toc-buffer-delete-registers :active t]
    "---"
    ["Show variables"    f90-ts-toc-buffer-toggle-variables
     :style toggle :selected f90-ts-toc-show-variables]
    ["Show interfaces" f90-ts-toc-buffer-toggle-interface-blocks
     :style toggle :selected f90-ts-toc-show-interface-blocks]
    ["Include doc comments" f90-ts-toc-buffer-toggle-doc-comments
     :style toggle :selected f90-ts-toc-include-doc-comments]
    ["Abbreviate labels" f90-ts-toc-buffer-toggle-abbreviations
     :style toggle :selected f90-ts-toc-abbreviate-labels]
    ["Show reference indicators" f90-ts-toc-buffer-toggle-refs-show
     :style toggle :selected f90-ts-toc-show-refs]
    ["Record and show registers" f90-ts-toc-buffer-toggle-registers
     :style toggle :selected f90-ts-toc-use-jump-registers]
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
    ["Dim filtered entries" f90-ts-toc-buffer-toggle-filter-dim
     :style toggle :selected f90-ts-toc-filter-dim]
    ["Clear filter" f90-ts-toc-buffer-filter-clear
     :active (not (string-empty-p f90-ts-toc--filter))]
    "---"
    ["Refresh"           f90-ts-toc-buffer-refresh :active t]
    "---"
    ["Quit"              f90-ts-toc-buffer-quit    :active t]))

(provide 'f90-ts-toc-operations)

;;; f90-ts-toc-operations.el ends here
