;;; f90-ts-toc-render.el --- View state and rendering of the f90-ts toc panel -*- lexical-binding: t; -*-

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

;; State of the panel buffer and the rendering of the toc nodes into it.
;;
;; Part of the f90-ts toc panel, see `f90-ts-toc.el'.

;;; Code:

(require 'cl-lib)
(require 'hl-line)
(require 'face-remap)

(require 'f90-ts-toc-core)

;; Back references to files later in the load order.  These are only used
;; at run time, after everything is loaded.
(declare-function f90-ts-toc-buffer-mouse-filter "f90-ts-toc-operations")
(declare-function f90-ts-toc-buffer-mouse-toggle-regexp "f90-ts-toc-operations")


;;;-----------------------------------------------------------------------------
;; View state of the toc buffer

(defvar f90-ts-toc--buffer-name "*tree-toc*"
  "Buffer name for the f90-ts toc buffer.")


(defvar-local f90-ts-toc--buffer-source-tick nil
  "`buffer-chars-modified-tick' of the source buffer at the last render.")


(defvar-local f90-ts-toc--buffer-project-key nil
  "Project identifier displayed in the TOC header at the last render.")


(defvar-local f90-ts-toc--buffer-project-function nil
  "Project resolver used to produce the TOC header at the last render.")


(defvar-local f90-ts-toc--buffer-rendered-name nil
  "Name of the source buffer shown in the header at the last render.
This is used to notice that the source buffer was renamed.")


(defvar-local f90-ts-toc--buffer-restriction nil
  "Restriction (BEG . END) of the source buffer used for the last confinement.
Nil if the source buffer was not narrowed.")


(cl-defstruct f90-ts-toc-confine-cache
  "Cache of `f90-ts-toc--buffer-confine'.
TICK is `buffer-chars-modified-tick' of the toc buffer and RESTRICTION the value
of `f90-ts-toc--buffer-restriction' when the bounds were computed.  BOUNDS is
the result (BEG . END), or nil if no line is confined.  The cache is only used
if both TICK and RESTRICTION are unchanged, so it cannot become stale."
  tick restriction bounds)


(defvar-local f90-ts-toc--buffer-confine-cache nil
  "The `f90-ts-toc-confine-cache' of `f90-ts-toc--buffer-confine', or nil.")


(defvar-local f90-ts-toc--buffer-last-sync-pos nil
  "Position in the source buffer at the last automatic sync.
This is used to avoid excessive syncing.")


(defvar-local f90-ts-toc--buffer-hl-hidden-line nil
  "Start of the line of the toc buffer which is not highlighted, or nil.
That is the line to which point was moved when the in between mark was drawn,
see `f90-ts-toc--buffer-hl-range'.")


(defvar-local f90-ts-toc--buffer-pre-command nil
  "Command and line of point of the toc buffer at the start of the command.
This is the cons (COMMAND . LINE-START), set before every command run in the
toc buffer.  It tells `f90-ts-toc--buffer-skip-dimmed' whether and in which
direction the command has moved point.")


(defvar-local f90-ts-toc--buffer-position-overlay nil
  "The overlay which marks the entry of the position, or nil.
It is only there if the filter shows that entry, otherwise there is
`f90-ts-toc--buffer-between-overlay'.
See `f90-ts-toc--buffer-update-position-mark'.")


(defvar-local f90-ts-toc--buffer-between-overlay nil
  "The overlay which marks the entry above the position, or nil.
It is only there if the filter hides the entry of the position.
See `f90-ts-toc--buffer-update-position-mark'.")


(defvar f90-ts-toc--filter-typing nil
  "Non-nil while the filter is typed in the minibuffer.
Only then the matches of the filter in the names are highlighted in the toc
buffer, see `f90-ts-toc-match-face'.  It is bound by `f90-ts-toc-buffer-filter'.")


(defvar-keymap f90-ts-toc--header-map
  :doc "Keymap of the header lines of the toc buffer.
Clicks there do nothing, so point stays where it is."
  "<down-mouse-1>"   #'ignore
  "<mouse-1>"        #'ignore
  "<double-mouse-1>" #'ignore
  "<triple-mouse-1>" #'ignore
  "<drag-mouse-1>"   #'ignore
  "<mouse-2>"        #'ignore
  "<mouse-3>"        #'ignore)


(defvar-keymap f90-ts-toc--filter-map
  :doc "Keymap of the filter string in the header of the toc buffer.
Clicking it edits the filter, other clicks do nothing."
  :parent f90-ts-toc--header-map
  "<mouse-1>"        #'f90-ts-toc-buffer-mouse-filter)


(defvar-keymap f90-ts-toc--regexp-map
  :doc "Keymap of the regexp checkbox in the header of the toc buffer.
Clicking it toggles regexp matching, other clicks do nothing."
  :parent f90-ts-toc--header-map
  "<mouse-1>"        #'f90-ts-toc-buffer-mouse-toggle-regexp)


;;;-----------------------------------------------------------------------------
;;; toc buffer: rendering


(defvar f90-ts-toc--render-width nil
  "Width available for lines while rendering the toc buffer, or nil.")


(defvar f90-ts-toc--render-regexp nil
  "Regexp of the filter while rendering the toc buffer, or nil.")


(defvar f90-ts-toc--render-dim nil
  "Non-nil while rendering the toc buffer with dimmed filtered entries.
Then all entries are rendered, and the ones which the filter would not show
are dimmed, see `f90-ts-toc-filter-dim-hide'.")


(defvar f90-ts-toc--render-shown nil
  "Hash table of the markers of the lines the filter shows while rendering.
It is only bound if `f90-ts-toc--render-dim' is non-nil, see
`f90-ts-toc--filter-shown-markers'.")


(defvar f90-ts-toc--render-highlight nil
  "Regexp whose matches are highlighted, or nil.
It is the same as the filter, but only while the filter is typed.")


(defvar-local f90-ts-toc--buffer-rendered-width nil
  "Width available for lines at the last render of the toc buffer.")


(defvar f90-ts-toc--render-state nil
  "Alist with the state of the extensions during a render, or nil.
It is bound by `f90-ts-toc--buffer-render'.  The functions of
`f90-ts-toc--render-start-hook' fill it, and the ones of
`f90-ts-toc--line-suffix-functions' and `f90-ts-toc--node-lines-functions' read
it, so that for example the backend of the references is queried only once per
render and not once per entry.")


;; Extension points.  The files for references and indicators plug into the
;; rendering with these hooks, so that this file does not depend on them.

(defvar f90-ts-toc--nodes-changed-functions nil
  "Abnormal hook run with the new toc buffer nodes.
It is run in the toc buffer by `f90-ts-toc--buffer-update-nodes' after the
nodes have been replaced by a freshly built tree, and before it is rendered.")


(defvar f90-ts-toc--render-start-hook nil
  "Hook run in the toc buffer at the start of `f90-ts-toc--buffer-render'.
It is run within the dynamic scope of the render, so its functions can set
`f90-ts-toc--render-state'.")


(defvar f90-ts-toc--line-suffix-functions nil
  "Abnormal hook to get the text appended to the line of an entry.
It is run by `f90-ts-toc--node-line' with the arguments KIND, NAME, NODE-PATH
and NODE of the entry.  A function returns a string, with its properties and a
leading space if wanted, or nil.  The strings of all functions are appended in
the order of the hook.  The label of the entry is shortened to leave room for
them.")


(defvar f90-ts-toc--node-lines-functions nil
  "Abnormal hook to insert lines below the line of an entry.
It is run by `f90-ts-toc--buffer-render-node' after the line of the entry has
been inserted, with the arguments NODE-PATH, DEPTH (the one of the lines to
insert, one more than the one of the entry) and DIMMED.  The functions insert
their lines at point, each terminated by a newline.  The lines must not carry
`f90-ts-toc-marker', since they are not entries.")


(defvar f90-ts-toc--render-end-hook nil
  "Hook run in the toc buffer at the end of `f90-ts-toc--buffer-render'.")


(defvar f90-ts-toc--clear-hook nil
  "Hook run in the toc buffer by `f90-ts-toc--buffer-clear' after it was emptied.")


(defun f90-ts-toc--buffer-body-start ()
  "Return the start of the first line of the toc buffer below its header.
Without header this is the start of the buffer, and if there is nothing below
the header it is the end of the buffer.  The header lines carry the text
property `f90-ts-toc-header'."
  (or (text-property-not-all (point-min) (point-max) 'f90-ts-toc-header t)
      (point-max)))


(defun f90-ts-toc--lines (&optional beg end)
  "Return the lines of the toc buffer as a list of (POS . PLIST).
POS is the start of the line and PLIST its text properties, which are shared
with the buffer and must not be modified, see `f90-ts-toc--line-get'.  The
list starts with the line of BEG, default is the start of the buffer, and
ends with the last line starting before END, default is the end of the buffer.
The empty last line after a final newline is not a line.
Must be called with the toc buffer as current buffer."
  (save-excursion
    (goto-char (or beg (point-min)))
    (forward-line 0)
    (let ((end (or end (point-max))))
      (cl-loop
       while (and (not (eobp))
                  (< (point) end))
       collect (cons (point) (text-properties-at (point)))
       do (forward-line 1)))))


(defun f90-ts-toc--line-get (line prop)
  "Return the value of the text property PROP of LINE.
LINE is an element of the list returned by `f90-ts-toc--lines', or nil."
  (plist-get (cdr line) prop))


(defun f90-ts-toc--header-string (string keymap &rest props)
  "Return STRING as part of the header of the toc buffer.
KEYMAP is the keymap for clicks on it.  The other text properties are PROPS."
  (apply #'propertize string
         'f90-ts-toc-header t
         'keymap            keymap
         props))


(defun f90-ts-toc--buffer-filter-line (width)
  "Return the filter line of the header of the toc buffer, without newline.
It shows the filter string or <none> if there is none, and the checkbox for
regexp matching (rx) at the right end.  If WIDTH is non-nil, the string is
shortened and padded so that the line is WIDTH columns wide.  An invalid
regexp is shown with `f90-ts-toc-filter-invalid-face'.  Clicks on the string
edit the filter, clicks on the checkbox toggle regexp matching."
  (let* ((prompt "Filter: ")
         (rx-box (if f90-ts-toc--filter-is-regexp "[x] rx" "[ ] rx"))
         (empty  (string-empty-p f90-ts-toc--filter))
         (text   (if empty "<none>" f90-ts-toc--filter))
         (avail  (and width
                      (- width (string-width prompt)
                         1 (string-width rx-box))))
         (shown  (if avail
                     (f90-ts-toc--fit-filter-text text avail)
                   text))
         (pad    (make-string (if avail
                                  (max 0 (- avail (string-width shown)))
                                1)
                              ?\s))
         (face   (cond (empty 'f90-ts-toc-separator-face)
                       ((f90-ts-toc--filter-error)
                        'f90-ts-toc-filter-invalid-face)
                       (t 'f90-ts-toc-filter-face))))
    (concat
     (f90-ts-toc--header-string prompt f90-ts-toc--filter-map
                                'face      'f90-ts-toc-separator-face
                                'help-echo "mouse-1: edit the filter")
     (f90-ts-toc--header-string (concat shown pad) f90-ts-toc--filter-map
                                'face      face
                                'help-echo "mouse-1: edit the filter")
     (f90-ts-toc--header-string " " f90-ts-toc--header-map)
     (f90-ts-toc--header-string rx-box f90-ts-toc--regexp-map
                                'face       (if f90-ts-toc--filter-is-regexp
                                                'f90-ts-toc-header-face
                                              'f90-ts-toc-separator-face)
                                'mouse-face 'highlight
                                'help-echo  "mouse-1: toggle regexp matching"))))


(defun f90-ts-toc--shorten-to-render-width (text)
  "Return TEXT shortened to `f90-ts-toc--render-width', if there is one."
  (if f90-ts-toc--render-width
      (f90-ts-toc--shorten-name text f90-ts-toc--render-width)
    text))


(defun f90-ts-toc--buffer-project-line (project-key)
  "Return (SHOWN . DESCRIPTION) for the project line of the header, or nil.
There is no project line unless `f90-ts-toc-project-function' is configured.
PROJECT-KEY is the key of the source buffer, see `f90-ts-toc--project-key'.
DESCRIPTION is obtained from `f90-ts-toc-project-description-function', or
\"<no project>\".  SHOWN is the final text for the line, shortened to the
render width if necessary."
  (when f90-ts-toc-project-function
    (let ((description
           (if (and (consp project-key)
                    (eq (car project-key) :buffer))
               "(no project)"
             (funcall f90-ts-toc-project-description-function project-key))))
      (cons (f90-ts-toc--shorten-to-render-width
             (format "Project: %s" description))
            description))))


(defun f90-ts-toc--header-rule-width (&rest lines)
  "Return the width of the widest of LINES, which may contain nil entries.
The separator line of the header is as wide as its widest line."
  (apply #'max (mapcar #'string-width
                       (delq nil (copy-sequence lines)))))


(defun f90-ts-toc--buffer-header-strings (src project-key)
  "Return the list of the propertized header strings for the source buffer SRC.
PROJECT-KEY is the key of SRC, see `f90-ts-toc--project-key'.  Inserting the
strings in order gives the header: the source-buffer name and filter lines,
optionally a project line if `f90-ts-toc-project-function' is configured, see
`f90-ts-toc--buffer-project-line', and a separator line.  The tooltip of the
source name is the file name of SRC, if it visits a file.  The lines are not
entries, so they have no marker.  This neither inserts anything nor records the
rendered state, see `f90-ts-toc--buffer-render'.  See also
`f90-ts-toc--buffer-body-start' and `f90-ts-toc--buffer-keep-off-header'."
  (let* ((name    (buffer-name src))
         (tooltip (or (buffer-file-name src) name))
         (shown   (f90-ts-toc--shorten-to-render-width name))
         (filter  (f90-ts-toc--buffer-filter-line f90-ts-toc--render-width))
         (project (f90-ts-toc--buffer-project-line project-key))
         (rule    (f90-ts-toc--header-rule-width shown filter (car project))))
    (delq nil
          (list
           (f90-ts-toc--header-string (concat shown "\n") f90-ts-toc--header-map
                                      'face      'f90-ts-toc-header-face
                                      'help-echo tooltip)
           (and project
                (f90-ts-toc--header-string
                 (concat (car project) "\n") f90-ts-toc--header-map
                 'face      'f90-ts-toc-separator-face
                 'help-echo (cdr project)))
           filter
           (f90-ts-toc--header-string "\n" f90-ts-toc--header-map)
           (f90-ts-toc--header-string (concat (make-string rule ?=) "\n")
                                      f90-ts-toc--header-map
                                      'face      'f90-ts-toc-separator-face
                                      'help-echo tooltip)))))


(defun f90-ts-toc--buffer-keep-off-header ()
  "Move point out of the header lines onto the first line below them.
This makes the header non-selectable for motion commands such as
`previous-line' or `beginning-of-buffer'.  Clicks on the header are ignored by
`f90-ts-toc--header-map'.  This is a `post-command-hook' function of the toc
buffer, it runs before `f90-ts-toc--buffer-walk'."
  (let ((start (f90-ts-toc--buffer-body-start)))
    (when (< (point) start)
      (goto-char start))))


(defun f90-ts-toc--buffer-remember-line ()
  "Remember the command and the line of point before a command in the toc buffer.
This is a `pre-command-hook' function of the toc buffer, see
`f90-ts-toc--buffer-pre-command'."
  (setq f90-ts-toc--buffer-pre-command
        (cons this-command (line-beginning-position))))


(defun f90-ts-toc--buffer-nearest-match (dir)
  "Return the start of the nearest toc buffer line with a matching entry, or nil.
Search from the line of point, which is included, forward if DIR is positive and
backward otherwise.  Only lines with an entry count, and if filtered entries are
dimmed, see `f90-ts-toc-filter-dim-hide', not the dimmed ones."
  (let ((forward (> dir 0)))
    (car (cl-find-if
          (lambda (line)
            (and (f90-ts-toc--line-get line 'f90-ts-toc-marker)
                 (not (f90-ts-toc--line-get line 'f90-ts-toc-nomatch))))
          (if forward
              (f90-ts-toc--lines (line-beginning-position))
            (f90-ts-toc--lines nil (line-beginning-position 2)))
          :from-end (not forward)))))


(defun f90-ts-toc--buffer-skip-dimmed ()
  "Move point off a dimmed line, to the nearest matching line in its direction.
This makes point jump from one undimmed line to the next one if filtered
entries are dimmed, see `f90-ts-toc-filter-dim-hide'.  It applies if a command
has moved point onto a dimmed line, see `f90-ts-toc--buffer-pre-command'.
Point goes in the direction of the motion, or in the other direction if there
is no undimmed line that way, and stays if there is no undimmed line at all.
The undimmed ancestors of matches are not skipped.  The point can be moved onto
them and their folds toggled, hiding or showing the matches below, as without
dimming.  Mouse commands are left alone, so any line can be clicked.  Nothing
happens if the command did not change the line of point, so a command on a
clicked dimmed line works there.  This is a `post-command-hook' function of the
toc buffer, it runs before `f90-ts-toc--buffer-walk' so that walking sees the
final line.  See `f90-ts-toc--buffer-keep-off-dimmed' for the same after
rendering."
  (let ((pre f90-ts-toc--buffer-pre-command)
        (bol (line-beginning-position)))
    (when (and pre
               (eq (car pre) this-command)
               (/= (cdr pre) bol)
               (get-text-property bol 'f90-ts-toc-nomatch)
               (not (mouse-event-p last-command-event)))
      (let ((dir (if (> bol (cdr pre)) 1 -1)))
        (when-let* ((line (or (f90-ts-toc--buffer-nearest-match dir)
                              (f90-ts-toc--buffer-nearest-match (- dir)))))
          (goto-char line))))))


(defun f90-ts-toc--buffer-keep-off-dimmed (win)
  "Move point, and the point of window WIN, off a dimmed line.
Point goes to the nearest matching line below, or above if there is none, see
`f90-ts-toc--buffer-nearest-match'.  This is for the end of a rendering, which
can dim the line at point, and for the sync with the source buffer, since the
keyboard never puts point on a dimmed line, see
`f90-ts-toc--buffer-skip-dimmed'."
  (when (get-text-property (line-beginning-position) 'f90-ts-toc-nomatch)
    (when-let* ((line (or (f90-ts-toc--buffer-nearest-match 1)
                          (f90-ts-toc--buffer-nearest-match -1))))
      (goto-char line)
      (when win
        (set-window-point win line)))))


(defun f90-ts-toc--highlight-matches (text start regexp)
  "Highlight the matches of REGEXP in TEXT from index START on, and return TEXT.
The face is `f90-ts-toc-match-face', case is ignored.  Anchors in REGEXP refer
to START.  TEXT is changed."
  (let ((case-fold-search t)
        (part (substring text start)))
    (ignore-errors
      (cl-loop
       for beg = (string-match regexp part 0)
       then (string-match regexp part (max (match-end 0) (1+ beg)))
       while beg
       for end = (match-end 0)
       when (< beg end)
       do (f90-ts-toc--add-face text 'f90-ts-toc-match-face nil
                                (+ start beg) (+ start end))))
    text))


(defconst f90-ts-toc--symbol-min-gap 0.125
  "Minimal gap behind a symbol, as fraction of the width of \"xx\".
It applies if the glyph of the symbol is as wide as \"xx\" or wider.")


(defun f90-ts-toc--pixel-width (string)
  "Return the width of STRING in pixels, as displayed in the toc buffer.
The face remapping of the current buffer, the text size ratio, is taken over."
  (let ((remap face-remapping-alist))
    (with-temp-buffer
      (setq-local face-remapping-alist remap)
      (insert string)
      (car (buffer-text-pixel-size nil nil t)))))


(defun f90-ts-toc--fix-symbol-width (text face)
  "Make the symbol label at the start of TEXT as wide as \"xx\".
Return TEXT.
The label is a symbol followed by a space with the property
`f90-ts-toc-symbol-pad', see `f90-ts-toc--kind-symbol-label'.  Fonts give
symbols all kinds of widths, even in a monospace font, usually less than
\"xx\", and in a proportional font the width of a column is not defined at all.
Therefore the space is displayed as a stretch of the pixel width that is left
when the symbol is taken from the width of \"xx\" in FACE.  If the symbol is
too wide, a minimal gap remains, see `f90-ts-toc--symbol-min-gap'.
TEXT is changed."
  (when-let* (((display-graphic-p))
              (pad (text-property-any 0 (length text)
                                      'f90-ts-toc-symbol-pad t text))
              ((> pad 0)))
    (let* ((width-xx (f90-ts-toc--pixel-width (propertize "xx" 'face face)))
           (sym (f90-ts-toc--pixel-width
                 (propertize (substring text 0 pad) 'face face)))
           (gap (max 1
                     (- width-xx sym)
                     (round (* f90-ts-toc--symbol-min-gap width-xx)))))
      (put-text-property pad (1+ pad) 'display (list 'space :width (list gap))
                         text)))
  text)


(defun f90-ts-toc--buffer-node-text (node depth reserve)
  "Return the label of toc buffer NODE at DEPTH as shown in the toc buffer.
RESERVE is the number of columns reserved at the end of the line for the
reference indicator.  The name is shortened to fit, see `f90-ts-toc--fit-label'.
The face is the one of NODE, and the matches of `f90-ts-toc--render-highlight'
in the name are highlighted."
  (let* ((name  (f90-ts-toc-buffer-node-name node))
         (label (f90-ts-toc-buffer-node-label node))
         (text  (f90-ts-toc--add-face
                 (copy-sequence
                  (f90-ts-toc--fit-label
                   label name
                   (and f90-ts-toc--render-width
                        (- f90-ts-toc--render-width
                           (f90-ts-toc--indent-width depth)
                           reserve))))
                 (f90-ts-toc-buffer-node-face node))))
    (f90-ts-toc--fix-symbol-width text (f90-ts-toc-buffer-node-face node))
    (when (and f90-ts-toc--render-highlight
               name
               (not (string-empty-p name))
               (string-suffix-p name label))
      ;; the prefix in front of the name is not shortened
      (f90-ts-toc--highlight-matches text
                                     (- (length label) (length name))
                                     f90-ts-toc--render-highlight))
    text))


(defun f90-ts-toc--node-line (node depth node-path dimmed)
  "Return the line of toc buffer NODE at DEPTH, without newline.
NODE-PATH is the list of (KIND . NAME) pairs from the root to NODE, DIMMED
non-nil if the filter dims the entry.  The line carries the properties of an
entry, among them the marker, so it is one, and the suffix provided by
`f90-ts-toc--line-suffix-functions', that is the fold and the reference
indicator.  This only builds the string, see `f90-ts-toc--buffer-render-node'
for inserting it."
  (let* ((kind (f90-ts-toc-buffer-node-kind node))
         (name (f90-ts-toc-buffer-node-name node))
         (suffix (let (parts)
                   (run-hook-wrapped
                    'f90-ts-toc--line-suffix-functions
                    (lambda (fn &rest args)
                      (when-let* ((part (apply fn args)))
                        (push part parts))
                      nil)             ; nil: go on with the next function
                    kind name node-path node)
                   (and parts (apply #'concat (nreverse parts)))))
         ;; the label has to leave room for the suffix
         (reserve (if suffix
                      (string-width suffix)
                    0))
         (line (propertize
                (concat (make-string (f90-ts-toc--indent-width depth) ?\s)
                        (f90-ts-toc--buffer-node-text node depth reserve))
                'f90-ts-toc-marker  (f90-ts-toc-buffer-node-marker node)
                'f90-ts-toc-kind    kind
                'f90-ts-toc-depth   depth
                'f90-ts-toc-key     node-path
                'f90-ts-toc-span    (f90-ts-toc-buffer-node-span node)
                'f90-ts-toc-trimmed (f90-ts-toc-buffer-node-trimmed node)
                'f90-ts-toc-expanded (f90-ts-toc-buffer-node-expanded node)
                'f90-ts-toc-nomatch dimmed
                'mouse-face         'highlight
                'help-echo          (f90-ts-toc-buffer-node-help node)))
         (line (if dimmed
                   (f90-ts-toc--add-face line 'f90-ts-toc-filter-dimmed-face)
                 line)))
    (if suffix
        (concat line suffix)
      line)))


(defun f90-ts-toc--buffer-render-node (node depth path)
  "Insert NODE at DEPTH into the toc buffer.
PATH is the list of (KIND . NAME) pairs from the root to NODE.  The lines of
`f90-ts-toc--node-lines-functions' follow, that are its references if they are
expanded, and then its children.  A node without a line, see
`f90-ts-toc--line-hidden-p', inserts nothing of its own, and its children are
at DEPTH."
  (let* ((node-path (append path
                            (list (cons (f90-ts-toc-buffer-node-kind node)
                                        (f90-ts-toc-buffer-node-name node)))))
         (hidden (f90-ts-toc--line-hidden-p node))
         (dimmed (and f90-ts-toc--render-dim
                      (not (gethash (f90-ts-toc-buffer-node-marker node)
                                    f90-ts-toc--render-shown)))))
    (unless hidden
      (insert (f90-ts-toc--node-line node depth node-path dimmed) "\n")
      (run-hook-with-args 'f90-ts-toc--node-lines-functions
                          node-path (1+ depth) dimmed))
    (f90-ts-toc--buffer-render-nodes
     (f90-ts-toc--visible-children node)
     (if hidden depth (1+ depth))
     node-path)))


(defun f90-ts-toc--buffer-render-nodes (nodes depth &optional path)
  "Insert NODES at DEPTH into the toc buffer and recurse into children.
PATH is the list of (KIND . NAME) pairs from the root to the current
entry, nil at the top level.  It is threaded through the recursion and
stored on each rendered line as `f90-ts-toc-key', so that xref expansion
state can be keyed stably across re-renders.
The children of collapsed entries are not rendered, see
`f90-ts-toc--visible-children'.
If `f90-ts-toc--render-dim' is non-nil, the lines of the entries which the
filter would not show, see `f90-ts-toc--filter-shown-markers', get the text
property `f90-ts-toc-nomatch' and the face `f90-ts-toc-filter-dimmed-face'."
  (cl-loop
   for node in nodes
   do (f90-ts-toc--buffer-render-node node depth path)))


(defun f90-ts-toc--buffer-reset-position-marks ()
  "Remove the position overlays of the current toc buffer and forget them.
The line at which the in between mark hid the highlight is forgotten too, see
`f90-ts-toc--buffer-hl-range'."
  (remove-overlays (point-min) (point-max) 'f90-ts-toc-position t)
  (setq f90-ts-toc--buffer-position-overlay nil
        f90-ts-toc--buffer-between-overlay  nil
        f90-ts-toc--buffer-hl-hidden-line   nil))


(defun f90-ts-toc--buffer-ref-anchor (pos)
  "Return the anchor of the reference line at POS, or nil for other lines.
That is (OWNER-KEY . REFIX) if the line at POS is a reference line, which
carries `f90-ts-toc-ref': OWNER-KEY is the `f90-ts-toc-key' of the owner
entry and REFIX the zero-based index of the line among the reference lines
of that owner.  Reference lines are rendered directly below their owner, so
the index is the number of reference lines of the owner above POS, see
`f90-ts-toc--buffer-restore-ref'."
  (save-excursion
    (goto-char pos)
    (forward-line 0)
    (when-let* ((key (get-text-property (point) 'f90-ts-toc-key))
                ((get-text-property (point) 'f90-ts-toc-ref)))
      (cons key
            (cl-loop
             while (not (bobp))
             do (forward-line -1)
             while (and (get-text-property (point) 'f90-ts-toc-ref)
                        (equal (get-text-property (point) 'f90-ts-toc-key)
                               key))
             count t)))))


(defun f90-ts-toc--buffer-restore-ref (anchor)
  "Return the position of the reference line of ANCHOR, or nil.
ANCHOR is (OWNER-KEY . REFIX), see `f90-ts-toc--buffer-ref-anchor'.  That
is the REFIX-th reference line below the entry line of OWNER-KEY, or the
last one if the refetched list of the owner has fewer lines now.  If the
owner shows no references anymore, then it is the entry line itself.
Return nil if no entry line of OWNER-KEY is left."
  (when-let* ((key (car anchor))
              (owner (cl-find-if
                      (lambda (line)
                        (and (f90-ts-toc--line-get line 'f90-ts-toc-marker)
                             (equal (f90-ts-toc--line-get line 'f90-ts-toc-key)
                                    key)))
                      (f90-ts-toc--lines (f90-ts-toc--buffer-body-start)))))
    (let ((owner-bol (car owner)))
      (or (save-excursion
            (goto-char owner-bol)
            (cl-loop
             for i from 0
             while (and (zerop (forward-line 1))
                        (not (eobp))
                        (get-text-property (point) 'f90-ts-toc-ref)
                        (equal (get-text-property (point) 'f90-ts-toc-key)
                               key))
             for ref-pos = (point)
             when (>= i (cdr anchor))
             return ref-pos
             finally return ref-pos))
          owner-bol))))


(defun f90-ts-toc--buffer-view-state (win)
  "Return the view state of the current toc buffer as a list.
The elements are POINT-LINE, the number of the line at point, START-LINE,
the number of the first visible line, and REF-ANCHOR, the anchor of the
reference line at point, see `f90-ts-toc--buffer-ref-anchor'.  WIN is the
window showing the buffer, or nil.  Point is taken from WIN if there is one.
START-LINE is nil without WIN.  See `f90-ts-toc--buffer-restore-view'."
  (let ((pos (if win
                (window-point win)
              (point))))
    (list (line-number-at-pos pos)
          (and win
               (line-number-at-pos (window-start win)))
          (f90-ts-toc--buffer-ref-anchor pos))))


(defun f90-ts-toc--buffer-restore-view (view win)
  "Put point and the window start of WIN back to VIEW after a render.
VIEW is the value of `f90-ts-toc--buffer-view-state', or nil to go to the top.
Point is never left in the header."
  (goto-char (point-min))
  (when-let* ((line (car view)))
    (forward-line (1- line)))
  (goto-char (max (point) (f90-ts-toc--buffer-body-start)))
  (when-let* ((anchor (nth 2 view))
              (ref (f90-ts-toc--buffer-restore-ref anchor)))
    (goto-char ref))
  (when win
    (set-window-point win (point))
    ;; the filter may have made the buffer shorter than the old view
    (when-let* ((start-line (cadr view))
                ((<= start-line (count-lines (point-min) (point-max)))))
      (save-excursion
        (goto-char (point-min))
        (forward-line (1- start-line))
        (set-window-start win (point))))))


(defun f90-ts-toc--buffer-render-header ()
  "Insert the header of the current toc buffer and remember what it show(s).
The header shows the source buffer and its project.  The name, project key and
project function are stored, so that a change of any of them is detected, see
`f90-ts-toc--source-stale-p' and `f90-ts-toc--project-stale-p'.  The source
buffer is registered under its project key.  Do nothing if the source buffer
is not live."
  (when (buffer-live-p f90-ts-toc--buffer-source)
    (let* ((src         f90-ts-toc--buffer-source)
           (project-key (f90-ts-toc--project-key src)))
      (f90-ts-toc--register-project-buffer src project-key)
      (setq f90-ts-toc--buffer-rendered-name     (buffer-name src)
            f90-ts-toc--buffer-project-key       project-key
            f90-ts-toc--buffer-project-function  f90-ts-toc-project-function)
      (apply #'insert (f90-ts-toc--buffer-header-strings src project-key)))))


(defun f90-ts-toc--buffer-render (tree-nodes &optional keep-view)
  "Render TREE-NODES into the current toc buffer.
The entries are restricted by the filter, see `f90-ts-toc--filter-nodes', or,
if `f90-ts-toc-filter-dim-hide' is non-nil, all are shown and the ones which
the filter would not show, see `f90-ts-toc--filter-shown-markers', are dimmed,
so the undimmed lines are the same as the lines of the panel without dimming.
The folds stay in effect in both cases: the panel shows what it showed without
filter, with the entries which do not match removed or dimmed.
If KEEP-VIEW is non-nil, restore the line of point and the first visible line
afterwards, so that re-rendering the same source does not scroll the panel.
The extensions (references, indicators) take part by
`f90-ts-toc--render-start-hook', `f90-ts-toc--line-suffix-functions',
`f90-ts-toc--node-lines-functions' and `f90-ts-toc--render-end-hook'."
  (let* ((inhibit-read-only t)
         (win  (get-buffer-window (current-buffer) 'visible))
         (view (and keep-view (f90-ts-toc--buffer-view-state win)))
         (f90-ts-toc--render-width  (f90-ts-toc--buffer-text-width win))
         (f90-ts-toc--render-regexp (f90-ts-toc--filter-pattern))
         (f90-ts-toc--render-dim    (and f90-ts-toc-filter-dim-hide
                                         f90-ts-toc--render-regexp))
         (f90-ts-toc--render-shown  (and f90-ts-toc--render-dim
                                         (f90-ts-toc--filter-shown-markers
                                          tree-nodes f90-ts-toc--render-regexp)))
         (f90-ts-toc--render-highlight (and f90-ts-toc--filter-typing
                                            f90-ts-toc--render-regexp))
         (f90-ts-toc--render-state nil)
         (nodes (if (and f90-ts-toc--render-regexp
                         (not f90-ts-toc--render-dim))
                    (f90-ts-toc--filter-nodes tree-nodes
                                              f90-ts-toc--render-regexp)
                  tree-nodes)))
    (run-hooks 'f90-ts-toc--render-start-hook)
    (setq f90-ts-toc--buffer-rendered-width f90-ts-toc--render-width)
    (f90-ts-toc--buffer-reset-position-marks)
    (remove-overlays (point-min) (point-max) 'f90-ts-toc-jump-history t)
    (erase-buffer)
    (f90-ts-toc--buffer-render-header)
    (f90-ts-toc--buffer-render-nodes nodes 0)
    (f90-ts-toc--buffer-restore-view view win)
    (f90-ts-toc--buffer-keep-off-dimmed win)
    (run-hooks 'f90-ts-toc--render-end-hook)))


(defun f90-ts-toc--buffer-update-nodes (src tree-nodes tick)
  "Make TREE-NODES the content of the toc buffer, which must be current.
TREE-NODES are the toc buffer nodes of the source buffer SRC, built when its
modification tick was TICK, see `f90-ts-toc--source-tree-nodes'.  This renders
them and adjusts the confinement, but does not display the buffer.  If SRC is
a different source buffer than the one before, its filter is loaded.  The
functions of `f90-ts-toc--nodes-changed-functions' are run with TREE-NODES
before the rendering."
  (let ((same-source (eq src f90-ts-toc--buffer-source)))
    ;; every source buffer has its own filter
    (unless same-source
      (f90-ts-toc--load-filter src))
    (setq f90-ts-toc--buffer-source      src
          f90-ts-toc--buffer-lang        (f90-ts-toc--lang src)
          f90-ts-toc--buffer-source-tick tick
          f90-ts-toc--buffer-nodes       tree-nodes)
    (run-hook-with-args 'f90-ts-toc--nodes-changed-functions tree-nodes)
    (f90-ts-toc--buffer-render tree-nodes same-source)
    (f90-ts-toc--buffer-apply-confine)))


(defun f90-ts-toc--source-restriction (src)
  "Return the restriction (BEG . END) of the buffer SRC, or nil if not narrowed."
  (and (buffer-live-p src)
       (with-current-buffer src
         (and (buffer-narrowed-p)
              (cons (point-min) (point-max))))))


(defun f90-ts-toc--buffer-confine-bounds (restriction)
  "Return (BEG . END) of the toc buffer lines with entries inside RESTRICTION.
RESTRICTION is a pair of positions in the source buffer.  BEG is the start of
the first such line, END the end of the last one.  A line without an entry
marker, which is not part of the header, belongs to the entry line above it, so
it is confined if that entry is.  If there are no confined lines, return nil.
This scans the buffer, see `f90-ts-toc--buffer-confine' for the cached value."
  (let ((lo (car restriction))
        (hi (cdr restriction)))
    (cl-loop
     for (bol . props) in (f90-ts-toc--lines)
     for marker = (plist-get props 'f90-ts-toc-marker)
     for mpos = (and marker
                     (marker-position marker))
     for inside = (and mpos
                       (<= lo mpos hi))
     ;; a line without marker keeps the state of the entry line above it,
     ;; the header has no entry above, so it is never confined
     for confined = inside then (if marker
                                    inside
                                  confined)
     when confined
     minimize bol into beg
     and maximize bol into last-bol
     finally return (and beg
                         (cons beg (save-excursion
                                     (goto-char last-bol)
                                     (line-end-position)))))))


(defun f90-ts-toc--buffer-confine ()
  "Return (BEG . END) of the toc buffer lines inside the narrowed source region.
These are the lines of the entries inside the narrowed region of the source
buffer, the other lines are dimmed.  Return nil if the source buffer is not
narrowed, see `f90-ts-toc--buffer-restriction', or if the narrowed region
contains no entry.  Must be called with the toc buffer as current buffer.
Also see `f90-ts-toc--buffer-confine-bounds', `f90-ts-toc--buffer-apply-confine'
and `f90-ts-toc--buffer-walk'."
  (when-let* ((restriction f90-ts-toc--buffer-restriction))
    (let ((tick  (buffer-chars-modified-tick))
          (cache f90-ts-toc--buffer-confine-cache))
      (if (and cache
               (eql (f90-ts-toc-confine-cache-tick cache) tick)
               (equal (f90-ts-toc-confine-cache-restriction cache) restriction))
          (f90-ts-toc-confine-cache-bounds cache)
        (let ((bounds (f90-ts-toc--buffer-confine-bounds restriction)))
          (setq f90-ts-toc--buffer-confine-cache
                (make-f90-ts-toc-confine-cache
                 :tick tick :restriction restriction :bounds bounds))
          bounds)))))


(defun f90-ts-toc--buffer-clamp (pos)
  "Return POS moved into `f90-ts-toc--buffer-confine', if there is one."
  (if-let* ((confine (f90-ts-toc--buffer-confine)))
      (max (car confine)
           (min pos (cdr confine)))
    pos))


(defun f90-ts-toc--buffer-update-dimming ()
  "Dim the lines of the current toc buffer outside `f90-ts-toc--buffer-confine'.
The header is not dimmed.  Remove all dimming if there is no confinement."
  (remove-overlays (point-min) (point-max) 'f90-ts-toc-dim t)
  (when-let* ((confine (f90-ts-toc--buffer-confine)))
    (cl-loop
     for (beg . end) in (list (cons (f90-ts-toc--buffer-body-start)
                                    (car confine))
                              (cons (cdr confine)
                                    (point-max)))
     when (< beg end)
     do (let ((ov (make-overlay beg end)))
          (overlay-put ov 'face 'f90-ts-toc-dimmed-face)
          (overlay-put ov 'f90-ts-toc-dim t)))))


(defun f90-ts-toc--buffer-apply-confine ()
  "Dim the lines outside of the narrowed source region and keep point inside.
Must be called with the toc buffer as current buffer.  If the source buffer is
narrowed, the lines of the entries inside the narrowed region (for example a
structure with its declarations and procedures) are the confined ones, see
`f90-ts-toc--buffer-confine'.  All lines stay visible, but the other lines are
dimmed, and point is moved onto a confined line if it is not on one.  Moving
point out of the confined lines afterwards is walking, see
`f90-ts-toc--buffer-walk'.  Nothing is confined if the source buffer is not
narrowed, or if the narrowed region contains no entry."
  (let* ((restriction (f90-ts-toc--source-restriction f90-ts-toc--buffer-source))
         (win (get-buffer-window (current-buffer) 'visible)))
    (setq f90-ts-toc--buffer-restriction restriction)
    (f90-ts-toc--buffer-update-dimming)
    (when (f90-ts-toc--buffer-confine)
      (goto-char (f90-ts-toc--buffer-clamp (point)))
      (when win
        (set-window-point win (f90-ts-toc--buffer-clamp (window-point win)))))))


(defun f90-ts-toc--buffer-clear ()
  "Empty the toc buffer, which must be current, after its source was killed."
  (cl-assert (eq (current-buffer)
                 (get-buffer f90-ts-toc--buffer-name))
             t "current buffer must be the f90-ts toc buffer")
  (let ((inhibit-read-only t))
    (f90-ts-toc--buffer-reset-position-marks)
    (remove-overlays (point-min) (point-max) 'f90-ts-toc-jump-history t)
    (erase-buffer))
  (setq f90-ts-toc--buffer-source             nil
        f90-ts-toc--buffer-lang               nil
        f90-ts-toc--buffer-source-tick        nil
        f90-ts-toc--buffer-project-key        nil
        f90-ts-toc--buffer-project-function   nil
        f90-ts-toc--buffer-nodes              nil
        f90-ts-toc--buffer-rendered-name      nil
        f90-ts-toc--buffer-restriction        nil
        f90-ts-toc--buffer-confine-cache      nil
        f90-ts-toc--buffer-last-sync-pos      nil)
  (run-hooks 'f90-ts-toc--clear-hook)
  (f90-ts-toc--buffer-update-dimming))


;;;-----------------------------------------------------------------------------
;; Panel resizing

(defvar-local f90-ts-toc--buffer-ratio nil
  "The value of `f90-ts-toc-text-scale-ratio' applied to this buffer.")


(defvar-local f90-ts-toc--buffer-ratio-cookie nil
  "Cookie of the face remapping which implements the text size ratio.
It is the value returned by `face-remap-add-relative' and is needed to remove
exactly this remapping with `face-remap-remove-relative', because relative
remappings accumulate (heights multiply).
Value nil maps to ratio 1.")


(defun f90-ts-toc--buffer-apply-text-ratio ()
  "Apply `f90-ts-toc-text-scale-ratio' to the toc buffer.
The toc buffer is expected to be the current buffer."
  (when f90-ts-toc--buffer-ratio-cookie
    (face-remap-remove-relative f90-ts-toc--buffer-ratio-cookie)
    (setq f90-ts-toc--buffer-ratio-cookie nil))
  (setq f90-ts-toc--buffer-ratio f90-ts-toc-text-scale-ratio)
  (unless (= f90-ts-toc-text-scale-ratio 1)
    (setq f90-ts-toc--buffer-ratio-cookie
          (face-remap-add-relative 'default :height f90-ts-toc-text-scale-ratio))))


(defun f90-ts-toc--buffer-refresh-text-ratio ()
  "Apply a changed `f90-ts-toc-text-scale-ratio' to a live toc buffer."
  (when-let* ((buf (get-buffer f90-ts-toc--buffer-name)))
    (with-current-buffer buf
      (f90-ts-toc--buffer-apply-text-ratio))
    (f90-ts-toc--rerender-if-width-stale buf)))


(defun f90-ts-toc--buffer-text-width (win)
  "Return the number of columns available for lines in window WIN.
Columns are those of the text scaled by the ratio.  If WIN is nil, use
`f90-ts-toc-buffer-width' corrected by the ratio."
  (max 1
       (floor
        ;; add a minor epsilon to use width as best as possible (necessary?)
        (+ 1e-3
           (if win
               (/ (float (window-body-width win t))
                  (* (frame-char-width (window-frame win))
                     (buffer-local-value 'f90-ts-toc--buffer-ratio
                                         (window-buffer win))))
             (/ (float f90-ts-toc-buffer-width)
                (or f90-ts-toc--buffer-ratio 1)))))))


(defun f90-ts-toc--width-stale-p (toc-buf win)
  "Return non-nil if TOC-BUF must be rendered again to fit window WIN.
That is the case if the window width has changed since the last render,
because the filter line is as wide as the window and, if names are shortened,
the names depend on it."
  (not (eql (window-body-width win)
            (buffer-local-value 'f90-ts-toc--buffer-rendered-width toc-buf))))


;;;-----------------------------------------------------------------------------
;; Source buffer and window helpers

(defun f90-ts-toc--buffer-marker-at-point ()
  "Return the marker stored on the current line, or nil."
  (get-text-property (line-beginning-position) 'f90-ts-toc-marker))


(defun f90-ts-toc--buffer-entry-marker ()
  "Return the marker of the entry on the current line, or nil if there is none.
Signal a `user-error' if the source buffer was killed."
  (when-let* ((marker (f90-ts-toc--buffer-marker-at-point)))
    (unless (and (buffer-live-p (marker-buffer marker))
                 (buffer-live-p f90-ts-toc--buffer-source))
      (user-error "Source buffer no longer live"))
    marker))


(defun f90-ts-toc--buffer-source-window (buffer)
  "Return a window displaying the source BUFFER.
If BUFFER is shown in several windows, take the one selected most recently.
If BUFFER is not visible, display it in some window other than the toc panel."
  (or (car (sort (get-buffer-window-list buffer nil 'visible)
                 (lambda (w1 w2)
                   (> (window-use-time w1) (window-use-time w2)))))
      (display-buffer buffer
                      '((display-buffer-reuse-window
                         display-buffer-use-some-window
                         display-buffer-pop-up-window)
                        (inhibit-same-window . t)))))


;;;-----------------------------------------------------------------------------
;; toc buffer: sync of point


(defun f90-ts-toc--buffer-associated-line (pos)
  "Return the start of the toc buffer line associated with source position POS.
Must be called with the toc buffer as current buffer.  Return nil if the toc
buffer has no entries.

For non-variable entries the associated entry is the closest one whose
marker position is on or before the line of POS.  Entries of the kinds in
non-struct kinds, see `f90-ts-toc--non-struct-kind-p', only count if they are
on the same source line as POS.  Among those, the entry is selected if POS
is >= the marker position, except for the first one on the line which also
captures positions before it on that line.  If no such entry is on the line,
because it continues a statement, for example after `&', the line belongs to
the entries of the statement whose span covers it: the last one before POS,
or the first one if all names come later.
A structure starts where its trimmed span starts, so a position in front of
its name, for example on a decorator, is associated with its entry.  If the
structure has an expanded span, which includes the doc comments before it, see
`f90-ts-toc-include-doc-comments', a position there is associated with this
entry as well.  See `f90-ts-toc--associated-entry'.  Dimmed lines, see
`f90-ts-toc-filter-dim-hide', are left out: they are associated with nothing."
  (f90-ts-toc--associated-entry
   (cl-loop
    for (bol . props) in (f90-ts-toc--lines (f90-ts-toc--buffer-body-start))
    for marker = (plist-get props 'f90-ts-toc-marker)
    ;; a dimmed line is as good as removed: point never goes there
    when (and marker
              (not (plist-get props 'f90-ts-toc-nomatch)))
    collect (f90-ts-toc--association-item
             bol marker
             (f90-ts-toc--structure-beg
              (plist-get props 'f90-ts-toc-kind)
              (plist-get props 'f90-ts-toc-trimmed)
              (plist-get props 'f90-ts-toc-expanded))
             (plist-get props 'f90-ts-toc-kind)
             (plist-get props 'f90-ts-toc-span)))
   pos))


(defun f90-ts-toc--buffer-source-point ()
  "Return point in the source buffer of the toc buffer.
If the source buffer is shown in a window, this is the point of that window."
  (let ((win (get-buffer-window f90-ts-toc--buffer-source 'visible)))
    (if win
        (window-point win)
      (with-current-buffer f90-ts-toc--buffer-source
        (point)))))


(defun f90-ts-toc--buffer-position-line (pos)
  "Return the start of the first toc buffer line with an entry after POS.
POS is a position in the source buffer.  If there is no such line, return the
end of the buffer.  Dimmed lines, see `f90-ts-toc-filter-dim-hide', do not
count.  Must be called with the toc buffer as current buffer."
  (or (car (cl-find-if
            (lambda (line)
              (when-let* ((marker (f90-ts-toc--line-get line 'f90-ts-toc-marker))
                          ((not (f90-ts-toc--line-get line 'f90-ts-toc-nomatch))))
                (> (marker-position marker) pos)))
            (f90-ts-toc--lines (f90-ts-toc--buffer-body-start))))
      (point-max)))


(defun f90-ts-toc--buffer-between-mark-p ()
  "Return non-nil if the in between position mark is shown in the toc buffer.
That is the mark of `f90-ts-toc-position-between-face', which is used if the
filter hides the entry of the position."
  (and (overlayp f90-ts-toc--buffer-between-overlay)
       (overlay-buffer f90-ts-toc--buffer-between-overlay)
       t))


(defun f90-ts-toc--buffer-hl-range ()
  "Return the range for `hl-line-range-function' in the toc buffer.
That is the line at point, except for the line at which point was left by the
last sync if the in between mark is shown: that entry is not the location in
the source buffer, the underline below the marked line is."
  (unless (eql f90-ts-toc--buffer-hl-hidden-line (line-beginning-position))
    (cons (line-beginning-position) (line-beginning-position 2))))


(defun f90-ts-toc--buffer-make-position-overlay (beg end face)
  "Return a new position overlay from BEG to END in the toc buffer.
The overlay has the face FACE.  It is removed with the other position
overlays, see `f90-ts-toc--buffer-update-position-mark'."
  (let ((ov (make-overlay beg (max beg end))))
    (overlay-put ov 'f90-ts-toc-position t)
    (overlay-put ov 'face face)
    ov))


(defun f90-ts-toc--buffer-between-mark-line (pos)
  "Return the start of the line that gets the in between mark for POS, or nil.
POS is a source position whose entry the filter hides, see
`f90-ts-toc--buffer-hidden-position-p'.  The line is the one above where POS
would be, see `f90-ts-toc--buffer-position-line', and nil if there is no line
above it.  That is an entry line or, if the references of the entry are
expanded, their last line: the references belong to the entry and are shown
below it, so the mark has to be below them.  Reference lines have no
`f90-ts-toc-marker', but the property `f90-ts-toc-ref'.  Dimmed lines do not
count, see `f90-ts-toc-filter-dim-hide'.  Never a line of the
header is used if there is an entry line.  With no entry line above, the last
header line is used.  Must be called with the toc buffer as current buffer."
  (let ((bol   (f90-ts-toc--buffer-position-line pos))
        (start (f90-ts-toc--buffer-body-start)))
    (when (> bol (point-min))
      (or (car (cl-find-if
                (lambda (line)
                  (and (not (f90-ts-toc--line-get line 'f90-ts-toc-nomatch))
                       (or (f90-ts-toc--line-get line 'f90-ts-toc-marker)
                           (f90-ts-toc--line-get line 'f90-ts-toc-ref))))
                (f90-ts-toc--lines start bol)
                :from-end t))
          (save-excursion
            (goto-char start)
            (line-beginning-position 0))))))



(defun f90-ts-toc--buffer-update-position-mark (pos)
  "Mark the entry of source position POS in the toc buffer.
The marker is set by using overlays.
If the filter shows the entry of POS, its line is marked with the face
`f90-ts-toc-position-face'.  The range is the one of the highlight of the line
at point, see `f90-ts-toc--buffer-hl-range'.
If the filter hides the entry, see `f90-ts-toc--buffer-hidden-position-p', the
line above where POS would be is marked with the face
`f90-ts-toc-position-between-face' instead, from the first position of the
line (the indentation is included) to its end.  It is the line before the first
line with an entry after POS, see `f90-ts-toc--buffer-between-mark-line'.
Must be called with the toc buffer as current buffer."
  (f90-ts-toc--buffer-reset-position-marks)
  (if (f90-ts-toc--buffer-hidden-position-p pos)
      (when-let* ((line-pos (f90-ts-toc--buffer-between-mark-line pos)))
        (setq f90-ts-toc--buffer-between-overlay
              (f90-ts-toc--buffer-make-position-overlay
               line-pos
               (save-excursion
                 (goto-char line-pos)
                 (line-end-position))
               'f90-ts-toc-position-between-face)))
    (when-let* ((bol (f90-ts-toc--buffer-associated-line pos)))
      (save-excursion
        (goto-char bol)
        (setq f90-ts-toc--buffer-position-overlay
              (f90-ts-toc--buffer-make-position-overlay
               (point) (line-beginning-position 2)
               'f90-ts-toc-position-face))))))


(defun f90-ts-toc--buffer-sync-now (&optional pos mark-pos)
  "Move point in the toc buffer to the entry associated with POS.
POS is a position in the source buffer, default is point there.
The entry of MARK-POS (default POS) is marked, see
`f90-ts-toc--buffer-update-position-mark'.  If the filter hides it, the line
above where it would be is marked by the in between face, and the entry at
point is not highlighted, see `f90-ts-toc--buffer-hl-range'.
Do nothing if the toc buffer is not visible."
  (when-let* ((toc-buf (get-buffer f90-ts-toc--buffer-name))
              (toc-win (get-buffer-window toc-buf 'visible))
              (src     (buffer-local-value 'f90-ts-toc--buffer-source toc-buf))
              ((buffer-live-p src)))
    (let ((pos (or pos (with-current-buffer src (point)))))
      (with-current-buffer toc-buf
        (f90-ts-toc--buffer-update-position-mark (or mark-pos pos))
        (when-let* ((line-pos (f90-ts-toc--buffer-associated-line pos)))
          (setq line-pos (f90-ts-toc--buffer-clamp line-pos))
          (goto-char line-pos)
          (set-window-point toc-win line-pos)
          ;; only scroll if necessary, do not recenter on every sync
          (unless (pos-visible-in-window-p line-pos toc-win)
            (with-selected-window toc-win
              (recenter))))
        (setq f90-ts-toc--buffer-hl-hidden-line
              (and (f90-ts-toc--buffer-between-mark-p)
                   (line-beginning-position)))
        (hl-line-highlight)))))


(defun f90-ts-toc--buffer-nodes-current-p ()
  "Return non-nil if `f90-ts-toc--buffer-nodes' are up to date.
That is the case if the source buffer has not been changed since they were
built."
  (and f90-ts-toc--buffer-nodes
       (buffer-live-p f90-ts-toc--buffer-source)
       (eql (buffer-chars-modified-tick f90-ts-toc--buffer-source)
            f90-ts-toc--buffer-source-tick)))


(defun f90-ts-toc--buffer-rerender (&optional cached)
  "Render the toc buffer again.
For example, this is invoked after a display option has changed.
Must be called with the toc buffer as current buffer.  Keep the entry
at point if it still exists, and keep point on a reference line by its
anchor, see `f90-ts-toc--buffer-ref-anchor'.
If CACHED is non-nil and the source buffer is unchanged, the nodes of the last
render are used instead of building them again, see
`f90-ts-toc--buffer-nodes-current-p'.  That is fast enough to be done for every
key typed into the filter."
  (when (buffer-live-p f90-ts-toc--buffer-source)
    (let* ((marker (f90-ts-toc--buffer-marker-at-point))
           (pos    (and marker (marker-position marker)))
           (ref-p  (get-text-property (line-beginning-position)
                                      'f90-ts-toc-ref)))
      (if (and cached
               (f90-ts-toc--buffer-nodes-current-p))
          (progn
            (f90-ts-toc--buffer-render f90-ts-toc--buffer-nodes t)
            (f90-ts-toc--buffer-apply-confine))
        (let ((src f90-ts-toc--buffer-source))
          (f90-ts-toc--buffer-update-nodes
           src (f90-ts-toc--source-tree-nodes src)
           (buffer-chars-modified-tick src))))
      (if (and ref-p
               (get-text-property (line-beginning-position) 'f90-ts-toc-ref))
          ;; point was on a reference line before and the render put it back
          ;; onto one, see `f90-ts-toc--buffer-restore-view',
          ;; note that a reference line has no marker, so there is no position
          ;; of the panel the point could be synced to, and syncing to the point
          ;; of the source buffer would drag point off the reference line
          (progn
            (f90-ts-toc--buffer-update-position-mark
             (f90-ts-toc--buffer-source-point))
            (setq f90-ts-toc--buffer-hl-hidden-line
                  (and (f90-ts-toc--buffer-between-mark-p)
                       (line-beginning-position)))
            (hl-line-highlight))
        (f90-ts-toc--buffer-sync-now pos (f90-ts-toc--buffer-source-point))))))


(defun f90-ts-toc--rerender-if-width-stale (toc-buf)
  "Render TOC-BUF again if its window was resized.
Shortened names and the filter line must fit the new width."
  (when-let* ((win (get-buffer-window toc-buf 'visible))
              ((f90-ts-toc--width-stale-p toc-buf win)))
    (with-current-buffer toc-buf
      (f90-ts-toc--buffer-rerender))))


(provide 'f90-ts-toc-render)

;;; f90-ts-toc-render.el ends here
