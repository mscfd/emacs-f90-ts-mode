;;; f90-ts-toc-indicators.el --- Register and diagnostic indicators of the f90-ts toc panel -*- lexical-binding: t; -*-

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

;; Indicators next to the entries.  These are jump registers and history
;; marks in the margin and flymake diagnostic marks in the fringe.
;;
;; Part of the f90-ts toc panel, see `f90-ts-toc.el'.

;;; Code:

(require 'cl-lib)
(require 'flymake)

(require 'f90-ts-toc-render)


;;;-----------------------------------------------------------------------------
;;; Indicator state


(defvar f90-ts-toc--jump-register-next 0
  "Index into `f90-ts-toc-jump-register-chars' for the next jump.
Advanced modulo the number of chars, in round-robin order, see
`f90-ts-toc--buffer-record-jump'.  Like the registers it is global.")


(defvar-local f90-ts-toc--buffer-drawn-registers nil
  "The registers drawn in the margin of the toc buffer, or nil.
This is the value of `f90-ts-toc--jump-registers' at the last redraw, see
`f90-ts-toc--buffer-update-jump-history-marks'.  Comparing it with the current
value tells whether the registers changed, see
`f90-ts-toc--refresh-register-marks'.")


(defvar-local f90-ts-toc--buffer-drawn-diagnostics nil
  "The Flymake diagnostics of the source buffer at the last diagnostic redraw.
Comparing it with the current diagnostics tells whether the marks are stale, see
`f90-ts-toc--refresh-diagnostic-marks'.")


;;;-----------------------------------------------------------------------------
;;; Jump registers


(defun f90-ts-toc--jump-register-chars ()
  "Return the validated, de-duplicated list of jump-history register chars.
The value of `f90-ts-toc-jump-register-chars' as a list of characters, with the
ones not usable as register names dropped, see `f90-ts-toc--register-char-p',
and duplicates removed (keeping the first occurrence).  A string or a list is
accepted.  Return nil if the result is empty, then nothing can be recorded.
This does not depend on `f90-ts-toc-jump-registers', which decides whether
registers are recorded and drawn at all."
  (when (sequencep f90-ts-toc-jump-register-chars)
    (cl-remove-duplicates
     (cl-remove-if-not #'f90-ts-toc--register-char-p
                       (append f90-ts-toc-jump-register-chars nil))
     :from-end t)))


(defun f90-ts-toc--jump-chars-changed ()
  "Update the toc buffer, if there is one, after the register settings changed.
This is the `:set' function of `f90-ts-toc-jump-register-chars' and
`f90-ts-toc-jump-registers'."
  (when-let* ((toc (get-buffer f90-ts-toc--buffer-name)))
    (with-current-buffer toc
      (f90-ts-toc--buffer-apply-jump-margin)
      (f90-ts-toc--buffer-rerender t))))


(defun f90-ts-toc--entry-share-span (lines span)
  "Return the part of SPAN which belongs to the entry on the first of LINES.
For the kinds in non-struct kinds several entries share the span
of their statement, for example the variables of `integer :: a, b, c'.  Each
of them gets the part from its own start to the start of the next entry of the
statement shown below it.  The first one also gets what is before it, from the
start of the line of SPAN, so the indentation is not left to the parent, and
the last one what is after it, up to the end of the line.
So a register inside the statement shows up on one entry only.  Other entries,
and entries whose siblings are not in source order, get SPAN as it is.
LINES is a tail of the list returned by `f90-ts-toc--lines'; the toc buffer must
be current."
  (let* ((line   (car lines))
         (kind   (f90-ts-toc--line-get line 'f90-ts-toc-kind))
         (marker (f90-ts-toc--line-get line 'f90-ts-toc-marker)))
    ;; only entries of a kind which shares its statement with others, and
    ;; which know their position, are split, everything else keeps SPAN
    (if (not (and (f90-ts-toc--non-struct-kind-p kind)
                  (markerp marker)
                  (marker-position marker)))
        span
      (cl-flet ((sibling-pos
                  (props)
                  ;; source position of the entry with PROPS, if it belongs
                  ;; to the same statement as this entry: same kind, same
                  ;; span; otherwise nil, there is no sibling
                  (and props
                       (equal (plist-get props 'f90-ts-toc-kind) kind)
                       (equal (plist-get props 'f90-ts-toc-span) span)
                       (let ((m (plist-get props 'f90-ts-toc-marker)))
                         (and (markerp m) (marker-position m))))))
        (let* ((pos  (marker-position marker))
               ;; prev is the sibling on the line above, if there is any
               (prev (sibling-pos
                      (save-excursion
                        (goto-char (car line))
                        (and (zerop (forward-line -1))
                             (text-properties-at (point))))))
               ;; next is the sibling on the line below, if there is one
               (next (sibling-pos (cdr (cadr lines)))))
          ;; a sibling which is not in source order, or at the same position,
          ;; makes the split meaningless: give SPAN as it is
          (if (or (and prev (>= prev pos))
                  (and next (<= next pos)))
              span
            ;; start: the first entry of the statement (no PREV) also owns
            ;; everything before it on its line, the others start at their
            ;; own position;
            ;; end: the start of the next entry, or for the last one the
            ;; rest of the line including the newline
            (cons (if prev
                      pos
                    (f90-ts-toc--span-line-start marker span))
                  (or next
                      (f90-ts-toc--span-line-end marker span)))))))))


(defun f90-ts-toc--own-ranges (lines)
  "Return the own ranges of the first line of LINES, or nil.
LINES is a tail of the list returned by `f90-ts-toc--lines'.  The own ranges
are the span of the entry on the first line without the spans of the entries
below it, that is the lines which follow with a larger depth, see
`f90-ts-toc--span-minus'.  Return nil for a line without a span, for example
a reference line or a separator.  The lines shown are what counts: an entry
the filter or the display options hide does not take its span away from the
entry above it.  Entries which share the span of one statement, like variables,
split it, see `f90-ts-toc--entry-share-span'."
  (let* ((line  (car lines))
         (span  (f90-ts-toc--line-get line 'f90-ts-toc-span))
         (depth (f90-ts-toc--line-get line 'f90-ts-toc-depth)))
    (when (and span depth)
      (let ((subs nil)
            (span (f90-ts-toc--entry-share-span lines span)))
        (cl-loop
         for tail on (cdr lines)
         for next = (car tail)
         for d = (f90-ts-toc--line-get next 'f90-ts-toc-depth)
         while (or (null d) (> d depth))
         do (when-let* ((sub (f90-ts-toc--line-get
                              next 'f90-ts-toc-span)))
              ;; a non-struct entry takes its share of the statement away
              ;; from the parent, not only the statement itself
              (push (f90-ts-toc--entry-share-span tail sub) subs)))
        (f90-ts-toc--span-minus span subs)))))


(defun f90-ts-toc--buffer-line-ranges ()
  "Return the own ranges of the toc buffer line at point, or nil.
See `f90-ts-toc--own-ranges'.  Must be called with the toc buffer as current
buffer."
  (let ((bol (line-beginning-position)))
    (f90-ts-toc--own-ranges (cl-member bol (f90-ts-toc--lines)
                                       :key #'car :test #'eql))))


(defun f90-ts-toc--register-marker (value)
  "Return the marker of the register VALUE, or nil if it has none.
That is VALUE itself for a register of `point-to-register', and the marker of
the pair (CONFIGURATION MARKER) which window and frame configurations store.
Other values, such as text or numbers, are no positions."
  (cond ((markerp value) value)
        ((and (consp value)
              (consp (cdr value))
              (markerp (cadr value)))
         (cadr value))))


(defun f90-ts-toc--register-entry-lessp (a b)
  "Return non-nil if the register entry A sorts before B.
The entries are (CHAR POS CLASS), see `f90-ts-toc--jump-registers'.  Sort by
class, then position, then char."
  (or (< (nth 2 a) (nth 2 b))
      (and (= (nth 2 a) (nth 2 b))
           (or (< (nth 1 a) (nth 1 b))
               (and (= (nth 1 a) (nth 1 b))
                    (< (car a) (car b)))))))


(defun f90-ts-toc--jump-registers (buffer)
  "Return the registers with a position in BUFFER, the best one first.
The elements are (CHAR POS CLASS).  Only registers with a marker are taken,
see `f90-ts-toc--register-marker', the others are not positions.  CLASS is 0
for a char of `f90-ts-toc-jump-register-chars' and 1 for any other register.
Without chars all registers have the class 1.
The list is sorted by class, then position, then char, so the first element in
a range is the one to show.  Return nil if `f90-ts-toc-jump-registers' is nil
or BUFFER is not live.  The registers are global, so this is the same whichever
buffer is current."
  (when (and f90-ts-toc-jump-registers
             (buffer-live-p buffer))
    (let ((chars (f90-ts-toc--jump-register-chars)))
      (sort (cl-loop
             for (char . val) in register-alist
             for marker = (f90-ts-toc--register-marker val)
             when (and (characterp char)
                       marker
                       (eq (marker-buffer marker) buffer))
             collect (list char (marker-position marker)
                           (if (memq char chars) 0 1)))
            #'f90-ts-toc--register-entry-lessp))))


(defun f90-ts-toc--register-in-ranges (registers ranges)
  "Return the first of REGISTERS with its position in RANGES, or nil.
REGISTERS is sorted as returned by `f90-ts-toc--jump-registers'."
  (cl-find-if (lambda (reg)
                (f90-ts-toc--ranges-contain-p ranges (nth 1 reg)))
              registers))


(defun f90-ts-toc--refresh-register-marks (&optional toc)
  "Redraw the register chars in toc buffer TOC if the registers changed.
TOC defaults to the toc buffer.  Registers are global and can be set at any
time, for example with `point-to-register', so this is called from the timer
and after a jump.  Nothing is done if the registers are as drawn already."
  (when-let* ((toc (or toc (get-buffer f90-ts-toc--buffer-name)))
              ((buffer-live-p toc)))
    (with-current-buffer toc
      (unless (equal (f90-ts-toc--jump-registers f90-ts-toc--buffer-source)
                     f90-ts-toc--buffer-drawn-registers)
        (f90-ts-toc--buffer-update-jump-history-marks)))))


(defun f90-ts-toc--buffer-record-jump (marker ranges)
  "Save the position of MARKER in the next register of the jump history.
MARKER is a marker into the source buffer pointing at the jumped-to entry and
RANGES the own ranges of that entry, see `f90-ts-toc--own-ranges'.
The current buffer must be the source buffer with point at the jumped-to
position, so `point-to-register' captures the right location for jumping back
with `jump-to-register'.  The history is the set of registers of
`f90-ts-toc-jump-register-chars': the next char is used in round-robin order,
and the register is overwritten.  If RANGES already contain a register, for
example of the entry itself or one set by hand, nothing happens: no new
register is consumed, since the entry already shows its char, see
`f90-ts-toc--buffer-update-jump-history-marks'.  Do nothing when the feature
does not record, see `f90-ts-toc-jump-registers', or there are no chars."
  (when-let* (((memq f90-ts-toc-jump-registers
                    '(jump jump-and-preview)))
              (chars  (f90-ts-toc--jump-register-chars))
              (mbuf   (marker-buffer marker))
              (ranges (or ranges
                          (list (cons (marker-position marker)
                                      (1+ (marker-position marker))))))
              ((not (f90-ts-toc--register-in-ranges
                     (f90-ts-toc--jump-registers mbuf) ranges)))
              (idx    (mod f90-ts-toc--jump-register-next (length chars)))
              (char   (nth idx chars)))
    (point-to-register char)
    (setq f90-ts-toc--jump-register-next (mod (1+ idx) (length chars)))
    (f90-ts-toc--refresh-register-marks)))


;;;-----------------------------------------------------------------------------
;;; Margin and fringe indicators


(defun f90-ts-toc--buffer-apply-jump-margin ()
  "Set the right margin of the toc buffer to fit the register chars.
When `f90-ts-toc-jump-registers' is non-nil, reserve one column in the
right margin for the chars drawn by
`f90-ts-toc--buffer-update-jump-history-marks'; otherwise use no margin.  The
left margin is always cleared: a leftover left margin (for example left over
from an earlier version that used the left margin) would shift the entry text
right and strand the chars on the left, so it must be reset to zero here
rather than echoed back.  Since `window-body-width' excludes the margin,
reserving the right column also shortens the available text width of every
line by one while registers are shown.  Windows already showing the buffer are
updated with `set-window-margins' so the change is visible at once.  Must be
called with the toc buffer as current buffer."
  (let ((want (if f90-ts-toc-jump-registers 1 0)))
    (unless (and (eql left-margin-width 0)
                 (eql right-margin-width want))
      (setq-local left-margin-width  0
                  right-margin-width want)
      (cl-loop
       for win in (get-buffer-window-list (current-buffer) nil t)
       do (set-window-margins win 0 want)))))


(defun f90-ts-toc--buffer-make-jump-mark (bol char)
  "Return a new overlay at BOL showing the register CHAR in the right margin.
The overlay is removed with the other jump-history marks, see
`f90-ts-toc--buffer-update-jump-history-marks'.  Must be called with the toc
buffer as current buffer."
  (let ((ov (make-overlay bol bol)))
    (overlay-put ov 'f90-ts-toc-jump-history t)
    (overlay-put ov 'before-string
                 (propertize
                  " "
                  'display
                  `((margin right-margin)
                    ,(propertize (string char)
                                 'face 'f90-ts-toc-jump-register-face))))
    ov))


(defun f90-ts-toc--diagnostic-severity (diagnostic)
  "Return the numeric severity of the Flymake DIAGNOSTIC.
Higher is worse: 3 or more is an error, 2 a warning and 1 a note, see
`warning-numeric-level'.  The type is not compared with `:error' directly,
since backends define their own types, for example Eglot's `eglot-error',
which only inherit the severity from a `flymake-category'."
  (let ((type (flymake-diagnostic-type diagnostic)))
    (if (fboundp 'flymake--severity)
        (flymake--severity type)
      (pcase type
        (:error   (warning-numeric-level :error))
        (:warning (warning-numeric-level :warning))
        (_        (warning-numeric-level :debug))))))


(defun f90-ts-toc--diagnostic-level (source beg end)
  "Return the highest Flymake diagnostic severity in SOURCE between BEG and END.
The result is `error', `warning', or nil.  A diagnostic counts if it has at
least one char in the span; the overlays of Flymake follow edits, so this is
right even if the diagnostics were reported before the last edit."
  (when (and f90-ts-toc-show-diagnostics
             (buffer-live-p source)
             (integer-or-marker-p beg)
             (integer-or-marker-p end)
             (< beg end))
    (with-current-buffer source
      (when (bound-and-true-p flymake-mode)
        (when-let* ((diagnostics (flymake-diagnostics beg end))
                    (severity (apply #'max
                                     (mapcar #'f90-ts-toc--diagnostic-severity
                                             diagnostics))))
          (cond
           ((>= severity (warning-numeric-level :error))   'error)
           ((>= severity (warning-numeric-level :warning)) 'warning)))))))


(defun f90-ts-toc--diagnostics-snapshot (source)
  "Return the Flymake diagnostics of SOURCE, or nil if they are not shown.
Used to find out whether the dots in the margin are stale, see
`f90-ts-toc--refresh-diagnostic-marks'."
  (and f90-ts-toc-show-diagnostics
       (buffer-live-p source)
       (with-current-buffer source
         (and (bound-and-true-p flymake-mode)
              (flymake-diagnostics)))))


(defun f90-ts-toc--diagnostic-range (kind marker span)
  "Return the source range (BEG . END) to look for diagnostics of an entry.
That is SPAN, except if KIND is in non-struct kinds.  For non-struct kinds
several entries can share the span of their statement, so a diagnostic of
one of them would mark all (for example several variables in a declaration
statement).  For them it is the identifier at MARKER, if there is one."
  (or (and (f90-ts-toc--non-struct-kind-p kind)
           (not (f90-ts-toc--group-kind-p kind))
           (f90-ts-toc--identifier-range marker))
      span))


(defun f90-ts-toc--diagnostics-changed ()
  "Redraw the diagnostic mark(s) of the toc buffer, if there is one.
This is the `:set' function of `f90-ts-toc-show-diagnostics'."
  (when-let* ((toc (get-buffer f90-ts-toc--buffer-name)))
    (with-current-buffer toc
      (f90-ts-toc--buffer-update-diagnostic-marks))))


(defun f90-ts-toc--diagnostic-fringe-spec (level)
  "Return the display spec for the left fringe mark of LEVEL.
LEVEL is `error' or `warning'.  The bitmap and its face are the ones of Flymake,
see `flymake-error-bitmap' and `flymake-warning-bitmap': the value is either a
bitmap or a list (BITMAP FACE).  Without a face the faces
`f90-ts-toc-diagnostic-error-face' and `f90-ts-toc-diagnostic-warning-face' are
used, and without a bitmap `exclamation-mark'."
  (let* ((error-p (eq level 'error))
         (value   (if error-p
                      (bound-and-true-p flymake-error-bitmap)
                    (bound-and-true-p flymake-warning-bitmap)))
         (bitmap  (or (if (consp value) (car value) value)
                      'exclamation-mark))
         (face    (or (and (consp value) (cadr value))
                      (if error-p
                          'f90-ts-toc-diagnostic-error-face
                        'f90-ts-toc-diagnostic-warning-face))))
    `(left-fringe ,bitmap ,face)))


(defun f90-ts-toc--buffer-make-diagnostic-mark (bol level)
  "Return a new overlay at BOL showing a mark for LEVEL in the left fringe.
LEVEL is `error' or `warning', see `f90-ts-toc--diagnostic-level'.  The overlay
is removed with the other diagnostic marks, see
`f90-ts-toc--buffer-update-diagnostic-marks'.  Must be called with the toc
buffer as current buffer."
  (let ((ov (make-overlay bol bol)))
    (overlay-put ov 'f90-ts-toc-diagnostic t)
    (overlay-put ov 'before-string
                 (propertize "!" 'display
                             (f90-ts-toc--diagnostic-fringe-spec level)))
    ov))


(defun f90-ts-toc--buffer-update-diagnostic-marks ()
  "Draw diagnostic mark(s) for TOC entries in the left fringe.
An error bitmap of Flymake indicates at least one error in the span of the
entry, a warning bitmap warnings but no errors.  Entries which share the span of
a statement, like variables, use their identifier instead, see
`f90-ts-toc--diagnostic-range'.  Existing diagnostic marks are
removed first.  Must be called with the TOC buffer current."
  (remove-overlays (point-min) (point-max) 'f90-ts-toc-diagnostic t)
  (setq f90-ts-toc--buffer-drawn-diagnostics
        (f90-ts-toc--diagnostics-snapshot f90-ts-toc--buffer-source))
  (when f90-ts-toc--buffer-drawn-diagnostics
    (cl-loop
     for line in (f90-ts-toc--lines (f90-ts-toc--buffer-body-start))
     for marker = (f90-ts-toc--line-get line 'f90-ts-toc-marker)
     for span   = (and marker
                       (f90-ts-toc--diagnostic-range
                        (f90-ts-toc--line-get line 'f90-ts-toc-kind)
                        marker
                        (f90-ts-toc--line-get line 'f90-ts-toc-span)))
     for level  = (and span
                       (f90-ts-toc--diagnostic-level
                        f90-ts-toc--buffer-source (car span) (cdr span)))
     when level
     do (f90-ts-toc--buffer-make-diagnostic-mark (car line) level))))


(defun f90-ts-toc--refresh-diagnostic-marks (&optional toc)
  "Redraw the diagnostic mark(s) in toc buffer TOC if the diagnostics changed.
TOC defaults to the toc buffer.  Flymake offers no hook for new diagnostics, so
this is called from the timer, like `f90-ts-toc--refresh-register-marks'.
Nothing is done if the diagnostics are as drawn already."
  (when-let* ((toc (or toc (get-buffer f90-ts-toc--buffer-name)))
              ((buffer-live-p toc)))
    (with-current-buffer toc
      (let ((now  (f90-ts-toc--diagnostics-snapshot f90-ts-toc--buffer-source))
            (then f90-ts-toc--buffer-drawn-diagnostics))
        (unless (and (= (length now) (length then))
                     (cl-subsetp now then :test #'eq))
          (f90-ts-toc--buffer-update-diagnostic-marks))))))


(defun f90-ts-toc--buffer-update-jump-history-marks ()
  "Draw the register chars in the right margin of the toc buffer.
The registers are the global ones, see `f90-ts-toc--jump-registers'; the toc
buffer keeps no history of its own.  Each toc line with a span shows the char
of a register in its own span, which is the span without the spans of the
lines below it, see `f90-ts-toc--own-ranges'.  A register of
`f90-ts-toc-jump-register-chars' wins over any other register.  Otherwise the
line shows the first one in the source buffer, and for the same position the
smallest char in ascii order, see `f90-ts-toc--jump-registers'.
The chars have the face `f90-ts-toc-jump-register-face'.  Existing marks are
removed first.  Nothing is drawn while `f90-ts-toc-jump-registers' is nil.
Must be called with the toc buffer as current buffer."
  (remove-overlays (point-min) (point-max) 'f90-ts-toc-jump-history t)
  (let ((registers (f90-ts-toc--jump-registers f90-ts-toc--buffer-source)))
    (setq f90-ts-toc--buffer-drawn-registers registers)
    (when registers
      (cl-loop
       for tail on (f90-ts-toc--lines)
       for ranges = (f90-ts-toc--own-ranges tail)
       for reg    = (and ranges
                         (f90-ts-toc--register-in-ranges registers ranges))
       when reg
       do (f90-ts-toc--buffer-make-jump-mark (caar tail) (car reg))))))


;;;-----------------------------------------------------------------------------
;;; toc buffer: rendering hooks


(defun f90-ts-toc--buffer-update-indicators ()
  "Draw the indicators of the toc buffer after it was rendered.
Those are the jump margin, the jump history marks and the diagnostic marks.
This is a function of `f90-ts-toc--render-end-hook'."
  (f90-ts-toc--buffer-apply-jump-margin)
  (f90-ts-toc--buffer-update-jump-history-marks)
  (f90-ts-toc--buffer-update-diagnostic-marks))


(defun f90-ts-toc--buffer-clear-indicators ()
  "Forget the registers drawn in the toc buffer.
This is a function of `f90-ts-toc--clear-hook'."
  (setq f90-ts-toc--buffer-drawn-registers nil))


(add-hook 'f90-ts-toc--render-end-hook #'f90-ts-toc--buffer-update-indicators)
(add-hook 'f90-ts-toc--clear-hook #'f90-ts-toc--buffer-clear-indicators)

(provide 'f90-ts-toc-indicators)

;;; f90-ts-toc-indicators.el ends here
