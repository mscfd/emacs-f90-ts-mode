;;; f90-ts-toc-custom.el --- Options and faces of the f90-ts toc panel -*- lexical-binding: t; -*-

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

;; Group, faces and user options of the toc panel.  The options are split
;; into the subgroups `f90-ts-toc-display', `f90-ts-toc-references',
;; `f90-ts-toc-registers' and `f90-ts-toc-faces', all
;; below `f90-ts-toc'.  The `:set' functions of some options call into
;; the indicator and reference code if that is loaded.
;;
;; Part of the f90-ts toc panel, see `f90-ts-toc.el'.

;;; Code:

(require 'cl-lib)

;; back references to files later in the load order, these are only used
;; at run time, after everything is loaded
(declare-function f90-ts-toc--project-description "f90-ts-toc-core")
(declare-function f90-ts-toc--diagnostics-changed "f90-ts-toc-indicators")
(declare-function f90-ts-toc--doc-comments-changed "f90-ts-toc-operations")
(declare-function f90-ts-toc--jump-chars-changed "f90-ts-toc-indicators")
(declare-function f90-ts-toc--refs-fetch "f90-ts-toc-references")


;;;###autoload
(defgroup f90-ts-toc nil
  "TOC buffer (table of content) options used by `f90-ts-toc'.
The toc does not depend on `f90-ts-mode'.  The languages it serves are provided
by backends, which are loaded on demand, see `f90-ts-toc-backend-features'."
  :prefix "f90-ts-"
  :group  'f90-ts)


(defgroup f90-ts-toc-display nil
  "Layout and appearance of the toc buffer."
  :prefix "f90-ts-toc-"
  :group  'f90-ts-toc)


(defgroup f90-ts-toc-references nil
  "References of toc entries, fetched via xref, and their projects."
  :prefix "f90-ts-toc-"
  :group  'f90-ts-toc)


(defgroup f90-ts-toc-registers nil
  "Jump history of the toc buffer in registers."
  :prefix "f90-ts-toc-"
  :group  'f90-ts-toc)


(defgroup f90-ts-toc-faces nil
  "Faces of the toc buffer."
  :prefix "f90-ts-toc-"
  :group  'f90-ts-toc)


;; Faces

(defface f90-ts-toc-procedure-face
  '((t :inherit font-lock-function-name-face))
  "Face for procedure-like entries in toc buffer."
  :group 'f90-ts-toc-faces)


(defface f90-ts-toc-type-face
  '((t :inherit font-lock-type-face))
  "Face for type entries in toc buffer."
  :group 'f90-ts-toc-faces)


(defface f90-ts-toc-module-face
  '((t :inherit font-lock-function-name-face))
  "Face for module-like entries in toc buffer."
  :group 'f90-ts-toc-faces)


(defface f90-ts-toc-variable-face
  '((t :inherit default))
  "Face for variable and other single statement entries in toc buffer."
  :group 'f90-ts-toc-faces)


(defface f90-ts-toc-separator-face
  '((t :inherit shadow))
  "Face for the separator in toc buffer."
  :group 'f90-ts-toc-faces)


(defface f90-ts-toc-header-face
  '((t :inherit font-lock-keyword-face))
  "Face for the name of the source buffer in the header of the toc buffer.
The line below it uses `f90-ts-toc-separator-face'."
  :group 'f90-ts-toc-faces)


(defface f90-ts-toc-dimmed-face
  '((t :inherit shadow))
  "Face for entries outside the narrowed region of the source buffer.
It is applied on top of the faces of the entries by overlays."
  :group 'f90-ts-toc-faces)


(defface f90-ts-toc-filter-dimmed-face
  '((t :inherit f90-ts-toc-dimmed-face))
  "Face for entries not matching the filter if they are shown dimmed.
See `f90-ts-toc-filter-dim-hide'.  It is applied on top of the faces of the
entries."
  :group 'f90-ts-toc-faces)


(defface f90-ts-toc-filter-face
  '((t :inherit warning))
  "Face for the filter string in the filter line of the toc buffer.
It is only used if there is a filter, so that an active filter is easy to see."
  :group 'f90-ts-toc-faces)


(defface f90-ts-toc-filter-invalid-face
  '((t :inherit error :underline (:style wave)))
  "Face for a filter string which is not a valid regexp."
  :group 'f90-ts-toc-faces)


(defface f90-ts-toc-match-face
  '((t :inherit match))
  "Face for the part of an entry name matching the filter in the toc buffer."
  :group 'f90-ts-toc-faces)


(defface f90-ts-toc-position-face
  '((t :inherit font-lock-warning-face))
  "Face for the entry of the position of the source buffer in the toc buffer.
It is applied by an overlay to the line of the entry which belongs to point in
the source buffer, if the filter shows that entry.  Otherwise the position is
marked by `f90-ts-toc-position-between-face'."
  :group 'f90-ts-toc-faces)


(defface f90-ts-toc-position-between-face
  `((t :underline (:color "red"
                   :style ,(if (>= emacs-major-version 30) 'double-line 'wave)
                   :position 0)))
  "Face for the position of the source buffer between two entries.
It is only used if the filter hides the entry of point in the source buffer,
and replaces `f90-ts-toc-position-face' in that case.  It is applied by an
overlay to the whole line of the entry above the position, so the underline
shows that point is between that line and the next one.  If the references of
that entry are expanded, the last of its reference lines is marked, as they are
shown below the entry.  If there is no entry above, the last line of the
header is marked.  The underline is a double line,
or a wave in Emacs before 30, which has no double line."
  :group 'f90-ts-toc-faces)


(defface f90-ts-toc-ref-face
  '((t :inherit font-lock-doc-face))
  "Base face for reference lines in the toc buffer.
Reference lines are shown below an expanded entry, see `f90-ts-toc-show-refs'.
The faces `f90-ts-toc-ref-internal-face' and `f90-ts-toc-ref-external-face'
inherit from it."
  :group 'f90-ts-toc-faces
  :group 'f90-ts-toc-references)


(defface f90-ts-toc-ref-internal-face
  '((t :inherit f90-ts-toc-ref-face))
  "Face for reference lines in the source buffer of the toc buffer."
  :group 'f90-ts-toc-faces
  :group 'f90-ts-toc-references)


(defface f90-ts-toc-ref-external-face
  '((t :inherit f90-ts-toc-ref-face :slant italic))
  "Face for reference lines in other files than the source of the toc buffer."
  :group 'f90-ts-toc-faces
  :group 'f90-ts-toc-references)


(defface f90-ts-toc-busy-face
  '((t :inherit warning))
  "Face for the star after the source buffer name in the header of the toc buffer.
The star is shown while expanded references are being refetched lazily, see
`f90-ts-toc--buffer-show-busy', signalling that the TOC is still busy."
  :group 'f90-ts-toc-faces
  :group 'f90-ts-toc-references)


(defface f90-ts-toc-indicator-face
  '((t :inherit shadow))
  "Face for the reference indicator appended to an entry in the toc buffer.
The indicator is the trailing expansion glyph with the cached reference count."
  :group 'f90-ts-toc-faces
  :group 'f90-ts-toc-references)


(defface f90-ts-toc-diagnostic-error-face
  '((t :inherit error :weight bold))
  "Face for error marks in the TOC left fringe.
Used if `flymake-error-bitmap' does not name a face."
  :group 'f90-ts-toc-faces)


(defface f90-ts-toc-diagnostic-warning-face
  '((t :inherit warning :weight bold))
  "Face for warning marks in the TOC left fringe.
Used if `flymake-warning-bitmap' does not name a face."
  :group 'f90-ts-toc-faces)


(defface f90-ts-toc-jump-register-face
  '((t :inherit font-lock-constant-face :weight bold))
  "Face for the register chars shown in the right margin of the toc buffer.
Each char marks an entry whose own span contains a register position, for
example one recently jumped to from the toc buffer, see
`f90-ts-toc-jump-register-chars' and `f90-ts-toc--buffer-record-jump'.
The chars are shown in the right margin since Emacs can only draw arbitrary
characters there, not in the strict fringe which takes bitmap symbols only.
When the feature is on, one column is reserved in the right margin, which
shortens the available text width of every line by one."
  :group 'f90-ts-toc-faces
  :group 'f90-ts-toc-registers)


;; Display


(defcustom f90-ts-toc-indent 1
  "Number of columns the toc buffer indents each level of the tree.
It applies to entries and to their reference lines.  The panel picks up a new
value the next time it is rendered, for example by refreshing it."
  :type  'natnum
  :group 'f90-ts-toc-display)


(defcustom f90-ts-toc-buffer-width 40
  "Width of toc buffer."
  :type 'integer
  :safe (lambda (x)
          (and (integerp x)
               (> x 0)))
  :group 'f90-ts-toc-display)


(defcustom f90-ts-toc-text-scale-ratio 1.0
  "Size of the toc text relative to the normal text size.
A value below 1 gives smaller text, so that more columns fit into the panel
of width `f90-ts-toc-buffer-width'.  The lines are rendered for as many columns
as fit.  Scaling the panel with the mouse wheel or `text-scale-adjust'
changes this value.  Such a change lasts for the session.  Customize this value
to save it across session."
  :type  'number
  :safe  (lambda (x)
           (and (numberp x)
                (> x 0)))
  :set   (lambda (sym val)
           (set-default sym val)
           (when (fboundp 'f90-ts-toc--buffer-refresh-text-ratio)
             (f90-ts-toc--buffer-refresh-text-ratio)))
  :group 'f90-ts-toc-display)


(defcustom f90-ts-toc-buffer-side 'left
  "Side of the frame where the toc buffer is displayed.
Toggle interactively with `f90-ts-toc-buffer-toggle-side', which also moves a
visible panel.  Changing this option only takes effect when the panel is
opened again."
  :type '(choice (const :tag "Left" left)
                 (const :tag "Right" right))
  :safe (lambda (x)
          (memq x '(left right)))
  :group 'f90-ts-toc-display)


(defconst f90-ts-toc--label-styles '(full short symbol)
  "Values of `f90-ts-toc-label-style' in the order of cycling.")


(defcustom f90-ts-toc-label-style 'short
  "How the kind of an entry is shown in the toc buffer.
With `full', the long label of the kind, for example \"subroutine: foo\".  With
`short', the short label of the kind, for example \"sub: foo\".  With `symbol',
a symbol character followed by one space, for example \"⚙ foo\".  This is the
narrowest style.  A kind without symbol is shown abbreviated, and a kind
without short label in full.
The short labels and symbols are provided by the language backend and are
customized there, for Fortran see `f90-ts-toc-fortran-labels'.
Cycle interactively with `f90-ts-toc-buffer-cycle-label-style'."
  :type '(choice (const :tag "Full labels" full)
                 (const :tag "Short labels" short)
                 (const :tag "Symbols" symbol))
  :safe (lambda (x)
          (memq x f90-ts-toc--label-styles))
  :group 'f90-ts-toc-display)


(defconst f90-ts-toc--shortening-modes '(truncate left right)
  "Values of `f90-ts-toc-name-shortening' in the order of cycling.")


(defcustom f90-ts-toc-name-shortening 'truncate
  "How names that do not fit into the toc buffer are shown.
With `truncate', the window truncates the line at its edge.  With `left' or
`right', the name is shortened from that side and the cut is marked with
`f90-ts-toc-ellipsis', so that the interesting end stays visible, for example
\"…me_which_does_not_fit\" (left) or \"very_long_name_which_…\" (right).
The full name is shown as tooltip.
Cycle interactively with `f90-ts-toc-buffer-cycle-shortening'."
  :type '(choice (const :tag "Truncate line at window edge" truncate)
                 (const :tag "Shorten name from the left" left)
                 (const :tag "Shorten name from the right" right))
  :safe (lambda (x)
          (memq x f90-ts-toc--shortening-modes))
  :group 'f90-ts-toc-display)


(defcustom f90-ts-toc-ellipsis "…"
  "String marking the cut of a shortened name in the toc buffer.
This should be a single character.  It is only used if
`f90-ts-toc-name-shortening' is `left' or `right'.  Choose a plain character
like `*' if your font lacks the Unicode ones."
  :type '(choice (const :tag "… horizontal ellipsis" "…")
                 (const :tag "⋯ midline horizontal ellipsis" "⋯")
                 (const :tag "‥ two dot leader" "‥")
                 (const :tag "· middle dot" "·")
                 (const :tag "* asterisk" "*")
                 (const :tag "+ plus" "+")
                 (const :tag "~ tilde" "~")
                 (const :tag "> greater than" ">")
                 (string :tag "Other (one character)"))
  :safe (lambda (x)
          (and (stringp x)
               (= (length x) 1)))
  :group 'f90-ts-toc-display)


;; Behavior


(defcustom f90-ts-toc-buffer-auto-sync t
  "If non-nil the point in the toc buffer follows point in the source buffer."
  :type 'boolean
  :safe  #'booleanp
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-buffer-idle-delay 0.5
  "Seconds of idle time before the toc buffer follows the selected window.
This covers switching to another source buffer, refreshing after edits and
syncing point.  A change takes effect when the panel is (re)opened."
  :type 'number
  :safe (lambda (x)
          (and (numberp x)
               (> x 0)))
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-fold-keep-time 300
  "Seconds to keep the fold state of an entry which has disappeared.
The tree of the toc buffer is rebuilt after every change of the source buffer,
and while code is rewritten an entry may be gone for a while, for example if
its declaration is incomplete.  Its fold state, expanded or collapsed, is kept
for this time at its position in the source buffer.  If an entry of the same
kind shows up there before the time is over, it gets the state back.  After
that the state is forgotten."
  :type 'natnum
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-include-doc-comments t
  "If non-nil, doc comments are part of the structure node when the tree is built.
The backend then gives a structure an expanded span, which adds the doc
comments before it to the trimmed span.  By default these are the comments
before it, which aims at documentation comments with a special comment prefix
recognised by documentation tools.  What is part of the structure itself, like
the decorators of a Python function, always belongs to the entry, whatever this
option says.
It applies to structures, but not to entries made from a single statement.
By default, if the previous sibling of the structure in the syntax tree is a
comment, it is a doc comment, even if separated from the structure by an empty
line.  Further comments before it only count if there is no empty line between
them.
Point in the expanded span outside of the structure is synced to its entry,
and narrowing the source buffer to the entry includes the span.  Marking with
the expanded span, see `f90-ts-toc-buffer-mark-node-expanded', uses the
trimmed span if there is no expanded span.
The option is read when the tree is built.  Setting it with Customize or
`setopt' builds the tree again; with `setq' the change shows up after the next
rebuild, for example `f90-ts-toc-buffer-refresh'."
  :type 'boolean
  :safe #'booleanp
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'f90-ts-toc--doc-comments-changed)
           (f90-ts-toc--doc-comments-changed)))
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-filter-dim-hide nil
  "If non-nil, entries not matching the filter are dimmed instead of hidden.
All entries stay in the panel, with the folds as they are.  An entry which the
filter would not show, see `f90-ts-toc--filter-shown-markers', is shown with
`f90-ts-toc-filter-dimmed-face', and point cannot be put on it with the
keyboard.  The undimmed lines are the same as the lines of the panel without
dimming: the matching entries and the ancestors which lead to them.  So point
can be moved onto them and their folds toggled, hiding or showing the matches
below, as without dimming.  A separator is only undimmed if its label
matches."
  :type 'boolean
  :safe #'booleanp
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-show-diagnostics t
  "Whether to show Flymake errors and warnings in the TOC left fringe.
An entry is marked if a diagnostic overlaps its source span, so a parent entry
is marked as well if there is a diagnostic in one of its children.  Errors take
precedence over warnings, notes are ignored.  The marks are the bitmaps of
Flymake, see `flymake-error-bitmap' and `flymake-warning-bitmap', drawn in the
left fringe, so they need a graphical display with a left fringe.  This works
with any Flymake backend, including Eglot's LSP integration and lsp-mode.
Flymake has no hook for new diagnostics, so the panel picks them up with the
idle timer, see `f90-ts-toc-buffer-idle-delay'.
Toggle interactively with `f90-ts-toc-buffer-toggle-diagnostics'."
  :type 'boolean
  :safe #'booleanp
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'f90-ts-toc--diagnostics-changed)
           (f90-ts-toc--diagnostics-changed)))
  :group 'f90-ts-toc)


;;;; References


(defcustom f90-ts-toc-show-refs nil
  "If non-nil, show a reference indicator on each entry of the toc buffer.
Pressing TAB or clicking the indicator expands the entry to list its
references, fetched via the xref backend of the source buffer.  This requires
a non-etags xref backend (for example eglot) to be active in the source buffer;
otherwise the indicators are not shown even if this option is on.
Toggle interactively with `f90-ts-toc-buffer-toggle-refs-show'."
  :type 'boolean
  :safe #'booleanp
  :group 'f90-ts-toc-references)


(defcustom f90-ts-toc-refs-function #'f90-ts-toc--refs-fetch
  "Function called to fetch the references of an entry marker.
It receives one argument, a marker pointing at the entry identifier in the
source buffer, and returns a list of `xref-item' objects, sorted by file and
line with the declaration and the skipped references dropped.  The default,
`f90-ts-toc--refs-fetch', uses the xref backend of the source buffer.
Bind this to a stub returning `xref-item' objects made with `xref-make'
to exercise the reference display without an LSP server."
  :type 'function
  :group 'f90-ts-toc-references)


(defcustom f90-ts-toc-project-function nil
  "How to identify the project of a source buffer.
Identifying projects is necessary to handle and update references in other
files of the same project.
Nil means that no projects are recognised and files do not interact with
each other.  The value `project' uses the built-in `project.el' API,
`projectile' uses function `projectile-project-root' when available.
Function is called with the source buffer as its sole argument and should
return a project identifier.
Project identifiers are compared with `equal'.  A function may return any
stable object; use `f90-ts-toc-project-description-function' to control how
that object is displayed in the TOC header."
  :type '(choice (const :tag "off" nil)
                 (const :tag "project" project)
                 (const :tag "Projectile" projectile)
                 (function :tag "Custom project resolver"))
  :group 'f90-ts-toc-references)


(defcustom f90-ts-toc-project-description-function
  #'f90-ts-toc--project-description
  "Function returning a readable description of a project identifier.
It receives the object returned by `f90-ts-toc-project-function' and should
return a string.  The default displays strings as-is."
  :type 'function
  :group 'f90-ts-toc-references)


(defcustom f90-ts-toc-refs-refresh-delay 2.0
  "Idle seconds between lazy refetches of successive stale reference lists.
Each refetch is one call to `f90-ts-toc-refs-function' (an xref query).
A small non-zero delay keeps Emacs responsive on large code bases by
interleaving refetches with redisplay and user input.  Set to 0 to
refetch as fast as possible.  The cycle starts after the panel becomes
idle following a switch to it or an edit in a buffer of the same project,
see `f90-ts-toc--refs-schedule-refresh-if-stale'."
  :type 'number
  :safe (lambda (x)
          (and (numberp x)
               (>= x 0)))
  :group 'f90-ts-toc-references)


(defcustom f90-ts-toc-ref-internal-prefix "\u2192"
  "Prefix of reference lines in the source buffer of the toc buffer.
It is followed by the name of the enclosing entry."
  :type  'string
  :group 'f90-ts-toc-references)


(defcustom f90-ts-toc-ref-external-prefix "\u21b3"
  "Prefix of reference lines in other files than the source of the toc buffer.
It is followed by the file name and line number."
  :type  'string
  :group 'f90-ts-toc-references)


;; Jump registers


(defun f90-ts-toc--register-char-p (char)
  "Return non-nil if CHAR can be used as a register of the toc jump history.
Registers are named by characters.  Programmatically any character works, but
the name is also typed at the prompt of `jump-to-register', which reads one key:
\\`C-g' and \\`ESC' quit there, and \\`C-h' shows the preview of the registers
instead of being taken as a name.  The name is also drawn in the one column
wide right margin of the toc buffer.  So CHAR must be a graphic character of
width one: no control character, no space or other separator, no private use
or unassigned code point, and no wide or combining character."
  (and (characterp char)
       (not (memq (get-char-code-property char 'general-category)
                  '(Cc Cf Cs Co Cn Zs Zl Zp)))
       (eql (char-width char) 1)))


(defun f90-ts-toc--validate-register-string (widget)
  "Validate the value of the string WIDGET as chars for the jump registers.
Return nil if all of its chars satisfy `f90-ts-toc--register-char-p'.
Otherwise set the error message of WIDGET and return it, as `:validate'
functions of widgets do."
  (let ((bad (cl-remove-if #'f90-ts-toc--register-char-p
                           (widget-value widget))))
    (when (> (length bad) 0)
      (widget-put widget :error
                  (format "Not usable as register names: %s (graphic chars of width one only, no space)"
                          (mapconcat (lambda (c) (format "%S" (string c)))
                                     (cl-remove-duplicates bad) " ")))
      widget)))


(defconst f90-ts-toc--jump-registers-modes '(nil show jump jump-and-preview)
  "Values of `f90-ts-toc-jump-registers' in the order of cycling.")


(defcustom f90-ts-toc-jump-registers 'jump
  "Whether the toc buffer shows registers and when it records them.
The chars of all registers with a position in the source buffer are drawn in
the right margin, those of `f90-ts-toc-jump-register-chars' first.  Recording
the jump history in these registers needs `f90-ts-toc-jump-register-chars',
without chars nothing is recorded, whatever the mode is.
The value is one of:
 nil               Nothing is recorded, nothing is drawn and no margin is
                   reserved, but the chars and all registers stay as they are.
 `show'            Draw the existing registers, but never record any.
 `jump'            Like `show', and register the entry when jumping to it
                   with `f90-ts-toc-buffer-jump'.
 `jump-and-preview'
                   Like `jump', and `f90-ts-toc-buffer-preview' also
                   registers the previewed entry.  This is handy when you scan
                   the panel with \\[f90-ts-toc-buffer-preview] and want every
                   previewed entry to be reachable afterwards via
                   `jump-to-register'.  Previews of references are not
                   recorded, only previews of entries shown in the toc buffer.
Cycle interactively with `f90-ts-toc-buffer-cycle-jump-registers'."
  :type '(choice (const :tag "Off" nil)
                 (const :tag "Show registers only" show)
                 (const :tag "Register on jump" jump)
                 (const :tag "Register on jump and preview" jump-and-preview))
  :safe (lambda (x) (memq x f90-ts-toc--jump-registers-modes))
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'f90-ts-toc--jump-chars-changed)
           (f90-ts-toc--jump-chars-changed)))
  :group 'f90-ts-toc-registers)


(defcustom f90-ts-toc-jump-register-chars nil
  "Register names for the toc jump history, as a string, or nil for none.
Example: \"1234iop\" uses the registers 1, 2, 3, 4, i, o and p.
Without names nothing is recorded, but `f90-ts-toc-jump-registers' still draws
the registers set by other means.

Each time `f90-ts-toc-buffer-jump' lands in the source buffer, the position
is saved with `point-to-register' under the next char of the string, in
round-robin order.  When all are in use, the oldest register is overwritten.
Use `jump-to-register' to jump to recorded positions.

Registers are global, and so is this setting.  Picked chars should not be
used for anything else.  Every char must satisfy `f90-ts-toc--register-char-p',
which is graphic, one column wide and not a space.  Customize rejects other
chars and duplicates are ignored.

See also `f90-ts-toc-jump-registers'."
  :type '(choice (const  :tag "None" nil)
                 (string :tag "Names"
                         :validate f90-ts-toc--validate-register-string))
  :safe (lambda (x)
          (or (null x)
              (and (stringp x)
                   (cl-every #'f90-ts-toc--register-char-p x))))
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'f90-ts-toc--jump-chars-changed)
           (f90-ts-toc--jump-chars-changed)))
  :group 'f90-ts-toc-registers)

(provide 'f90-ts-toc-custom)

;;; f90-ts-toc-custom.el ends here
