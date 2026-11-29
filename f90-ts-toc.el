;;; f90-ts-toc.el --- Table of content tree for f90-ts-mode buffers -*- lexical-binding: t; -*-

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
;; The panel follows the selected window: a single idle timer switches the
;; panel to the current f90-ts buffer, refreshes it after edits, and moves
;; point in the panel to the entry belonging to point in the source.  If the
;; panel itself is selected, it follows the f90-ts window selected last, so
;; that a quick switch from one source buffer to another and then to the panel
;; does not leave the panel behind.
;; Besides this core navigation facility, it offers operations like mark and
;; comment region based on toc entry span, narrowing, filtering, xref and
;; flymake diagnostic integration etc.

;;; Code:

(require 'cl-lib)
(require 'treesit)
(require 'flymake)

;; hl-line is used for highlighting lines in the toc buffer
(require 'hl-line)

;; pulse is used to flash the previewed entry
(require 'pulse)

;; eldoc shows the summary of the reference at point in the echo area
(require 'eldoc)

;; transient menu of the panel
(require 'transient)

;; defface and defcustom stuff
(require 'f90-ts-custom)

;; provide workarounds and missing functions
(require 'f90-ts-workaround)

;; auxiliary stuff, in particular `f90-ts--nav-queries'
(require 'f90-ts-auxiliary)

;; mark and comment region, used for the node operations in the panel
(require 'f90-ts-mark-region)
(require 'f90-ts-comment-region)

;; main mode to hook into f90-ts-mode-menu
(require 'f90-ts-mode)

;; xref backend, for the reference expansion of entries, see `f90-ts-toc-show-refs'
(require 'xref)


;;;-----------------------------------------------------------------------------

(defgroup f90-ts-toc nil
  "TOC buffer (table of content) options used by `f90-ts-toc'.
This is part of `f90-ts-mode'."
  :prefix "f90-ts-"
  :group  'f90-ts)


(defface f90-ts-toc-procedure-face
  '((t :inherit font-lock-function-name-face :weight bold))
  "Face for subroutine, function, and interface entries in toc buffer."
  :group 'f90-ts-toc)


(defface f90-ts-toc-type-face
  '((t :inherit font-lock-type-face :weight bold))
  "Face for type entries in toc buffer."
  :group 'f90-ts-toc)


(defface f90-ts-toc-module-face
  '((t :inherit font-lock-function-name-face :weight bold))
  "Face for module, submodule, program entries in toc buffer."
  :group 'f90-ts-toc)


(defface f90-ts-toc-variable-face
  '((t :inherit default))
  "Face for variable entries in toc buffer."
  :group 'f90-ts-toc)


(defface f90-ts-toc-separator-face
  '((t :inherit shadow))
  "Face for the `contains' separator in toc buffer."
  :group 'f90-ts-toc)


(defface f90-ts-toc-header-face
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for the name of the source buffer in the header of the toc buffer.
The line below it uses `f90-ts-toc-separator-face'."
  :group 'f90-ts-toc)


(defface f90-ts-toc-dimmed-face
  '((t :inherit shadow))
  "Face for entries outside the narrowed region of the source buffer.
It is applied on top of the faces of the entries by overlays."
  :group 'f90-ts-toc)


(defface f90-ts-toc-filter-dimmed-face
  '((t :inherit f90-ts-toc-dimmed-face))
  "Face for entries not matching the filter if they are shown dimmed.
See `f90-ts-toc-filter-dim'.  It is applied on top of the faces of the entries."
  :group 'f90-ts-toc)


(defface f90-ts-toc-filter-face
  '((t :inherit warning))
  "Face for the filter string in the filter line of the toc buffer.
It is only used if there is a filter, so that an active filter is easy to see."
  :group 'f90-ts-toc)


(defface f90-ts-toc-filter-invalid-face
  '((t :inherit error :underline (:style wave)))
  "Face for a filter string which is not a valid regexp."
  :group 'f90-ts-toc)


(defface f90-ts-toc-match-face
  '((t :inherit match))
  "Face for the part of an entry name matching the filter in the toc buffer."
  :group 'f90-ts-toc)


(defface f90-ts-toc-position-face
  '((t :inherit font-lock-warning-face))
  "Face for the entry of the position of the source buffer in the toc buffer.
It is applied by an overlay to the line of the entry which belongs to point in
the source buffer, if the filter shows that entry.  Otherwise the position is
marked by `f90-ts-toc-position-between-face'."
  :group 'f90-ts-toc)


(defface f90-ts-toc-position-between-face
  `((t :underline (:color "red"
                   :style ,(if (>= emacs-major-version 30) 'double-line 'wave)
                   :position 0)))
  "Face for the position of the source buffer between two entries.
It is only used if the filter hides the entry of point in the source buffer,
and replaces `f90-ts-toc-position-face' in that case.  It is applied by an
overlay to the whole line of the entry above the position, so the underline
shows that point is between that line and the next one.  If there is no entry
above, the last line of the header is marked.  The underline is a double line,
or a wave in Emacs before 30, which has no double line."
  :group 'f90-ts-toc)


(defface f90-ts-toc-ref-face
  '((t :inherit font-lock-doc-face))
  "Base face for reference lines in the toc buffer.
Reference lines are shown below an expanded entry, see `f90-ts-toc-show-refs'.
The faces `f90-ts-toc-ref-internal-face' and `f90-ts-toc-ref-external-face'
inherit from it."
  :group 'f90-ts-toc)


(defface f90-ts-toc-ref-internal-face
  '((t :inherit f90-ts-toc-ref-face))
  "Face for reference lines in the source buffer of the toc buffer."
  :group 'f90-ts-toc)


(defface f90-ts-toc-ref-external-face
  '((t :inherit f90-ts-toc-ref-face :slant italic))
  "Face for reference lines in other files than the source of the toc buffer."
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-indent 1
  "Number of columns the toc buffer indents each level of the tree.
It applies to entries and to their reference lines.  The panel picks up a new
value the next time it is rendered, for example by refreshing it."
  :type  'natnum
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-ref-internal-prefix "\u2192"
  "Prefix of reference lines in the source buffer of the toc buffer.
It is followed by the name of the enclosing entry."
  :type  'string
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-ref-external-prefix "\u21b3"
  "Prefix of reference lines in other files than the source of the toc buffer.
It is followed by the file name and line number."
  :type  'string
  :group 'f90-ts-toc)


(defface f90-ts-toc-busy-face
  '((t :inherit warning))
  "Face for the star after the source buffer name in the header of the toc buffer.
The star is shown while expanded references are being refetched lazily, see
`f90-ts-toc--buffer-show-busy', signalling that the TOC is still busy."
  :group 'f90-ts-toc)


(defface f90-ts-toc-indicator-face
  '((t :inherit shadow))
  "Face for the reference indicator appended to an entry in the toc buffer.
The indicator is the trailing expansion glyph with the cached reference count."
  :group 'f90-ts-toc)


(defface f90-ts-toc-diagnostic-error-face
  '((t :inherit error :weight bold))
  "Face for error marks in the TOC left fringe.
Used if `flymake-error-bitmap' does not name a face."
  :group 'f90-ts-toc)


(defface f90-ts-toc-diagnostic-warning-face
  '((t :inherit warning :weight bold))
  "Face for warning marks in the TOC left fringe.
Used if `flymake-warning-bitmap' does not name a face."
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-show-diagnostics t
  "Whether to show Flymake errors and warnings in the TOC left fringe.
An entry is marked if a diagnostic overlaps its source span, so a parent entry
is marked as well if there is a diagnostic in one of its children.  Errors take
precedence over warnings, notes are ignored.  The marks are the bitmaps of
Flymake, see `flymake-error-bitmap' and `flymake-warning-bitmap', drawn in the
left fringe, so they need a graphical display with a left fringe.  This works
with any Flymake backend, including Eglot's LSP integration.  Flymake has no
hook for new diagnostics, so the panel picks them up with the idle timer,
see `f90-ts-toc-buffer-idle-delay'.
Toggle interactively with `f90-ts-toc-buffer-toggle-diagnostics'."
  :type 'boolean
  :safe #'booleanp
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'f90-ts-toc--diagnostics-changed)
           (f90-ts-toc--diagnostics-changed)))
  :group 'f90-ts-toc)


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
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-contains-label "---contains---"
  "Label of the separator shown in the toc buffer for `contains'.
It separates the entries before and after the `contains' keyword of a module,
submodule, program, procedure or type, if there are entries after it.
If nil, no separator is shown."
  :type '(choice (const :tag "No separator" nil) string)
  :safe (lambda (x) (or (null x) (stringp x)))
  :group 'f90-ts-toc)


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
  :safe (lambda (x) (and (numberp x) (> x 0)))
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-buffer-side 'left
  "Side of the frame where the toc buffer is displayed.
Toggle interactively with `f90-ts-toc-buffer-toggle-side', which also moves a
visible panel.  Changing this option only takes effect when the panel is
opened again."
  :type '(choice (const :tag "Left" left)
                 (const :tag "Right" right))
  :safe (lambda (x) (memq x '(left right)))
  :group 'f90-ts-toc)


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
  :group 'f90-ts-toc)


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
  :safe (lambda (x) (and (stringp x) (= (length x) 1)))
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-buffer-width 40
  "Width of toc buffer."
  :type 'integer
  :safe (lambda (x) (and (integerp x) (> x 0)))
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-show-variables t
  "If non-nil, show variable declarations in the toc buffer.
Toggle interactively with `f90-ts-toc-buffer-toggle-variables'."
  :type 'boolean
  :safe #'booleanp
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-show-interface-blocks t
  "If non-nil, show interface blocks in the toc buffer.
This applies to all interface blocks (generic, general without a name,
and abstract) together with their contents, like procedure statements and
interface bodies.
Toggle interactively with `f90-ts-toc-buffer-toggle-interface-blocks'."
  :type 'boolean
  :safe #'booleanp
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-include-doc-comments t
  "If non-nil, comments before a structure belong to its entry.
This aims at documentation comments with special comment prefix, such as \"!>\"
recognised by doxygen or ford.
It applies to entries like subroutines, functions, types, and interfaces, but
not to variables.  If the previous sibling of the structure in the syntax tree
is a comment, it is a doc comment, even if separated from the structure by an
empty line.  Further comments before it only count if there is no empty line
between them.  Point in such a comment line is then synced to the entry of the
structure, and narrowing the source buffer to the entry also includes the doc
comments.  Marking with and without doc comments is always available.
Toggle interactively with `f90-ts-toc-buffer-toggle-doc-comments'."
  :type 'boolean
  :safe #'booleanp
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-filter-dim nil
  "If non-nil, entries not matching the filter are dimmed instead of removed.
Entries whose name does not match the filter are shown with
`f90-ts-toc-filter-dimmed-face'."
  :type 'boolean
  :safe #'booleanp
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-abbreviate-labels t
  "If non-nil, use the short labels of `f90-ts-toc-short-labels'.
This reduces the width needed by the toc buffer.
Toggle interactively with `f90-ts-toc-buffer-toggle-abbreviations'."
  :type 'boolean
  :safe #'booleanp
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-short-labels
  '(("program"                 . "prog")
    ("module"                  . "mod")
    ("submodule"               . "smod")
    ("subroutine"              . "sub")
    ("function"                . "fun")
    ("module_procedure"        . "proc")
    ("procedure_statement"     . "proc")
    ("derived_type_definition" . "type")
    ("interface"               . "ifc")
    ("variable_declaration"    . "var"))
  "Alist mapping entry kinds to short labels in the toc buffer.
Entries of a kind without an element here use their long label.
Only used if `f90-ts-toc-abbreviate-labels' is non-nil."
  :type '(alist :key-type string :value-type string)
  :safe (lambda (x)
          (and (listp x)
               (cl-every (lambda (c)
                           (and (consp c) (stringp (car c)) (stringp (cdr c))))
                         x)))
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-show-refs nil
  "If non-nil, show a reference indicator on each entry of the toc buffer.
Pressing TAB or clicking the indicator expands the entry to list its
references, fetched via the xref backend of the source buffer.  This requires
a non-etags xref backend (for example eglot) to be active in the source buffer;
otherwise the indicators are not shown even if this option is on.
Toggle interactively with `f90-ts-toc-buffer-toggle-refs-show'."
  :type 'boolean
  :safe #'booleanp
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-refs-function #'f90-ts-toc--refs-fetch
  "Function called to fetch the references of an entry marker.
It receives one argument, a marker pointing at the entry identifier in the
source buffer, and returns a list of `xref-item' objects, sorted by file and
line with the declaration and use statements dropped.  The default,
`f90-ts-toc--refs-fetch', uses the xref backend of the source buffer.
Bind this to a stub returning `xref-item' objects made with `xref-make'
to exercise the reference display without an LSP server."
  :type 'function
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-project-function nil
  "How to identify the project of a Fortran source buffer.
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
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-project-description-function
  #'f90-ts-toc--project-description
  "Function returning a readable description of a project identifier.
It receives the object returned by `f90-ts-toc-project-function' and should
return a string.  The default displays strings as-is."
  :type 'function
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-refs-refresh-delay 0.3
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
  :group 'f90-ts-toc)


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


(defcustom f90-ts-toc-use-jump-registers t
  "If non-nil, the toc buffer records and shows registers.
Registers are saved when jumping to entries, and the chars of the registers
with a position in the source buffer are drawn in the right margin, see
`f90-ts-toc-jump-register-chars', which also tells which chars are used.
If nil, nothing is recorded, nothing is drawn and no margin is reserved, but
the chars and all registers stay as they are.
Toggle interactively with `f90-ts-toc-buffer-toggle-registers'."
  :type 'boolean
  :safe #'booleanp
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'f90-ts-toc--jump-chars-changed)
           (f90-ts-toc--jump-chars-changed)))
  :group 'f90-ts-toc)



(defcustom f90-ts-toc-jump-register-chars nil
  "Register names for the toc jump history, as a string, or nil to disable.
Example: \"1234iop\" uses the registers 1, 2, 3, 4, i, o and p.

Each time `f90-ts-toc-buffer-jump' lands in the source buffer, the position
is saved with `point-to-register' under the next char of the string, in
round-robin order.  When all are in use, the oldest register is overwritten.
Use `jump-to-register' to jump to recorded positions.

Registers are global, and so is this setting.  Picked chars should not be
used for anything else.  Every char must satisfy `f90-ts-toc--register-char-p',
which is graphic, one column wide and not a space.  Customize rejects other
chars and duplicates are ignored.

See also `f90-ts-toc-use-jump-registers'."
  :type '(choice (const  :tag "Off" nil)
                 (string :tag "On"
                         :validate f90-ts-toc--validate-register-string))
  :safe (lambda (x)
          (or (null x)
              (and (stringp x)
                   (cl-every #'f90-ts-toc--register-char-p x))))
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'f90-ts-toc--jump-chars-changed)
           (f90-ts-toc--jump-chars-changed)))
  :group 'f90-ts-toc)


(defcustom f90-ts-toc-preview-saves-position nil
  "If non-nil, `f90-ts-toc-buffer-preview' also records the previewed entry.
The position is saved into the jump history exactly like a jump, using the
next char of `f90-ts-toc-jump-register-chars'.  This is handy when you scan
the panel with \\[f90-ts-toc-buffer-preview] and want every previewed entry
to be reachable afterwards via `jump-to-register'.  Reference previews are
not recorded, only previews of entries shown in the toc buffer."
  :type 'boolean
  :safe #'booleanp
  :group 'f90-ts-toc)


;;;-----------------------------------------------------------------------------

(defconst f90-ts-toc--faces
  '(("program"                  :face f90-ts-toc-module-face)
    ("module"                   :face f90-ts-toc-module-face)
    ("submodule"                :face f90-ts-toc-module-face)
    ("subroutine"               :face f90-ts-toc-procedure-face)
    ("function"                 :face f90-ts-toc-procedure-face)
    ("module_procedure"         :face f90-ts-toc-procedure-face)
    ("derived_type_definition"  :face f90-ts-toc-type-face)
    ("interface"                :face f90-ts-toc-procedure-face)
    ("procedure_statement"      :face f90-ts-toc-procedure-face)
    ("variable_declaration"     :face f90-ts-toc-variable-face))
  "Face lookup by type key.
This complements `f90-ts-toc--queries'.")


(defconst f90-ts-toc--extra-queries
  '(("procedure_statement"
     :label   "procedure"
     :capture name_iface_proc
     :parent  ("interface")
     :query   "(procedure_statement (procedure_kind) declarator: (method_name) @name_iface_proc)"
     :leaf    t))
  "Query specifications for the toc buffer in addition to `f90-ts--nav-queries'.
Format as in `f90-ts--nav-queries'.  The additional property :parent is a
list of node types.  If present, an entry is only created if the parent of its
struct node is of one of these types.  For example, `procedure_statement' also
occurs for type-bound procedures, which are not listed.")


(defconst f90-ts-toc--anonymous-kinds '("interface")
  "Kinds whose structure is listed even if no name was captured.
This applies to interface blocks without a generic name.")


(cl-defstruct f90-ts-toc-queries-cache
  "Data derived from the toc query specifications, see `f90-ts-toc--queries'.
NAV and EXTRA are the values of `f90-ts--nav-queries' and
`f90-ts-toc--extra-queries' which the data was derived from.  The cache is
stale as soon as one of them is no longer `eq' to the current value, for
example after the constant was redefined by evaluating it again.
ALL is the list of all specifications, PLISTS a hash table mapping a key to its
plist (the first specification of a key wins), and CAPTURE-KEYS an alist
mapping capture symbols to keys.  COMPILED is the compiled tree query, built on
first use by `f90-ts-toc--tree-query'."
  nav extra all plists capture-keys compiled)


(defvar f90-ts-toc--queries-cache nil
  "The current `f90-ts-toc-queries-cache', or nil if none was built yet.
Use `f90-ts-toc--queries-cache-get', which rebuilds a stale cache.")


(defun f90-ts-toc--queries-cache-build ()
  "Build a `f90-ts-toc-queries-cache' from the current query specifications."
  (let* ((nav   f90-ts--nav-queries)
         (extra f90-ts-toc--extra-queries)
         (all   (append nav extra))
         (plists (make-hash-table :test 'equal)))
    ;; the first specification of a key wins, as with `alist-get'
    (cl-loop
     for (key . plist) in all
     unless (gethash key plists)
     do (puthash key plist plists))
    (make-f90-ts-toc-queries-cache
     :nav          nav
     :extra        extra
     :all          all
     :plists       plists
     :capture-keys (cl-loop
                    for (key . plist) in all
                    collect (cons (plist-get plist :capture) key)))))


(defun f90-ts-toc--queries-cache-get ()
  "Return the current `f90-ts-toc-queries-cache', rebuild it if it is stale."
  (let ((cache f90-ts-toc--queries-cache))
    (if (and cache
             (eq (f90-ts-toc-queries-cache-nav cache) f90-ts--nav-queries)
             (eq (f90-ts-toc-queries-cache-extra cache)
                 f90-ts-toc--extra-queries))
        cache
      (setq f90-ts-toc--queries-cache (f90-ts-toc--queries-cache-build)))))


(defun f90-ts-toc--queries ()
  "Return `f90-ts--nav-queries' followed by `f90-ts-toc--extra-queries'.
The list is computed once and shared, so it must not be modified."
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


(defun f90-ts-toc--entry-face (key)
  "Return the face for KEY stored in `f90-ts-toc--faces'.
If no :face property is present, return `f90-ts-toc-variable-face' as default."
  (or (plist-get (alist-get key f90-ts-toc--faces nil nil #'string=) :face)
      'f90-ts-toc-variable-face))


(defun f90-ts-toc--entry-short-label (key name)
  "Return the label for KEY and NAME as used in the toc buffer.
This is the short label from `f90-ts-toc-short-labels' if
`f90-ts-toc-abbreviate-labels' is non-nil and KEY has one, otherwise the same
as `f90-ts-toc--entry-label'."
  (let ((short (and f90-ts-toc-abbreviate-labels
                    (alist-get key f90-ts-toc-short-labels nil nil #'string=))))
    (cond
     ((null short)
      (f90-ts-toc--entry-label key name))
     ((and name
           (not (string-empty-p name)))
      (format "%s: %s" short name))
     (t short))))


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
  "Increment the project generation after a Fortran source edit.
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


(defun f90-ts-toc--call-in-f90-ts-buffers (fn)
  "Call FN without arguments in every f90-ts buffer, with it as current buffer."
  (cl-loop
   for buf in (buffer-list)
   do (with-current-buffer buf
        (when (derived-mode-p 'f90-ts-mode)
          (funcall fn)))))


(defun f90-ts-toc--tracking-enable ()
  "Track edits in all f90-ts buffers, existing and future ones.
This is internal and driven by the panel, see `f90-ts-toc--start'.
It is undone by `f90-ts-toc--tracking-disable'."
  (add-hook 'f90-ts-mode-hook #'f90-ts-toc--project-setup)
  (f90-ts-toc--call-in-f90-ts-buffers #'f90-ts-toc--project-setup))


(defun f90-ts-toc--tracking-disable ()
  "Stop tracking edits in all f90-ts buffers, see `f90-ts-toc--stop'."
  (remove-hook 'f90-ts-mode-hook #'f90-ts-toc--project-setup)
  (f90-ts-toc--call-in-f90-ts-buffers #'f90-ts-toc--project-dispose))


;;;-----------------------------------------------------------------------------
;;; TOC tree builder (for use with the toc buffer)
;;; (this mirrors imenu, but it is recursively constructed)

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
               'fortran
               (mapconcat
                (lambda (entry)
                  (let ((query (plist-get (cdr entry) :query)))
                    ;; wrap each original query with @struct on the outer form
                    ;; Example:
                    ;;   (subroutine (...) @name_subroutine)
                    ;; becomes:
                    ;;   ((subroutine (...) @name_subroutine) @struct)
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
\(nil struct-node nil), see `f90-ts-toc--anonymous-kinds'."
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


(defun f90-ts-toc--contains-pos (struct-node groups)
  "Return the position of the keyword separating procedures in STRUCT-NODE.
This is the start of the \"contains\" statement of STRUCT-NODE, or nil.
The statement is either a child of STRUCT-NODE or a child of a wrapper node
which is a child of STRUCT-NODE (like the list of internal procedures).
Children which are struct nodes in GROUPS themselves, see
`f90-ts-toc--tree-entity-groups', are not searched, so that a nested procedure
or type does not contribute its own `contains'."
  (cl-flet ((contains-p (n)
              (f90-ts--node-type-p n "contains_statement")))
    (cl-loop
     for child in (treesit-node-children struct-node)
     for found = (cond
                  ((contains-p child)
                   child)
                  ((gethash child groups)
                   nil)
                  (t
                   (cl-find-if #'contains-p (treesit-node-children child))))
     when found
     return (treesit-node-start found))))


(defun f90-ts-toc--anonymous-name (struct-node)
  "Return a name for STRUCT-NODE, which has no captured name, or nil.
Currently, this is \"abstract\" for an abstract interface."
  (let ((statement (treesit-node-child struct-node 0)))
    (and statement
         (cl-some
          (lambda (child)
            (f90-ts--node-type-p child "abstract_specifier"))
          (treesit-node-children statement))
         "abstract")))


(defun f90-ts-toc--entity-key (cap-sym struct-node capture-keys)
  "Return the query key for an entity, or nil if it should not be listed.
CAP-SYM is the capture symbol of the name, or nil if the struct has no name.
STRUCT-NODE is the struct node.  CAPTURE-KEYS maps capture symbols to keys.
A struct without name is only listed for a type in
`f90-ts-toc--anonymous-kinds'.  The :parent property of the query is taken
into account: if present, the parent of STRUCT-NODE must be of one of these
types.  A capture symbol without key is an error, as the queries and
CAPTURE-KEYS are built from the same specifications."
  (let* ((type   (treesit-node-type struct-node))
         (key    (if cap-sym
                     (or (alist-get cap-sym capture-keys)
                         (error "No toc key for capture symbol %s, struct %s"
                                cap-sym struct-node))
                   (and (member type f90-ts-toc--anonymous-kinds)
                        type)))
         (parent (plist-get (and key
                                 (f90-ts-toc--query-plist key))
                            :parent)))
    (and key
         (or (null parent)
             (f90-ts--node-type-p (treesit-node-parent struct-node) parent))
         key)))


(defun f90-ts-toc--prev-sibling (node)
  "Return the previous sibling of NODE, or nil.
If NODE is the first child of a parent which starts at the same position, use
the previous sibling of the parent instead.  Tree-sitter may attach comments
before the first entry of a wrapper node (like a list of procedures) to the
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
    (= pos (f90-ts--pos-first-nonspace pos))))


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
                  (f90-ts--node-type-p cur "comment")
                  (f90-ts-toc--comment-starts-line-p cur)
                  (or (null last)
                      (f90-ts-toc--comments-adjacent-p cur last)))
       finally return (when last
                        (treesit-node-start last))))))


(cl-defstruct f90-ts-toc-entry
  "An entry of the sparse toc tree, see `f90-ts-toc--tree-node-table'.
KEY is a type name from `f90-ts-toc--queries' or `f90-ts-toc--extra-queries'.
NAME is the name of the entry, or nil for an anonymous one.
POS is the start of the name node, or of the struct node if there is no name.
CONTAINS is the position of the `contains' keyword of the struct, or nil if
there is none.
SPAN is the span (BEG . END) of the struct node used for the registers, see
`f90-ts--node-span-line-bounds', for kinds of `f90-ts-toc--non-struct-kinds' it
is the trimmed span.  TRIMMED is the trimmed span of the struct node, see
`f90-ts--node-span-trimmed', which the mark operations use.  An entry without
TRIMMED, for example one made by hand, is treated as if TRIMMED were SPAN.
DOC-BEG is the start of the doc comments before the struct, see
`f90-ts-toc--doc-start', or nil.  Only structures have DOC-BEG, not the kinds in
`f90-ts-toc--non-struct-kinds'."
  key name pos contains span trimmed doc-beg)


(defun f90-ts-toc--tree-entity-groups (root)
  "Group the toc entities under ROOT per struct node.
Return a hash table mapping each struct node to its specs, a list
of (KEY NAME POS) without duplicates, in reverse capture order.  The grouping
is done first, as `f90-ts-toc--contains-pos' needs to know all struct nodes.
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
`f90-ts-toc--tree-entity-groups'.  Span, `contains' position and start of doc
comment only depend on STRUCT-NODE, so they are computed once and not per
entry.  Only structures, not the kinds in `f90-ts-toc--non-struct-kinds', can
have a `contains' or doc comments, so those are skipped for non-struct kinds.
The buffer must be widened, see `f90-ts-toc--tree-node-table'."
  (let* ((structure-p (cl-notevery
                       (lambda (spec)
                         (f90-ts-toc--non-struct-kind-p (car spec)))
                       specs))
         (contains (and structure-p
                        (f90-ts-toc--contains-pos struct-node groups)))
         (doc-beg  (and structure-p
                        (f90-ts-toc--doc-start struct-node)))
         (trimmed  (f90-ts--node-span-trimmed struct-node))
         (span     (if structure-p
                       (f90-ts--node-span-line-bounds struct-node)
                     trimmed)))
    (cl-loop
     for (key name pos) in (reverse specs)
     collect (make-f90-ts-toc-entry
              :key key
              :name name
              :pos pos
              :contains contains
              :span span
              :trimmed trimmed
              :doc-beg (and (not (f90-ts-toc--non-struct-kind-p key))
                            doc-beg)))))


(defun f90-ts-toc--tree-node-table (root)
  "Capture all toc nodes under ROOT using name-struct pairing.
Return a hash table mapping each struct node to a list of `f90-ts-toc-entry'
structs in capture order.  Each entry is constructed once, with its `contains'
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
;;; toc buffer: based on toc tree

;; There is exactly one toc buffer, with two global timers.
;; The idle timer follows the selected window: whenever Emacs is idle and the
;; selected window shows an f90-ts buffer, the toc buffer is switched to that
;; buffer, refreshed if the buffer was modified and synced to point.
;; If the toc buffer itself is selected, the f90-ts window selected last is
;; followed instead, see `f90-ts-toc--followed-window'.
;; Polling is used to discover changes or point movement in the source buffer.
;; The timer is cancelled when the toc buffer is killed.
;; A second refresh timer is used to lazily update stale references when those
;; are enabled.

(defvar f90-ts-toc--buffer-name "*F90-TS TOC*"
  "Buffer name for the f90-ts toc buffer.")


(defvar-local f90-ts-toc--buffer-source nil
  "The Fortran source buffer this toc panel was spawned from.")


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


(defvar-local f90-ts-toc--buffer-nodes nil
  "The toc buffer nodes of the last render, before filtering.
This is used to find out whether the filter hides the section of a position.")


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

(defvar f90-ts-toc--timer nil
  "The idle timer driving switch, refresh and sync of the toc buffer.
It only exists while the toc buffer is live, see `f90-ts-toc--start'
and `f90-ts-toc--stop'.")

;; forward declaration for `f90-ts-toc-buffer-context-menu'
(defvar f90-ts-toc-mode-menu)


(defvar f90-ts-toc--filter ""
  "The filter string of the toc buffer.
Only entries whose name contains it (or matches it, see
`f90-ts-toc--filter-is-regexp') are shown, besides their parents.  The
empty string shows all entries.  This is the filter for the current source
buffer of the toc buffer.  Each source buffer has its own filter state, see
`f90-ts-toc--source-filter'.")


(defvar f90-ts-toc--filter-is-regexp nil
  "If non-nil, `f90-ts-toc--filter' is an Emacs regexp, otherwise a substring.")


(defvar-local f90-ts-toc--source-filter nil
  "The filter of the toc buffer for this source buffer, or nil if there is none.
It is the cons (STRING . IS-REGEXP) of `f90-ts-toc--filter' and
`f90-ts-toc--filter-is-regexp'.  It is stored here whenever the filter changes,
see `f90-ts-toc--store-filter', and loaded if the toc buffer switches to this
source buffer, see `f90-ts-toc--load-filter'.  So the filter of a buffer is
kept while another buffer is shown in the toc buffer.")


(defvar f90-ts-toc--filter-valid-pattern nil
  "The regexp of the last valid filter, see `f90-ts-toc--filter-pattern'.")


(defvar f90-ts-toc--filter-history nil
  "Minibuffer history of the filter strings of the toc buffer.")


(defvar f90-ts-toc--filter-toc-buffer nil
  "The toc buffer while its filter is read in the minibuffer.")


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


(defvar-keymap f90-ts-toc--filter-minibuffer-map
  :doc "Keymap for reading the filter of the toc buffer in the minibuffer."
  :parent minibuffer-local-map
  "M-r"              #'f90-ts-toc--filter-minibuffer-toggle-regexp
  "RET"              #'f90-ts-toc--filter-minibuffer-exit
  "C-j"              #'f90-ts-toc--filter-minibuffer-exit)


(defvar-keymap f90-ts-toc-mode-map
  :doc "Keymap for `f90-ts-toc-mode'."
  "RET"              #'f90-ts-toc-buffer-jump
  "SPC"              #'f90-ts-toc-buffer-preview
  "n"                #'next-line
  "p"                #'previous-line
  "g"                #'f90-ts-toc-buffer-refresh
  "m"                #'f90-ts-toc-buffer-mark-node
  "M"                #'f90-ts-toc-buffer-mark-node-with-doc
  "c"                #'f90-ts-toc-buffer-comment-node
  "C"                #'f90-ts-toc-buffer-comment-node-custom
  "w"                #'f90-ts-toc-buffer-narrow-node
  "D"                #'f90-ts-toc-buffer-delete-registers
  "j"                #'f90-ts-toc-buffer-toggle-registers
  "v"                #'f90-ts-toc-buffer-toggle-variables
  "i"                #'f90-ts-toc-buffer-toggle-interface-blocks
  "d"                #'f90-ts-toc-buffer-toggle-doc-comments
  "a"                #'f90-ts-toc-buffer-toggle-abbreviations
  "s"                #'f90-ts-toc-buffer-toggle-side
  "t"                #'f90-ts-toc-buffer-cycle-shortening
  "/"                #'f90-ts-toc-buffer-filter
  "r"                #'f90-ts-toc-buffer-toggle-regexp
  "x"                #'f90-ts-toc-buffer-filter-clear
  "f"                #'f90-ts-toc-buffer-toggle-filter-dim
  "TAB"              #'f90-ts-toc-buffer-toggle-refs
  "<backtab>"        #'f90-ts-toc-buffer-collapse-all-refs
  "R"                #'f90-ts-toc-buffer-toggle-refs-show
  "q"                #'f90-ts-toc-buffer-quit
  "?"                #'f90-ts-toc-transient
  "C-g"              #'f90-ts-toc-buffer-quit
  "<mouse-1>"        #'f90-ts-toc-buffer-mouse-preview
  "<double-mouse-1>" #'f90-ts-toc-buffer-mouse-jump
  "<mouse-2>"        #'f90-ts-toc-buffer-mouse-jump
  "<mouse-3>"        #'f90-ts-toc-buffer-context-menu)


;;;-----------------------------------------------------------------------------
;;; toc buffer: map sparse tree to toc buffer tree

(cl-defstruct f90-ts-toc-buffer-node
  "A node in the toc buffer tree.
KIND is the type key (\"subroutine\", \"module\", etc.), which serves as a key.
LABEL is the display string, HELP the (long) tooltip string.
MARKER points into the source buffer.
SPAN is the line based span (BEG . END) of the node in the source buffer, or
nil, see `f90-ts-toc-entry'.  TRIMMED is its trimmed span, or nil.  Both are
valid as long as the source buffer is not modified.
DOC-BEG is the start of the doc comments before the node, or nil.
NAME is the name part of LABEL, which may be shortened, or nil.
CHILDREN is a (possibly empty) list of child nodes."
  kind label marker face children help name span trimmed doc-beg)


(defun f90-ts-toc--kind-hidden-p (kind)
  "Return non-nil if entries of KIND are hidden by the display options."
  (and kind
       (or (and (not f90-ts-toc-show-variables)
                (string= kind "variable_declaration"))
           (and (not f90-ts-toc-show-interface-blocks)
                (member kind '("interface" "procedure_statement"))))))


(defconst f90-ts-toc--non-struct-kinds
  '("variable_declaration" "procedure_statement")
  "Kinds of entries made from a single statement, not from a block structure.
One statement may yield several entries which share one span, for example
  integer :: a, b, c       (variable_declaration: entries a, b and c)
  module procedure f, g    (procedure_statement: entries f and g)
Such entries have no body, no `contains' and no doc comments, and cannot be
narrowed to.  They are only associated with point on their own line.")


(defun f90-ts-toc--non-struct-kind-p (kind)
  "Return non-nil if KIND is in `f90-ts-toc--non-struct-kinds'."
  (and kind
       (cl-member kind f90-ts-toc--non-struct-kinds :test #'string=)
       t))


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


(defun f90-ts-toc--buffer-add-contains (entry child-nodes)
  "Return CHILD-NODES of ENTRY, with a separator inserted at the keyword.
The separator is placed before the first child located after the `contains'
keyword of ENTRY.  Without `contains', without a child after it, or if
`f90-ts-toc-contains-label' is nil, return CHILD-NODES unchanged.
The marker is created in the current buffer, which must be the source buffer."
  (let* ((contains (f90-ts-toc-entry-contains entry))
         (index    (and contains f90-ts-toc-contains-label
                        (cl-position-if
                         (lambda (node)
                           (> (marker-position (f90-ts-toc-buffer-node-marker node))
                              contains))
                         child-nodes))))
    (if (null index)
        child-nodes
      (append (cl-subseq child-nodes 0 index)
              (list (make-f90-ts-toc-buffer-node
                     :kind     "contains"
                     :label    f90-ts-toc-contains-label
                     :help     "contains"
                     :marker   (set-marker (make-marker) contains)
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
               (f90-ts-toc--buffer-add-contains (car entries) child-nodes))
              (mapcar #'f90-ts-toc--buffer-node-from-entry (cdr entries))))))))


;;;-----------------------------------------------------------------------------
;;; toc buffer: filter

;; The filter restricts the nodes before they are rendered.  An entry is shown
;; if its name matches the filter, or if one of its descendants is shown, so
;; that the parents of a match give the context.  Entries hidden by the display
;; options (variables, interfaces) stay hidden.  The `contains' separator is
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
Case is ignored, like in Fortran.  A node without name does not match."
  (let ((name (f90-ts-toc-buffer-node-name node))
        (case-fold-search t))
    (and name
         (condition-case nil
             (string-match-p regexp name)
           (error nil))        ; e.g. regexp stack overflow
         t)))


(defun f90-ts-toc--filter-nodes (nodes regexp)
  "Return the list NODES of toc buffer nodes restricted to matches of REGEXP.
A node is kept if its name matches or if it has a kept child.  Kept nodes are
copies, with their children restricted in the same way, and the nodes of NODES
are not changed.  The `contains' separator is kept if there is at least one
other kept node in NODES, before or after it, and dropped otherwise.  The
copies share the markers of the original nodes."
  (let ((kept
         (cl-loop
          for node in nodes
          for kind = (f90-ts-toc-buffer-node-kind node)
          for hidden = (f90-ts-toc--kind-hidden-p kind)
          for children = (and (not hidden)
                              (f90-ts-toc--filter-nodes
                               (f90-ts-toc-buffer-node-children node) regexp))
          when (and (not hidden)
                    (or children
                        (equal kind "contains")
                        (f90-ts-toc--filter-match-p node regexp)))
          collect (let ((copy (copy-f90-ts-toc-buffer-node node)))
                    (setf (f90-ts-toc-buffer-node-children copy) children)
                    copy))))
    ;; a separator on its own tells nothing
    (if (cl-every (lambda (node)
                    (equal (f90-ts-toc-buffer-node-kind node) "contains"))
                  kept)
        nil
      kept)))


(defun f90-ts-toc--flatten-nodes (nodes)
  "Return the list of the nodes in NODES and their descendants in source order.
Nodes hidden by the display options are left out together with their children,
as they are not rendered, see `f90-ts-toc--buffer-render-nodes'."
  (seq-mapcat
   (lambda (node)
     (unless (f90-ts-toc--kind-hidden-p
              (f90-ts-toc-buffer-node-kind node))
       ;; if visible, return a list containing the node followed by its
       ;; flattened children
       (cons node
             (f90-ts-toc--flatten-nodes
              (f90-ts-toc-buffer-node-children node)))))
   nodes))


(defun f90-ts-toc--buffer-hidden-position-p (pos)
  "Return non-nil if the filter hides the entry of source position POS.
The entry of POS is the one which is associated with POS without filter, see
`f90-ts-toc--associated-entry'.  It may be a structure, a variable or a
`contains' separator, and it is hidden if the filter does not show it, whether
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
;;; toc buffer: rendering

(defvar f90-ts-toc--render-width nil
  "Width available for lines while rendering the toc buffer, or nil.")


(defvar f90-ts-toc--render-regexp nil
  "Regexp of the filter while rendering the toc buffer, or nil.")


(defvar f90-ts-toc--render-dim nil
  "Non-nil while rendering the toc buffer with dimmed filtered entries.
Then all entries are rendered, and the ones not matching
`f90-ts-toc--render-regexp' are dimmed, see `f90-ts-toc-filter-dim'.")


(defvar f90-ts-toc--render-highlight nil
  "Regexp whose matches are highlighted, or nil.
It is the same as the filter, but only while the filter is typed.")


(defvar-local f90-ts-toc--buffer-rendered-width nil
  "Width available for lines at the last render of the toc buffer.")


(defvar f90-ts-toc--render-refs-available nil
  "Non-nil while rendering if reference expansion is available for the source.
Bound once per render by `f90-ts-toc--buffer-render' and read by
`f90-ts-toc--buffer-render-nodes' so that the backend is queried only once.")


(defun f90-ts-toc--indent-width (depth)
  "Return the number of columns of indentation at DEPTH."
  (* depth f90-ts-toc-indent))


(defun f90-ts-toc--tail-to-width (string width)
  "Return the longest tail of STRING with display width at most WIDTH."
  (cl-loop
   for start from 0
   when (<= (string-width (substring string start)) width)
   return (substring string start)))


(defun f90-ts-toc--shorten-name (name width &optional mode)
  "Return NAME shortened to display width WIDTH.
Shorten from the side given by MODE, one of `truncate', `left' and `right',
default `f90-ts-toc-name-shortening', and mark the cut with
`f90-ts-toc-ellipsis'.  Return NAME unchanged if it fits, if MODE is
`truncate', or if WIDTH is too small to show anything besides the marker."
  (let* ((mode     (or mode f90-ts-toc-name-shortening))
         (ellipsis (or f90-ts-toc-ellipsis ""))
         (avail    (- width (string-width ellipsis))))
    (cond
     ((eq mode 'truncate)            name)
     ((<= (string-width name) width) name)
     ((< avail 1)                    name)
     ((eq mode 'left)
      (concat ellipsis (f90-ts-toc--tail-to-width name avail)))
     (t
      (concat (truncate-string-to-width name avail) ellipsis)))))


(defun f90-ts-toc--fit-label (label name width)
  "Return LABEL with its trailing NAME shortened to fit into WIDTH columns.
The prefix of LABEL in front of NAME is kept.  Return LABEL unchanged if WIDTH
or NAME is nil, or if LABEL does not end with NAME."
  (if (and width name
           (not (string-empty-p name))
           (string-suffix-p name label))
      (let ((prefix (string-remove-suffix name label)))
        (concat prefix
                (f90-ts-toc--shorten-name name
                                          (- width (string-width prefix)))))
    label))


(defun f90-ts-toc--buffer-text-width (win)
  "Return the number of columns available for lines in window WIN.
If WIN is nil use `f90-ts-toc-buffer-width'."
  (if win
      (window-body-width win)
    f90-ts-toc-buffer-width))


(defun f90-ts-toc--width-stale-p (toc-buf win)
  "Return non-nil if TOC-BUF must be rendered again to fit window WIN.
That is the case if the window width has changed since the last render,
because the filter line is as wide as the window and, if names are shortened,
the names depend on it."
  (not (eql (window-body-width win)
            (buffer-local-value 'f90-ts-toc--buffer-rendered-width toc-buf))))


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


(defun f90-ts-toc--fit-filter-text (text width)
  "Return TEXT shortened to WIDTH columns for the filter line.
This is `f90-ts-toc--shorten-name', but also for `truncate', where it is
shortened from the right: the checkbox behind the text must stay visible."
  (f90-ts-toc--shorten-name
   text width
   (if (eq f90-ts-toc-name-shortening 'truncate)
       'right
     f90-ts-toc-name-shortening)))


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
dimmed, see `f90-ts-toc-filter-dim', not the dimmed ones."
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
This makes point jump from one matching line to the next one if filtered entries
are dimmed, see `f90-ts-toc-filter-dim'.  It applies if a command has moved
point onto a dimmed line, see `f90-ts-toc--buffer-pre-command'.  Point goes in
the direction of the motion, or in the other direction if there is no matching
line that way, and stays if there is no matching line at all.  Mouse commands
are left alone, so any line can be clicked.  Nothing happens if the command did
not change the line of point, so a command on a clicked dimmed line works there.
This is a `post-command-hook' function of the toc buffer, it runs before
`f90-ts-toc--buffer-walk' so that walking sees the final line."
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


(defun f90-ts-toc--add-face (string face &optional append beg end)
  "Add FACE to STRING between BEG and END and return STRING.
BEG defaults to 0, END to the length of STRING.  If APPEND is non-nil, FACE
is appended to the faces already present, otherwise it is prepended and
takes precedence.  Wrapper around `add-face-text-property', which mutates
STRING in place and returns nil."
  (add-face-text-property (or beg 0) (or end (length string))
                          face append string)
  string)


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
entry, among them the marker, so it is one, and the reference indicator if
reference expansion is available for NODE.  This only builds the string, see
`f90-ts-toc--buffer-render-node' for inserting it."
  (let* ((kind (f90-ts-toc-buffer-node-kind node))
         (name (f90-ts-toc-buffer-node-name node))
         (indicator (and f90-ts-toc--render-refs-available
                         (f90-ts-toc--referenceable-p kind name)
                         (f90-ts-toc--refs-indicator node-path)))
         ;; the label has to leave room for the indicator
         (reserve (if indicator
                      (1+ (string-width indicator))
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
                'f90-ts-toc-doc     (f90-ts-toc-buffer-node-doc-beg node)
                'f90-ts-toc-nomatch dimmed
                'mouse-face         'highlight
                'help-echo          (f90-ts-toc-buffer-node-help node)))
         (line (if dimmed
                   (f90-ts-toc--add-face line 'f90-ts-toc-filter-dimmed-face)
                 line)))
    (if indicator
        (f90-ts-toc--refs-add-indicator line indicator node-path)
      line)))


(defun f90-ts-toc--buffer-render-node (node depth path)
  "Insert NODE at DEPTH into the toc buffer.
PATH is the list of (KIND . NAME) pairs from the root to NODE.  Its references
follow if they are expanded, and then its children."
  (let* ((node-path (append path
                            (list (cons (f90-ts-toc-buffer-node-kind node)
                                        (f90-ts-toc-buffer-node-name node)))))
         (dimmed (and f90-ts-toc--render-dim
                      (not (f90-ts-toc--filter-match-p
                            node f90-ts-toc--render-regexp)))))
    (insert (f90-ts-toc--node-line node depth node-path dimmed) "\n")
    (when (and f90-ts-toc--render-refs-available
               (f90-ts-toc--refs-expanded-p node-path))
      (f90-ts-toc--buffer-render-refs node-path (1+ depth) dimmed))
    (f90-ts-toc--buffer-render-nodes
     (f90-ts-toc-buffer-node-children node) (1+ depth) node-path)))


(defun f90-ts-toc--buffer-render-nodes (nodes depth &optional path)
  "Insert NODES at DEPTH into the toc buffer and recurse into children.
PATH is the list of (KIND . NAME) pairs from the root to the current
entry, nil at the top level.  It is threaded through the recursion and
stored on each rendered line as `f90-ts-toc-key', so that xref expansion
state can be keyed stably across re-renders.
Variable entries are skipped unless `f90-ts-toc-show-variables' is non-nil,
and interface blocks (generic, general, abstract) including their children
unless `f90-ts-toc-show-interface-blocks' is non-nil.
If `f90-ts-toc--render-dim' is non-nil, the lines of the entries not matching
`f90-ts-toc--render-regexp' get the text property `f90-ts-toc-nomatch' and the
face `f90-ts-toc-filter-dimmed-face'."
  (cl-loop
   for node in nodes
   unless (f90-ts-toc--kind-hidden-p
           (f90-ts-toc-buffer-node-kind node))
   do (f90-ts-toc--buffer-render-node node depth path)))


(defun f90-ts-toc--buffer-reset-position-marks ()
  "Remove the position overlays of the current toc buffer and forget them.
The line at which the in between mark hid the highlight is forgotten too, see
`f90-ts-toc--buffer-hl-range'."
  (remove-overlays (point-min) (point-max) 'f90-ts-toc-position t)
  (setq f90-ts-toc--buffer-position-overlay nil
        f90-ts-toc--buffer-between-overlay  nil
        f90-ts-toc--buffer-hl-hidden-line   nil))


(defun f90-ts-toc--buffer-view-state (win)
  "Return (POINT-LINE . START-LINE) of the current toc buffer.
WIN is the window showing it, or nil.  Point is taken from WIN if there is one.
START-LINE, the first visible line, is nil without WIN.  See
`f90-ts-toc--buffer-restore-view'."
  (cons (line-number-at-pos (if win
                                (window-point win)
                              (point)))
        (and win
             (line-number-at-pos (window-start win)))))


(defun f90-ts-toc--buffer-restore-view (view win)
  "Put point and the window start of WIN back to VIEW after a render.
VIEW is the value of `f90-ts-toc--buffer-view-state', or nil to go to the top.
Point is never left in the header."
  (goto-char (point-min))
  (when-let* ((line (car view)))
    (forward-line (1- line)))
  (goto-char (max (point) (f90-ts-toc--buffer-body-start)))
  (when win
    (set-window-point win (point))
    ;; the filter may have made the buffer shorter than the old view
    (when-let* ((start-line (cdr view))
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
if `f90-ts-toc-filter-dim' is non-nil, all are shown and the ones not matching
the filter are dimmed.
If KEEP-VIEW is non-nil, restore the line of point and the first visible line
afterwards, so that re-rendering the same source does not scroll the panel."
  (let* ((inhibit-read-only t)
         (win  (get-buffer-window (current-buffer) 'visible))
         (view (and keep-view (f90-ts-toc--buffer-view-state win)))
         (f90-ts-toc--render-width  (f90-ts-toc--buffer-text-width win))
         (f90-ts-toc--render-regexp (f90-ts-toc--filter-pattern))
         (f90-ts-toc--render-dim    (and f90-ts-toc-filter-dim
                                         f90-ts-toc--render-regexp))
         (f90-ts-toc--render-highlight (and f90-ts-toc--filter-typing
                                            f90-ts-toc--render-regexp))
         (f90-ts-toc--render-refs-available (f90-ts-toc--refs-available-p))
         (nodes (if (and f90-ts-toc--render-regexp
                         (not f90-ts-toc--render-dim))
                    (f90-ts-toc--filter-nodes tree-nodes
                                              f90-ts-toc--render-regexp)
                  tree-nodes)))
    (setq f90-ts-toc--buffer-rendered-width f90-ts-toc--render-width)
    (f90-ts-toc--buffer-reset-position-marks)
    (remove-overlays (point-min) (point-max) 'f90-ts-toc-jump-history t)
    (erase-buffer)
    (f90-ts-toc--buffer-render-header)
    (f90-ts-toc--buffer-render-nodes nodes 0)
    (f90-ts-toc--buffer-restore-view view win)
    (f90-ts-toc--buffer-apply-jump-margin)
    (f90-ts-toc--buffer-update-jump-history-marks)
    (f90-ts-toc--buffer-update-diagnostic-marks)
    (f90-ts-toc--buffer-show-busy)))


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
module, its variables, subroutines and types) are the confined ones, see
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
        f90-ts-toc--buffer-source-tick        nil
        f90-ts-toc--buffer-project-key        nil
        f90-ts-toc--buffer-project-function   nil
        f90-ts-toc--buffer-nodes              nil
        f90-ts-toc--buffer-rendered-name      nil
        f90-ts-toc--buffer-restriction        nil
        f90-ts-toc--buffer-confine-cache      nil
        f90-ts-toc--buffer-last-sync-pos      nil
        f90-ts-toc--buffer-drawn-registers    nil)
  (f90-ts-toc--buffer-update-dimming))


(defun f90-ts-toc--buffer-update (src)
  "Rebuild the toc buffer from the f90-ts source buffer SRC and return it.
This only fills the buffer, and might adjust point.  It does not display it."
  (let* ((tree-nodes (with-current-buffer src
                       (save-restriction
                         (widen)
                         (f90-ts-toc--buffer-from-sparse-tree
                          (f90-ts-toc--tree-build)))))
         (tick       (buffer-chars-modified-tick src))
         (toc-buf    (get-buffer-create f90-ts-toc--buffer-name)))
    (with-current-buffer toc-buf
      ;; only on first creation, otherwise defvar-local variables are deleted
      (unless (derived-mode-p 'f90-ts-toc-mode)
        (f90-ts-toc-mode))
      (let ((same-source (eq src f90-ts-toc--buffer-source)))
        ;; every source buffer has its own filter
        (unless same-source
          (f90-ts-toc--load-filter src))
        (setq f90-ts-toc--buffer-source      src
              f90-ts-toc--buffer-source-tick tick
              f90-ts-toc--buffer-nodes       tree-nodes)
        (f90-ts-toc--buffer-refs-prune tree-nodes)
        (f90-ts-toc--buffer-render tree-nodes same-source)
        (f90-ts-toc--buffer-apply-confine)))
    toc-buf))


;;;-----------------------------------------------------------------------------
;;; toc buffer: references (xref)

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
The double-click is bound to `ignore' on purpose: `<mouse-1>' fires first and
toggles, and the following `<double-mouse-1>' would toggle back, so the net
effect of a double-click would be no change."
  :parent f90-ts-toc-mode-map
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


(defun f90-ts-toc--referenceable-p (kind name)
  "Return non-nil if an entry of KIND with NAME can have references.
The `contains' separator and unnamed (abstract) interfaces are not
referenceable, since their marker does not sit on an identifier."
  (and name
       (not (string-empty-p name))
       (not (equal kind "contains"))
       (not (and (equal kind "interface")
                 (equal name "abstract")))))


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


(defun f90-ts-toc--refs-add-indicator (line indicator key)
  "Return LINE with the reference INDICATOR appended for KEY.
The indicator gets its own keymap and face so that clicks on it toggle the
references instead of previewing the entry.  It is dimmed if the cached
references are stale."
  (let ((part (propertize
               (concat " " indicator)
               'keymap               f90-ts-toc--indicator-map
               'mouse-face           'highlight
               'face                 (if (f90-ts-toc--refs-stale-p key)
                                         'f90-ts-toc-dimmed-face
                                       'f90-ts-toc-indicator-face)
               'help-echo            (f90-ts-toc--refs-indicator-help key)
               'f90-ts-toc-indicator t
               'f90-ts-toc-key       key)))
    (concat line part)))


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


(defun f90-ts-toc--refs-enclosing-pos-aux (nodes pos)
  "Return the best enclosing reference among NODES at POS."
  (cl-reduce
   (lambda (best n)
     (if (f90-ts-toc--kind-hidden-p
          (f90-ts-toc-buffer-node-kind n))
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
            (f90-ts-toc-buffer-node-children n) pos))))))
   nodes
   :initial-value nil))


(defun f90-ts-toc--refs-enclosing-pos (nodes pos)
  "Return the name of the innermost node in NODES whose span encloses POS.
Return nil if no such node exists.  Nodes hidden by the display options
are skipped, since the innermost visible structure gives the label we want.
Entries made from a single statement, like variables, are skipped as well: a
reference in the declaration of a dummy argument belongs to the procedure."
  (car (f90-ts-toc--refs-enclosing-pos-aux nodes pos)))


(defun f90-ts-toc--refs-enclosing (nodes src line &optional column)
  "Return the name of the innermost node in NODES enclosing source LINE/COLUMN.
SRC is the source buffer.  COLUMN (default 0) is added to the start of the
line before the span check, since node spans are trimmed to the actual
definition text and a reference at the start of an indented procedure line (such
as `type(t) function f(x)') would otherwise resolve to its parent.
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
  "Return a hidden buffer with a Fortran parser holding the contents of FILE.
Return nil if FILE cannot be read or parsed; no buffer is left behind then.
The buffer runs no mode hooks.  The caller has to kill it."
  (when (and (treesit-language-available-p 'fortran)
             (file-readable-p file))
    (let ((buf (generate-new-buffer " *f90-ts-toc-scratch*" t)))
      (condition-case nil
          (with-current-buffer buf
            (insert-file-contents file)
            (treesit-parser-create 'fortran)
            buf)
        (error (kill-buffer buf)
               nil)))))


(defun f90-ts-toc--parsed-buffer (file)
  "Return a buffer with a Fortran parser holding the contents of FILE, or nil.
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


(defun f90-ts-toc--use-statement-p (item)
  "Return non-nil if ITEM refers to a use statement import."
  (f90-ts-toc--ref-statement-p
   item
   (lambda (n) (f90-ts--node-type-p n "use_statement"))))


(defun f90-ts-toc--end-statement-p (item)
  "Return non-nil if ITEM lies in an end statement.
Examples are `end subroutine s' and `end type t', which repeat the name of
the declaration and are no real references."
  (f90-ts-toc--ref-statement-p
   item
   (lambda (n)
     (string-match-p "\\`end_.*_statement\\'" (treesit-node-type n)))))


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
         (not (f90-ts-toc--use-statement-p item))
         (not (f90-ts-toc--end-statement-p item)))))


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
Drop the declaration itself, end statement and use statement lines.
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
;;; toc buffer: interaction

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


(defun f90-ts-toc--jump-register-chars ()
  "Return the validated, de-duplicated list of jump-history register chars.
The value of `f90-ts-toc-jump-register-chars' as a list of characters, with the
ones not usable as register names dropped, see `f90-ts-toc--register-char-p',
and duplicates removed (keeping the first occurrence).  A string or a list is
accepted.  Return nil if the result is empty, which disables the feature, or
if `f90-ts-toc-use-jump-registers' is nil.  All the rest of the feature,
that is recording, drawing and the margin, depends on this function."
  (when (and f90-ts-toc-use-jump-registers
             (sequencep f90-ts-toc-jump-register-chars))
    (cl-remove-duplicates
     (cl-remove-if-not #'f90-ts-toc--register-char-p
                       (append f90-ts-toc-jump-register-chars nil))
     :from-end t)))

(defun f90-ts-toc--jump-chars-changed ()
  "Update the toc buffer, if there is one, after the register settings changed.
This is the `:set' function of `f90-ts-toc-jump-register-chars' and
`f90-ts-toc-use-jump-registers'."
  (when-let* ((toc (get-buffer f90-ts-toc--buffer-name)))
    (with-current-buffer toc
      (f90-ts-toc--buffer-apply-jump-margin)
      (f90-ts-toc--buffer-rerender t))))


(defun f90-ts-toc--span-minus (span subspans)
  "Return the ranges of SPAN = (BEG . END) not covered by SUBSPANS.
The result is a list of (BEG . END) in ascending order, with exclusive ends.
SUBSPANS is a list of spans in any order, which may overlap or reach outside of
SPAN.  The result is nil if SUBSPANS cover SPAN."
  (let ((beg (car span))
        (end (cdr span)))
    (cl-loop
     with sorted = (sort (copy-sequence subspans)
                         (lambda (a b)
                           (< (car a)
                              (car b))))
     for sub in (append sorted (list (cons end end)))
     ;; pos: end of everything covered before SUB
     for pos = beg then (max pos (cdr prev))
     for prev = sub
     for stop = (min (car sub) end)
     when (< pos stop)
     collect (cons pos stop))))


(defun f90-ts-toc--span-line-start (marker span)
  "Return the start of the first source line of SPAN.
MARKER is the marker of an entry in the source buffer, whose restriction is
ignored.  Without a live source buffer it is the start of SPAN.  This is the
counterpart of `f90-ts-toc--span-line-end'."
  (if (not (and (markerp marker) (marker-buffer marker)))
      (car span)
    (with-current-buffer (marker-buffer marker)
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (car span))
          (min (car span)
               (line-beginning-position)))))))


(defun f90-ts-toc--span-line-end (marker span)
  "Return the exclusive end of the last source line of SPAN.
MARKER is the marker of an entry in the source buffer, whose restriction is
ignored.  Without a live source buffer it is the end of SPAN.  This is the
counterpart of `f90-ts-toc--span-line-start'."
  (if (not (and (markerp marker) (marker-buffer marker)))
      (cdr span)
    (with-current-buffer (marker-buffer marker)
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (max (car span) (1- (cdr span))))
          (max (cdr span) (1+ (line-end-position))))))))


(defun f90-ts-toc--entry-share-span (lines span)
  "Return the part of SPAN which belongs to the entry on the first of LINES.
For the kinds in `f90-ts-toc--non-struct-kinds' several entries share the span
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
a reference line or the separator before the contained procedures.  The lines
shown are what counts: an entry the filter or the display options hide does not
take its span away from the entry above it.  Entries which share the span of one
statement, like variables, split it, see `f90-ts-toc--entry-share-span'."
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


(defun f90-ts-toc--ranges-contain-p (ranges pos)
  "Return non-nil if POS is in one of RANGES, a list of (BEG . END).
The end of a range is exclusive."
  (cl-some (lambda (r)
             (and (<= (car r) pos)
                  (< pos (cdr r))))
           ranges))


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


(defun f90-ts-toc--jump-registers (buffer)
  "Return the registers with a position in BUFFER, the best one first.
The elements are (CHAR POS CLASS).  Only registers with a marker are taken,
see `f90-ts-toc--register-marker', the others are not positions.  CLASS is 0
for a char of `f90-ts-toc-jump-register-chars' and 1 for any other register.
The list is sorted by class, then position, then char, so the first element in
a range is the one to show.  Return nil if the feature is disabled or BUFFER
is not live.  The registers are global, so this is the same whichever buffer
is current."
  (when-let* ((chars (f90-ts-toc--jump-register-chars))
              ((buffer-live-p buffer)))
    (sort (cl-loop
           for (char . val) in register-alist
           for marker = (f90-ts-toc--register-marker val)
           when (and (characterp char)
                     marker
                     (eq (marker-buffer marker) buffer))
           collect (list char (marker-position marker)
                         (if (memq char chars) 0 1)))
          ;; TODO: put into helper function
          (lambda (a b)
            (or (< (nth 2 a) (nth 2 b))
                (and (= (nth 2 a) (nth 2 b))
                     (or (< (nth 1 a) (nth 1 b))
                         (and (= (nth 1 a) (nth 1 b))
                              (< (car a) (car b))))))))))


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
is disabled."
  (when-let* ((chars  (f90-ts-toc--jump-register-chars))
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
;;; toc buffer: sync of point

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


(defun f90-ts-toc--buffer-associated-line (pos)
  "Return the start of the toc buffer line associated with source position POS.
Must be called with the toc buffer as current buffer.  Return nil if the toc
buffer has no entries.

For non-variable entries the associated entry is the closest one whose
marker position is on or before the line of POS.  Entries of the kinds in
`f90-ts-toc--non-struct-kinds' only count if they are on the same source line
as POS.  Among those, the entry is selected if POS is >= the marker position,
except for the first one on the line which also captures positions before it on
that line.  If `f90-ts-toc-include-doc-comments' is non-nil, the doc comments
before a structure belong to its entry, so a position there is associated with
this entry.  See `f90-ts-toc--associated-entry'."
  (f90-ts-toc--associated-entry
   (cl-loop
    for (bol . props) in (f90-ts-toc--lines (f90-ts-toc--buffer-body-start))
    for marker = (plist-get props 'f90-ts-toc-marker)
    when marker
    collect (f90-ts-toc--association-item
             bol marker
             (plist-get props 'f90-ts-toc-doc)
             (plist-get props 'f90-ts-toc-kind)))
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
end of the buffer.  Must be called with the toc buffer as current buffer."
  (or (car (cl-find-if
            (lambda (line)
              (when-let* ((marker (f90-ts-toc--line-get line 'f90-ts-toc-marker)))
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


(defun f90-ts-toc--buffer-apply-jump-margin ()
  "Set the right margin of the toc buffer to fit the jump-history chars.
When `f90-ts-toc-jump-register-chars' is non-nil, reserve one column in the
right margin for the chars drawn by
`f90-ts-toc--buffer-update-jump-history-marks'; otherwise use no margin.  The
left margin is always cleared: a leftover left margin (for example left over
from an earlier version that used the left margin) would shift the entry text
right and strand the chars on the left, so it must be reset to zero here
rather than echoed back.  Since `window-body-width' excludes the margin,
reserving the right column also shortens the available text width of every
line by one while any chars are set.  Windows already showing the buffer are
updated with `set-window-margins' so the change is visible at once.  Must be
called with the toc buffer as current buffer."
  (let ((want (if (f90-ts-toc--jump-register-chars) 1 0)))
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


(defun f90-ts-toc--identifier-range (marker)
  "Return the range (BEG . END) of the identifier at MARKER, or nil.
MARKER is the marker of an entry in the source buffer, which points to the start
of its name.  The restriction of the source buffer is ignored."
  (when (and (markerp marker) (marker-buffer marker))
    (with-current-buffer (marker-buffer marker)
      (save-excursion
        (save-restriction
          (widen)
          (goto-char marker)
          (let ((beg (point)))
            (skip-chars-forward "[:alnum:]_")
            (and (> (point) beg)
                 (cons beg (point)))))))))


(defun f90-ts-toc--diagnostic-range (kind marker span)
  "Return the source range (BEG . END) to look for diagnostics of an entry.
That is SPAN, except if KIND is in `f90-ts-toc--non-struct-kinds'.  For
non-struct kinds several entries can share the span of their statement, so a
diagnostic of one of them would mark all (for example several variables in
a declaration statement).  For them it is the identifier at MARKER, if there
is one."
  (or (and (f90-ts-toc--non-struct-kind-p kind)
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
removed first.  Nothing is drawn while the feature is disabled.  Must be
called with the toc buffer as current buffer."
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
       do (f90-ts-toc--buffer-make-jump-mark (car (car tail)) (car reg))))))


(defun f90-ts-toc--buffer-between-mark-line (pos)
  "Return the start of the line that gets the in between mark for POS, or nil.
POS is a source position whose entry the filter hides, see
`f90-ts-toc--buffer-hidden-position-p'.  The line is the one above where POS
would be, see `f90-ts-toc--buffer-position-line', and nil if there is no line
above it.  A hidden position line can land on a reference line of the previous
expanded entry (it has no `f90-ts-toc-marker'); then the entry line itself is
used, so that the mark sits on it, but never a line of the header.  With no
entry line above, the last header line is used.  Must be called with the toc
buffer as current buffer."
  (let ((bol   (f90-ts-toc--buffer-position-line pos))
        (start (f90-ts-toc--buffer-body-start)))
    (when (> bol (point-min))
      (or (car (cl-find-if
                (lambda (line)
                  (f90-ts-toc--line-get line 'f90-ts-toc-marker))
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
at point if it still exists.
If CACHED is non-nil and the source buffer is unchanged, the nodes of the last
render are used instead of building them again, see
`f90-ts-toc--buffer-nodes-current-p'.  That is fast enough to be done for every
key typed into the filter."
  (when (buffer-live-p f90-ts-toc--buffer-source)
    (let* ((marker (f90-ts-toc--buffer-marker-at-point))
           (pos    (and marker (marker-position marker))))
      (if (and cached
               (f90-ts-toc--buffer-nodes-current-p))
          (progn
            (f90-ts-toc--buffer-render f90-ts-toc--buffer-nodes t)
            (f90-ts-toc--buffer-apply-confine))
        (f90-ts-toc--buffer-update f90-ts-toc--buffer-source))
      (f90-ts-toc--buffer-sync-now pos (f90-ts-toc--buffer-source-point)))))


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
      (setq f90-ts-toc--tree-cache-root nil))
    ;; stale references are refetched lazily, see
    ;; `f90-ts-toc--refs-schedule-refresh-if-stale'
    (f90-ts-toc--project-changed (f90-ts-toc--project-key src))
    (f90-ts-toc--buffer-rerender)
    (f90-ts-toc--refs-schedule-refresh-if-stale)))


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
;;; toc buffer: transient menu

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
  [["Entry"
    ("RET" "Jump to entry"    f90-ts-toc-buffer-jump)
    ("SPC" "Preview entry"    f90-ts-toc-buffer-preview :transient t)
    ("TAB" "Toggle references" f90-ts-toc-buffer-toggle-refs :transient t)
    ("<backtab>" "Collapse all references" f90-ts-toc-buffer-collapse-all-refs :transient t)
    ("n"   "Next line"        next-line :transient t)
    ("p"   "Previous line"    previous-line :transient t)]
   ["Node"
    ("m"   "Mark/unmark"      f90-ts-toc-buffer-mark-node)
    ("M"   "Mark/unmark with doc comments"
     f90-ts-toc-buffer-mark-node-with-doc)
    ("c"   "Comment/uncomment" f90-ts-toc-buffer-comment-node)
    ("C"   "Comment/uncomment (custom prefix)"
     f90-ts-toc-buffer-comment-node-custom)
    ("w"   "Narrow/widen"     f90-ts-toc-buffer-narrow-node)
    ("D"   "Delete registers in span"
     f90-ts-toc-buffer-delete-registers :transient t)]]
  [["Options"
    ("v" (lambda ()
           (f90-ts-toc--transient-state "Variables" f90-ts-toc-show-variables))
     f90-ts-toc-buffer-toggle-variables :transient t)
    ("i" (lambda ()
           (f90-ts-toc--transient-state
            "Interfaces" f90-ts-toc-show-interface-blocks))
     f90-ts-toc-buffer-toggle-interface-blocks :transient t)
    ("d" (lambda ()
           (f90-ts-toc--transient-state
            "Preceding doc comments" f90-ts-toc-include-doc-comments))
     f90-ts-toc-buffer-toggle-doc-comments :transient t)
    ("a" (lambda ()
           (f90-ts-toc--transient-state
            "Abbreviated labels" f90-ts-toc-abbreviate-labels))
     f90-ts-toc-buffer-toggle-abbreviations :transient t)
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
            "Registers" f90-ts-toc-use-jump-registers))
     f90-ts-toc-buffer-toggle-registers :transient t)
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
           (f90-ts-toc--transient-state "Dim filtered" f90-ts-toc-filter-dim))
     f90-ts-toc-buffer-toggle-filter-dim :transient t)
    ("x"   "Clear filter"     f90-ts-toc-buffer-filter-clear :transient t)]
   ["Panel"
    ;; moving the panel deletes and recreates its window: close the menu
    ("s" (lambda ()
           (f90-ts-toc--transient-state
            "Side" (format "[%s]" f90-ts-toc-buffer-side)))
     f90-ts-toc-buffer-toggle-side)
    ("g"   "Refresh"          f90-ts-toc-buffer-refresh :transient t)
    ("q"   "Quit panel"       f90-ts-toc-buffer-quit)]])


;;;-----------------------------------------------------------------------------
;;; toc buffer: background timer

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
      (f90-ts-toc--buffer-show-busy)))
  (f90-ts-toc--refs-close-peek-window))


(defun f90-ts-toc--stop ()
  "Stop all background activity of the toc buffer.
Cancel the timers and stop tracking edits in f90-ts buffers."
  (f90-ts-toc--cancel-timers)
  (f90-ts-toc--tracking-disable))


(defun f90-ts-toc--start ()
  "Start or restart the background activity of the toc buffer.
The idle timer drives switching, refreshing and syncing of the toc buffer.
Edits of all f90-ts buffers are tracked to detect stale reference lists."
  (f90-ts-toc--cancel-timers)
  (f90-ts-toc--tracking-enable)
  (setq f90-ts-toc--timer
        (run-with-idle-timer f90-ts-toc-buffer-idle-delay t
                             #'f90-ts-toc--tick)))


(defun f90-ts-toc--followed-window (toc-buf)
  "Return window showing the f90-ts buffer, which panel TOC-BUF should follow.
That is the selected window if it shows a f90-ts buffer.  If the selected window
is the panel itself, it is the f90-ts window which was selected last.  Without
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
                         (with-current-buffer (window-buffer w)
                           (derived-mode-p 'f90-ts-mode))))
                  (window-list nil 'no-minibuf))
                 (lambda (w1 w2)
                   (> (window-use-time w1)
                      (window-use-time w2))))))
     ((and (not (f90-ts-toc--peek-window-p win))
           (with-current-buffer buf (derived-mode-p 'f90-ts-mode)))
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


(defun f90-ts-toc--rerender-if-width-stale (toc-buf)
  "Render TOC-BUF again if its window was resized.
Shortened names and the filter line must fit the new width."
  (when-let* ((win (get-buffer-window toc-buf 'visible))
              ((f90-ts-toc--width-stale-p toc-buf win)))
    (with-current-buffer toc-buf
      (f90-ts-toc--buffer-rerender))))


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
      ;; backend changed (like eglot connected)
      ;; TODO: do we need in-panel check?
      ;;(when (and (not in-panel) (buffer-live-p buf))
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
up on its own.  The timer cancels itself once the toc buffer is gone."
  (condition-case-unless-debug err
      (let ((toc-buf (get-buffer f90-ts-toc--buffer-name)))
        (if (not (buffer-live-p toc-buf))
            (f90-ts-toc--stop)
          (when (get-buffer-window toc-buf 'visible)
            (f90-ts-toc--update-visible toc-buf)
            (f90-ts-toc--refresh-register-marks toc-buf)
            (f90-ts-toc--refresh-diagnostic-marks toc-buf))))
    (error
     (f90-ts-toc--stop)
     (message "f90-ts-toc: background update stopped: %s"
              (error-message-string err)))))


;;;-----------------------------------------------------------------------------
;;; toc buffer: mode and entry points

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
  ;; no background activity without a toc buffer
  (add-hook 'kill-buffer-hook #'f90-ts-toc--stop nil t)
  ;; walking: moving point to a dimmed line narrows to its structure
  (add-hook 'post-command-hook #'f90-ts-toc--buffer-walk nil t)
  ;; the header is not selectable; this must run before walking
  (add-hook 'post-command-hook #'f90-ts-toc--buffer-keep-off-header -50 t)
  ;; dimmed filtered entries are skipped by motion; this must run before
  ;; walking, too
  (add-hook 'pre-command-hook #'f90-ts-toc--buffer-remember-line nil t)
  (add-hook 'post-command-hook #'f90-ts-toc--buffer-skip-dimmed -40 t)
  (f90-ts-toc--buffer-apply-jump-margin))


(defun f90-ts-toc--buffer-show (toc-buf)
  "Display TOC-BUF in a side window unless it is visible already.
The side is given by `f90-ts-toc-buffer-side'.  Return the window."
  (or (get-buffer-window toc-buf 'visible)
      (display-buffer
       toc-buf
       `(display-buffer-in-side-window
         (side . ,f90-ts-toc-buffer-side)
         (window-width . ,f90-ts-toc-buffer-width)
         (preserve-size . (t . nil))))))


;;;###autoload
(defun f90-ts-toc-buffer-open ()
  "Open (or refresh) the F90-TS TOC side panel for the current buffer."
  (interactive)
  (unless (derived-mode-p 'f90-ts-mode)
    (user-error "Not a F90-TS source buffer, toc buffer not available"))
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

  (when-let* ((toc-buf (get-buffer f90-ts-toc--buffer-name)))
    (if-let* ((win (get-buffer-window toc-buf 'visible)))
        (quit-window t win)
      (kill-buffer toc-buf)))
  ;; the filter belongs to the source buffer and stays there
  (f90-ts-toc--stop))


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


;;;-----------------------------------------------------------------------------

(provide 'f90-ts-toc)

;;; f90-ts-toc.el ends here
