# f90-ts-mode

Tree-sitter-based major mode for editing Fortran (Fortran 90 / 2003 and
newer) in free source form in Emacs. It requires Emacs 29+.

The mode is inspired by f90-mode in Emacs core. Alongside modern
Tree-sitter-based functionality, it aims to provide and enhance features
such as smart end completion and region commenting that have made f90-mode
productive and enjoyable to use.

This project is under active [development](#roadmap).
For a comprehensive overview see [MANUAL.md](MANUAL.md).

### Changelog (recent)

**12-2026**
- Indentation and smart end completion for code behind openmp sentinels
  fixed. This requires rather possibly extensive blanking and restoring
  of sentinels (parsed as comments) to make the code after sentinels
  visible to the tree-sitter parser, indentation and completion machinery.
- Joining within continued openmp statements fixed.  Openmp statements are
  plain comments, hence some corner cases are not dealt with properly,
  see `f90-ts--join-action-openmp-amp-pos` for known problems.
- Protection for toc side panel against window deletion added.
- Performance issue in smart end completion queries fixed.  With the fix
  the indentation test cases run 4x faster.
- `f90-ts-toc` prepared for moving into a separate package independent of
  fortran and usable with other languages as well.  This includes:
  * TOC buffer from \"F90-TS TOC\" to \"tree-toc\" renamed
  * TOC implementation refactored to decouple language and tree-sitter
    layer from toc implementation.
  * Abstract concepts which generalise to other languages introduced (like
    expanded span as a generalisation to doc comments).
  * Language backends of the toc loaded only on demand, see the option
    `f90-ts-toc-backend-features`.  It lists the Fortran backend by default.
    `f90-ts-mode` does not know about the toc backends any more, and the
    Fortran backend declares the functions of `f90-ts-mode` it uses instead
    of requiring them.
  * Many minor details fixed or improved.
  * Some defcustom and defface variables renamed, removed and changed,
    for example:
    + `f90-ts-toc-contains-label` renamed to
      `f90-ts-toc-fortran-contains-label`,
    + `f90-ts-toc-show-variables` and
      `f90-ts-toc-show-interface-procedures` removed,
    + `f90-ts-toc-abbreviate-labels` changed to `f90-ts-toc-label-style`,
      and `f90-ts-toc-short-labels` integrated into language backend.
- Text scaling within toc buffer added. This decouples the column width
  provided by `f90-ts-toc-buffer-width` (in normal text size) from the
  text size used for the toc text.  The scale factor is provided by
  `f90-ts-toc-text-scale-ratio` and can be customized.
- Customizable toc separators added (example: a special comment line
  separating the implementation of different derived types within the
  same module, see `f90-ts-toc-fortran-separators`.
- The whole TOC tree made properly foldable. This replaces awkward options
  for variables and interfaces.
- Single char symbol option for entry kinds in TOC added, see
  `f90-ts-toc-fortran-labels` and `f90-ts-toc-label-style`.
- Flymake diagnostics markers added to TOC side panel.
- History tracking via registers (`jump-to-register`) and markers added to TOC side panel.
- Project-aware `xref` provided references added to TOC side panel.
- Filter option added to TOC side panel.

**11-2026**
- Alignment of rhs-operands in operator expressions added.
- Support for tree-sitter core 0.22.6 (for example used by Debian) added.
  The bugs within the core library and particularly this version are a
  nightmare and some workarounds might be pretty slow. See
  `f90-ts--indent-full-reparse` for more details. Please report any problems!
- Alignment rules added for:
  * io item lists,
  * result keyword for functions,
  * extent_specifier for array ranges,
  * do concurrent statement,
  * use, public and private statements and
  * procedure and generic binding lists.
- Indentation for old-style labelled do loops added.
- Syntax highlighting for keywords goto and continue, and for label
  references added.
- Header in TOC buffer added which shows the name of the associated buffer.
- Abbrev expansion at start of `f90-ts-indent-and-complete-line` added.
  In particular, TAB-based indentation and completion functions also check
  for abbrev expansion.
- Function `f90-ts-install-grammar` added to provide a pinned grammar
  tested against this version.
- Mode adjusted to finally merged grammar variant of the string_literal
  patch set.  Update grammar to avoid broken setup!
- Mode adjusted to grammar changes concerning `block_label_start_expression`.
- Support for abbreviations through abbrev-mode and transient menu added.
  New abbrevs can be added via defcustom `f90-ts-extra-abbrevs`.
- Alignment rules for case statements of select case blocks added.
- Alignment rules for trailing comments within continued lines as well as
  those following a statement added.

**10-2026**
- Extend/reduce variants for mark region operations based on siblings
  (first, last, previous, next) added.
- Package f90-ts-nav replaced by improved f90-ts-toc providing a side panel
  with a table of content of a f90 buffer, see `MANUAL.md` for details.  This
  optional package requires its own use-package statement.
- Alignment rules for improved indentation of variable declarations with
  initialisation added.
- Infinite loop caused by `f90-ts-indent-delete-trailing-whitespace` fixed.
  This happened if region ended at last line without a trailing newline.
- Right-align-at-comma options for array literals added,
  see `f90-ts-indent-array-align`.
- Changes required by updates to the proposed string_literal branch added.
- Support for new keyword `non_recursive` added (requires new grammar).
- Support for new grammar version with a different tree structure in some
  type related statements (allocate, select type) added.  Both new and old
  grammar CST variants are supported.
- Prefix of ERT test names shortened `f90-ts-mode-test--` (no distinction
  between std and extra anymore).
- Transient menu restructured and decomposed.
- Support for hideshow and outline added.


## Overview

f90-ts-mode provides a modern Fortran editing experience using Tree-sitter,
including syntax highlighting, indentation, navigation, and structural editing features.

### Features

- Almost all statements up to F2023
- Syntax highlighting (font lock faces)
- Indentation of lines, regions, multiline statements and structure blocks
- Alignment for multiline statements with rotation and other options
- Smart end completion
- Configurable leading ampersand and statement label positions
- Break line with automatic continuation and comment starters for comment lines
- Join with previous and next line
- Fill and rebalance operations for lines or regions (with rightmost breakpoint
  selection or interactive break and join session)
- Region selection based on tree-sitter nodes
- (Un)commenting regions with configurable prefixes and indentation rules
- Special comments like doc strings and separators
  (syntax highlighting and indentation options)
- Keyword highlighting in comments (like TODO, Remark etc.)
- OpenMP and preprocessor directives
- Coarray keywords and statements
- Imenu and a Fortran menu in the menu bar
- Navigation (defun, things, Xref)
- TOC side panel to show interactive table of content for a source buffer,
  with language backends for Fortran and Python
  (see [optional package](#4-enable-optional-packages))
- LSP server support (tested with: fortls, eglot, lsp-mode, flymake, eldoc) and
  integration with TOC (references and diagnostics)
- Hideshow, outline and treesit-fold support
- Abbreviations via abbrev-mode or via a transient menu

## Keybindings

The mode provides direct keybindings for the most frequent operations like indentation with `TAB`
and a **transient popup** for discoverability of all commands:

| Key                            | Description                            |
|--------------------------------|----------------------------------------|
| `C-c C-f`                      | Open the transient command popup       |
| `<tab>`                        | Indent and complete line               |
| `C-<tab>`                      |  Indent and complete statement (block) |
| `<backtab>` (shift `<tab>`)    | Indent and complete line variant 2     |
| `C-S-<iso-lefttab>` (Linux)    | Indent and complete line variant 3     |
| `C-<backtab>`       (Windows?) | Indent and complete line variant 3     |
| `C-<return>`                   | Break line                             |
| `C-c ;`                        | Comment region (default prefix)        |
| `C-c '`                        | Comment region (custom prefix)         |
| `C-`                           | Transient menu for abbreviations       |

Pressing `C-c C-f` opens a transient popup, grouping all major commands by category.

For the full keybinding reference see the
[Keybindings section in the manual](MANUAL.md#keybindings).


## Installation

This mode requires **Emacs 29+** and a compatible Tree-sitter Fortran grammar and compatible
shared core libraries.

The mode is tested in CI (Ubuntu 24.04) with the following combinations, each against the `master`
branch and the compatibility tag of the grammar fork (see below):

| Emacs | tree-sitter library | grammar ABI |
|-------|---------------------|-------------|
| 29.1  | 0.20.8              | 14          |
| 29.3  | 0.20.8              | 14          |
| 30.1  | 0.22.6              | 14          |
| 30.1  | 0.24.7              | 14          |
| 30.1  | 0.25.10             | 15          |
| 30.2  | 0.24.7              | 14          |
| 30.2  | 0.25.10             | 15          |
| 31.1  | 0.26.11             | 15          |

The grammar ABI must lie within the range supported by the tree-sitter library linked into Emacs.
But expect possible glitches with non-tested versions (like in between tree-sitter libraries).

Detailed technical requirements and troubleshooting can be found
in [MANUAL.md](MANUAL.md#installation).

The mode can be installed through melpa as outlined below.
Alternatively, the repository can be cloned and setup by hand.
For more details see [MANUAL.md](MANUAL.md#installation).

Installation steps are:

1. Install a compatible Tree-sitter Fortran grammar.

The mode relies on the `tree-sitter-fortran` grammar.

There is pinned version in "https://github.com/mscfd/tree-sitter-fortran" tagged with `emacs-f90-ts-mode-v0.7.x`.
It can be installed by executing `M-x f90-ts-install-grammar`.

If more control is desired, register the grammar repository in Emacs:

```elisp
(setq treesit-language-source-alist
      (append treesit-language-source-alist
              '((fortran "https://github.com/stadelmanma/tree-sitter-fortran"))))
```
Grammar versions tested with f90-ts-mode are tagged. Use matching version (like emacs-f90-ts-mode-0.7.x for 0.7.x
versions for the mode) if problems occur:
```elisp
(setq treesit-language-source-alist
      (append treesit-language-source-alist
              '((fortran "https://github.com/mscfd/tree-sitter-fortran" "emacs-f90-ts-mode-v0.7.x"))))
```

Then compile and install it once with:

```elisp
M-x treesit-install-language-grammar RET fortran RET
```


2. Install the mode from melpa via package-install

Install the f90-ts-mode package via `package-install`.


3. Enable the mode

The mode can be activated by `M-x f90-ts-mode`.
To enable it automatically, add a use-package section to init.el.
Below is an example with custom keybindings.
It will automatically be loaded when opening a file with extension `.f90`.

```elisp
(use-package f90-ts-mode
  :ensure t
  :mode ("\\.f90\\'" . f90-ts-mode)

  :init
  (require 'treesit)

  ;; uncomment if Imenu entry in menu bar is desired
  ;; :hook (f90-ts-mode . (lambda () (imenu-add-to-menubar "Imenu")))

  ;; uncomment to switch on a minor mode automatically
  ;; :hook (f90-ts-mode . hs-minor-mode)
  ;; :hook (f90-ts-mode . outline-minor-mode)
  ;; :hook (f90-ts-mode . abbrev-mode)

  :config
  (message "f90-ts-mode loaded")

  :bind (;; mode-specific bindings, adjust to your needs
         :map f90-ts-mode-map
         ;; transient popup (additional shorter binding to "C-c C-f")
         ("A-<up>"        . #'f90-ts-transient)
         ;; examples for shortcuts
         ("A-<return>"    . #'f90-ts-break-line)
         ("C-<return>"    . #'f90-ts-shift-line-break)
         ("A-<backspace>" . #'f90-ts-join-line-prev)
         ("A-<delete>"    . #'f90-ts-join-line-next)
         ("A-l"           . (lambda () (interactive)
                              (let ((f90-ts-fill-select-breakpoint-by 'interactive))
                                (f90-ts-fill-at-line))))

         ("A-\\"          . #'f90-ts-mark-region-enlarge)
         ("A-0"           . #'f90-ts-mark-region-shrink-child-first)
         ("A-9"           . #'f90-ts-mark-region-shrink-child-last)
         ("A-{"           . #'f90-ts-mark-region-first-sibling)
         ("A-["           . #'f90-ts-mark-region-prev-sibling)
         ("A-]"           . #'f90-ts-mark-region-next-sibling)
         ("A-}"           . #'f90-ts-mark-region-last-sibling)))
```

4. Enable optional packages

A TOC side panel with a table-of-content tree (see [TOC buffer](MANUAL.md#toc-buffer)) can be
enabled by loading the optional package `f90-ts-toc`.

If installed through package manager like melpa, it can be loaded deferred.
There are two autoload functions, which appear in the transient or fortran menu
to start the TOC side panel:
```elisp
(use-package f90-ts-toc
  :defer t)
```

If installed locally via `load-path`, then the two autoload functions should be declared explicitly:
```elisp
(use-package f90-ts-toc
  ;; implies deferred loading
  :commands (f90-ts-toc-buffer-open
             f90-ts-toc-buffer-focus))
```


*Remark:*
The readme and manual documents can be easily loaded from github and opened via the fortran menu
or the transient popup keybinding.
For easily viewing `README.md` and `MANUAL.md` in a buffer instead of a browser,
install the package `markdown-mode`, whose view mode is used if installed.


## Customization

All options can be found under `M-x customize-group RET f90-ts` and its subgroups.
The group can also be reached via the Fortran menu added by the mode.


## Contributing

Contributions and feature requests are welcome. Please open an issue or pull request on GitHub.

When reporting a bug, please include a small code snippet, showing the issue or desired behaviour.


## Roadmap

There are a number of features still missing or incomplete.
The following list provides features planned for implementation (somewhat ordered by priority):

- Split off the TOC feature into a separate package (mostly prepared and already properly decoupled).
- Add rules for some remaining list contexts for alignment in continued lines.
- Fill operations with lower column width (before joining).
- Fill operation similar to `f90-fill-paragraph`. In conjunction with mark operations: determine interesting
  nodes within tree as region (like: statements, structure block, subroutine/function level).
- Support for (context-aware) `completion-at-point-function` (capf).
- Electric insert similar to `f90-electric-insert`.
