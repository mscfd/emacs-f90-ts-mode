;;; toc-nodes.el --- Node operation tests for the toc buffer of f90-ts-mode -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Martin Stein

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;;; Commentary:

;; Resource file with subtests for `f90-ts-toc', not meant to be loaded
;; directly.  It is registered in f90-ts-mode-test.el through
;; `f90-ts-mode-test--collection-register' and runs as a single ert test, with
;; one subtest per `f90-ts-mode-test-defsub' form below.
;;
;; These subtests check the operations on the node of a toc entry (mark,
;; narrow, comment), doc comments and spans, and the dimming and walking of toc
;; lines while the source is narrowed.  Most of them parse real source, see
;; `f90-ts-mode-test--toc-with-real'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'f90-ts-mode)
(require 'f90-ts-mode-test)
(require 'f90-ts-toc)
(require 'toc-common)


;;;-----------------------------------------------------------------------------
;; node operations: guards (no grammar needed)

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--mark-node-on-separator ()
  "The contains separator has a span, so it can be marked, like a variable."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-mode-test--toc-goto-line 4)          ; the contains separator
    (should (consp (f90-ts-toc--buffer-entry-span)))
    (f90-ts-toc-buffer-mark-node)
    (let ((beg (with-current-buffer src
                 (f90-ts-mode-test--toc-pos "contains"))))
      (should (equal (f90-ts-mode-test--toc-region-of src)
                     (cons beg (+ beg (length "contains"))))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--narrow-node-on-separator ()
  "On the separator, narrowing uses the structure the separator belongs to."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-mode-test--toc-goto-line 4)          ; the contains separator
    (f90-ts-toc-buffer-narrow-node)
    (with-current-buffer src
      ;; the module span is the whole buffer without the final newline
      (should (buffer-narrowed-p))
      (should (= (point-min) 1))
      (should (= (point-max) (buffer-size))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--narrow-node-on-variable ()
  "On a variable, narrowing uses the structure the entry belongs to."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-mode-test--toc-goto-line 2)          ; "var: a", belongs to module m
    (f90-ts-toc-buffer-narrow-node)
    (with-current-buffer src
      ;; the module span is the whole buffer without the final newline
      (should (buffer-narrowed-p))
      (should (= (point-min) 1))
      (should (= (point-max) (buffer-size))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--node-ops-refuse-modified-source ()
  "Spans are positions, so they are only used while the source is unchanged."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-mode-test--toc-goto-line 1)          ; module, has a span
    (should (consp (f90-ts-toc--buffer-entry-span)))
    (with-current-buffer src (goto-char (point-min)) (insert "! edit\n"))
    (let ((err (should-error (f90-ts-toc-buffer-mark-node) :type 'user-error)))
      (should (string-match-p "modified" (cadr err))))
    (should-error (f90-ts-toc-buffer-narrow-node) :type 'user-error)
    (should-error (f90-ts-toc-buffer-comment-node) :type 'user-error)
    ;; after the refresh the span is valid again
    (with-current-buffer f90-ts-toc--buffer-name (f90-ts-toc-buffer-refresh))
    (f90-ts-mode-test--toc-goto-line 1)
    (should (consp (f90-ts-toc--buffer-entry-span)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--toggle-doc-comments ()
  "Toggling doc comments flips `f90-ts-toc-include-doc-comments'."
  (f90-ts-mode-test--toc-with-sources ((src "a.f90"))
    (with-current-buffer src (f90-ts-toc-buffer-open))
    (should-not f90-ts-toc-include-doc-comments)
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-toggle-doc-comments))
    (should f90-ts-toc-include-doc-comments)
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-toggle-doc-comments))
    (should-not f90-ts-toc-include-doc-comments)))


;;;-----------------------------------------------------------------------------
;; doc comments, spans and node operations (real grammar)

(defconst f90-ts-mode-test--toc-doc-text
  "! file header comment

! doc of module m
module m
  ! doc of type t
  type t
    integer :: i  ! trailing comment of i
  end type

  ! doc line 1 of gen
  ! doc line 2 of gen
  interface gen
     module procedure sub1
  end interface gen

contains
  ! first doc of s (first after contains)

  ! second doc of s
  subroutine s()
  end subroutine

  ! not adjacent

  ! adjacent a
  ! adjacent b
  function f()
  end function
end module
"
  "Source text with doc comments for the real-grammar tests.")


(defconst f90-ts-mode-test--toc-doc-text-tree
  `(nil ((,(make-f90-ts-toc-entry :key "module" :name "m"
                                  :pos 49 :span '(42 . 435) :trimmed '(42 . 435)
                                  :doc-beg 24))
         ((,(make-f90-ts-toc-entry :key "derived_type_definition" :name "t"
                                   :pos 76 :span '(69 . 130) :trimmed '(71 . 130)
                                   :doc-beg 53))
          ((,(make-f90-ts-toc-entry :key "variable_declaration" :name "i"
                                    :pos 93 :span '(82 . 94) :trimmed '(82 . 94)))))
         ((,(make-f90-ts-toc-entry :key "interface" :name "gen"
                                   :pos 188 :span '(176 . 238) :trimmed '(178 . 238)
                                   :doc-beg 134))
          ((,(make-f90-ts-toc-entry :key "procedure_statement" :name "sub1"
                                    :pos 214 :span '(197 . 218) :trimmed '(197 . 218)))))
         ((,(f90-ts-toc-separator-entry
             240 "---contains---" "contains" '(240 . 248) '(240 . 248))))
         ((,(make-f90-ts-toc-entry :key "subroutine" :name "s"
                                   :pos 325 :span '(312 . 345) :trimmed '(314 . 345)
                                   :doc-beg 294)))
         ((,(make-f90-ts-toc-entry :key "function" :name "f"
                                   :pos 406 :span '(395 . 424) :trimmed '(397 . 424)
                                   :doc-beg 367)))))
  "Sparse toc tree of `f90-ts-mode-test--toc-doc-text' from the real grammar.
See `f90-ts-mode-test--toc-text-tree'.  The entries of structures have the
start of their doc comments in DOC-BEG, and their span extends to line bounds.")


(defun f90-ts-mode-test--toc-line-of (pos)
  "Return the line number of POS in the current buffer, or nil."
  (and pos (line-number-at-pos pos)))


(defun f90-ts-mode-test--toc-entry-info (src)
  "Return a list (NAME DOC-LINE BEG-LINE END-LINE) per entry for SRC."
  (with-current-buffer src
    (mapcan
     (lambda (entries)
       (mapcar
        (lambda (entry)
          (let ((span (f90-ts-toc-entry-span entry)))
            (list (f90-ts-toc-entry-name entry)
                  (f90-ts-mode-test--toc-line-of
                   (f90-ts-toc-entry-doc-beg entry))
                  (f90-ts-mode-test--toc-line-of (car span))
                  (f90-ts-mode-test--toc-line-of (cdr span)))))
        entries))
     (hash-table-values
      (f90-ts-toc-treesit--node-table
       f90-ts-toc--fortran-spec
       (treesit-buffer-root-node))))))


(defun f90-ts-mode-test--toc-span-of (src begin-regexp end-regexp)
  "Return (BEG . END) in SRC from BEGIN-REGEXP to the end of END-REGEXP."
  (with-current-buffer src
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (re-search-forward begin-regexp)
        (let ((beg (match-beginning 0)))
          (re-search-forward end-regexp)
          (cons beg (match-end 0)))))))


(defun f90-ts-mode-test--toc-select-entry (text)
  "Select the toc window and move point to the line showing TEXT."
  (select-window (get-buffer-window f90-ts-toc--buffer-name 'visible))
  (with-current-buffer f90-ts-toc--buffer-name
    (goto-char (point-min))
    (re-search-forward (concat "^ *" (regexp-quote text) "$"))
    (beginning-of-line)))


(defun f90-ts-mode-test--toc-region-of (src)
  "Return the active region of SRC as (BEG . END), or nil."
  (with-current-buffer src
    (and (use-region-p)
         (cons (region-beginning) (region-end)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--doc-start-detection ()
  "Doc comments: previous comment siblings, adjacent ones, empty lines."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (let ((info (f90-ts-mode-test--toc-entry-info src)))
      (cl-flet ((doc (name)
                  (nth 0 (cdr (assoc name info))))
                (span (name)
                  (nthcdr 2 (assoc name info))))
        ;; the nearest comment is a doc comment, even after an empty line
        (should (= (doc "m") 3))
        (should (= (doc "t") 5))
        ;; two adjacent comment lines
        (should (= (doc "gen") 10))
        ;; first comment of a wrapper node (after `contains')
        ;; only the comment block next to the structure counts
        (should (= (doc "s") 19))
        (should (= (doc "f") 25))
        ;; no doc comments for variables and procedure statements
        (should-not (doc "i"))
        (should-not (doc "sub1"))
        ;; spans are trimmed: from the statement to the end statement
        (should (equal (span "m") '(4 29)))
        (should (equal (span "t") '(6 8)))
        (should (equal (span "gen") '(12 14)))
        (should (equal (span "s") '(20 21)))
        (should (equal (span "f") '(27 28)))
        (should (equal (span "i") '(7 7)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--doc-start-trailing-comment ()
  "A trailing comment of a statement is not a doc comment."
  (f90-ts-mode-test--toc-with-real src
      "module m
contains
  subroutine a()
  end subroutine  ! trailing comment of a
  subroutine b()
  end subroutine
end module
"
    (let ((info (f90-ts-mode-test--toc-entry-info src)))
      (should-not (nth 1 (assoc "b" info)))
      (should-not (nth 1 (assoc "a" info))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--sync-doc-comments ()
  "A doc comment belongs to its entry only if enabled."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (let ((pos (with-current-buffer src
                 (f90-ts-mode-test--toc-pos "doc line 2 of gen"))))
      ;; without doc comments the previous entry is selected
      (should (equal (f90-ts-mode-test--toc-sync-at-pos src pos)
                     "type: t"))
      (let ((f90-ts-toc-include-doc-comments t))
        (with-current-buffer f90-ts-toc--buffer-name
          (setq f90-ts-toc--buffer-last-sync-pos nil))
        (should (equal (f90-ts-mode-test--toc-sync-at-pos src pos)
                       "ifc: gen"))
        ;; first and second doc line of s: only the adjacent block counts
        (should (equal (f90-ts-mode-test--toc-sync-at-match src "second doc of s")
                       "subr: s"))
        ;; separated from the doc block of s by an empty line, so it is no
        ;; doc comment of s
        (should (equal (f90-ts-mode-test--toc-sync-at-match src "first doc of s")
                       "mod: m"))
        ;; comment which is not adjacent to the doc block of f
        (should (equal (f90-ts-mode-test--toc-sync-at-match src "not adjacent")
                       "subr: s"))
        (should (equal (f90-ts-mode-test--toc-sync-at-match src "adjacent a")
                       "fun: f"))
        (should (equal (f90-ts-mode-test--toc-sync-at-match src "adjacent b")
                       "fun: f"))
        (should (equal (f90-ts-mode-test--toc-sync-at-match src "doc of module m")
                       "mod: m"))
        ;; the file header is not a doc comment
        (should (equal (f90-ts-mode-test--toc-sync-at-match src "file header")
                       "mod: m"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--mark-node ()
  "Mark selects the trimmed node, a second mark unmarks it."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (let ((span (f90-ts-mode-test--toc-span-of src "subroutine s()" "end subroutine")))
      (f90-ts-mode-test--toc-select-entry "subr: s")
      (f90-ts-toc-buffer-mark-node)
      ;; the region is only visible in the source window
      (should (eq (window-buffer (selected-window))
                  src))
      (should (equal (f90-ts-mode-test--toc-region-of src)
                     span))
      ;; second time: deactivate
      (f90-ts-mode-test--toc-select-entry "subr: s")
      (f90-ts-toc-buffer-mark-node)
      (should-not (f90-ts-mode-test--toc-region-of src)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--mark-node-with-doc ()
  "The variant with doc comments starts at the first doc comment."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (f90-ts-mode-test--toc-select-entry "fun: f")
    (f90-ts-toc-buffer-mark-node-with-doc)
    (should (equal (f90-ts-mode-test--toc-region-of src)
                   (f90-ts-mode-test--toc-span-of src "! adjacent a" "end function")))
    ;; a node without doc comments gets the plain span
    (f90-ts-mode-test--toc-select-entry "var: i")
    (f90-ts-toc-buffer-mark-node-with-doc)
    (should (equal (f90-ts-mode-test--toc-region-of src)
                   (f90-ts-mode-test--toc-span-of src "integer :: i" "")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--mark-node-ignores-doc-option ()
  "Marking does not depend on `f90-ts-toc-include-doc-comments'."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (let ((f90-ts-toc-include-doc-comments t))
      (f90-ts-mode-test--toc-select-entry "fun: f")
      (f90-ts-toc-buffer-mark-node)
      (should (equal (f90-ts-mode-test--toc-region-of src)
                     (f90-ts-mode-test--toc-span-of src "function f()" "end function"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--mark-node-switches-marked-node ()
  "Marking another node replaces the region instead of unmarking."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-mark-node)
    (f90-ts-mode-test--toc-select-entry "fun: f")
    (f90-ts-toc-buffer-mark-node)
    (should (equal (f90-ts-mode-test--toc-region-of src)
                   (f90-ts-mode-test--toc-span-of src "function f()" "end function")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--narrow-node ()
  "Narrow to the node, narrowing again widens."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (let ((span (f90-ts-mode-test--toc-span-of src "subroutine s()" "end subroutine")))
      (f90-ts-mode-test--toc-select-entry "subr: s")
      (f90-ts-toc-buffer-narrow-node)
      (with-current-buffer src
        (should (buffer-narrowed-p))
        (should (= (point-min) (car span)))
        (should (= (point-max) (cdr span)))
        (should (= (point) (car span))))
      ;; like preview, narrowing leaves the focus in the panel
      (should (eq (window-buffer (selected-window))
                  (get-buffer f90-ts-toc--buffer-name)))
      ;; same node again: widen
      (f90-ts-mode-test--toc-select-entry "subr: s")
      (f90-ts-toc-buffer-narrow-node)
      (with-current-buffer src
        (should-not (buffer-narrowed-p))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--narrow-node-redisplay ()
  "Widening from the panel redisplays the source window."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (let ((updated nil))
      (cl-letf (((symbol-function 'force-window-update)
                 (lambda (&optional object) (push object updated))))
        (f90-ts-mode-test--toc-select-entry "subr: s")
        (f90-ts-toc-buffer-narrow-node)
        (should (memq src updated))
        (setq updated nil)
        ;; same node again: widen
        (f90-ts-mode-test--toc-select-entry "subr: s")
        (f90-ts-toc-buffer-narrow-node)
        (with-current-buffer src
          (should-not (buffer-narrowed-p)))
        (should (memq src updated))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--narrow-node-doc-option ()
  "Narrowing includes doc comments if the option is set."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (let ((f90-ts-toc-include-doc-comments t))
      (f90-ts-mode-test--toc-select-entry "fun: f")
      (f90-ts-toc-buffer-narrow-node)
      (with-current-buffer src
        (should (= (point-min)
                   (car (f90-ts-mode-test--toc-span-of src "! adjacent a" "end function"))))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--narrow-node-other-node ()
  "Narrowing to another node replaces the restriction."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (f90-ts-mode-test--toc-select-entry "fun: f")
    (f90-ts-toc-buffer-narrow-node)
    (with-current-buffer src
      (should (buffer-narrowed-p))
      (should (looking-at "function f()")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--narrowed-source-panel-update ()
  "Rebuilding the panel works while the source is narrowed.
The panel keeps listing the whole buffer."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (let ((all-lines (f90-ts-mode-test--toc-lines)))
      (f90-ts-mode-test--toc-select-entry "subr: s")
      (f90-ts-toc-buffer-narrow-node)
      ;; edit within the restriction, the timer must rebuild without error;
      ;; it follows the selected window
      (select-window (get-buffer-window src))
      (with-current-buffer src
        (goto-char (point-min))
        (end-of-line)
        (insert " ! edit"))
      (f90-ts-toc--tick)
      (should (timerp f90-ts-toc--timer))
      (should (equal (f90-ts-mode-test--toc-lines)
                     all-lines))
      ;; also the manual refresh and the menu tree
      (with-current-buffer f90-ts-toc--buffer-name (f90-ts-toc-buffer-refresh))
      (should (equal (f90-ts-mode-test--toc-lines)
                     all-lines))
      (with-current-buffer src
        (should (buffer-narrowed-p))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--comment-node ()
  "Comment the node, the panel keeps the focus and source point stays."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (let ((point-before (with-current-buffer src (point)))
          (prefix f90-ts-comment-region-prefix))
      (f90-ts-mode-test--toc-select-entry "fun: f")
      (f90-ts-toc-buffer-comment-node)
      (should (eq (window-buffer (selected-window))
                  (get-buffer f90-ts-toc--buffer-name)))
      (with-current-buffer src
        (should (= (point) point-before))
        (save-excursion
          (goto-char (point-min))
          ;; the two lines of the function, nothing else
          (should (= 2
                     (cl-loop
                      while (re-search-forward (regexp-quote prefix) nil t)
                      count (point))))
          (goto-char (point-min))
          (should-not (re-search-forward "^[ \t]*function f()" nil t))
          ;; doc comments of f are untouched
          (goto-char (point-min))
          (should (re-search-forward "^  ! adjacent a$" nil t))))
      ;; the source changed: the old span must not be used again
      (f90-ts-mode-test--toc-select-entry "subr: s")
      (should-error (f90-ts-toc-buffer-comment-node) :type 'user-error)
      ;; after the refresh the function entry is gone
      (f90-ts-toc--tick)
      (select-window (get-buffer-window src))
      (f90-ts-toc--tick)
      (should-not (cl-some (lambda (l) (string-match-p "fun: f" l))
                           (f90-ts-mode-test--toc-lines))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--comment-node-read-only ()
  "Commenting a node in a read-only source signals and changes nothing."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (with-current-buffer src (setq buffer-read-only t))
    (let ((text (with-current-buffer src (buffer-string))))
      (f90-ts-mode-test--toc-select-entry "fun: f")
      (should-error (f90-ts-toc-buffer-comment-node) :type 'buffer-read-only)
      (should (equal text
                     (with-current-buffer src (buffer-string)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--comment-node-custom ()
  "Comment the node with the given prefix, focus and source point stay."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (let ((point-before (with-current-buffer src (point)))
          (prefix "!X "))
      (f90-ts-mode-test--toc-select-entry "fun: f")
      (f90-ts-toc-buffer-comment-node-custom prefix)
      (should (eq (window-buffer (selected-window))
                  (get-buffer f90-ts-toc--buffer-name)))
      (with-current-buffer src
        (should (= (point) point-before))
        (save-excursion
          (goto-char (point-min))
          ;; the two lines of the function, nothing else
          (should (= 2
                     (cl-loop
                      while (re-search-forward (regexp-quote prefix) nil t)
                      count (point))))
          (goto-char (point-min))
          (should-not (re-search-forward "^[ \t]*function f()" nil t))
          ;; the default prefix is not used, the doc comments are untouched
          (goto-char (point-min))
          (should-not (re-search-forward
                       (regexp-quote f90-ts-comment-region-prefix) nil t))
          (goto-char (point-min))
          (should (re-search-forward "^  ! adjacent a$" nil t)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--comment-node-custom-prompt ()
  "Interactively the prefix is read from the extra and the default prefixes."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (let ((f90-ts-extra-comment-prefixes '("!X " "!Y "))
          (candidates nil))
      (f90-ts-mode-test--toc-select-entry "fun: f")
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _)
                   (setq candidates collection)
                   "!Y ")))
        (call-interactively #'f90-ts-toc-buffer-comment-node-custom))
      (should (equal candidates
                     (append f90-ts-extra-comment-prefixes
                             (list f90-ts-comment-region-prefix))))
      (with-current-buffer src
        (save-excursion
          (goto-char (point-min))
          (should (= 2
                     (cl-loop
                      while (re-search-forward (regexp-quote "!Y ") nil t)
                      count (point)))))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--comment-node-custom-refused ()
  "Nothing is commented, and nothing asked, for a node which is not accessible."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (let ((text (with-current-buffer src
                  (save-restriction (widen) (buffer-string))))
          (asked nil))
      (f90-ts-mode-test--toc-select-entry "fun: f")
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (setq asked t) "!X ")))
        ;; outside of the restriction: refused before the user is asked
        (should-error (call-interactively #'f90-ts-toc-buffer-comment-node-custom)
                      :type 'user-error)
        (should-not asked)
        (should-error (f90-ts-toc-buffer-comment-node-custom "!X ")
                      :type 'user-error))
      (should (equal text (with-current-buffer src
                            (save-restriction (widen) (buffer-string)))))
      ;; read-only source: the error of the buffer
      (with-current-buffer src (setq buffer-read-only t))
      (f90-ts-mode-test--toc-select-entry "subr: s")
      (should-error (f90-ts-toc-buffer-comment-node-custom "!X ")
                    :type 'buffer-read-only)
      (should (equal text (with-current-buffer src
                            (save-restriction (widen) (buffer-string))))))))



(f90-ts-mode-test-defsub f90-ts-mode-test--toc--node-ops-outside-restriction ()
  "Nodes outside the narrowed region are refused.
Operations like selection of an entry are not allowed outside narrowed region."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (let ((text (with-current-buffer src
                  (save-restriction (widen) (buffer-string))))
          (restriction (with-current-buffer src (cons (point-min) (point-max)))))
      (cl-loop
       for command in '(f90-ts-toc-buffer-mark-node
                        f90-ts-toc-buffer-mark-node-with-doc
                        f90-ts-toc-buffer-comment-node)
       do (progn
            (f90-ts-mode-test--toc-select-entry "fun: f")
            (should-error (funcall command) :type 'user-error)
            (should (equal text (with-current-buffer src
                                  (save-restriction (widen) (buffer-string)))))
            (should-not (f90-ts-mode-test--toc-region-of src))
            (should (equal restriction
                           (with-current-buffer src (cons (point-min) (point-max)))))))
      ;; the node the source is narrowed to is accessible
      (f90-ts-mode-test--toc-select-entry "subr: s")
      (f90-ts-toc-buffer-mark-node)
      (should (f90-ts-mode-test--toc-region-of src)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--mark-with-doc-needs-doc-in-restriction ()
  "Narrowed to the plain node, the doc comments are outside the restriction."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (f90-ts-mode-test--toc-select-entry "fun: f")
    (f90-ts-toc-buffer-narrow-node)
    (f90-ts-mode-test--toc-select-entry "fun: f")
    (should-error (f90-ts-toc-buffer-mark-node-with-doc) :type 'user-error)
    (f90-ts-mode-test--toc-select-entry "fun: f")
    (f90-ts-toc-buffer-mark-node)
    (should (f90-ts-mode-test--toc-region-of src))))


;;;-----------------------------------------------------------------------------
;; separators of the user: spans and doc comments (real grammar)

(defun f90-ts-mode-test--toc-separator-info (src)
  "Return a list (LABEL BEG-LINE END-LINE) per separator entry of SRC.
The list is in the order of the source.  The lines are those of the span."
  (with-current-buffer src
    (let ((entries
           (cl-loop
            for list in (hash-table-values
                         (f90-ts-toc-treesit--node-table
                          f90-ts-toc--fortran-spec
                          (treesit-buffer-root-node)))
            append (cl-loop
                    for entry in list
                    when (equal (f90-ts-toc-entry-key entry)
                                f90-ts-toc--separator-kind)
                    collect entry))))
      (cl-loop
       for entry in (sort entries
                          (lambda (a b)
                            (< (f90-ts-toc-entry-pos a)
                               (f90-ts-toc-entry-pos b))))
       for span = (f90-ts-toc-entry-span entry)
       collect (list (f90-ts-toc-entry-label entry)
                     (f90-ts-mode-test--toc-line-of (car span))
                     (f90-ts-mode-test--toc-line-of (cdr span)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-spans ()
  "The span of a separator made of several comments covers all of them."
  (f90-ts-mode-test--toc-with-separators f90-ts-mode-test--toc-separators
    (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-separator-text
      (should (equal (f90-ts-mode-test--toc-separator-info src)
                     '(("+++ alpha +++"        3  3)
                       ("section: some_name"   5  9)
                       ("---contains---"      11 11)
                       ("section: other_name" 13 17)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-block-regexp-spans ()
  "A heading made of regexps has the same spans and ends the doc comments as well."
  (f90-ts-mode-test--toc-with-separators f90-ts-mode-test--toc-separators-regexps
    (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-separator-text
      (should (equal (f90-ts-mode-test--toc-separator-info src)
                     '(("+++ alpha +++"        3  3)
                       ("section: some_name"   5  9)
                       ("---contains---"      11 11)
                       ("section: other_name" 13 17))))
      (should (equal (cdr (assoc "s" (f90-ts-mode-test--toc-entry-info src)))
                     '(18 19 20))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--user-separator-ends-doc-comments ()
  "A separator ends the doc comments of the entry below, and so do its comments.
The comments between the block and the entry are the doc comments."
  (let ((doc-of-s (lambda (src)
                    (let ((info (assoc "s" (f90-ts-mode-test--toc-entry-info src))))
                      (list (nth 1 info) (nth 2 info) (nth 3 info))))))
    ;; the comments after the heading, without it all comments after `contains'
    (f90-ts-mode-test--toc-with-separators f90-ts-mode-test--toc-separators
      (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-separator-text
        (should (equal (funcall doc-of-s src) '(18 19 20)))))
    (f90-ts-mode-test--toc-with-separators nil
      (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-separator-text
        (should (equal (funcall doc-of-s src) '(12 19 20)))))
    ;; a separator of one comment ends them as well
    (f90-ts-mode-test--toc-with-separators
        '((comment-single-regexp "!\\s-*other_name" "o"))
      (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-separator-text
        (should (equal (funcall doc-of-s src) '(16 19 20)))))))


;;;-----------------------------------------------------------------------------
;; dimming and walking while the source is narrowed (real grammar)

(defconst f90-ts-mode-test--toc-nested-text
  "module m
  integer :: mv
contains
  subroutine s
    integer :: a, b
  contains
    subroutine inner
    end subroutine
  end subroutine
  subroutine t
  end subroutine
end module
"
  "Source text with nested procedures for the confinement tests.")


(defconst f90-ts-mode-test--toc-nested-text-tree
  `(nil ((,(make-f90-ts-toc-entry :key "module" :name "m"
                                  :pos 8 :span '(1 . 180) :trimmed '(1 . 180)))
         ((,(make-f90-ts-toc-entry :key "variable_declaration" :name "mv"
                                   :pos 23 :span '(12 . 25) :trimmed '(12 . 25))))
         ((,(f90-ts-toc-separator-entry
             26 "---contains---" "contains" '(26 . 34) '(26 . 34))))
         ((,(make-f90-ts-toc-entry :key "subroutine" :name "s"
                                   :pos 48
                                   :span '(35 . 137) :trimmed '(37 . 137)))
          ((,(make-f90-ts-toc-entry :key "variable_declaration" :name "a"
                                    :pos 65 :span '(54 . 69) :trimmed '(54 . 69))
            ,(make-f90-ts-toc-entry :key "variable_declaration" :name "b"
                                    :pos 68 :span '(54 . 69) :trimmed '(54 . 69))))
          ((,(f90-ts-toc-separator-entry
              72 "---contains---" "contains" '(72 . 80) '(72 . 80))))
          ((,(make-f90-ts-toc-entry :key "subroutine" :name "inner"
                                    :pos 96 :span '(81 . 120) :trimmed '(85 . 120)))))
         ((,(make-f90-ts-toc-entry :key "subroutine" :name "t"
                                   :pos 151 :span '(138 . 169) :trimmed '(140 . 169))))))
  "Sparse toc tree of `f90-ts-mode-test--toc-nested-text' from the real grammar.
See `f90-ts-mode-test--toc-text-tree'.")


(defconst f90-ts-mode-test--toc-nested-lines
  '("mod: m" "  var: mv" "  ---contains---"
    "  subr: s" "    var: a" "    var: b" "    ---contains---" "    subr: inner"
    "  subr: t")
  "TOC lines for `f90-ts-mode-test--toc-nested-text'.")


(defun f90-ts-mode-test--toc-confined-lines ()
  "Return the lines of the toc buffer point is confined to, or nil."
  (with-current-buffer f90-ts-toc--buffer-name
    (when-let* ((confine (f90-ts-toc--buffer-confine)))
      (split-string
       (buffer-substring-no-properties (car confine) (cdr confine))
       "\n" t))))


(defun f90-ts-mode-test--toc-line-number (text)
  "Return the number of the toc line showing TEXT after trimming.
Lines are counted below the header, as for `f90-ts-mode-test--toc-goto-line'."
  (1+ (cl-position text (f90-ts-mode-test--toc-lines)
                   :test (lambda (a b) (equal a (string-trim b))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--confine-narrow-node ()
  "Narrowed to a node, all lines stay, and point is on one of its lines."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (should (equal (f90-ts-mode-test--toc-lines)
                   f90-ts-mode-test--toc-nested-lines))
    (should-not (f90-ts-mode-test--toc-confined-lines))
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    ;; nothing is hidden, the toc buffer is not narrowed
    (should (equal (f90-ts-mode-test--toc-lines)
                   f90-ts-mode-test--toc-nested-lines))
    (with-current-buffer f90-ts-toc--buffer-name
      (should-not (buffer-narrowed-p)))
    ;; the subroutine, its variables, its contains and the inner procedure
    (should (equal (f90-ts-mode-test--toc-confined-lines)
                   '("  subr: s" "    var: a" "    var: b"
                     "    ---contains---" "    subr: inner")))
    ;; and point is on one of them
    (should (member (f90-ts-mode-test--toc-current-line)
                    '("subr: s" "var: a" "var: b" "---contains---"
                      "subr: inner")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--dim-outside-narrowing ()
  "Lines outside the narrowed region are dimmed, widening removes the dimming."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (should-not (f90-ts-mode-test--toc-filter-dimmed-lines))
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (should (equal (f90-ts-mode-test--toc-confine-dimmed-lines)
                   '("mod: m" "var: mv" "---contains---" "subr: t")))
    ;; narrowing to another node moves the dimming
    (f90-ts-mode-test--toc-select-entry "subr: t")
    (f90-ts-toc-buffer-narrow-node)
    (should (equal (f90-ts-mode-test--toc-confine-dimmed-lines)
                   '("mod: m" "var: mv" "---contains---" "subr: s" "var: a"
                     "var: b" "---contains---" "subr: inner")))
    ;; same node again: widen
    (f90-ts-mode-test--toc-select-entry "subr: t")
    (f90-ts-toc-buffer-narrow-node)
    (should-not (f90-ts-mode-test--toc-confine-dimmed-lines))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--header-not-dimmed ()
  "The header stays undimmed while the source is narrowed."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (should (f90-ts-mode-test--toc-confine-dimmed-lines))
    ;; none of the three header lines is dimmed
    (should-not (cl-intersection
                 (f90-ts-mode-test--toc-header-lines)
                 (f90-ts-mode-test--toc-confine-dimmed-lines)
                 :test #'equal))
    ;; point stays on a confined line, not in the header
    (with-current-buffer f90-ts-toc--buffer-name
      (should (>= (point) (car (f90-ts-toc--buffer-confine)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--narrow-variable-parent ()
  "Narrowing on a variable narrows to the structure declaring it."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (f90-ts-mode-test--toc-select-entry "var: a")
    (f90-ts-toc-buffer-narrow-node)
    (should (string-prefix-p "subroutine s" (f90-ts-mode-test--toc-narrowed-text src)))
    (should (equal (f90-ts-mode-test--toc-confine-dimmed-lines)
                   '("mod: m" "var: mv" "---contains---" "subr: t")))
    ;; again on a variable of the same structure: widen
    (f90-ts-mode-test--toc-select-entry "var: b")
    (f90-ts-toc-buffer-narrow-node)
    (with-current-buffer src
      (should-not (buffer-narrowed-p)))
    ;; a variable of the module
    (f90-ts-mode-test--toc-select-entry "var: mv")
    (f90-ts-toc-buffer-narrow-node)
    (should (string-prefix-p "module m" (f90-ts-mode-test--toc-narrowed-text src)))))


(defun f90-ts-mode-test--toc-insert-line-below (line text)
  "Insert the line TEXT without entry marker below the toc line LINE.
LINE is the trimmed text of a line below the header.  The new line is indented
one level deeper than LINE and has the properties `f90-ts-toc-ref' and
`f90-ts-toc-depth', like a line of a reference list would, but no
`f90-ts-toc-marker'.  Afterwards `f90-ts-toc--buffer-apply-confine' is called
like after other changes of the toc buffer."
  (with-current-buffer f90-ts-toc--buffer-name
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (f90-ts-toc--buffer-body-start))
        (cl-loop
         until (equal (string-trim
                       (buffer-substring-no-properties
                        (line-beginning-position)
                        (line-end-position)))
                      line)
         do (should (zerop (forward-line 1))))
        (let ((depth (1+ (get-text-property (line-beginning-position)
                                            'f90-ts-toc-depth))))
          (forward-line 1)
          (insert (propertize (concat (make-string (* 2 depth) ?\s)
                                      text "\n")
                              'f90-ts-toc-ref t
                              'f90-ts-toc-depth depth)))))
    (f90-ts-toc--buffer-apply-confine)))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--confine-is-cached ()
  "The confined range is only computed again if the buffer changed."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (with-current-buffer f90-ts-toc--buffer-name
      (should-not (f90-ts-toc--buffer-confine)))
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (with-current-buffer f90-ts-toc--buffer-name
      (let ((bounds (f90-ts-toc--buffer-confine)))
        (should bounds)
        ;; same text: the cached value
        (should (eq bounds (f90-ts-toc--buffer-confine)))
        ;; if cache is nil, automatically recompute
        (setq f90-ts-toc--buffer-confine-cache nil)
        (should (equal bounds (f90-ts-toc--buffer-confine)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--confine-follows-buffer-changes ()
  "Changes of the toc buffer text do not leave the confined range stale."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (let ((expected (f90-ts-mode-test--toc-confined-lines)))
      (should (equal expected '("  subr: s" "    var: a" "    var: b"
                                "    ---contains---" "    subr: inner")))
      ;; a line above the confined lines moves their positions
      (with-current-buffer f90-ts-toc--buffer-name
        (let ((inhibit-read-only t))
          (save-excursion
            (goto-char (f90-ts-toc--buffer-body-start))
            (insert "inserted above\n"))))
      ;; the inserted line has no entry above it, so it is not confined
      (should (equal (f90-ts-mode-test--toc-confined-lines) expected)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--confine-lines-without-entry ()
  "A line without entry marker is confined like the entry line above it."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    ;; below the last confined entry: part of the confined lines
    (f90-ts-mode-test--toc-insert-line-below "subr: inner" "owned by inner")
    (should (equal (f90-ts-mode-test--toc-confined-lines)
                   '("  subr: s" "    var: a" "    var: b"
                     "    ---contains---" "    subr: inner"
                     "      owned by inner")))
    (should-not (member "owned by inner"
                        (f90-ts-mode-test--toc-confine-dimmed-lines)))
    ;; in the middle of the confined lines
    (f90-ts-mode-test--toc-insert-line-below "var: a" "owned by a")
    (should (equal (f90-ts-mode-test--toc-confined-lines)
                   '("  subr: s" "    var: a" "      owned by a" "    var: b"
                     "    ---contains---" "    subr: inner"
                     "      owned by inner")))
    ;; below an entry outside: not confined, dimmed
    (f90-ts-mode-test--toc-insert-line-below "subr: t" "owned by t")
    (should (equal (length (f90-ts-mode-test--toc-confined-lines)) 7))
    (should (equal (f90-ts-mode-test--toc-confine-dimmed-lines)
                   '("mod: m" "var: mv" "---contains---" "subr: t"
                     "owned by t")))
    ;; and above the first confined line: an entry outside owns it
    (f90-ts-mode-test--toc-insert-line-below "---contains---" "owned by contains")
    (should (member "owned by contains"
                    (f90-ts-mode-test--toc-confine-dimmed-lines)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--confine-clamp-lines-without-entry ()
  "Point is clamped to the last line below the last confined entry."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (f90-ts-mode-test--toc-insert-line-below "subr: inner" "owned by inner")
    (with-current-buffer f90-ts-toc--buffer-name
      (cl-flet ((line-at (pos)
                  (save-excursion
                    (goto-char (f90-ts-toc--buffer-clamp pos))
                    (string-trim (buffer-substring-no-properties
                                  (line-beginning-position)
                                  (line-end-position))))))
        (should (equal (line-at (point-max)) "owned by inner"))
        (should (equal (line-at (point-min)) "subr: s"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--walk-lines-without-entry ()
  "Walking on a line without entry acts on the entry above it."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (f90-ts-mode-test--toc-insert-line-below "subr: inner" "owned by inner")
    (f90-ts-mode-test--toc-insert-line-below "subr: t" "owned by t")
    ;; owned by a confined entry: nothing happens
    (f90-ts-mode-test--toc-select-entry "owned by inner")
    (f90-ts-mode-test--toc-walk)
    (should (string-prefix-p "subroutine s" (f90-ts-mode-test--toc-narrowed-text src)))
    ;; owned by a dimmed structure: narrow to it
    (f90-ts-mode-test--toc-select-entry "owned by t")
    (f90-ts-mode-test--toc-walk)
    (should (string-prefix-p "subroutine t" (f90-ts-mode-test--toc-narrowed-text src)))
    ;; the lines of that structure are confined now
    (should (equal (f90-ts-mode-test--toc-confined-lines)
                   '("  subr: t" "    owned by t")))))


(defun f90-ts-mode-test--toc-narrowed-text (src)
  "Return the trimmed text SRC is narrowed to."
  (with-current-buffer src
    (string-trim (buffer-substring-no-properties (point-min) (point-max)))))


(defun f90-ts-mode-test--toc-walk ()
  "Run the walking hook in the toc buffer, as after a command there."
  ;; `f90-ts-toc--buffer-walk' normally runs from a hook after toc commands
  (with-current-buffer f90-ts-toc--buffer-name
    (f90-ts-toc--buffer-walk)))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--walk-to-structure ()
  "Point on a dimmed structure widens and narrows to this structure."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (should (memq #'f90-ts-toc--buffer-walk
                  (buffer-local-value 'post-command-hook
                                      (get-buffer f90-ts-toc--buffer-name))))
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    ;; inside of the narrowed region nothing happens
    (f90-ts-mode-test--toc-select-entry "var: b")
    (f90-ts-mode-test--toc-walk)
    (should (string-prefix-p "subroutine s" (f90-ts-mode-test--toc-narrowed-text src)))
    ;; a dimmed structure
    (f90-ts-mode-test--toc-select-entry "subr: t")
    (f90-ts-mode-test--toc-walk)
    (should (string-prefix-p "subroutine t" (f90-ts-mode-test--toc-narrowed-text src)))
    ;; point stays on its line, the dimming follows
    (should (equal (f90-ts-mode-test--toc-current-line)
                   "subr: t"))
    (should (equal (f90-ts-mode-test--toc-confine-dimmed-lines)
                   '("mod: m" "var: mv" "---contains---" "subr: s" "var: a"
                     "var: b" "---contains---" "subr: inner")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--walk-to-variable ()
  "Point on a dimmed variable narrows to the structure declaring it."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (f90-ts-mode-test--toc-select-entry "subr: t")
    (f90-ts-toc-buffer-narrow-node)
    (f90-ts-mode-test--toc-select-entry "var: a")
    (f90-ts-mode-test--toc-walk)
    (should (string-prefix-p "subroutine s" (f90-ts-mode-test--toc-narrowed-text src)))
    (should (equal (f90-ts-mode-test--toc-current-line)
                   "var: a"))
    (should (equal (f90-ts-mode-test--toc-confine-dimmed-lines)
                   '("mod: m" "var: mv" "---contains---" "subr: t")))
    ;; a variable of the module
    (f90-ts-mode-test--toc-select-entry "var: mv")
    (f90-ts-mode-test--toc-walk)
    (should (string-prefix-p "module m" (f90-ts-mode-test--toc-narrowed-text src)))
    (should (equal (f90-ts-mode-test--toc-current-line)
                   "var: mv"))
    (should-not (f90-ts-mode-test--toc-confine-dimmed-lines))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--narrow-further ()
  "Inside of a narrowed module nothing is dimmed, narrowing again narrows more."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (f90-ts-mode-test--toc-select-entry "mod: m")
    (f90-ts-toc-buffer-narrow-node)
    (should (string-prefix-p "module m" (f90-ts-mode-test--toc-narrowed-text src)))
    (should-not (f90-ts-mode-test--toc-confine-dimmed-lines))
    ;; walking to a substructure does not change the narrowing
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-mode-test--toc-walk)
    (should (string-prefix-p "module m" (f90-ts-mode-test--toc-narrowed-text src)))
    ;; but narrowing does
    (f90-ts-toc-buffer-narrow-node)
    (should (string-prefix-p "subroutine s" (f90-ts-mode-test--toc-narrowed-text src)))
    (should (equal (f90-ts-mode-test--toc-confine-dimmed-lines)
                   '("mod: m" "var: mv" "---contains---" "subr: t")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--walk-movement-commands ()
  "Moving with the keys walks through the structures."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (cl-flet ((move (command)
                (call-interactively command)
                (run-hooks 'post-command-hook))
              (narrowed-to (text)
                (string-prefix-p text (f90-ts-mode-test--toc-narrowed-text src))))
      ;; down to the last line of the subroutine
      (dotimes (_ 4)
        (move #'next-line))
      (should (equal (f90-ts-mode-test--toc-current-line)
                     "subr: inner"))
      (should (narrowed-to "subroutine s"))
      ;; one more leaves it
      (move #'next-line)
      (should (equal (f90-ts-mode-test--toc-current-line)
                     "subr: t"))
      (should (narrowed-to "subroutine t"))
      ;; and back
      (move #'previous-line)
      (should (equal (f90-ts-mode-test--toc-current-line)
                     "subr: inner"))
      (should (narrowed-to "subroutine inner"))
      (move #'previous-line)
      (should (equal (f90-ts-mode-test--toc-current-line)
                     "---contains---"))
      (should (narrowed-to "subroutine s"))
      (move #'previous-line)
      (should (equal (f90-ts-mode-test--toc-current-line)
                     "var: b"))
      (should (narrowed-to "subroutine s")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--walk-mouse ()
  "A click on a dimmed line narrows to its structure, then acts on the entry."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (let ((toc (get-buffer f90-ts-toc--buffer-name)))
      (select-window (get-buffer-window toc))
      (f90-ts-toc-buffer-mouse-preview
       (f90-ts-mode-test--toc-click-event (f90-ts-mode-test--toc-line-number "subr: t")))
      (should (string-prefix-p "subroutine t"
                               (f90-ts-mode-test--toc-narrowed-text src)))
      ;; previewed the start of the subroutine, the panel keeps the focus;
      ;; a structure is shown at the start of its line based span, which is
      ;; before the restriction here, so point is clamped to its start
      (should (= (with-current-buffer src (point))
                 (with-current-buffer src (point-min))))
      (should (eq (window-buffer (selected-window))
                  toc))
      ;; a variable of the module narrows to the module
      (f90-ts-toc-buffer-mouse-jump
       (f90-ts-mode-test--toc-click-event (f90-ts-mode-test--toc-line-number "var: mv")))
      (should (string-prefix-p "module m" (f90-ts-mode-test--toc-narrowed-text src)))
      (should (eq (window-buffer (selected-window))
                  src)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--confine-widen ()
  "Widening the source removes the dimming."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (should (f90-ts-mode-test--toc-confined-lines))
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (with-current-buffer src (should-not (buffer-narrowed-p)))
    (should-not (f90-ts-mode-test--toc-confined-lines))
    (with-current-buffer f90-ts-toc--buffer-name
      (should-not f90-ts-toc--buffer-restriction))
    (should-not (f90-ts-mode-test--toc-confine-dimmed-lines))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--confine-external-narrowing ()
  "Narrowing and widening in the source by other means is noticed."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (let ((span (f90-ts-mode-test--toc-span-of src "subroutine t" "end subroutine")))
      (select-window (get-buffer-window src))
      (with-current-buffer src
        (narrow-to-region (car span) (cdr span))
        (goto-char (car span)))
      (f90-ts-toc--tick)
      (should (equal (f90-ts-mode-test--toc-confined-lines)
                     '("  subr: t")))
      (should (equal (f90-ts-mode-test--toc-current-line)
                     "subr: t"))
      (with-current-buffer src (widen))
      (f90-ts-toc--tick)
      (should-not (f90-ts-mode-test--toc-confined-lines)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--confine-sync-inside ()
  "Following point in the source works inside the confined lines."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (select-window (get-buffer-window src))

    (should (equal (f90-ts-mode-test--toc-sync-at-match src "subroutine inner")
                   "subr: inner"))
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "integer :: a")
                   "var: a"))
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "  contains")
                   "---contains---"))
    (should (equal (f90-ts-mode-test--toc-sync-at-match src "subroutine s")
                   "subr: s"))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--confine-sync-clamped ()
  "A sync target outside of the confined lines is moved inside."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    ;; the restriction starts with the doc comments of f, which belong to
    ;; the previous entry as long as doc comments are not part of entries
    (let ((span (f90-ts-mode-test--toc-span-of src "! adjacent a" "end function")))
      (select-window (get-buffer-window src))
      (with-current-buffer src
        (narrow-to-region (car span) (cdr span))
        (goto-char (car span)))
      (f90-ts-toc--tick)
      (should (equal (f90-ts-mode-test--toc-confined-lines)
                     '("  fun: f")))
      (should (equal (f90-ts-mode-test--toc-current-line)
                     "fun: f")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--confine-region-without-entries ()
  "Nothing is confined if the narrowed region contains no entry."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (let ((span (f90-ts-mode-test--toc-span-of src "! not adjacent" "")))
      (select-window (get-buffer-window src))
      (with-current-buffer src
        (narrow-to-region (car span) (cdr span))
        (goto-char (car span)))
      (f90-ts-toc--tick)
      (should-not (f90-ts-mode-test--toc-confined-lines))
      (with-current-buffer f90-ts-toc--buffer-name
        (should (equal f90-ts-toc--buffer-restriction
                       span))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--confine-follows-display-options ()
  "Folding entries recomputes the confined lines."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (f90-ts-mode-test--toc-select-entry "var: a")
    ;; collapse the variables of s, point stays on their group line
    (f90-ts-toc-buffer-toggle-fold)
    (should (= 4 (length (f90-ts-mode-test--toc-confined-lines))))
    (should (string-match-p "\\`    variables" (nth 1 (f90-ts-mode-test--toc-confined-lines))))
    (f90-ts-toc-buffer-toggle-fold)
    (should (= 5 (length (f90-ts-mode-test--toc-confined-lines))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--confine-survives-edit-and-refresh ()
  "The confinement is recomputed after the panel was rebuilt."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (select-window (get-buffer-window src))
    ;; a new variable inside the narrowed region, in front of a and b
    (with-current-buffer src
      (goto-char (point-min))
      (end-of-line)
      (insert "\n    integer :: c"))
    (f90-ts-toc--tick)
    (should (equal (f90-ts-mode-test--toc-confined-lines)
                   '("  subr: s" "    var: c" "    var: a" "    var: b"
                     "    ---contains---" "    subr: inner")))
    (with-current-buffer f90-ts-toc--buffer-name (f90-ts-toc-buffer-refresh))
    (should (= 6 (length (f90-ts-mode-test--toc-confined-lines))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--confine-source-killed ()
  "The confinement is dropped with the source."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (f90-ts-mode-test--toc-with-other-buffer other
      (select-window (get-buffer-window src))
      (switch-to-buffer other)
      (kill-buffer src)
      (f90-ts-toc--tick)
      (should-not (f90-ts-mode-test--toc-confined-lines))
      (with-current-buffer f90-ts-toc--buffer-name
        (should-not f90-ts-toc--buffer-restriction)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--confine-operations-on-confined-lines ()
  "Mark and comment work on the lines point can be on."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-nested-text
    (f90-ts-mode-test--toc-select-entry "subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (f90-ts-mode-test--toc-select-entry "subr: inner")
    (f90-ts-toc-buffer-mark-node)
    (should (equal (f90-ts-mode-test--toc-region-of src)
                   (f90-ts-mode-test--toc-span-of src
                                                  "subroutine inner"
                                                  "end subroutine")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--comment-node-with-narrowing ()
  "Commenting works while the source is narrowed to the node."
  (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-doc-text
    (f90-ts-mode-test--toc-select-entry "fun: f")
    (f90-ts-toc-buffer-narrow-node)
    (f90-ts-mode-test--toc-select-entry "fun: f")
    (f90-ts-toc-buffer-comment-node)
    (with-current-buffer src
      (should (buffer-narrowed-p))
      (should (string-match-p (regexp-quote f90-ts-comment-region-prefix)
                              (buffer-string))))))


;;;-----------------------------------------------------------------------------
;; mock trees are the trees of the real grammar

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--real-tree-doc-text ()
  "Tree for the text with doc comments is the tree of the real grammar."
  (should (equal (f90-ts-mode-test--toc-real-tree f90-ts-mode-test--toc-doc-text)
                 f90-ts-mode-test--toc-doc-text-tree)))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--real-tree-nested-text ()
  "Tree for the text with nested procedures is the tree of the real grammar."
  (should (equal (f90-ts-mode-test--toc-real-tree f90-ts-mode-test--toc-nested-text)
                 f90-ts-mode-test--toc-nested-text-tree)))


(provide 'toc-nodes)

;;; toc-nodes.el ends here
