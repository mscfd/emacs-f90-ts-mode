;;; toc-fold.el --- Fold tests for the toc buffer of f90-ts-mode -*- lexical-binding: t; -*-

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
;; These subtests check folding the entries of the toc buffer: the initial
;; state of the kinds, the variable groups and interface blocks, the entries
;; which are not folded, the commands for subtrees, that folds survive a
;; rebuild of the toc and how they interact with a filter.  The toc is built from
;; the real grammar of `f90-ts-mode-test--toc-fold-text', and, unlike in the
;; other groups, the kinds say which entries are collapsed initially, see
;; `f90-ts-mode-test--toc-expand-all'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'ert)
(require 'f90-ts-mode)
(require 'f90-ts-mode-test)
(require 'f90-ts-toc)
(require 'toc-common)


;;;-----------------------------------------------------------------------------
;; source text and helpers

(defconst f90-ts-mode-test--toc-fold-text
  "module m
  integer :: a, b
  interface gen
    module procedure sub1
  end interface
  integer :: c
contains
  subroutine p
    real :: x
    interface
      subroutine f
      end subroutine
    end interface
  end subroutine
end module
"
  "Source text for the fold tests.
The module has two variable groups, a generic interface and a subroutine with
a group and an unnamed interface block.  Initially the interface blocks, the
subroutine and the groups are collapsed, so the toc shows
`f90-ts-mode-test--toc-fold-initial-lines'.")


(defun f90-ts-mode-test--toc-fold-initial-lines ()
  "Return the toc lines of `f90-ts-mode-test--toc-fold-text' initially.
The interface blocks, the subroutine and the groups are collapsed and show the
number of their children.  Line 2 is the group of the variables a and b, 3 the
generic interface, 4 the group of the variable c, 5 the separator and 6 the
subroutine."
  '("mod: m"
    "  variables +2"
    "  ifc: gen +1"
    "  variables +1"
    "  ---contains---"
    "  subr: p +2"))


(defun f90-ts-mode-test--toc-fold-group-expanded-lines ()
  "Return the initial toc lines with the first group of the module expanded.
The group of a and b has no line then, its variables a and b are listed at the
depth of the group."
  (append '("mod: m" "  var: a" "  var: b")
          (nthcdr 2 (f90-ts-mode-test--toc-fold-initial-lines))))


(defmacro f90-ts-mode-test--toc-fold-with-real (var &rest body)
  "Run BODY with VAR a source buffer of the fold text and the panel open.
The entries are expanded or collapsed as their kinds say, see
`f90-ts-mode-test--toc-with-real'."
  (declare (indent 1))
  `(let ((f90-ts-mode-test--toc-expand-all nil))
     (f90-ts-mode-test--toc-with-real ,var f90-ts-mode-test--toc-fold-text
       ,@body)))


(defun f90-ts-mode-test--toc-fold-nodes ()
  "Return the top level nodes of the toc buffer."
  (buffer-local-value 'f90-ts-toc--buffer-nodes
                      (get-buffer f90-ts-toc--buffer-name)))


(defun f90-ts-mode-test--toc-fold-children (node)
  "Return the children of NODE, without the separator."
  (seq-remove (lambda (child)
                (equal (f90-ts-toc-buffer-node-kind child) "separator"))
              (f90-ts-toc-buffer-node-children node)))


(defun f90-ts-mode-test--toc-fold-at (line &optional command)
  "Move to LINE of the toc buffer (1-based, below the header) and run COMMAND.
The default is `f90-ts-toc-buffer-toggle-fold'.  The toc window is selected."
  (select-window (get-buffer-window f90-ts-toc--buffer-name))
  (f90-ts-mode-test--toc-goto-line line)
  (funcall (or command #'f90-ts-toc-buffer-toggle-fold)))


(defun f90-ts-mode-test--toc-fold-records (src)
  "Return the fold records of the source buffer SRC."
  (buffer-local-value 'f90-ts-toc--fold-records src))


;;;-----------------------------------------------------------------------------
;; initial state and groups

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-initial ()
  "Groups and interface blocks are collapsed and show their number of children."
  (f90-ts-mode-test--toc-fold-with-real src
    (should (equal (f90-ts-mode-test--toc-lines)
                   (f90-ts-mode-test--toc-fold-initial-lines)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-group-structure ()
  "Runs of variables are gathered below a group, which has no name and no span."
  (f90-ts-mode-test--toc-fold-with-real src
    (let* ((mod      (car (f90-ts-mode-test--toc-fold-nodes)))
           (children (f90-ts-mode-test--toc-fold-children mod))
           (group    (car children)))
      (should (equal (mapcar #'f90-ts-toc-buffer-node-kind children)
                     '("variable_group" "interface" "variable_group"
                       "subroutine")))
      (should (equal (mapcar #'f90-ts-toc-buffer-node-name
                             (f90-ts-toc-buffer-node-children group))
                     '("a" "b")))
      ;; the group is where its first variable is
      (should (= (marker-position (f90-ts-toc-buffer-node-marker group))
                 (marker-position
                  (f90-ts-toc-buffer-node-marker
                   (car (f90-ts-toc-buffer-node-children group))))))
      (should (equal (f90-ts-toc-buffer-node-label group)
                     (f90-ts-toc--group-label "variable_group")))
      (should-not (f90-ts-toc-buffer-node-span group)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-group-collapse ()
  "A group is collapsed initially: it has a line with the number of its variables.
Folding the group expands it, its variables are at its depth.  Folding a
variable collapses the group again."
  (f90-ts-mode-test--toc-fold-with-real src
    (f90-ts-mode-test--toc-fold-at 2)    ; toggle at "variables +2"
    (should (equal (f90-ts-mode-test--toc-lines)
                   (f90-ts-mode-test--toc-fold-group-expanded-lines)))
    ;; point is on the first variable, the line of the group is gone
    (should (equal (f90-ts-mode-test--toc-current-line) "var: a"))
    (f90-ts-mode-test--toc-fold-at 2)     ; toggle at "var: a"
    (should (equal (f90-ts-mode-test--toc-lines)
                   (f90-ts-mode-test--toc-fold-initial-lines)))
    ;; point is on the line of the group
    (should (equal (f90-ts-mode-test--toc-current-line) "variables +2"))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-var-collapses-group ()
  "On any variable of an expanded group, the group is collapsed."
  (f90-ts-mode-test--toc-fold-with-real src
    (cl-loop
     ;; "var: a", "var: b"
     for line in '(2 3)
     do (progn
          ;; expand the group
          (f90-ts-mode-test--toc-fold-at 2)
          (should (equal (f90-ts-mode-test--toc-lines)
                         (f90-ts-mode-test--toc-fold-group-expanded-lines)))
          ;; fold a variable
          (f90-ts-mode-test--toc-fold-at line)
          (should (equal (f90-ts-mode-test--toc-lines)
                         (f90-ts-mode-test--toc-fold-initial-lines)))
          ;; point is on the line of the group
          (should (equal (f90-ts-mode-test--toc-current-line) "variables +2"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-hidden-line ()
  "Only an expanded group has no line, the nodes without a line are not listed."
  (f90-ts-mode-test--toc-fold-with-real src
    (let* ((mod   (car (f90-ts-mode-test--toc-fold-nodes)))
           (group (car (f90-ts-mode-test--toc-fold-children mod)))
           (var   (car (f90-ts-toc-buffer-node-children group)))
           (ifc   (nth 1 (f90-ts-mode-test--toc-fold-children mod))))
      (with-current-buffer f90-ts-toc--buffer-name
        ;; the group is collapsed initially: it has a line, its variables
        ;; have none
        (should-not (f90-ts-toc--line-hidden-p group))
        (should (memq group (f90-ts-toc--flatten-nodes (list mod))))
        (should-not (memq var (f90-ts-toc--flatten-nodes (list mod))))
        ;; other kinds always have a line, also expanded; the generic
        ;; interface is on line 3
        (f90-ts-mode-test--toc-fold-at 3)
        (should (f90-ts-toc--expanded-p ifc))
        (should-not (f90-ts-toc--line-hidden-p ifc))
        (should-not (f90-ts-toc--line-hidden-p mod))
        ;; an expanded group has no line, but its variables
        (f90-ts-mode-test--toc-fold-at 2)
        (should (f90-ts-toc--line-hidden-p group))
        (should-not (memq group (f90-ts-toc--flatten-nodes (list mod))))
        (should (memq var (f90-ts-toc--flatten-nodes (list mod))))))))


;;;-----------------------------------------------------------------------------
;; interface blocks and entries which are not folded

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-interface ()
  "An interface block keeps its line, collapsed or expanded."
  (f90-ts-mode-test--toc-fold-with-real src
    (f90-ts-mode-test--toc-fold-at 3)    ; "ifc: gen +1"
    (should (equal (f90-ts-mode-test--toc-lines)
                   (append (seq-take (f90-ts-mode-test--toc-fold-initial-lines) 2)
                           '("  ifc: gen" "    proc: sub1")
                           (nthcdr 3 (f90-ts-mode-test--toc-fold-initial-lines)))))
    (should (equal (f90-ts-mode-test--toc-current-line) "ifc: gen"))
    (f90-ts-mode-test--toc-fold-at 3)
    (should (equal (f90-ts-mode-test--toc-lines)
                   (f90-ts-mode-test--toc-fold-initial-lines)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-leaf-does-nothing ()
  "An entry without children is not folded, nor is the entry which holds it."
  (f90-ts-mode-test--toc-fold-with-real src
    ;; the separator of the module
    (f90-ts-mode-test--toc-fold-at 5 #'ignore)
    (should-error (f90-ts-toc-buffer-toggle-fold) :type 'user-error)
    (should (equal (f90-ts-mode-test--toc-lines)
                   (f90-ts-mode-test--toc-fold-initial-lines)))
    ;; the procedure statement of the generic interface
    (f90-ts-mode-test--toc-fold-at 3)
    (let ((lines (f90-ts-mode-test--toc-lines)))
      (f90-ts-mode-test--toc-fold-at 4 #'ignore) ; "proc: sub1"
      (should-error (f90-ts-toc-buffer-toggle-fold) :type 'user-error)
      (should (equal (f90-ts-mode-test--toc-lines) lines)))
    ;; the subroutine in the interface block of p, the block stays expanded
    (f90-ts-mode-test--toc-fold-at 3)    ; collapse "ifc: gen" again
    (f90-ts-mode-test--toc-fold-at 6)    ; expand "subr: p"
    (f90-ts-mode-test--toc-fold-at 8)    ; expand the unnamed interface
    (let ((lines (f90-ts-mode-test--toc-lines)))
      (should (equal (car (last lines)) "      subr: f"))
      (f90-ts-mode-test--toc-fold-at (length lines) #'ignore)
      (should-error (f90-ts-toc-buffer-toggle-fold) :type 'user-error)
      (should (equal (f90-ts-mode-test--toc-lines) lines)))))


;;;-----------------------------------------------------------------------------
;; subtrees and reset

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-subtree ()
  "Expanding and collapsing a subtree changes the state of all entries below."
  (f90-ts-mode-test--toc-fold-with-real src
    (f90-ts-mode-test--toc-fold-at 1 #'f90-ts-toc-buffer-expand-subtree)
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m"
                     "  var: a" "  var: b"
                     "  ifc: gen" "    proc: sub1"
                     "  var: c"
                     "  ---contains---"
                     "  subr: p"
                     "    var: x"
                     "    ifc: interface" "      subr: f")))
    ;; collapsing p alone keeps the state of its children
    (f90-ts-mode-test--toc-fold-at 8)    ; "subr: p"
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m"
                     "  var: a" "  var: b"
                     "  ifc: gen" "    proc: sub1"
                     "  var: c"
                     "  ---contains---"
                     "  subr: p +2")))
    (f90-ts-mode-test--toc-fold-at 8)
    (should (= (length (f90-ts-mode-test--toc-lines)) 11))
    ;; everything collapsed, also the groups: when expanded again, the
    ;; children are collapsed
    (f90-ts-mode-test--toc-fold-at 1 #'f90-ts-toc-buffer-collapse-subtree)
    (should (equal (f90-ts-mode-test--toc-lines) '("mod: m +5")))
    (f90-ts-mode-test--toc-fold-at 1)
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m"
                     "  variables +2"
                     "  ifc: gen +1"
                     "  variables +1"
                     "  ---contains---"
                     "  subr: p +2")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-reset ()
  "Resetting the folds restores the initial state and releases the records."
  (f90-ts-mode-test--toc-fold-with-real src
    (f90-ts-mode-test--toc-fold-at 2)    ; expand the first group
    (f90-ts-mode-test--toc-fold-at 1 #'f90-ts-toc-buffer-expand-subtree)
    (should (f90-ts-mode-test--toc-fold-records src))
    (f90-ts-mode-test--toc-fold-at 1 #'f90-ts-toc-buffer-reset-folds)
    (should (equal (f90-ts-mode-test--toc-lines)
                   (f90-ts-mode-test--toc-fold-initial-lines)))
    (should-not (f90-ts-mode-test--toc-fold-records src))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-default-state-no-record ()
  "Folding an entry back to its initial state drops its record."
  (f90-ts-mode-test--toc-fold-with-real src
    (f90-ts-mode-test--toc-fold-at 2)    ; "variables +2": expand the group
    (should (= 1 (length (f90-ts-mode-test--toc-fold-records src))))
    (f90-ts-mode-test--toc-fold-at 2)    ; "var: a": collapse again
    (should-not (f90-ts-mode-test--toc-fold-records src))))


;;;-----------------------------------------------------------------------------
;; folds and rebuilding the toc

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-survives-refresh ()
  "The folds stay after a refresh, also if the text moved."
  (f90-ts-mode-test--toc-fold-with-real src
    (f90-ts-mode-test--toc-fold-at 3)    ; expand "ifc: gen"
    (f90-ts-mode-test--toc-fold-at 2)    ; expand the group of a and b
    (let ((lines (f90-ts-mode-test--toc-lines)))
      (with-current-buffer f90-ts-toc--buffer-name
        (f90-ts-toc-buffer-refresh))
      (should (equal (f90-ts-mode-test--toc-lines) lines))
      ;; text before the module, the records follow their entries
      (with-current-buffer src
        (goto-char (point-min))
        (insert "! comment\n! comment\n"))
      (with-current-buffer f90-ts-toc--buffer-name
        (f90-ts-toc-buffer-refresh))
      (should (equal (f90-ts-mode-test--toc-lines) lines)))))


(defun f90-ts-mode-test--toc-fold-comment-out (src regexp)
  "Comment out the line of SRC which matches REGEXP, return the match start.
The text is changed only by the two characters inserted at the start of the
match, so that the markers of the folds keep their place."
  (with-current-buffer src
    (let ((pos (f90-ts-mode-test--toc-pos regexp)))
      (goto-char pos)
      (insert "! ")
      pos)))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-keep-time ()
  "Folds of an entry which vanished are kept for a while, then released.
The record of a group belongs to the entry which holds it and the number of the
group among its groups.  So the last group of the module is the one to remove,
the record of an earlier one would be used by the group which follows it."
  (f90-ts-mode-test--toc-fold-with-real src
    (let ((f90-ts-toc-fold-keep-time 300)
          (lines nil)
          (pos nil))
      (f90-ts-mode-test--toc-fold-at 4)         ; expand the group of c
      (setq lines (f90-ts-mode-test--toc-lines))
      (should (member "  var: c" lines))
      ;; the declaration of c is commented out: no second group any more
      (setq pos (f90-ts-mode-test--toc-fold-comment-out src "integer :: c"))
      (with-current-buffer f90-ts-toc--buffer-name
        (f90-ts-toc-buffer-refresh))
      (should-not (member "  var: c" (f90-ts-mode-test--toc-lines)))
      (should (= 1 (length (f90-ts-mode-test--toc-fold-records src))))
      ;; it comes back within the grace period
      (with-current-buffer src
        (delete-region pos (+ pos 2)))
      (with-current-buffer f90-ts-toc--buffer-name
        (f90-ts-toc-buffer-refresh))
      (should (equal (f90-ts-mode-test--toc-lines) lines))
      ;; without grace it is gone for good: the first refresh notices that the
      ;; group is missing, the second one releases the record
      (let ((f90-ts-toc-fold-keep-time 0))
        (f90-ts-mode-test--toc-fold-comment-out src "integer :: c")
        (with-current-buffer f90-ts-toc--buffer-name
          (f90-ts-toc-buffer-refresh)
          (f90-ts-toc-buffer-refresh))
        (should-not (f90-ts-mode-test--toc-fold-records src))))))


;;;-----------------------------------------------------------------------------
;; filter and line suffix

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-filter ()
  "An active filter keeps the folds: a collapsed entry stands for what is below.
It is kept if an entry below it matches, and shows the count of all its
children.  It has to be expanded to show the matches.  Folding works while the
filter is active, and the state is the same with and without the filter."
  (f90-ts-mode-test--toc-fold-with-real src
    (f90-ts-toc--set-filter "x")
    ;; x is below the collapsed p, the count is that of all children of p
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m" "  subr: p +2")))
    ;; expanding p shows the match, the interface block without a match is
    ;; not shown
    (f90-ts-mode-test--toc-fold-at 2)    ; "subr: p +2"
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m" "  subr: p" "    variables +1")))
    ;; the state stays when the filter is cleared
    (f90-ts-toc--set-filter "")
    (should (equal (f90-ts-mode-test--toc-lines)
                   (append (butlast (f90-ts-mode-test--toc-fold-initial-lines))
                           '("  subr: p" "    variables +1" "    ifc: interface +1"))))
    ;; and a fold made without the filter is in effect with it
    (f90-ts-mode-test--toc-fold-at 6)    ; collapse "subr: p"
    (should (equal (f90-ts-mode-test--toc-lines)
                   (f90-ts-mode-test--toc-fold-initial-lines)))
    (f90-ts-toc--set-filter "x")
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m" "  subr: p +2")))
    (f90-ts-toc--set-filter "")
    (should (equal (f90-ts-mode-test--toc-lines)
                   (f90-ts-mode-test--toc-fold-initial-lines)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-filter-collapsed-match ()
  "A collapsed entry with a match below it is kept, and can be expanded.
The match is in the generic interface, which is collapsed.  Its line stands for
the match.  Expanding it shows the match.  The separator does not match, it is hidden."
  (f90-ts-mode-test--toc-fold-with-real src
    (f90-ts-toc--set-filter "sub1")
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m" "  ifc: gen +1")))
    (f90-ts-mode-test--toc-fold-at 2)    ; "ifc: gen +1"
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m" "  ifc: gen" "    proc: sub1")))
    (f90-ts-mode-test--toc-fold-at 2)
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m" "  ifc: gen +1")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-filter-group ()
  "The group of the matching variable can be expanded while the filter is on.
The collapsed group has a line, which stands for the match and counts all its
variables, not only the matching ones.  The variables of an expanded group are
shown at the depth of the group."
  (f90-ts-mode-test--toc-fold-with-real src
    ;; a regexp, since the name sub1 contains a b as well
    (f90-ts-toc--set-filter-is-regexp t)
    (f90-ts-toc--set-filter "^b$")
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m" "  variables +2")))
    (f90-ts-mode-test--toc-fold-at 2)    ; "variables +2": expand the group
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m" "  var: b")))
    (f90-ts-mode-test--toc-fold-at 2)    ; "var: b": collapse it again
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m" "  variables +2")))
    (should (equal (f90-ts-mode-test--toc-current-line) "variables +2"))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-filter-dim ()
  "Dimmed, the panel has the lines of the folds, the filter dims what it hides.
Undimmed are the lines which the filter shows without dimming: the matching
entries and the entries which lead to them, collapsed ones included.  Their
folds can be toggled, which shows or hides the matches below them."
  (f90-ts-mode-test--toc-fold-with-real src
    (setq f90-ts-toc-filter-dim-hide t)
    ;; x is below the collapsed p: p is not dimmed, the entries without a
    ;; match are, the lines are those of the folds
    (f90-ts-toc--set-filter "x")
    (should (equal (f90-ts-mode-test--toc-lines)
                   (f90-ts-mode-test--toc-fold-initial-lines)))
    (should (equal (f90-ts-mode-test--toc-filter-dimmed-lines)
                   '("variables +2" "ifc: gen +1" "variables +1" "---contains---")))
    ;; expanding p shows the match, the interface without a match is dimmed
    (f90-ts-mode-test--toc-fold-at 6)    ; "subr: p +2"
    (should (equal (f90-ts-mode-test--toc-lines)
                   (append (butlast (f90-ts-mode-test--toc-fold-initial-lines))
                           '("  subr: p" "    variables +1" "    ifc: interface +1"))))
    (should (equal (f90-ts-mode-test--toc-filter-dimmed-lines)
                   '("variables +2" "ifc: gen +1" "variables +1" "---contains---"
                     "ifc: interface +1")))
    ;; the generic interface is collapsed, the match is shown through it, and
    ;; expanding it shows the match itself
    (f90-ts-toc--set-filter "sub1")
    (should (equal (f90-ts-mode-test--toc-filter-dimmed-lines)
                   '("variables +2" "variables +1" "---contains---" "subr: p" "variables +1"
                     "ifc: interface +1")))
    (f90-ts-mode-test--toc-fold-at 3)    ; "ifc: gen +1"
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m" "  variables +2" "  ifc: gen" "    proc: sub1"
                     "  variables +1" "  ---contains---" "  subr: p" "    variables +1"
                     "    ifc: interface +1")))
    (should (equal (f90-ts-mode-test--toc-filter-dimmed-lines)
                   '("variables +2" "variables +1" "---contains---" "subr: p" "variables +1"
                     "ifc: interface +1")))
    ;; nothing matches: everything is dimmed
    (f90-ts-toc--set-filter "zzz")
    (should (= (length (f90-ts-mode-test--toc-filter-dimmed-lines))
               (length (f90-ts-mode-test--toc-lines))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-line-suffix-concat ()
  "The suffixes of the line functions are appended to the line in order."
  (f90-ts-mode-test--toc-fold-with-real src
    (with-current-buffer f90-ts-toc--buffer-name
      (let ((f90-ts-toc--line-suffix-functions
             (list (lambda (&rest _) " +1")
                   (lambda (&rest _) nil)
                   (lambda (&rest _) " >2")))
            (node (make-f90-ts-toc-buffer-node
                   :kind "module" :name "m" :label "m")))
        (should (equal (substring-no-properties
                        (f90-ts-toc--node-line node 0 '(("module" . "m")) nil))
                       "m +1 >2"))))))


;;;-----------------------------------------------------------------------------
;; derived types

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-type-bound ()
  "A derived type is collapsed initially, expanded it shows variables and
type-bound statements."
  (let ((f90-ts-mode-test--toc-expand-all nil))
    (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-bound-text
      (let* ((collapsed '("mod: m"
                          "  type: t +10"))
             (expanded '("mod: m"
                         "  type: t"
                         "    variables +2"
                         "    ---contains---"
                         "    proc: d" "    proc: p" "    proc: q" "    proc: r"
                         "    gen: g" "    gen: operator(+)"
                         "    fin: f1" "    fin: f2"))
             (group-expanded (append '("mod: m" "  type: t"
                                       "    var: i" "    var: j")
                                     (nthcdr 3 expanded))))
        (should (equal (f90-ts-mode-test--toc-lines) collapsed))
        ;; the type is expanded, its group of variables is collapsed
        (f90-ts-mode-test--toc-fold-at 2)       ; "type: t +10"
        (should (equal (f90-ts-mode-test--toc-lines) expanded))
        ;; the group of the variables can be expanded, the others stay
        (f90-ts-mode-test--toc-fold-at 3)       ; "variables +2"
        (should (equal (f90-ts-mode-test--toc-lines) group-expanded))
        (f90-ts-mode-test--toc-fold-at 3)       ; "var: i"
        (should (equal (f90-ts-mode-test--toc-lines) expanded))
        ;; the type itself is folded as a whole
        (f90-ts-mode-test--toc-fold-at 2)       ; "type: t"
        (should (equal (f90-ts-mode-test--toc-lines) collapsed))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--fold-type-bound-leaf ()
  "A type-bound procedure, generic or finalizer has no children to fold."
  (let ((f90-ts-mode-test--toc-expand-all nil))
    (f90-ts-mode-test--toc-with-real src f90-ts-mode-test--toc-bound-text
      ;; the type is collapsed initially
      (f90-ts-mode-test--toc-fold-at 2)         ; "type: t +10"
      (let ((lines (f90-ts-mode-test--toc-lines)))
        (cl-loop
         ;; "proc: d" "gen: g" "fin: f1"
         for line in '(5 9 11)
         do (progn
              (f90-ts-mode-test--toc-fold-at line #'ignore)
              (should-error (f90-ts-toc-buffer-toggle-fold) :type 'user-error)
              (should (equal (f90-ts-mode-test--toc-lines) lines))))))))


(provide 'toc-fold)

;;; toc-fold.el ends here
