;;; toc-jump-registers.el --- Register tests for the toc of f90-ts-mode -*- lexical-binding: t; -*-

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
;; These subtests check the jump registers of the toc panel: the registers of
;; `f90-ts-toc-jump-register-chars', which are saved by
;; `f90-ts-toc--buffer-record-jump' and drawn in the right margin of the toc
;; buffer by `f90-ts-toc--buffer-update-jump-history-marks'.
;;
;; The rules under test:
;; - Registers are global.  The toc buffer keeps no history of its own, it
;;   draws the registers which hold a position in its source buffer, whoever
;;   set them.
;; - `f90-ts-toc-jump-registers' decides what happens: nil shows and records
;;   nothing, `show' shows the registers but never records, `jump' also
;;   records on a jump, and `jump-and-preview' records on a preview as well.
;; - A jump saves the position with `point-to-register', using the next char in
;;   round-robin order, unless the own span of the entry already contains a
;;   register.  Then nothing is saved.  The history is bounded by the number
;;   of chars, the register of the oldest entry is overwritten.
;; - The own span of an entry is its span without the spans of the entries
;;   shown below it.
;; - A toc line shows the char of a register in its own span.  A char of
;;   `f90-ts-toc-jump-register-chars' wins over other registers, then the one
;;   with the smallest position wins, for the same position the smallest char.
;; - Only graphic chars of width one are register chars.
;;
;; The tests use the real parse tree and the real commands
;; `f90-ts-toc-buffer-jump' and `f90-ts-toc-buffer-preview', with the panel
;; open, see `f90-ts-mode-test--toc-with-registers'.  `register-alist' is bound
;; by `f90-ts-mode-test--toc-with-options', so existing register set in
;; interactive runs does not leak into the test or is modified by the tests.
;;
;; The Fortran grammar is assumed to be available.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'f90-ts-mode)
(require 'f90-ts-mode-test)
(require 'f90-ts-toc)
(require 'toc-common)


;;;-----------------------------------------------------------------------------
;; auxiliary stuff

(defconst f90-ts-mode-test--toc-reg-source
  "module m
  implicit none
contains
  subroutine s1()
  end subroutine s1
  subroutine s2()
  end subroutine s2
  subroutine s3()
  end subroutine s3
end module m
"
  "Source text of the register tests: the module m with s1, s2 and s3.
The span of the entry m contains the ones of s1, s2 and s3, but the own span of
m, which has the header `implicit none', does not.")


(defconst f90-ts-mode-test--toc-reg-vars-source
  "module m
  integer :: x, y, z
contains
  subroutine s1()
  end subroutine s1
end module m
"
  "Source text with the variables x, y and z, which share one statement.")


(defmacro f90-ts-mode-test--toc-with-registers (var chars text &rest body)
  "Run BODY with VAR a source buffer holding TEXT and the panel open.
`f90-ts-toc-jump-register-chars' is CHARS and `f90-ts-toc-jump-registers'
is `jump', which is applied to the panel.  BODY runs with the source buffer
current.  The registers are those bound by
`f90-ts-mode-test--toc-with-options', and the cleanup is the one of
`f90-ts-mode-test--toc-with-real'."
  (declare (indent 3))
  `(f90-ts-mode-test--toc-with-real ,var ,text
     (setq f90-ts-toc-jump-register-chars ,chars
           f90-ts-toc-jump-registers      'jump)
     (f90-ts-toc--jump-chars-changed)
     ,@body))


(defun f90-ts-mode-test--toc-reg-entry-name (bol)
  "Return the name of the entry of the toc line starting at BOL.
The current buffer must be the toc buffer."
  (cdr (car (last (get-text-property bol 'f90-ts-toc-key)))))


(defun f90-ts-mode-test--toc-reg-line (name)
  "Return the start of the toc line of the entry NAME, or nil."
  (with-current-buffer f90-ts-toc--buffer-name
    (cl-loop
     for (bol . props) in (f90-ts-toc--lines)
     when (equal (cdr (car (last (plist-get props 'f90-ts-toc-key))))
                 name)
     return bol)))


(defun f90-ts-mode-test--toc-reg-jump (name)
  "Jump to the entry NAME with `f90-ts-toc-buffer-jump' in the toc buffer."
  (let ((bol (or (f90-ts-mode-test--toc-reg-line name)
                 (ert-fail (format "No toc line for entry %s" name)))))
    (with-current-buffer f90-ts-toc--buffer-name
      (goto-char bol)
      (f90-ts-toc-buffer-jump))))


(defun f90-ts-mode-test--toc-reg-preview (name)
  "Preview the entry NAME with `f90-ts-toc-buffer-preview' in the toc buffer."
  (let ((bol (or (f90-ts-mode-test--toc-reg-line name)
                 (ert-fail (format "No toc line for entry %s" name)))))
    (with-current-buffer f90-ts-toc--buffer-name
      (goto-char bol)
      (f90-ts-toc-buffer-preview))))


(defun f90-ts-mode-test--toc-reg-delete-at (name)
  "Delete the registers of the entry NAME with the command of the toc buffer."
  (let ((bol (or (f90-ts-mode-test--toc-reg-line name)
                 (ert-fail (format "No toc line for entry %s" name)))))
    (with-current-buffer f90-ts-toc--buffer-name
      (goto-char bol)
      (f90-ts-toc-buffer-delete-registers))))


(defun f90-ts-mode-test--toc-reg-marks ()
  "Return the marks of the right margin of the toc buffer.
The result is a list of (NAME . STRING) in the order of the lines, where NAME is
the name of the entry of the line and STRING the propertized string drawn in
the margin."
  (with-current-buffer f90-ts-toc--buffer-name
    (cl-loop
     for ov in (sort (cl-remove-if-not
                      (lambda (ov) (overlay-get ov 'f90-ts-toc-jump-history))
                      (overlays-in (point-min) (point-max)))
                     (lambda (a b) (< (overlay-start a) (overlay-start b))))
     for display = (get-text-property 0 'display
                                      (overlay-get ov 'before-string))
     collect (cons (f90-ts-mode-test--toc-reg-entry-name (overlay-start ov))
                   (cadr display)))))


(defun f90-ts-mode-test--toc-reg-shown ()
  "Return the chars drawn in the margin of the toc buffer.
The result is a list of (NAME . CHAR) in the order of the lines."
  (cl-loop
   for (name . string) in (f90-ts-mode-test--toc-reg-marks)
   collect (cons name (aref string 0))))


(defun f90-ts-mode-test--toc-reg-pos (char)
  "Return the position saved in the register CHAR, or nil."
  (let ((value (get-register char)))
    (and (markerp value)
         (marker-position value))))


(defun f90-ts-mode-test--toc-reg-set-chars ()
  "Return the chars of `f90-ts-toc-jump-register-chars' with a position saved.
The result is sorted by char.  It is taken from the option itself and does not
depend on `f90-ts-toc-jump-registers': in the mode nil the registers stay set,
although `f90-ts-toc--jump-register-chars' returns no chars then."
  (sort (cl-loop
         for char in (delete-dups (append f90-ts-toc-jump-register-chars nil))
         when (and (characterp char)
                   (f90-ts-mode-test--toc-reg-pos char))
         collect char)
        #'<))


(defun f90-ts-mode-test--toc-reg-source-pos (string)
  "Return the position of the first STRING in the current buffer."
  (f90-ts-mode-test--toc-pos (regexp-quote string)))


(defun f90-ts-mode-test--toc-reg-var-pos (name)
  "Return the position of the variable NAME of the statement `x, y, z'."
  (+ (f90-ts-mode-test--toc-reg-source-pos "x, y, z")
     (pcase name ("x" 0) ("y" 3) ("z" 6))))


(defun f90-ts-mode-test--toc-reg-set-chars-by-setting (value)
  "Set `f90-ts-toc-jump-register-chars' to VALUE like Customize does."
  (funcall (get 'f90-ts-toc-jump-register-chars 'custom-set)
           'f90-ts-toc-jump-register-chars value))


(defun f90-ts-mode-test--toc-reg-set-mode-by-setting (value)
  "Set `f90-ts-toc-jump-registers' to VALUE like Customize does.
The toc buffer is updated by the `:set' function."
  (funcall (get 'f90-ts-toc-jump-registers 'custom-set)
           'f90-ts-toc-jump-registers value))


;;;-----------------------------------------------------------------------------
;; register chars and their validation

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-char-p ()
  "Register chars are graphic chars of width one."
  (cl-loop
   for (char expected) in `((?a t) (?1 t) (?+ t) (?é t)
                            (?\s nil) (?\t nil) (?\C-g nil) (?\e nil)
                            (?\C-h nil) (127 nil) (?🐑 nil)
                            (#xa0 nil) (#x301 nil) (0 nil)
                            ("a" nil) (nil nil))
   do (should (eq (f90-ts-toc--register-char-p char) expected))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-chars-validated ()
  "The chars of the setting are validated and de-duplicated."
  (cl-loop
   for (input expected) in '(("abca"      (?a ?b ?c))
                             ((?a "x" ?b) (?a ?b))
                             ((?z ?z ?y)  (?z ?y))
                             ("a b"       (?a ?b))
                             ("a🐑b"      (?a ?b))
                             ("1é+"       (?1 ?é ?+))
                             (nil         nil)
                             (""          nil)
                             (65          nil))
   do (let ((f90-ts-toc-jump-register-chars input))
        (should (equal (f90-ts-toc--jump-register-chars) expected))))
  ;; the chars do not depend on the mode
  (let ((f90-ts-toc-jump-register-chars "abc"))
    (cl-loop
     for mode in f90-ts-toc--jump-registers-modes
     do (let ((f90-ts-toc-jump-registers mode))
          (should (equal (f90-ts-toc--jump-register-chars) '(?a ?b ?c)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-string-widget ()
  "The string widget of the setting rejects chars which are no register names."
  (with-temp-buffer
    (cl-loop
     for (value valid) in '(("abc" t) ("12345" t) ("" t) ("a b" nil)
                            ("a🐑" nil) ("a\tb" nil))
     do (let ((widget (widget-create
                       'string :value value
                       :validate #'f90-ts-toc--validate-register-string)))
          (should (eq (null (widget-apply widget :validate)) valid))
          (unless valid
            (should (string-match-p "Not usable as register names"
                                    (widget-get widget :error))))))))


;;;-----------------------------------------------------------------------------
;; spans

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-span-minus ()
  "Ranges of a span which are not covered by the sub spans."
  (cl-loop
   for (subspans expected)
   in '((nil               ((1 . 10)))
        (((3 . 5))         ((1 . 3) (5 . 10)))
        (((7 . 9) (3 . 5)) ((1 . 3) (5 . 7) (9 . 10)))
        (((3 . 6) (5 . 8)) ((1 . 3) (8 . 10)))
        (((1 . 4))         ((4 . 10)))
        (((1 . 10))        nil)
        (((12 . 15))       ((1 . 10)))
        (((8 . 15))        ((1 . 8)))
        (((0 . 3))         ((3 . 10))))
   do (let ((copy (copy-tree subspans)))
        (should (equal (f90-ts-toc--span-minus '(1 . 10) subspans)
                       expected))
        ;; the sub spans are not modified
        (should (equal subspans copy)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-own-ranges ()
  "Own ranges of lines: the span without the spans of the lines below."
  ;; lines of a toc buffer: (POS . PLIST); a reference line has no span and
  ;; no depth, a line with a depth only has no span of its own
  (let ((lines (list (cons 1  '(f90-ts-toc-depth 0 f90-ts-toc-span (1 . 100)))
                     (cons 10 '(f90-ts-toc-depth 1 f90-ts-toc-span (10 . 20)))
                     (cons 20 '(f90-ts-toc-ref t))
                     (cons 30 '(f90-ts-toc-depth 2 f90-ts-toc-span (12 . 15)))
                     (cons 40 '(f90-ts-toc-depth 1))
                     (cons 50 '(f90-ts-toc-depth 1 f90-ts-toc-span (40 . 50)))
                     (cons 60 '(f90-ts-toc-depth 0 f90-ts-toc-span (100 . 120))))))
    (should (equal (cl-loop
                    for tail on lines
                    collect (f90-ts-toc--own-ranges tail))
                   '(((1 . 10) (20 . 40) (50 . 100))
                     ((10 . 12) (15 . 20))
                     nil
                     ((12 . 15))
                     nil
                     ((40 . 50))
                     ((100 . 120)))))))


;;;-----------------------------------------------------------------------------
;; registers of the source buffer

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-order ()
  "The registers are sorted by class, position and char; markers only."
  (f90-ts-mode-test--toc-with-options ()
    (f90-ts-mode-test--toc-with-other-buffer other
      (with-temp-buffer
        (insert "0123456789abcdef")
        (with-current-buffer other
          (insert "0123456789")
          (set-register ?i (copy-marker 1)))
        (let ((buf (current-buffer))
              (f90-ts-toc-jump-register-chars "abc")
              (f90-ts-toc-jump-registers 'show)
              (dead (copy-marker 2)))
          (set-register ?a (copy-marker 9))
          (set-register ?b (copy-marker 4))
          (set-register ?c (copy-marker 4))
          (set-register ?f (copy-marker 3))
          (set-register ?g (copy-marker 12))
          ;; the marker of a window configuration is a position as well
          (set-register ?w (list (current-window-configuration)
                                 (copy-marker 5)))
          ;; but not text, a file, a dead marker or one of another buffer
          (set-register ?h "text")
          (set-register ?k '(file . "/tmp/f90-ts-toc-jump-registers-test"))
          (set-register ?d dead)
          (set-marker dead nil)
          ;; the chars of the setting first, by position, then by char,
          ;; then the other registers by position
          (should (equal (f90-ts-toc--jump-registers buf)
                         '((?b 4 0) (?c 4 0) (?a 9 0)
                           (?f 3 1) (?w 5 1) (?g 12 1))))
          ;; the first one in the ranges is the one to show
          (let ((regs (f90-ts-toc--jump-registers buf)))
            (cl-loop
             for (ranges expected) in '((((1 . 4) (8 . 10)) ?a)
                                        (((1 . 4))          ?f)
                                        (((4 . 5))          ?b)
                                        (((4 . 6))          ?b)
                                        (((5 . 6))          ?w)
                                        (((20 . 30))        nil))
             do (should (eq (car (f90-ts-toc--register-in-ranges
                                  regs ranges))
                            expected))))
          ;; the registers of the other buffer are the ones of that buffer
          (should (equal (f90-ts-toc--jump-registers other) '((?i 1 1))))
          ;; without chars all registers are of the class 1, by position
          (let ((f90-ts-toc-jump-register-chars nil))
            (should (equal (f90-ts-toc--jump-registers buf)
                           '((?f 3 1) (?b 4 1) (?c 4 1) (?w 5 1)
                             (?a 9 1) (?g 12 1)))))
          ;; and nothing is shown in the mode nil
          (let ((f90-ts-toc-jump-registers nil))
            (should-not (f90-ts-toc--jump-registers buf)))
          ;; and there is nothing to show for a dead buffer
          (should-not (f90-ts-toc--jump-registers nil)))))))


;;;-----------------------------------------------------------------------------
;; jump sequences

(defconst f90-ts-mode-test--toc-reg-jump-cases
  '(;; TITLE CHARS JUMPS SHOWN SET
    ;; SHOWN is the list of (NAME . CHAR) of the lines with a char, SET the
    ;; chars with a saved position, sorted.  A line shows the registers of its
    ;; own span, so the module m shows none of the subroutines.
    ("jump to a subroutine"
     "abc" ("s1")
     (("s1" . ?a))
     (?a))
    ("the same entry twice records once"
     "abc" ("s1" "s1")
     (("s1" . ?a))
     (?a))
    ("parent of a recorded entry records a new char"
     "abc" ("s1" "m")
     (("m" . ?b) ("s1" . ?a))
     (?a ?b))
    ("child of a recorded entry records a new char"
     "abc" ("m" "s1")
     (("m" . ?a) ("s1" . ?b))
     (?a ?b))
    ("siblings"
     "abc" ("s1" "s2")
     (("s1" . ?a) ("s2" . ?b))
     (?a ?b))
    ("siblings in reverse order"
     "abc" ("s2" "s1")
     (("s1" . ?b) ("s2" . ?a))
     (?a ?b))
    ("one char, the oldest register is overwritten"
     "a" ("s1" "s2")
     (("s2" . ?a))
     (?a))
    ("two chars, the char of the oldest entry is reused"
     "ab" ("s1" "s2" "s3")
     (("s2" . ?b) ("s3" . ?a))
     (?a ?b))
    ("duplicate chars are removed"
     "aab" ("s1" "s2")
     (("s1" . ?a) ("s2" . ?b))
     (?a ?b))
    ("digits as chars"
     "12" ("s1")
     (("s1" . ?1))
     (?1))
    ("a list of chars"
     (?x ?y) ("s2" "s3")
     (("s2" . ?x) ("s3" . ?y))
     (?x ?y))
    ("chars which are no register names are ignored"
     "a b" ("s1" "s2" "s3")
     (("s2" . ?b) ("s3" . ?a))
     (?a ?b))
    ("feature disabled"
     nil ("s1" "s2")
     nil
     nil))
  "Jump sequences with the expected margin chars and registers.
Each element is (TITLE CHARS JUMPS SHOWN SET).  CHARS is the value of
`f90-ts-toc-jump-register-chars', JUMPS the names of the entries of
`f90-ts-mode-test--toc-reg-source' jumped to in this order.")


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-jump-table ()
  "Jumps from the toc buffer record registers and draw their chars."
  (cl-loop
   for (title chars jumps shown set) in f90-ts-mode-test--toc-reg-jump-cases
   do (ert-info (title)
        (f90-ts-mode-test--toc-with-registers
         src chars
         f90-ts-mode-test--toc-reg-source
         (mapc #'f90-ts-mode-test--toc-reg-jump jumps)
         (should (equal (f90-ts-mode-test--toc-reg-shown) shown))
         (should (equal (f90-ts-mode-test--toc-reg-set-chars) set))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-jump-position ()
  "A jump saves the position it lands on: the span start of a structure."
  (f90-ts-mode-test--toc-with-registers src "abc"
      f90-ts-mode-test--toc-reg-source
    (f90-ts-mode-test--toc-reg-jump "s2")
    (should (= (f90-ts-mode-test--toc-reg-pos ?a)
               (point)
               (f90-ts-mode-test--toc-reg-source-pos "  subroutine s2")))
    (f90-ts-mode-test--toc-reg-jump "m")
    (should (= (f90-ts-mode-test--toc-reg-pos ?b) (point-min)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-preview ()
  "A preview records a register only if `f90-ts-toc-jump-registers' says so."
  (f90-ts-mode-test--toc-with-registers src "abc"
      f90-ts-mode-test--toc-reg-source
    (f90-ts-mode-test--toc-reg-preview "s1")
    (should-not (f90-ts-mode-test--toc-reg-set-chars))
    (should-not (f90-ts-mode-test--toc-reg-shown))
    (setq f90-ts-toc-jump-registers 'jump-and-preview)
    (f90-ts-mode-test--toc-reg-preview "s1")
    (should (equal (f90-ts-mode-test--toc-reg-shown) '(("s1" . ?a))))
    ;; like a jump: nothing is recorded for an entry which shows a register
    (f90-ts-mode-test--toc-reg-preview "s1")
    (should (equal (f90-ts-mode-test--toc-reg-set-chars) '(?a)))
    (f90-ts-mode-test--toc-reg-preview "s2")
    (should (equal (f90-ts-mode-test--toc-reg-shown)
                   '(("s1" . ?a) ("s2" . ?b))))))


;;;-----------------------------------------------------------------------------
;; margin and settings

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-margin ()
  "One column of the right margin is reserved while there are chars."
  (f90-ts-mode-test--toc-with-registers src "ab"
      f90-ts-mode-test--toc-reg-source
    (let ((win (get-buffer-window f90-ts-toc--buffer-name 'visible)))
      (with-current-buffer f90-ts-toc--buffer-name
        (should (eql right-margin-width 1))
        (should (eql left-margin-width 0))
        (should (eql (cdr (window-margins win)) 1))
        ;; a left margin is never kept
        (setq-local left-margin-width 5)
        (f90-ts-toc--buffer-apply-jump-margin)
        (should (eql left-margin-width 0))
        (should (eql right-margin-width 1))
        ;; the mode nil: no margin
        (setq f90-ts-toc-jump-registers nil)
        (f90-ts-toc--buffer-apply-jump-margin)
        (should (eql right-margin-width 0))
        (should-not (eql (cdr (window-margins win)) 1)))))
  ;; the margin does not depend on the chars, registers set by other means are
  ;; drawn without chars as well, unless the mode is nil
  (f90-ts-mode-test--toc-with-registers src nil
      f90-ts-mode-test--toc-reg-source
    (with-current-buffer f90-ts-toc--buffer-name
      (should (eql right-margin-width 1))
      (should (eql left-margin-width 0))
      (setq f90-ts-toc-jump-registers nil)
      (f90-ts-toc--buffer-apply-jump-margin)
      (should (eql right-margin-width 0)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-margin-face ()
  "The chars of the margin have the register face."
  (f90-ts-mode-test--toc-with-registers src "ab"
      f90-ts-mode-test--toc-reg-source
    (f90-ts-mode-test--toc-reg-jump "s1")
    (let ((marks (f90-ts-mode-test--toc-reg-marks)))
      (should (= (length marks) 1))
      (should (equal (cdar marks) "a"))
      (should (eq (get-text-property 0 'face (cdar marks))
                  'f90-ts-toc-jump-register-face)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-set-chars ()
  "The `:set' function of the chars updates the toc buffer."
  (f90-ts-mode-test--toc-with-registers src "ab"
      f90-ts-mode-test--toc-reg-source
    (f90-ts-mode-test--toc-reg-jump "s1")
    (should (equal (f90-ts-mode-test--toc-reg-shown) '(("s1" . ?a))))
    ;; without chars the register is still shown, like any other register
    (f90-ts-mode-test--toc-reg-set-chars-by-setting nil)
    (with-current-buffer f90-ts-toc--buffer-name
      (should (eql right-margin-width 1)))
    (should (equal (f90-ts-mode-test--toc-reg-shown) '(("s1" . ?a))))
    (f90-ts-mode-test--toc-reg-set-chars-by-setting "ab")
    (with-current-buffer f90-ts-toc--buffer-name
      (should (eql right-margin-width 1)))
    (should (equal (f90-ts-mode-test--toc-reg-shown) '(("s1" . ?a))))
    ;; a register of the old chars which is not one of the new ones is still
    ;; shown, as any other register
    (f90-ts-mode-test--toc-reg-set-chars-by-setting "xy")
    (should (equal (f90-ts-mode-test--toc-reg-shown) '(("s1" . ?a))))
    ;; there may be no toc buffer, which is no error
    (f90-ts-toc-buffer-quit)
    (should-not (get-buffer f90-ts-toc--buffer-name))
    (f90-ts-mode-test--toc-reg-set-chars-by-setting "ab")))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-set-mode ()
  "The `:set' function of the mode updates the toc buffer."
  (f90-ts-mode-test--toc-with-registers src "ab"
      f90-ts-mode-test--toc-reg-source
    (f90-ts-mode-test--toc-reg-jump "s1")
    (should (equal (f90-ts-mode-test--toc-reg-shown) '(("s1" . ?a))))
    (let ((set (get 'f90-ts-toc-jump-registers 'custom-set)))
      (funcall set 'f90-ts-toc-jump-registers nil)
      (with-current-buffer f90-ts-toc--buffer-name
        (should (eql right-margin-width 0)))
      (should-not (f90-ts-mode-test--toc-reg-shown))
      ;; all modes except nil show the register again
      (cl-loop
       for mode in '(show jump jump-and-preview)
       do (progn
            (funcall set 'f90-ts-toc-jump-registers nil)
            (funcall set 'f90-ts-toc-jump-registers mode)
            (with-current-buffer f90-ts-toc--buffer-name
              (should (eql right-margin-width 1)))
            (should (equal (f90-ts-mode-test--toc-reg-shown)
                           '(("s1" . ?a)))))))))


(defconst f90-ts-mode-test--toc-reg-mode-cases
  '(;; TITLE MODE ACTIONS SHOWN SET
    ;; The registers of the first jump to s1, recorded in the mode `jump', exist
    ;; before MODE is set and ACTIONS, a list of (COMMAND . ENTRY), are run.
    ("off: nothing shown and nothing recorded, the register stays"
     nil ((jump . "s2") (preview . "s3"))
     nil
     (?a))
    ("show: the register is shown, jump and preview record nothing"
     show ((jump . "s2") (preview . "s3"))
     (("s1" . ?a))
     (?a))
    ("jump: a jump records, a preview does not"
     jump ((preview . "s3") (jump . "s2"))
     (("s1" . ?a) ("s2" . ?b))
     (?a ?b))
    ("jump-and-preview: a jump records and a preview does"
     jump-and-preview ((preview . "s3") (jump . "s2"))
     (("s1" . ?a) ("s2" . ?c) ("s3" . ?b))
     (?a ?b ?c)))
  "Modes of `f90-ts-toc-jump-registers' with the effect of jump and preview.
Each element is (TITLE MODE ACTIONS SHOWN SET), see the comment.  SHOWN and SET
are as in `f90-ts-mode-test--toc-reg-jump-cases'.")


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-mode-table ()
  "Jump and preview record registers as the mode says, and show them or not."
  (cl-loop
   for (title mode actions shown set) in f90-ts-mode-test--toc-reg-mode-cases
   do (ert-info (title)
        (f90-ts-mode-test--toc-with-registers
         src "abc"
         f90-ts-mode-test--toc-reg-source
         (f90-ts-mode-test--toc-reg-jump "s1")
         (f90-ts-mode-test--toc-reg-set-mode-by-setting mode)
         (cl-loop
          for (command . entry) in actions
          do (cl-ecase command
               (jump    (f90-ts-mode-test--toc-reg-jump entry))
               (preview (f90-ts-mode-test--toc-reg-preview entry))))
         (should (equal (f90-ts-mode-test--toc-reg-shown) shown))
         (should (equal (f90-ts-mode-test--toc-reg-set-chars) set))
         (with-current-buffer f90-ts-toc--buffer-name
           (should (eql right-margin-width (if mode 1 0))))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-show-keeps-registers ()
  "The mode `show' draws registers set by hand, which are never recorded over."
  (f90-ts-mode-test--toc-with-registers src "ab"
      f90-ts-mode-test--toc-reg-source
    (setq f90-ts-toc-jump-registers 'show)
    (f90-ts-toc--jump-chars-changed)
    (set-register ?a (copy-marker
                      (f90-ts-mode-test--toc-reg-source-pos "subroutine s1")))
    (f90-ts-toc--refresh-register-marks)
    (should (equal (f90-ts-mode-test--toc-reg-shown) '(("s1" . ?a))))
    (f90-ts-mode-test--toc-reg-jump "s2")
    (f90-ts-mode-test--toc-reg-preview "s2")
    (should (equal (f90-ts-mode-test--toc-reg-shown) '(("s1" . ?a))))
    (should-not (f90-ts-mode-test--toc-reg-pos ?b))))


(defconst f90-ts-mode-test--toc-reg-no-chars-cases
  '(;; MODE SHOWN MARGIN
    ;; A register set by hand on the entry s1, no chars set.
    (nil              nil              0)
    (show             (("s1" . ?x))    1)
    (jump             (("s1" . ?x))    1)
    (jump-and-preview (("s1" . ?x))    1))
  "Modes of `f90-ts-toc-jump-registers' without chars and what the panel shows.
Each element is (MODE SHOWN MARGIN), SHOWN as in
`f90-ts-mode-test--toc-reg-jump-cases'.")


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-no-chars ()
  "Without chars registers set by other means are shown, but nothing is recorded."
  (cl-loop
   for (mode shown margin) in f90-ts-mode-test--toc-reg-no-chars-cases
   do (ert-info ((format "mode %s" mode))
        (f90-ts-mode-test--toc-with-registers
         src nil
         f90-ts-mode-test--toc-reg-source
         (set-register ?x (copy-marker
                           (f90-ts-mode-test--toc-reg-source-pos
                            "subroutine s1")))
         (f90-ts-mode-test--toc-reg-set-mode-by-setting mode)
         (f90-ts-toc--refresh-register-marks)
         (should (equal (f90-ts-mode-test--toc-reg-shown) shown))
         (with-current-buffer f90-ts-toc--buffer-name
           (should (eql right-margin-width margin)))
         ;; no chars, so nothing is recorded in any mode
         (f90-ts-mode-test--toc-reg-jump "s2")
         (f90-ts-mode-test--toc-reg-preview "s3")
         (should (equal (mapcar #'car register-alist) '(?x)))
         (should (equal (f90-ts-mode-test--toc-reg-shown) shown))))))


(defun f90-ts-mode-test--toc-reg-message (mode)
  "Set MODE with `f90-ts-toc-buffer-set-jump-registers', return the message."
  (let (msg)
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (setq msg (apply #'format fmt args)))))
      (with-current-buffer f90-ts-toc--buffer-name
        (f90-ts-toc-buffer-set-jump-registers mode)))
    msg))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-set-command ()
  "The command to set the mode: value, message, invalid modes."
  (f90-ts-mode-test--toc-with-registers src "ab"
      f90-ts-mode-test--toc-reg-source
    (cl-loop
     for (mode regexp) in '((nil              "registers off")
                            (show             "shown, not recorded")
                            (jump             "recorded on jump$")
                            (jump-and-preview "on jump and preview"))
     do (progn
          (should (string-match-p regexp
                                  (f90-ts-mode-test--toc-reg-message mode)))
          (should (eq f90-ts-toc-jump-registers mode))
          (with-current-buffer f90-ts-toc--buffer-name
            (should (eql right-margin-width (if mode 1 0))))))
    ;; invalid modes are rejected and leave the setting as it is
    (f90-ts-toc-buffer-set-jump-registers 'show)
    (cl-loop
     for bad in '(t preview "jump" 1)
     do (progn
          (should-error (f90-ts-toc-buffer-set-jump-registers bad)
                        :type 'user-error)
          (should (eq f90-ts-toc-jump-registers 'show)))))
  ;; without chars there is nothing to show or record, which is said
  (f90-ts-mode-test--toc-with-registers src nil
      f90-ts-mode-test--toc-reg-source
    (cl-loop
     for mode in '(jump jump-and-preview)
     do (should (string-match-p "has no chars"
                                (f90-ts-mode-test--toc-reg-message mode))))
    ;; the modes which record nothing do not need chars
    (cl-loop
     for mode in '(nil show)
     do (should-not (string-match-p "has no chars"
                                    (f90-ts-mode-test--toc-reg-message mode))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-cycle ()
  "Cycling the registers: off, show, jump, jump and preview, and around."
  (f90-ts-mode-test--toc-with-registers src "abc"
      f90-ts-mode-test--toc-reg-source
    (f90-ts-mode-test--toc-reg-jump "s1")
    (should (equal (f90-ts-mode-test--toc-reg-shown) '(("s1" . ?a))))
    (should (eq f90-ts-toc-jump-registers 'jump))
    ;; jump -> jump-and-preview
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-cycle-jump-registers)
      (should (eq f90-ts-toc-jump-registers 'jump-and-preview))
      (should (eql right-margin-width 1)))
    (should (equal (f90-ts-mode-test--toc-reg-shown) '(("s1" . ?a))))
    ;; jump-and-preview -> off: nothing recorded or shown, the registers stay
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-cycle-jump-registers)
      (should-not f90-ts-toc-jump-registers)
      (should (eql right-margin-width 0)))
    (should-not (f90-ts-mode-test--toc-reg-shown))
    (should-not (f90-ts-toc--jump-registers src))
    (f90-ts-mode-test--toc-reg-jump "s2")
    (should (f90-ts-mode-test--toc-reg-pos ?a))
    (should-not (f90-ts-mode-test--toc-reg-pos ?b))
    ;; off -> show: shown again, but a jump records nothing
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-cycle-jump-registers)
      (should (eq f90-ts-toc-jump-registers 'show))
      (should (eql right-margin-width 1)))
    (should (equal (f90-ts-mode-test--toc-reg-shown) '(("s1" . ?a))))
    (f90-ts-mode-test--toc-reg-jump "s2")
    (should-not (f90-ts-mode-test--toc-reg-pos ?b))
    ;; show -> jump: a jump records again
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc-buffer-cycle-jump-registers)
      (should (eq f90-ts-toc-jump-registers 'jump)))
    (f90-ts-mode-test--toc-reg-jump "s2")
    (should (equal (f90-ts-mode-test--toc-reg-shown)
                   '(("s1" . ?a) ("s2" . ?b))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-keys ()
  "The commands of the registers are bound in the toc buffer."
  (should (eq (lookup-key f90-ts-toc-mode-map "D")
              #'f90-ts-toc-buffer-delete-registers))
  (should (eq (lookup-key f90-ts-toc-mode-map "j")
              #'f90-ts-toc-buffer-cycle-jump-registers))
  (should (commandp #'f90-ts-toc-buffer-set-jump-registers)))


;;;-----------------------------------------------------------------------------
;; marks follow the toc and the source

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-marks-after-render ()
  "The marks are drawn again after a render of the toc buffer."
  (f90-ts-mode-test--toc-with-registers src "abc"
      f90-ts-mode-test--toc-reg-source
    (f90-ts-mode-test--toc-reg-jump "s2")
    (let ((shown (f90-ts-mode-test--toc-reg-shown)))
      (should (equal shown '(("s2" . ?a))))
      (with-current-buffer f90-ts-toc--buffer-name
        (f90-ts-toc--buffer-rerender t))
      (should (equal (f90-ts-mode-test--toc-reg-shown) shown))
      (with-current-buffer f90-ts-toc--buffer-name
        (f90-ts-toc--buffer-rerender))
      (should (equal (f90-ts-mode-test--toc-reg-shown) shown)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-marks-follow-edits ()
  "The registers are markers: the marks stay at their entries after an edit."
  (f90-ts-mode-test--toc-with-registers src "abc"
      f90-ts-mode-test--toc-reg-source
    (f90-ts-mode-test--toc-reg-jump "s1")
    (f90-ts-mode-test--toc-reg-jump "s3")
    (let ((shown (f90-ts-mode-test--toc-reg-shown)))
      (should (equal shown '(("s1" . ?a) ("s3" . ?b))))
      (goto-char (point-min))
      (insert "! a comment line before the module\n! and a second one\n")
      (f90-ts-toc--buffer-update (current-buffer))
      (should (equal (f90-ts-mode-test--toc-reg-shown) shown))
      (should (equal (f90-ts-mode-test--toc-reg-set-chars) '(?a ?b))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-by-hand ()
  "Registers set by other means are shown, the chars of the setting first."
  ;; registers are global: the toc buffer shows the ones set by other means,
  ;; for example with `point-to-register', and follows the timer
  (f90-ts-mode-test--toc-with-registers src "123"
      f90-ts-mode-test--toc-reg-source
    (let ((in-header (f90-ts-mode-test--toc-reg-source-pos "implicit none"))
          (in-s2     (f90-ts-mode-test--toc-reg-source-pos "end subroutine s2"))
          (in-s3     (f90-ts-mode-test--toc-reg-source-pos "end subroutine s3")))
      ;; a register which is not one of the chars is shown in its entry
      (set-register ?f (copy-marker in-s2))
      (f90-ts-toc--refresh-register-marks)
      (should (equal (f90-ts-mode-test--toc-reg-shown) '(("s2" . ?f))))
      ;; in the header of the module only the module shows it: the span of
      ;; the module without the ones of its subroutines
      (set-register ?f (copy-marker in-header))
      (f90-ts-toc--refresh-register-marks)
      (should (equal (f90-ts-mode-test--toc-reg-shown) '(("m" . ?f))))
      ;; a char of the setting wins, wherever it is in the span
      (set-register ?f (copy-marker in-s2))
      (set-register ?2 (copy-marker (+ in-s2 8)))
      (f90-ts-toc--refresh-register-marks)
      (should (equal (f90-ts-mode-test--toc-reg-shown) '(("s2" . ?2))))
      ;; of two chars of the setting the first one in the source
      (set-register ?1 (copy-marker (+ in-s2 12)))
      (f90-ts-toc--refresh-register-marks)
      (should (equal (f90-ts-mode-test--toc-reg-shown) '(("s2" . ?2))))
      (set-register ?1 (copy-marker (+ in-s2 4)))
      (f90-ts-toc--refresh-register-marks)
      (should (equal (f90-ts-mode-test--toc-reg-shown) '(("s2" . ?1))))
      ;; another entry shows its own
      (set-register ?3 (copy-marker in-s3))
      (f90-ts-toc--refresh-register-marks)
      (should (equal (f90-ts-mode-test--toc-reg-shown)
                     '(("s2" . ?1) ("s3" . ?3))))
      ;; without registers nothing is shown
      (mapc (lambda (char) (set-register char nil)) '(?1 ?2 ?3 ?f))
      (f90-ts-toc--refresh-register-marks)
      (should-not (f90-ts-mode-test--toc-reg-shown))
      ;; a jump does not use a char for an entry which shows a register
      (set-register ?f (copy-marker in-s2))
      (f90-ts-toc--refresh-register-marks)
      (f90-ts-mode-test--toc-reg-jump "s2")
      (should-not (f90-ts-mode-test--toc-reg-set-chars))
      (should (equal (f90-ts-mode-test--toc-reg-shown) '(("s2" . ?f)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-other-source ()
  "The positions of another buffer are no positions of the source buffer."
  (f90-ts-mode-test--toc-with-registers src "abc"
      f90-ts-mode-test--toc-reg-source
    (f90-ts-mode-test--toc-reg-jump "s1")
    (let ((shown (f90-ts-mode-test--toc-reg-shown)))
      ;; no chars are drawn for the other buffer, but the register is set
      (with-temp-buffer
        (insert f90-ts-mode-test--toc-reg-source)
        (f90-ts-mode)
        (f90-ts-toc--buffer-update (current-buffer))
        (should-not (f90-ts-mode-test--toc-reg-shown))
        (should (equal (f90-ts-mode-test--toc-reg-set-chars) '(?a))))
      (f90-ts-toc--buffer-update src)
      (should (equal (f90-ts-mode-test--toc-reg-shown) shown)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-killed-source ()
  "Nothing is drawn for a killed source buffer, and clearing forgets the marks."
  (f90-ts-mode-test--toc-with-text src f90-ts-mode-test--toc-reg-source
    (let ((f90-ts-toc-jump-register-chars "abc")
          (f90-ts-toc-jump-registers 'show))
      (f90-ts-toc--buffer-update src)
      (with-current-buffer src
        (goto-char (f90-ts-mode-test--toc-reg-source-pos "subroutine s1"))
        (point-to-register ?a))
      (f90-ts-toc--refresh-register-marks)
      (should (equal (f90-ts-mode-test--toc-reg-shown) '(("s1" . ?a))))
      (with-current-buffer f90-ts-toc--buffer-name
        (kill-buffer src)
        ;; the register has no buffer any more, nothing is drawn
        (f90-ts-toc--buffer-update-jump-history-marks)
        (should-not f90-ts-toc--buffer-drawn-registers)
        (should-not (f90-ts-mode-test--toc-reg-shown))
        ;; and clearing the buffer forgets what was drawn
        (f90-ts-toc--buffer-clear)
        (should-not f90-ts-toc--buffer-drawn-registers)
        (should-not (f90-ts-mode-test--toc-reg-shown))))))


;;;-----------------------------------------------------------------------------
;; delete registers

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-delete ()
  "Delete the registers in the whole span of an entry, sub-entries included."
  ;; all registers in the whole span of the entry are deleted, the ones of the
  ;; sub-entries as well, whether they are chars of the setting or not
  (f90-ts-mode-test--toc-with-registers src "abc"
      f90-ts-mode-test--toc-reg-source
    (let ((in-s3 (f90-ts-mode-test--toc-reg-source-pos "end subroutine s3")))
      (f90-ts-mode-test--toc-reg-jump "s1")
      (f90-ts-mode-test--toc-reg-jump "s2")
      (set-register ?f (copy-marker in-s3))
      (set-register ?h "text")
      (f90-ts-toc--refresh-register-marks)
      (should (equal (f90-ts-mode-test--toc-reg-shown)
                     '(("s1" . ?a) ("s2" . ?b) ("s3" . ?f))))
      ;; the span of a subroutine contains its own registers only
      (f90-ts-mode-test--toc-reg-delete-at "s1")
      (should (equal (f90-ts-mode-test--toc-reg-shown)
                     '(("s2" . ?b) ("s3" . ?f))))
      (should-not (get-register ?a))
      ;; nothing in the span: nothing happens
      (f90-ts-mode-test--toc-reg-delete-at "s1")
      (should (equal (f90-ts-mode-test--toc-reg-shown)
                     '(("s2" . ?b) ("s3" . ?f))))
      ;; the module has all the others in its span, but registers which hold
      ;; no position stay
      (f90-ts-mode-test--toc-reg-delete-at "m")
      (should-not (f90-ts-mode-test--toc-reg-shown))
      (should-not (get-register ?b))
      (should-not (get-register ?f))
      (should (equal (get-register ?h) "text")))))


;;;-----------------------------------------------------------------------------
;; variables of one statement

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-vars-by-hand ()
  "Variables of one statement share it, each shows the registers of its share."
  ;; the statement is shared: x gets what is before it and up to y, y the part
  ;; up to z, and z the rest up to the end of the line.  What is before x
  ;; starts at the beginning of the line, but not before: the previous line
  ;; belongs to the module.
  (f90-ts-mode-test--toc-with-registers src "abc"
      f90-ts-mode-test--toc-reg-vars-source
    (let ((x (f90-ts-mode-test--toc-reg-var-pos "x"))
          (y (f90-ts-mode-test--toc-reg-var-pos "y"))
          (z (f90-ts-mode-test--toc-reg-var-pos "z")))
      (cl-loop
       for (title pos expected)
       in `(("at x"                  ,x      "x")
            ("newline of the line before"
             ,(f90-ts-mode-test--toc-reg-source-pos "\n  integer")
             "m")
            ("indentation before the keyword"
             ,(f90-ts-mode-test--toc-reg-source-pos "  integer")
             "x")
            ("keyword before x"
             ,(f90-ts-mode-test--toc-reg-source-pos "integer")
             "x")
            ("comma after x"         ,(1+ x) "x")
            ("blank after the comma" ,(+ x 2) "x")
            ("at y"                  ,y      "y")
            ("comma after y"         ,(1+ y) "y")
            ("at z"                  ,z      "z")
            ("newline after z"       ,(1+ z) "z")
            ;; the contains line is the one of the separator, which has no name
            ("next line"
             ,(f90-ts-mode-test--toc-reg-source-pos "contains")
             nil))
       do (ert-info (title)
            (set-register ?f (copy-marker pos))
            (f90-ts-toc--refresh-register-marks)
            (should (equal (f90-ts-mode-test--toc-reg-shown)
                           (list (cons expected ?f))))))
      ;; one register per variable: each shows its own, none shows two
      (set-register ?f (copy-marker x))
      (set-register ?g (copy-marker z))
      (f90-ts-toc--refresh-register-marks)
      (should (equal (f90-ts-mode-test--toc-reg-shown)
                     '(("x" . ?f) ("z" . ?g))))
      (set-register ?w (copy-marker y))
      (f90-ts-toc--refresh-register-marks)
      (should (equal (f90-ts-mode-test--toc-reg-shown)
                     '(("x" . ?f) ("y" . ?w) ("z" . ?g)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-vars-jumps ()
  "A jump to a variable records unless a register is on this variable."
  ;; whatever the registers on its siblings are
  (f90-ts-mode-test--toc-with-registers src "abc"
      f90-ts-mode-test--toc-reg-vars-source
    (f90-ts-mode-test--toc-reg-jump "y")
    (should (equal (f90-ts-mode-test--toc-reg-shown) '(("y" . ?a))))
    (should (= (f90-ts-mode-test--toc-reg-pos ?a)
               (f90-ts-mode-test--toc-reg-var-pos "y")))
    ;; the register on y is no register of z
    (f90-ts-mode-test--toc-reg-jump "z")
    (should (equal (f90-ts-mode-test--toc-reg-shown)
                   '(("y" . ?a) ("z" . ?b))))
    (f90-ts-mode-test--toc-reg-jump "x")
    (should (equal (f90-ts-mode-test--toc-reg-shown)
                   '(("x" . ?c) ("y" . ?a) ("z" . ?b))))
    ;; all three have one: nothing is consumed or overwritten
    (f90-ts-mode-test--toc-reg-jump "y")
    (f90-ts-mode-test--toc-reg-jump "x")
    (should (equal (f90-ts-mode-test--toc-reg-set-chars) '(?a ?b ?c)))
    (should (equal (f90-ts-mode-test--toc-reg-shown)
                   '(("x" . ?c) ("y" . ?a) ("z" . ?b))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--register-vars-delete ()
  "A variable deletes the registers of its own share of the statement only."
  ;; the same share which shows a register on its line
  (f90-ts-mode-test--toc-with-registers src "abc"
      f90-ts-mode-test--toc-reg-vars-source
    (let ((x (f90-ts-mode-test--toc-reg-var-pos "x"))
          (y (f90-ts-mode-test--toc-reg-var-pos "y"))
          (z (f90-ts-mode-test--toc-reg-var-pos "z")))
      (cl-flet ((set-all ()
                  (set-register ?f (copy-marker x))
                  (set-register ?g (copy-marker (1+ y))) ; comma after y
                  (set-register ?w (copy-marker z))
                  (f90-ts-toc--refresh-register-marks)))
        (set-all)
        (should (equal (f90-ts-mode-test--toc-reg-shown)
                       '(("x" . ?f) ("y" . ?g) ("z" . ?w))))
        ;; the middle one
        (f90-ts-mode-test--toc-reg-delete-at "y")
        (should (equal (f90-ts-mode-test--toc-reg-shown)
                       '(("x" . ?f) ("z" . ?w))))
        (should-not (get-register ?g))
        ;; the last one, which owns the rest of the line as well
        (f90-ts-mode-test--toc-reg-delete-at "z")
        (should (equal (f90-ts-mode-test--toc-reg-shown) '(("x" . ?f))))
        (should-not (get-register ?w))
        ;; the first one
        (f90-ts-mode-test--toc-reg-delete-at "x")
        (should-not (f90-ts-mode-test--toc-reg-shown))
        (should-not (get-register ?f))
        ;; a register in the indentation and in the keyword before x, and in
        ;; the blank after the comma behind x, belong to x
        (set-register ?h (copy-marker
                          (f90-ts-mode-test--toc-reg-source-pos "  integer")))
        (set-register ?f (copy-marker
                          (f90-ts-mode-test--toc-reg-source-pos "integer")))
        (set-register ?g (copy-marker (+ x 2)))
        (set-register ?w (copy-marker y))
        (f90-ts-toc--refresh-register-marks)
        (f90-ts-mode-test--toc-reg-delete-at "x")
        (should-not (get-register ?h))
        (should-not (get-register ?f))
        (should-not (get-register ?g))
        (should (f90-ts-mode-test--toc-reg-pos ?w))
        (should (equal (f90-ts-mode-test--toc-reg-shown) '(("y" . ?w))))
        ;; nothing in the share: nothing happens
        (f90-ts-mode-test--toc-reg-delete-at "z")
        (should (equal (f90-ts-mode-test--toc-reg-shown) '(("y" . ?w))))
        ;; the module has the registers of all the variables in its span
        (set-all)
        (f90-ts-mode-test--toc-reg-delete-at "m")
        (should-not (f90-ts-mode-test--toc-reg-shown))
        (should-not (get-register ?f))
        (should-not (get-register ?g))
        (should-not (get-register ?w))))))


(provide 'toc-jump-registers)

;;; toc-jump-registers.el ends here
