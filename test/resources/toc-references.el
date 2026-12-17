;;; toc-references.el --- Reference and project tests for the toc buffer of f90-ts-mode -*- lexical-binding: t; -*-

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
;; These subtests check the reference display of the toc buffer, which runs on
;; a mock xref backend, and the project handling of the header and the cache.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'f90-ts-mode)
(require 'f90-ts-mode-test)
(require 'f90-ts-toc)
(require 'toc-common)


;;;-----------------------------------------------------------------------------
;; references (with mock xref backend)

;; The mock backend answers `xref-backend-references' from a table, so the
;; reference display runs without an LSP server.  Reference locations are file
;; based, so the sources visit files of a temporary directory.  The directory
;; also holds the files with the references from other buffers.  The table
;; deliberately returns the items unsorted and including the declaration, to
;; see the filtering and sorting of `f90-ts-toc--refs-fetch'.

(defvar f90-ts-mode-test--toc-xref-dir nil
  "Temporary directory with the files used by the reference tests.")


(defvar f90-ts-mode-test--toc-xref-items nil
  "Alist (IDENTIFIER . ITEMS) which the mock xref backend answers with.")


(defvar f90-ts-mode-test--toc-xref-queries nil
  "Identifiers asked from the mock xref backend, most recent first.")


(defconst f90-ts-mode-test--toc-xref-other-text
  "subroutine caller\n  call s\n  call s\n  call f\nend subroutine\n"
  "Text of other.f90, a file which refers to the entries of the basic text.")


(defun f90-ts-mode-test--toc-xref-backend ()
  "Return the mock xref backend, for `xref-backend-functions'."
  'f90-ts-mode-test-toc)


(cl-defmethod xref-backend-identifier-at-point
  ((_backend (eql 'f90-ts-mode-test-toc)))
  "Return the symbol at point as identifier, for the mock xref backend."
  (thing-at-point 'symbol t))


(cl-defmethod xref-backend-references
  ((_backend (eql 'f90-ts-mode-test-toc)) identifier)
  "Return the items of IDENTIFIER from `f90-ts-mode-test--toc-xref-items'.
Record IDENTIFIER in `f90-ts-mode-test--toc-xref-queries', so tests can count
the queries.  The items are returned as stored, that is unsorted and with the
declaration, since filtering and sorting is the task of the toc code."
  (push identifier f90-ts-mode-test--toc-xref-queries)
  (copy-sequence (cdr (assoc identifier f90-ts-mode-test--toc-xref-items))))


(defun f90-ts-mode-test--toc-xref-file (name)
  "Return the absolute name of file NAME in the temporary directory."
  (expand-file-name name f90-ts-mode-test--toc-xref-dir))


(defun f90-ts-mode-test--toc-xref-item (name line summary &optional column)
  "Return an xref item at LINE (and COLUMN) of the file NAME with SUMMARY."
  (xref-make summary
             (xref-make-file-location
              (f90-ts-mode-test--toc-xref-file name) line (or column 0))))


(defun f90-ts-mode-test--toc-xref-fill ()
  "Fill the table of the mock backend.
The references of s are its declaration (line 4 of a.f90), line 6 (in s) and
line 8, column 2 (in f) of a.f90, line 12 of alpha.f90, and lines 2 and 3 of
other.f90.  The item at line 9 of a.f90 is the end statement of f, which the
filter has to drop, like the declaration.
The variable x has a reference in a.f90 and the variable a one in other.f90.
The module m and the function f have none."
  (let ((item #'f90-ts-mode-test--toc-xref-item))
    (setq f90-ts-mode-test--toc-xref-items
          (list (cons "s" (list (funcall item "other.f90" 3 "call s")
                                (funcall item "a.f90" 9 "end function")
                                (funcall item "a.f90" 8 "function f()" 2)
                                (funcall item "a.f90" 4 "subroutine s")
                                (funcall item "alpha.f90" 12 "call s")
                                (funcall item "other.f90" 2 "call s")
                                (funcall item "a.f90" 6 "x = 1" 4)))
                (cons "x" (list (funcall item "a.f90" 5 "real :: x")
                                (funcall item "a.f90" 6 "x = 1" 4)))
                (cons "a" (list (funcall item "other.f90" 2 "call a")))))))


(defun f90-ts-mode-test--toc-xref-attach (buffer name)
  "Make the source BUFFER visit the file NAME and use the mock xref backend."
  (with-current-buffer buffer
    (let ((file (f90-ts-mode-test--toc-xref-file name)))
      (write-region (point-min) (point-max) file nil 'silent)
      (setq buffer-file-name file)
      (set-visited-file-modtime)
      (set-buffer-modified-p nil)
      ;; in front of the backend of the mode
      (add-hook 'xref-backend-functions
                #'f90-ts-mode-test--toc-xref-backend -90 t))))


(defun f90-ts-mode-test--toc-xref-cleanup ()
  "Kill the buffers visiting files of the temporary directory, delete it."
  (let ((dir (file-truename f90-ts-mode-test--toc-xref-dir)))
    (cl-loop
     for buffer in (buffer-list)
     do (when-let* ((file (buffer-file-name buffer))
                    ((string-prefix-p dir (file-truename file))))
          (with-current-buffer buffer
            (set-buffer-modified-p nil))
          (kill-buffer buffer))))
  (delete-directory f90-ts-mode-test--toc-xref-dir t))


(defmacro f90-ts-mode-test--toc-with-refs (bindings &rest body)
  "Run BODY with the sources BINDINGS visiting files, with the mock backend.
BINDINGS is as for `f90-ts-mode-test--toc-with-sources', each source visits a
file of its name in a temporary directory, which also holds other.f90.  The
reference indicators are on, and the table of the backend is empty, see
`f90-ts-mode-test--toc-xref-fill'."
  (declare (indent 1))
  `(let ((f90-ts-mode-test--toc-xref-dir
          (make-temp-file "f90-ts-toc-xref-" t))
         (f90-ts-mode-test--toc-xref-items nil)
         (f90-ts-mode-test--toc-xref-queries nil)
         (create-lockfiles nil))
     (unwind-protect
         (f90-ts-mode-test--toc-with-sources ,bindings
           (unwind-protect
               (progn
                 (with-temp-file (f90-ts-mode-test--toc-xref-file "other.f90")
                   (insert f90-ts-mode-test--toc-xref-other-text))
                 ,@(mapcar (lambda (b)
                             `(f90-ts-mode-test--toc-xref-attach
                               ,(car b) ,(cadr b)))
                           bindings)
                 (let ((f90-ts-toc-show-refs t))
                   ,@body))
             ;; unmodified, so that killing the sources does not ask anything
             (cl-loop
              for buffer in (list ,@(mapcar #'car bindings))
              when (buffer-live-p buffer)
              do (with-current-buffer buffer
                   (set-buffer-modified-p nil)))))
       (f90-ts-mode-test--toc-xref-cleanup))))


(defun f90-ts-mode-test--toc-open-selected (src)
  "Open the panel of SRC and select its window."
  (with-current-buffer src (f90-ts-toc-buffer-open))
  (select-window (get-buffer-window f90-ts-toc--buffer-name)))


(defun f90-ts-mode-test--toc-goto-match (regexp)
  "Move point in toc buffer to first line below the header matching REGEXP."
  (let ((n (cl-position-if
            (lambda (line)
              (string-match-p regexp line))
            (f90-ts-mode-test--toc-lines))))
    (should n)
    (f90-ts-mode-test--toc-goto-line (1+ n))))


(defun f90-ts-mode-test--toc-line-faces (regexp)
  "Return the faces (a list) at the start of the first toc line matching REGEXP."
  (with-current-buffer f90-ts-toc--buffer-name
    (save-excursion
      (f90-ts-mode-test--toc-goto-match regexp)
      (ensure-list (get-text-property
                    (+ (line-beginning-position) 2) 'face)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-availability ()
  "Indicators need the option and a backend which is not etags.
Without the option, or with etags, the lines have no indicator and the toggle
command refuses; the `R' command turns the indicators on and off."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (f90-ts-mode-test--toc-xref-fill)
    (setq f90-ts-toc-show-refs nil)
    (f90-ts-mode-test--toc-open-selected src)
    (should-not (f90-ts-toc--refs-available-p src))
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m" "  var: a" "  var: b" "  ---contains---"
                     "  subr: s" "    var: x" "  fun: f")))
    (f90-ts-mode-test--toc-goto-line 5)
    (should-error (f90-ts-toc-buffer-toggle-refs) :type 'user-error)
    ;; the option is on, but only etags is there
    (setq f90-ts-toc-show-refs t)
    (cl-letf (((symbol-function 'xref-find-backend) (lambda () 'etags)))
      (should-not (f90-ts-toc--refs-available-p src))
      (should-error (f90-ts-toc-buffer-toggle-refs) :type 'user-error))
    ;; the mock backend: all entries but the contains line get an indicator
    (should (f90-ts-toc--refs-available-p src))
    (setq f90-ts-toc-show-refs nil)
    (f90-ts-toc-buffer-toggle-refs-show)
    (should f90-ts-toc-show-refs)
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m ▸" "  var: a ▸" "  var: b ▸" "  ---contains---"
                     "  subr: s ▸" "    var: x ▸" "  fun: f ▸")))
    (f90-ts-toc-buffer-toggle-refs-show)
    (should (= (length (f90-ts-mode-test--toc-lines)) 7))
    (should-not (cl-some (lambda (line)
                           (string-match-p "▸" line))
                         (f90-ts-mode-test--toc-lines)))
    ;; nothing was asked from the backend
    (should-not f90-ts-mode-test--toc-xref-queries)))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-fetch-sorted ()
  "The fetch drops the declaration and end statements, sorts by file and line.
The function asks the backend for the identifier at the marker."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (f90-ts-mode-test--toc-xref-fill)
    (let* ((marker (with-current-buffer src
                     (copy-marker (f90-ts-mode-test--toc-pos "subroutine \\(s\\)" 1))))
           (items (f90-ts-toc--refs-fetch marker)))
      (should (equal f90-ts-mode-test--toc-xref-queries '("s")))
      (should (equal (mapcar (lambda (item)
                               (let ((loc (xref-item-location item)))
                                 (cons (file-name-nondirectory
                                        (xref-file-location-file loc))
                                       (xref-file-location-line loc))))
                             items)
                     '(("a.f90" . 6) ("a.f90" . 8) ("alpha.f90" . 12)
                       ("other.f90" . 2) ("other.f90" . 3)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-expand-collapse ()
  "TAB expands an entry to its references, from this and from other files.
References in the source are labelled with the enclosing entry, references in
other files with file and line.  Collapsing keeps the count,
expanding again uses the cache, and a prefix argument fetches again."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (f90-ts-mode-test--toc-xref-fill)
    (f90-ts-mode-test--toc-open-selected src)
    (f90-ts-mode-test--toc-goto-line 5)
    (f90-ts-toc-buffer-toggle-refs)
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m ▸" "  var: a ▸" "  var: b ▸" "  ---contains---"
                     "  subr: s ▾5"
                     "    → s"
                     "    → f"
                     "    ↳ alpha.f90:12"
                     "    ↳ other.f90:2"
                     "    ↳ other.f90:3"
                     "    var: x ▸" "  fun: f ▸")))
    ;; point stays on the entry
    (should (equal (f90-ts-mode-test--toc-current-line) "subr: s ▾5"))
    (should (equal f90-ts-mode-test--toc-xref-queries '("s")))
    ;; collapse: the count stays
    (f90-ts-toc-buffer-toggle-refs)
    (should (equal (nth 4 (f90-ts-mode-test--toc-lines)) "  subr: s ▸5"))
    (should (= (length (f90-ts-mode-test--toc-lines)) 7))
    ;; expand again from the cache
    (f90-ts-toc-buffer-toggle-refs)
    (should (= (length (f90-ts-mode-test--toc-lines)) 12))
    (should (equal f90-ts-mode-test--toc-xref-queries '("s")))
    ;; the prefix argument fetches again
    (f90-ts-toc-buffer-toggle-refs t)
    (should (equal f90-ts-mode-test--toc-xref-queries '("s" "s")))
    (should (= (length (f90-ts-mode-test--toc-lines)) 12))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-collapse-from-reference ()
  "TAB on a reference line collapses the owner and moves to it."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (f90-ts-mode-test--toc-xref-fill)
    (f90-ts-mode-test--toc-open-selected src)
    (f90-ts-mode-test--toc-goto-line 5)
    (f90-ts-toc-buffer-toggle-refs)
    (f90-ts-mode-test--toc-goto-match "other\\.f90:3")
    (f90-ts-toc-buffer-toggle-refs)
    (should (= (length (f90-ts-mode-test--toc-lines)) 7))
    (should (equal (f90-ts-mode-test--toc-current-line) "subr: s ▸5"))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-no-references ()
  "An entry without references shows only the count, no line below it.
The `contains' line has no references and no indicator."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (f90-ts-mode-test--toc-xref-fill)
    (f90-ts-mode-test--toc-open-selected src)
    (f90-ts-mode-test--toc-goto-line 1)
    (f90-ts-toc-buffer-toggle-refs)
    (should (equal (seq-take (f90-ts-mode-test--toc-lines) 2)
                   '("mod: m ▾0" "  var: a ▸")))
    (f90-ts-mode-test--toc-goto-match "contains")
    (should-error (f90-ts-toc-buffer-toggle-refs) :type 'user-error)
    ;; no query for the separator
    (should (equal f90-ts-mode-test--toc-xref-queries '("m")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-survive-rerender ()
  "Expanded references stay expanded when the panel is rendered again."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (f90-ts-mode-test--toc-xref-fill)
    (f90-ts-mode-test--toc-open-selected src)
    (f90-ts-mode-test--toc-goto-line 5)
    (f90-ts-toc-buffer-toggle-refs)
    (f90-ts-mode-test--toc-goto-match "var: x")
    (f90-ts-toc-buffer-toggle-refs)
    (should (= (length (f90-ts-mode-test--toc-lines)) 13))
    ;; collapsing s hides its entries, not the state of its references
    (f90-ts-mode-test--toc-goto-match "subr: s")
    (f90-ts-toc-buffer-toggle-fold)
    (should (< (length (f90-ts-mode-test--toc-lines)) 13))
    (f90-ts-toc-buffer-toggle-fold)
    (should (= (length (f90-ts-mode-test--toc-lines)) 13))
    ;; collapsing everything keeps the cached counts
    (f90-ts-toc-buffer-collapse-all-refs)
    (should (equal (f90-ts-mode-test--toc-lines)
                   '("mod: m ▸" "  var: a ▸" "  var: b ▸" "  ---contains---"
                     "  subr: s ▸5" "    var: x ▸1" "  fun: f ▸")))
    ;; both were fetched once
    (should (equal (sort (copy-sequence f90-ts-mode-test--toc-xref-queries)
                         #'string<)
                   '("s" "x")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-jump ()
  "Jump on a reference goes to the reference, in this and in another file."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (f90-ts-mode-test--toc-xref-fill)
    (f90-ts-mode-test--toc-open-selected src)
    (f90-ts-mode-test--toc-goto-line 5)
    (f90-ts-toc-buffer-toggle-refs)
    ;; within the source
    (f90-ts-mode-test--toc-goto-match "\\`\\s-*→ s\\'")
    (f90-ts-toc-buffer-jump)
    (should (eq (window-buffer (selected-window)) src))
    (should (= (line-number-at-pos) 6))
    (should (= (current-column) 4))
    ;; in another buffer
    (select-window (get-buffer-window f90-ts-toc--buffer-name))
    (f90-ts-mode-test--toc-goto-match "other\\.f90:3")
    (f90-ts-toc-buffer-jump)
    (should-not (eq (window-buffer (selected-window)) src))
    (should (file-equal-p (buffer-file-name (window-buffer (selected-window)))
                          (f90-ts-mode-test--toc-xref-file "other.f90")))
    (should (= (line-number-at-pos) 3))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-preview ()
  "Preview of a reference keeps the toc selected.
A reference in another file is shown in a peek window and the panel keeps
showing the source, instead of switching to the tree of the other file."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (f90-ts-mode-test--toc-xref-fill)
    (f90-ts-mode-test--toc-open-selected src)
    (f90-ts-mode-test--toc-goto-line 5)
    (f90-ts-toc-buffer-toggle-refs)
    (let ((toc (get-buffer f90-ts-toc--buffer-name)))
      ;; within the source: the normal source window
      (f90-ts-mode-test--toc-goto-match "\\`\\s-*→ f\\'")
      (f90-ts-toc-buffer-preview)
      (should (eq (window-buffer (selected-window)) toc))
      (should (= (with-current-buffer src (line-number-at-pos)) 8))
      ;; another file: the peek window
      (f90-ts-mode-test--toc-goto-match "other\\.f90:2")
      (f90-ts-toc-buffer-preview)
      (should (eq (window-buffer (selected-window)) toc))
      (let ((peek (cl-find-if (lambda (w) (window-parameter w 'f90-ts-toc-peek))
                              (window-list))))
        (should peek)
        (should (file-equal-p (buffer-file-name (window-buffer peek))
                              (f90-ts-mode-test--toc-xref-file "other.f90")))
        (should (= (with-current-buffer (window-buffer peek) (line-number-at-pos))
                   2)))
      ;; the panel does not switch to the other file
      (f90-ts-toc--tick)
      (should (equal (f90-ts-mode-test--toc-header-name) "a.f90"))
      (should (eq (buffer-local-value 'f90-ts-toc--buffer-source toc) src)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-stale-after-edit ()
  "An edit of the source makes the references stale, the refresh fetches again.
Stale references are dimmed, the refresh happens lazily, one entry per step."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (f90-ts-mode-test--toc-xref-fill)
    (f90-ts-mode-test--toc-open-selected src)
    (f90-ts-mode-test--toc-goto-line 5)
    (f90-ts-toc-buffer-toggle-refs)
    (let ((key '(("module" . "m") ("subroutine" . "s"))))
      (with-current-buffer f90-ts-toc--buffer-name
        (should-not (f90-ts-toc--refs-stale-p key)))
      (should-not (memq 'f90-ts-toc-dimmed-face
                        (f90-ts-mode-test--toc-line-faces "\\`\\s-*→ s\\'")))
      ;; the edit is behind the entries, so their positions do not change
      (with-current-buffer src
        (goto-char (point-max))
        (insert "! edit\n"))
      (f90-ts-toc--tick)
      (with-current-buffer f90-ts-toc--buffer-name
        (should (f90-ts-toc--refs-stale-p key)))
      (should (memq 'f90-ts-toc-dimmed-face
                    (f90-ts-mode-test--toc-line-faces "\\`\\s-*→ s\\'")))
      (should (equal f90-ts-mode-test--toc-xref-queries '("s")))
      ;; the lazy refresh starts also while the panel is selected
      (should (timerp f90-ts-toc--refs-refresh-timer))
      (select-window (get-buffer-window src))
      (f90-ts-toc--tick)
      (should (timerp f90-ts-toc--refs-refresh-timer))
      (with-current-buffer f90-ts-toc--buffer-name
        (f90-ts-toc--refs-refresh-step)
        (should-not (f90-ts-toc--refs-stale-p key)))
      (should (equal f90-ts-mode-test--toc-xref-queries '("s" "s")))
      (should-not (memq 'f90-ts-toc-dimmed-face
                        (f90-ts-mode-test--toc-line-faces "\\`\\s-*→ s\\'")))
      ;; nothing is stale any more: the next step ends the cycle
      (with-current-buffer f90-ts-toc--buffer-name
        (f90-ts-toc--refs-refresh-step))
      (should-not f90-ts-toc--refs-refresh-timer)
      (should (equal f90-ts-mode-test--toc-xref-queries '("s" "s"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-collapsed-stale-reexpand ()
  "A collapsed entry with stale references fetches again when expanded."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (f90-ts-mode-test--toc-xref-fill)
    (f90-ts-mode-test--toc-open-selected src)
    (f90-ts-mode-test--toc-goto-line 5)
    (f90-ts-toc-buffer-toggle-refs)
    (f90-ts-toc-buffer-toggle-refs)
    (with-current-buffer src
      (goto-char (point-max))
      (insert "! edit\n"))
    (f90-ts-toc--tick)
    (f90-ts-mode-test--toc-goto-match "subr: s")
    (f90-ts-toc-buffer-toggle-refs)
    (should (equal f90-ts-mode-test--toc-xref-queries '("s" "s")))
    (should (equal (f90-ts-mode-test--toc-current-line) "subr: s ▾5"))))


;;;-----------------------------------------------------------------------------
;; projects

(defvar f90-ts-mode-test--toc-project-alist nil
  "Alist (BUFFER . PROJECT) for `f90-ts-mode-test--toc-project-resolver'.")


(defvar f90-ts-mode-test--toc-project-calls 0
  "Number of calls of `f90-ts-mode-test--toc-project-resolver'.")


(defun f90-ts-mode-test--toc-project-resolver (buffer)
  "Return the project of BUFFER from `f90-ts-mode-test--toc-project-alist'."
  (cl-incf f90-ts-mode-test--toc-project-calls)
  (cdr (assq buffer f90-ts-mode-test--toc-project-alist)))


(defun f90-ts-mode-test--toc-edit (buffer)
  "Edit BUFFER at its end and keep it unmodified.
The project tracking of BUFFER is set up first, since it is installed by
`f90-ts-mode-hook' only if the module was loaded before the buffer was created,
which is not the case when the test runs in a fresh Emacs.  Setting it up
again is harmless."
  (with-current-buffer buffer
    (f90-ts-toc--project-setup)
    (save-excursion
      (goto-char (point-max))
      (insert "! edit\n"))
    (set-buffer-modified-p nil)))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--project-key-cache ()
  "The project is resolved once per buffer, resolver and default directory.
A resolver without project gives the buffer itself as key."
  (f90-ts-mode-test--toc-with-sources ((a "a.f90") (b "b.f90"))
    (let ((f90-ts-mode-test--toc-project-calls 0)
          (f90-ts-mode-test--toc-project-alist
           (list (cons a "proj")))
          (f90-ts-toc-project-function
           #'f90-ts-mode-test--toc-project-resolver))
      (should (equal (f90-ts-toc--project-key a) "proj"))
      (should (equal (f90-ts-toc--project-key a) "proj"))
      (should (= f90-ts-mode-test--toc-project-calls 1))
      ;; another default directory: resolved again
      (with-current-buffer a
        (setq default-directory (expand-file-name "x/" temporary-file-directory)))
      (should (equal (f90-ts-toc--project-key a) "proj"))
      (should (= f90-ts-mode-test--toc-project-calls 2))
      ;; no project: the buffer, also cached
      (should (equal (f90-ts-toc--project-key b) (cons :buffer b)))
      (should (equal (f90-ts-toc--project-key b) (cons :buffer b)))
      (should (= f90-ts-mode-test--toc-project-calls 3))
      ;; another resolver: resolved again
      (let ((f90-ts-toc-project-function (lambda (_buffer) "other")))
        (should (equal (f90-ts-toc--project-key a) "other")))
      ;; without resolver all sources are separate
      (let ((f90-ts-toc-project-function nil))
        (should (equal (f90-ts-toc--project-key a) (cons :buffer a)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--project-generation ()
  "An edit counts in the generation of the project of the buffer.
Buffers of one project share the counter, other projects keep theirs.
Without a project function each buffer has its own counter, which is removed
when the buffer is killed."
  (f90-ts-mode-test--toc-with-sources ((a "a.f90") (b "b.f90") (c "c.f90"))
    (let ((f90-ts-mode-test--toc-project-alist
           (list (cons a "proj") (cons b "proj") (cons c "other")))
          (f90-ts-toc-project-function
           #'f90-ts-mode-test--toc-project-resolver))
      (should (= (f90-ts-toc--project-generation "proj") 0))
      (f90-ts-mode-test--toc-edit a)
      (should (= (f90-ts-toc--project-generation "proj") 1))
      (f90-ts-mode-test--toc-edit b)
      (should (= (f90-ts-toc--project-generation "proj") 2))
      (should (= (f90-ts-toc--project-generation "other") 0))
      (f90-ts-mode-test--toc-edit c)
      (should (= (f90-ts-toc--project-generation "proj") 2))
      (should (= (f90-ts-toc--project-generation "other") 1)))
    ;; no project function: one counter per buffer
    (let ((f90-ts-toc--project-generations (make-hash-table :test #'equal))
          (f90-ts-toc-project-function nil))
      (f90-ts-mode-test--toc-edit a)
      (f90-ts-mode-test--toc-edit a)
      (f90-ts-mode-test--toc-edit b)
      (should (= (f90-ts-toc--project-generation (cons :buffer a)) 2))
      (should (= (f90-ts-toc--project-generation (cons :buffer b)) 1))
      (kill-buffer b)
      (should-not (gethash (cons :buffer b) f90-ts-toc--project-generations))
      (should (= (f90-ts-toc--project-generation (cons :buffer a)) 2)))))


(defun f90-ts-mode-test--toc-header-lines-project ()
  "Return the project line of the header of the toc buffer."
  (cadr (f90-ts-mode-test--toc-header-lines)))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--project-header ()
  "The header has a project line only if a project function is set.
The line shows the description of the project and the generation, which the
panel updates after an edit in another buffer of the project."
  (f90-ts-mode-test--toc-with-sources ((a "a.f90") (b "b.f90") (c "c.f90"))
    ;; no project function: name, filter, rule
    (with-current-buffer a (f90-ts-toc-buffer-open))
    (should (= (length (f90-ts-mode-test--toc-header-lines)) 3))
    (let ((f90-ts-mode-test--toc-project-alist
           (list (cons a "proj") (cons b "proj") (cons c "other")))
          (f90-ts-toc-project-function
           #'f90-ts-mode-test--toc-project-resolver)
          (f90-ts-toc-project-description-function
           (lambda (project) (format "<%s>" project))))
      (f90-ts-toc--tick)
      (should (equal (f90-ts-mode-test--toc-header-lines-project)
                     "Project: <proj>"))
      ;; no project found: the buffer is alone
      (setq f90-ts-mode-test--toc-project-alist nil)
      (with-current-buffer a (setq f90-ts-toc--project-cache nil))
      (f90-ts-toc--tick)
      (should (equal (f90-ts-mode-test--toc-header-lines-project)
                     "Project: (no project)")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-stale-by-other-buffer ()
  "An edit in another buffer of the project makes the references stale.
An edit in a buffer of another project does not.  The refresh then fetches
the references again."
  (f90-ts-mode-test--toc-with-refs ((a "a.f90") (b "b.f90") (c "c.f90"))
    (f90-ts-mode-test--toc-xref-fill)
    (let ((f90-ts-mode-test--toc-project-alist
           (list (cons a "proj") (cons b "proj") (cons c "other")))
          (f90-ts-toc-project-function
           #'f90-ts-mode-test--toc-project-resolver)
          (key '(("module" . "m") ("subroutine" . "s"))))
      (f90-ts-mode-test--toc-open-selected a)
      (f90-ts-mode-test--toc-goto-line 5)
      (f90-ts-toc-buffer-toggle-refs)
      (with-current-buffer f90-ts-toc--buffer-name
        (should-not (f90-ts-toc--refs-stale-p key)))
      ;; another project
      (f90-ts-mode-test--toc-edit c)
      (f90-ts-toc--tick)
      (with-current-buffer f90-ts-toc--buffer-name
        (should-not (f90-ts-toc--refs-stale-p key)))
      (should-not f90-ts-toc--refs-refresh-timer)
      ;; the same project: stale although the tick of a did not change
      (f90-ts-mode-test--toc-edit b)
      (should (equal f90-ts-mode-test--toc-xref-queries '("s")))
      (with-current-buffer f90-ts-toc--buffer-name
        (should (f90-ts-toc--refs-stale-p key)))
      ;; the lazy refresh starts also while the panel is selected
      (f90-ts-toc--tick)
      (should (timerp f90-ts-toc--refs-refresh-timer))
      (select-window (get-buffer-window a))
      (f90-ts-toc--tick)
      (should (timerp f90-ts-toc--refs-refresh-timer))
      (with-current-buffer f90-ts-toc--buffer-name
        (f90-ts-toc--refs-refresh-step)
        (should-not (f90-ts-toc--refs-stale-p key)))
      (should (equal f90-ts-mode-test--toc-xref-queries '("s" "s"))))))


;;;-----------------------------------------------------------------------------
;; references: faces

(defconst f90-ts-mode-test--toc-ref-texts
  '("→ s" "→ f" "↳ alpha.f90:12" "↳ other.f90:2" "↳ other.f90:3")
  "Texts of the reference lines of s, see `f90-ts-mode-test--toc-xref-fill'.")


(defun f90-ts-mode-test--toc-ref-faces (text)
  "Return the faces (a list) of the reference line which shows exactly TEXT."
  (f90-ts-mode-test--toc-line-faces
   (concat "\\`\\s-*" (regexp-quote text) "\\'")))


(defun f90-ts-mode-test--toc-nomatch-lines ()
  "Return the trimmed toc lines which the filter dims, entries and references.
These are the lines with the text property `f90-ts-toc-nomatch'.  Their face is
not looked at, since the reference indicator at the end of an entry line has a
face of its own."
  (with-current-buffer f90-ts-toc--buffer-name
    (save-excursion
      (goto-char (f90-ts-toc--buffer-body-start))
      (cl-loop
       until (eobp)
       when (get-text-property (point) 'f90-ts-toc-nomatch)
       collect (string-trim
                (buffer-substring-no-properties
                 (point) (line-end-position)))
       do (forward-line 1)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-faces ()
  "References in the source have the internal face, the others the external one."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (f90-ts-mode-test--toc-xref-fill)
    (f90-ts-mode-test--toc-open-selected src)
    (f90-ts-mode-test--toc-goto-line 5)
    (f90-ts-toc-buffer-toggle-refs)
    (cl-loop
     for text in '("→ s" "→ f")
     do (let ((faces (f90-ts-mode-test--toc-ref-faces text)))
          (should (memq 'f90-ts-toc-ref-internal-face faces))
          (should-not (memq 'f90-ts-toc-ref-external-face faces))))
    (cl-loop
     for text in '("↳ alpha.f90:12" "↳ other.f90:2" "↳ other.f90:3")
     do (let ((faces (f90-ts-mode-test--toc-ref-faces text)))
          (should (memq 'f90-ts-toc-ref-external-face faces))
          (should-not (memq 'f90-ts-toc-ref-internal-face faces))))
    ;; no filter and no narrowing: nothing is dimmed
    (should-not (f90-ts-mode-test--toc-nomatch-lines))
    (should-not (f90-ts-mode-test--toc-confine-dimmed-lines))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-faces-filter ()
  "The filter dims the references of an entry like the entry itself.
If the entry is shown by the filter, its references keep their faces.  If it is
dimmed, they get the face and the property of the dimmed entries, so that
walking skips them.  A parent of a match is shown, so it is not dimmed."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (f90-ts-mode-test--toc-xref-fill)
    (setq f90-ts-toc-filter-dim-hide t)
    (f90-ts-mode-test--toc-open-selected src)
    (f90-ts-mode-test--toc-goto-line 5)
    (f90-ts-toc-buffer-toggle-refs)
    ;; s matches: m is its parent, so only the entries beside s are dimmed
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc--set-filter "s"))
    (let ((dimmed (f90-ts-mode-test--toc-nomatch-lines)))
      (should-not (member "mod: m ▸" dimmed))
      (should-not (member "subr: s ▾5" dimmed))
      (should (member "fun: f ▸" dimmed))
      (cl-loop
       for text in f90-ts-mode-test--toc-ref-texts
       do (should-not (member text dimmed))))
    (should (memq 'f90-ts-toc-ref-internal-face
                  (f90-ts-mode-test--toc-ref-faces "→ s")))
    (should (memq 'f90-ts-toc-ref-external-face
                  (f90-ts-mode-test--toc-ref-faces "↳ alpha.f90:12")))
    ;; s does not match: its references are dimmed, in whatever file they are,
    ;; the parent m of the match f is not
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc--set-filter "f"))
    (let ((dimmed (f90-ts-mode-test--toc-nomatch-lines)))
      (should-not (member "mod: m ▸" dimmed))
      (should (member "subr: s ▾5" dimmed))
      (should-not (member "fun: f ▸" dimmed))
      (cl-loop
       for text in f90-ts-mode-test--toc-ref-texts
       do (progn
            (should (member text dimmed))
            (let ((faces (f90-ts-mode-test--toc-ref-faces text)))
              (should (memq 'f90-ts-toc-filter-dimmed-face faces))
              (should-not (memq 'f90-ts-toc-ref-internal-face faces))
              (should-not (memq 'f90-ts-toc-ref-external-face faces))))))
    ;; without the filter all is as before
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc--set-filter ""))
    (should-not (f90-ts-mode-test--toc-nomatch-lines))
    (should (memq 'f90-ts-toc-ref-internal-face
                  (f90-ts-mode-test--toc-ref-faces "→ s")))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-faces-filter-folded ()
  "The collapsed entry which a match is below is not dimmed, nor its references.
The line of the entry stands for the match below it, which is not shown while
the entry is collapsed.  The references belong to the entry, so they are not
dimmed either.  The entries which do not lead to a match are dimmed."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (f90-ts-mode-test--toc-xref-fill)
    (setq f90-ts-toc-filter-dim-hide t)
    (f90-ts-mode-test--toc-open-selected src)
    (f90-ts-mode-test--toc-goto-line 5)
    (f90-ts-toc-buffer-toggle-refs)
    ;; collapse s
    (f90-ts-mode-test--toc-goto-match "\\`\\s-*subr: s")
    (f90-ts-toc-buffer-toggle-fold)
    ;; x is below s
    (with-current-buffer f90-ts-toc--buffer-name
      (f90-ts-toc--set-filter "x"))
    (let ((dimmed (f90-ts-mode-test--toc-nomatch-lines)))
      (should-not (cl-some (lambda (line)
                             (string-prefix-p "mod: m" line))
                           dimmed))
      (should-not (cl-some (lambda (line)
                             (string-prefix-p "subr: s" line))
                           dimmed))
      (should (cl-some (lambda (line)
                         (string-prefix-p "fun: f" line))
                       dimmed))
      (cl-loop
       for text in f90-ts-mode-test--toc-ref-texts
       do (should-not (member text dimmed))))
    ;; the fold is in effect: x has no line while s is collapsed
    (should-not (cl-some (lambda (line)
                           (string-match-p "var: x" line))
                         (f90-ts-mode-test--toc-lines)))
    ;; expanding s shows x, which is not dimmed
    (f90-ts-mode-test--toc-goto-match "\\`\\s-*subr: s")
    (f90-ts-toc-buffer-toggle-fold)
    (should (cl-some (lambda (line)
                       (string-match-p "var: x" line))
                     (f90-ts-mode-test--toc-lines)))
    (should-not (cl-some (lambda (line)
                           (string-prefix-p "var: x" line))
                         (f90-ts-mode-test--toc-nomatch-lines)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-faces-narrowed ()
  "The references of an entry are dimmed if the source is narrowed elsewhere.
They have no marker, they are confined together with the entry above them."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (f90-ts-mode-test--toc-xref-fill)
    (f90-ts-mode-test--toc-open-selected src)
    (f90-ts-mode-test--toc-goto-line 5)
    (f90-ts-toc-buffer-toggle-refs)
    ;; narrowed to f: s and its references are outside
    (f90-ts-mode-test--toc-goto-match "\\`\\s-*fun: f")
    (f90-ts-toc-buffer-narrow-node)
    (let ((dimmed (f90-ts-mode-test--toc-confine-dimmed-lines)))
      (should (member "subr: s ▾5" dimmed))
      (cl-loop
       for text in f90-ts-mode-test--toc-ref-texts
       do (should (member text dimmed)))
      (should-not (member "fun: f ▸" dimmed)))
    ;; narrowed to s: its references are inside, f is outside
    (f90-ts-mode-test--toc-goto-match "\\`\\s-*subr: s")
    (f90-ts-toc-buffer-narrow-node)
    (let ((dimmed (f90-ts-mode-test--toc-confine-dimmed-lines)))
      (should-not (member "subr: s ▾5" dimmed))
      (cl-loop
       for text in f90-ts-mode-test--toc-ref-texts
       do (should-not (member text dimmed)))
      (should (member "fun: f ▸" dimmed)))
    ;; the faces of the references themselves do not change
    (should (memq 'f90-ts-toc-ref-internal-face
                  (f90-ts-mode-test--toc-ref-faces "→ s")))
    (should (memq 'f90-ts-toc-ref-external-face
                  (f90-ts-mode-test--toc-ref-faces "↳ other.f90:3")))))


;;;-----------------------------------------------------------------------------
;; references: description (tooltip and eldoc)

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-description ()
  "The description tells what the reference line leaves out.
In the source it is the line and the summary, in other files the file, the line
and the summary.  What is not known is left out, the summary is trimmed."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (let* ((item  #'f90-ts-mode-test--toc-xref-item)
           (other (abbreviate-file-name
                   (f90-ts-mode-test--toc-xref-file "other.f90")))
           (descr (lambda (i) (f90-ts-toc--refs-description i src))))
      ;; in the source
      (should (equal (funcall descr (funcall item "a.f90" 6 "x = 1"))
                     "line 6: x = 1"))
      (should (equal (funcall descr (funcall item "a.f90" 6 "  x = 1  "))
                     "line 6: x = 1"))
      (should (equal (funcall descr (funcall item "a.f90" 6 ""))
                     "line 6"))
      (should (equal (funcall descr (funcall item "a.f90" 0 "x = 1"))
                     "x = 1"))
      ;; in another file
      (should (equal (funcall descr (funcall item "other.f90" 3 "call s"))
                     (concat other ":3: call s")))
      (should (equal (funcall descr (funcall item "other.f90" 3 ""))
                     (concat other ":3")))
      (should (equal (funcall descr (funcall item "other.f90" 0 "call s"))
                     (concat other ": call s")))
      (should (equal (funcall descr (funcall item "other.f90" 0 ""))
                     other))
      ;; no file at all
      (should (equal (funcall descr (xref-make "message"
                                               (xref-make-bogus-location "x")))
                     "message")))))


(defun f90-ts-mode-test--toc-eldoc-here ()
  "Call the eldoc function of the toc buffer for the line at point.
Return (VALUE . CALLS), VALUE is what the function returns and CALLS the list of
the argument lists with which it called its callback."
  (with-current-buffer f90-ts-toc--buffer-name
    (let* ((calls nil)
           (value (f90-ts-toc--eldoc (lambda (&rest args)
                                       (push args calls)))))
      (cons value (nreverse calls)))))


(defun f90-ts-mode-test--toc-eldoc-at (regexp)
  "Return what `f90-ts-mode-test--toc-eldoc-here' returns at line matching REGEXP."
  (f90-ts-mode-test--toc-goto-match regexp)
  (f90-ts-mode-test--toc-eldoc-here))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-eldoc ()
  "Eldoc is given the description of the reference at point, and nothing else.
The tooltip of the line shows the same text.  Only the text is looked at here,
not how eldoc shows it."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (f90-ts-mode-test--toc-xref-fill)
    (f90-ts-mode-test--toc-open-selected src)
    (f90-ts-mode-test--toc-goto-line 5)
    (f90-ts-toc-buffer-toggle-refs)
    (let ((alpha (abbreviate-file-name
                  (f90-ts-mode-test--toc-xref-file "alpha.f90")))
          (other (abbreviate-file-name
                  (f90-ts-mode-test--toc-xref-file "other.f90"))))
      (cl-flet ((doc (text)
                  (f90-ts-mode-test--toc-eldoc-at
                   (concat "\\`\\s-*" (regexp-quote text) "\\'")))
                (tooltip (text)
                  (with-current-buffer f90-ts-toc--buffer-name
                    (f90-ts-mode-test--toc-goto-match
                     (concat "\\`\\s-*" (regexp-quote text) "\\'"))
                    (get-text-property (line-beginning-position) 'help-echo))))
        ;; references in the source
        (should (equal (doc "→ s")
                       '(t ("line 6: x = 1" :thing "reference"))))
        (should (equal (doc "→ f")
                       '(t ("line 8: function f()" :thing "reference"))))
        ;; references in other files
        (should (equal (doc "↳ alpha.f90:12")
                       `(t (,(concat alpha ":12: call s")
                            :thing "reference"))))
        (should (equal (doc "↳ other.f90:2")
                       `(t (,(concat other ":2: call s")
                            :thing "reference"))))
        ;; the tooltip is the same text
        (should (equal (tooltip "→ s") "line 6: x = 1"))
        (should (equal (tooltip "↳ other.f90:3")
                       (concat other ":3: call s")))))
    ;; entries, the separator and the header are no references
    (should (equal (f90-ts-mode-test--toc-eldoc-at "\\`\\s-*subr: s") '(nil)))
    (should (equal (f90-ts-mode-test--toc-eldoc-at "\\`\\s-*fun: f") '(nil)))
    (should (equal (f90-ts-mode-test--toc-eldoc-at "contains") '(nil)))
    (with-current-buffer f90-ts-toc--buffer-name
      (goto-char (point-min)))
    (should (equal (f90-ts-mode-test--toc-eldoc-here) '(nil)))))


;;;-----------------------------------------------------------------------------
;; references: real grammar

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-fetch-drops-use-statements ()
  "USE statements in other files are removed from references.
The file of the reference is visited in `f90-ts-mode', for the grammar."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (let ((auto-mode-alist (cons '("\\.f90\\'" . f90-ts-mode) auto-mode-alist))
          (item #'f90-ts-mode-test--toc-xref-item))
      (with-temp-file (f90-ts-mode-test--toc-xref-file "other.f90")
        (insert "subroutine caller\nuse m, only: s\n  call s\nend subroutine\n"))
      (setq f90-ts-mode-test--toc-xref-items
            (list (cons "s" (list (funcall item "other.f90" 2 "use m, only: s")
                                  (funcall item "other.f90" 3 "call s")))))
      (let* ((marker (with-current-buffer src
                       (copy-marker
                        (f90-ts-mode-test--toc-pos "subroutine \\(s\\)" 1))))
             (items (f90-ts-toc--refs-fetch marker)))
        (should (equal (mapcar #'xref-item-summary items) '("call s")))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-fetch-drops-end-statements ()
  "End statements in other files are removed from references.
`end subroutine s' repeats the name of the declaration and is no reference.
The file of the reference is visited in `f90-ts-mode', for the grammar."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (let ((auto-mode-alist (cons '("\\.f90\\'" . f90-ts-mode) auto-mode-alist))
          (item #'f90-ts-mode-test--toc-xref-item))
      (with-temp-file (f90-ts-mode-test--toc-xref-file "other.f90")
        (insert "module mm\n  type t\n  end type t\ncontains\n"
                "  subroutine s\n  end subroutine s\nend module mm\n"))
      (setq f90-ts-mode-test--toc-xref-items
            (list (cons "s" (list (funcall item "other.f90" 5 "subroutine s")
                                  (funcall item "other.f90" 6 "end subroutine s")))))
      (let* ((marker (with-current-buffer src
                       (copy-marker
                        (f90-ts-mode-test--toc-pos "subroutine \\(s\\)" 1))))
             (items (f90-ts-toc--refs-fetch marker)))
        ;; the declaration in the other file stays, the end statement goes
        (should (equal (mapcar #'xref-item-summary items)
                       '("subroutine s")))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-fetch-drops-indented-use ()
  "Indented USE statements in other files are removed from references.
The node of a line is looked up at its first non-blank character: in leading
blanks `treesit-node-at' finds the previous line.  The other file is visited in
`f90-ts-mode', for the grammar."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (let ((auto-mode-alist (cons '("\\.f90\\'" . f90-ts-mode) auto-mode-alist))
          (item #'f90-ts-mode-test--toc-xref-item))
      (with-temp-file (f90-ts-mode-test--toc-xref-file "other.f90")
        (insert "module mm\n  use m, only: s\ncontains\n  subroutine caller\n"
                "    use m, only: s\n    call s\n  end subroutine\n"
                "end module mm\n"))
      (setq f90-ts-mode-test--toc-xref-items
            (list (cons "s" (list (funcall item "other.f90" 2 "use m, only: s")
                                  (funcall item "other.f90" 5 "use m, only: s")
                                  (funcall item "other.f90" 6 "call s")))))
      (let* ((marker (with-current-buffer src
                       (copy-marker
                        (f90-ts-mode-test--toc-pos "subroutine \\(s\\)" 1))))
             (items (f90-ts-toc--refs-fetch marker)))
        (should (equal (mapcar #'xref-item-summary items) '("call s")))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-declaration-other-file ()
  "Only the declaration in the source file is dropped.
The same line of another file is a reference.  Without a file of the source,
which is a buffer not visiting a file, the line number alone decides."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (let ((item #'f90-ts-mode-test--toc-xref-item)
          (file (f90-ts-mode-test--toc-xref-file "a.f90")))
      (setq f90-ts-mode-test--toc-xref-items
            (list (cons "s" (list (funcall item "a.f90" 4 "subroutine s")
                                  (funcall item "other.f90" 4 "call f")))))
      (let* ((marker (with-current-buffer src
                       (copy-marker
                        (f90-ts-mode-test--toc-pos "subroutine \\(s\\)" 1))))
             (items (f90-ts-toc--refs-fetch marker)))
        (should (equal (mapcar (lambda (i)
                                 (let ((loc (xref-item-location i)))
                                   (cons (file-name-nondirectory
                                          (xref-file-location-file loc))
                                         (xref-file-location-line loc))))
                               items)
                       '(("other.f90" . 4)))))
      (f90-ts-toc--call-with-ref-session
       (lambda ()
         (let ((decl  (funcall item "a.f90" 4 "subroutine s"))
               (other (funcall item "other.f90" 4 "call f")))
           (should-not (f90-ts-toc--ref-valid-p decl 4 file))
           (should (f90-ts-toc--ref-valid-p other 4 file))
           ;; another line is no declaration
           (should (f90-ts-toc--ref-valid-p decl 5 file))
           ;; no file of the source
           (should-not (f90-ts-toc--ref-valid-p other 4 nil))))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--refs-in-declaration ()
  "A reference in a declaration line belongs to the structure, not a variable.
The statement `integer :: a, b' yields the entries a and b, which share one
statement, so neither of them is the enclosing entry of a reference in it,
wherever in the line the reference is.  The module encloses it."
  (f90-ts-mode-test--toc-with-refs ((src "a.f90"))
    (let ((item #'f90-ts-mode-test--toc-xref-item))
      ;; line 2 is `  integer :: a, b': column 15 is the identifier b
      (setq f90-ts-mode-test--toc-xref-items
            (list (cons "s" (list (funcall item "a.f90" 6 "x = 1" 4)
                                  (funcall item "a.f90" 2 "integer :: a, b" 15))))))
    (f90-ts-mode-test--toc-open-selected src)
    (f90-ts-mode-test--toc-goto-line 5)
    (f90-ts-toc-buffer-toggle-refs)
    ;; the reference in the declaration is one of the module, not of b
    (should (equal (seq-subseq (f90-ts-mode-test--toc-lines) 4 7)
                   '("  subr: s ▾2" "    → m" "    → s")))))


(provide 'toc-references)

;;; toc-references.el ends here
