;;; toc-tree.el --- Tree and query tests for the toc of f90-ts-mode -*- lexical-binding: t; -*-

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
;; These subtests check the building blocks of the sparse toc tree, one by one:
;; the cache and the cache macro, the query and kind tables of the Fortran
;; backend, pairing of captures, the key of an entity, the node helpers for doc
;; comments, the separators and the entries of a struct node.  The
;; functions do not depend on the display options, so the tests do not use the
;; toc buffer.  The complete tree is checked in toc-display.el.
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

(defmacro f90-ts-mode-test--toc-with-root (root text &rest body)
  "Run BODY with ROOT bound to the root node of the parse of TEXT.
TEXT is parsed in a temporary `f90-ts-mode' buffer, which is current in BODY.
`f90-ts-toc-include-doc-comments' is set, so the structures have doc comments."
  (declare (indent 2))
  `(with-temp-buffer
     (insert ,text)
     (f90-ts-mode)
     (let ((,root (treesit-buffer-root-node))
           (f90-ts-toc-include-doc-comments t))
       ,@body)))


(defun f90-ts-mode-test--toc-nodes (root type)
  "Return the nodes of TYPE under ROOT in document order."
  (sort (mapcar #'cdr (treesit-query-capture root (format "(%s) @n" type)))
        (lambda (a b)
          (< (treesit-node-start a) (treesit-node-start b)))))


(defun f90-ts-mode-test--toc-nth-pos (string n)
  "Return the start of the Nth (from 0) occurrence of STRING in the buffer."
  (save-excursion
    (goto-char (point-min))
    (dotimes (_ (1+ n))
      (search-forward string))
    (match-beginning 0)))


(defun f90-ts-mode-test--toc-text-pos (text string)
  "Return the buffer position of the first STRING in TEXT.
TEXT is the text which was inserted into an empty buffer."
  (1+ (string-match (regexp-quote string) text)))


(defconst f90-ts-mode-test--toc-alias-spec
  '("module_alias"
    :label   "alias"
    :capture name_alias
    :query   "(module (module_statement \"module\" (name) @name_alias))")
  "A query specification which is not part of the toc queries.")


(defun f90-ts-mode-test--toc-spec ()
  "Return the `f90-ts-toc-treesit-spec' of the Fortran backend."
  f90-ts-toc--fortran-spec)


(defmacro f90-ts-mode-test--toc-with-fresh-cache (&rest body)
  "Run BODY in an `f90-ts-mode' buffer with an empty query cache.
The query cache lives in the spec of the toc backend and not in a variable, so
it cannot be let-bound.  It is emptied for BODY and the original cache is
restored afterwards, so that redefined queries in BODY do not leak into other
tests.  The mode buffer is for the functions which find the backend through the
major mode."
  (declare (indent 0))
  `(with-temp-buffer
     (f90-ts-mode)
     (let* ((spec  (f90-ts-mode-test--toc-spec))
            (saved (f90-ts-toc-treesit-spec-cache spec)))
       (setf (f90-ts-toc-treesit-spec-cache spec) nil)
       (unwind-protect
           (progn ,@body)
         (setf (f90-ts-toc-treesit-spec-cache spec) saved)))))


;;;-----------------------------------------------------------------------------
;; cache of the query specifications

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-queries-cache-reused ()
  "Queries, capture keys and compiled query are computed once and shared."
  (f90-ts-mode-test--toc-with-fresh-cache
    (let ((spec (f90-ts-mode-test--toc-spec)))
      (should (eq (f90-ts-toc-treesit--cache spec)
                  (f90-ts-toc-treesit--cache spec)))
      ;; the slot of the spec holds (KEYS . CACHE), KEYS being the queries
      (should (eq (f90-ts-toc-treesit--cache spec)
                  (cdr (f90-ts-toc-treesit-spec-cache spec))))
      (should (eq (caar (f90-ts-toc-treesit-spec-cache spec))
                  (f90-ts-toc-treesit--queries spec)))
      (should (eq (f90-ts-toc-treesit--queries spec)
                  (f90-ts-toc-treesit--queries spec)))
      (should (eq (f90-ts-toc-treesit--capture-keys spec)
                  (f90-ts-toc-treesit--capture-keys spec)))
      (should (eq (f90-ts-toc-treesit--query spec)
                  (f90-ts-toc-treesit--query spec)))
      (should (equal (f90-ts-toc-treesit--queries spec)
                     (append f90-ts--nav-queries
                             f90-ts-toc--fortran-extra-queries)))
      (should (equal (f90-ts-toc-treesit--capture-keys spec)
                     (cl-loop
                      for (key . plist) in (f90-ts-toc-treesit--queries spec)
                      collect (cons (plist-get plist :capture) key)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-queries-cache-stale-extra ()
  "A changed `f90-ts-toc--fortran-extra-queries' rebuilds the cache and the query."
  (f90-ts-mode-test--toc-with-fresh-cache
   (let* ((spec  (f90-ts-mode-test--toc-spec))
          (cache (f90-ts-toc-treesit--cache spec))
          (query (f90-ts-toc-treesit--query spec)))
    (should-not (f90-ts-toc-treesit--plist spec "module_alias"))
    (let ((f90-ts-toc--fortran-extra-queries
           (cons f90-ts-mode-test--toc-alias-spec f90-ts-toc--fortran-extra-queries)))
      (should-not (eq cache (f90-ts-toc-treesit--cache spec)))
      (should (f90-ts-toc-treesit--plist spec "module_alias"))
      ;; the label of the panel is part of the kinds, which follow the queries
      (should (equal (f90-ts-toc--kind-prop "module_alias" :label) "alias"))
      (should (equal (alist-get 'name_alias
                                (f90-ts-toc-treesit--capture-keys spec))
                     "module_alias"))
      ;; the compiled query was dropped with the old cache
      (should-not (eq query (f90-ts-toc-treesit--query spec))))
    ;; back to the original value: the alias is gone again
    (should-not (f90-ts-toc-treesit--plist spec "module_alias"))
    (should-not (f90-ts-toc--kind-prop "module_alias" :label))
    (should-not (assq 'name_alias (f90-ts-toc-treesit--capture-keys spec))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-queries-cache-stale-nav ()
  "The cache goes by identity: a new list with equal content is rebuilt."
  (f90-ts-mode-test--toc-with-fresh-cache
   (let* ((spec    (f90-ts-mode-test--toc-spec))
          (cache   (f90-ts-toc-treesit--cache spec))
          (queries (f90-ts-toc-treesit--queries spec)))
    (let ((f90-ts--nav-queries (copy-sequence f90-ts--nav-queries)))
      (should-not (eq cache (f90-ts-toc-treesit--cache spec)))
      (should (equal queries (f90-ts-toc-treesit--queries spec)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-query-plist ()
  "The first specification of a key wins, keys are strings."
  (f90-ts-mode-test--toc-with-fresh-cache
   (let* ((duplicate '("module"
                      :label   "duplicate"
                      :capture name_duplicate
                      :query   "(module (module_statement (name) @name_duplicate))"))
         (f90-ts-toc--fortran-extra-queries
          (cons duplicate f90-ts-toc--fortran-extra-queries)))
    (let ((spec (f90-ts-mode-test--toc-spec)))
      (should (equal (plist-get (f90-ts-toc-treesit--plist spec "module") :label)
                     "module"))
      (should (equal (plist-get (f90-ts-toc-treesit--plist
                                 spec "procedure_statement")
                                :parent)
                     '("interface" "derived_type_procedures")))
      (should-not (f90-ts-toc-treesit--plist spec "no_such_kind"))
      ;; no conversion of symbols
      (should-not (f90-ts-toc-treesit--plist spec 'module))
      ;; the label of the panel comes from the kinds, not from the engine
      (should (equal (f90-ts-toc--kind-prop "module" :label) "module"))
      (should (equal (f90-ts-toc--kind-prop "procedure_statement" :label)
                     "procedure"))
      (should-not (f90-ts-toc--kind-prop "no_such_kind" :label))))))


;;;-----------------------------------------------------------------------------
;; cache macro

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-cache-valid-p ()
  "Keys are compared element by element with `eq'."
  (let ((a (list 1))
        (b (list 2)))
    (should (f90-ts-toc-treesit-cache--valid-p nil nil))
    (should (f90-ts-toc-treesit-cache--valid-p (list a b) (list a b)))
    (should-not (f90-ts-toc-treesit-cache--valid-p (list a b) (list b a)))
    (should-not (f90-ts-toc-treesit-cache--valid-p (list a b) (list a)))
    (should-not (f90-ts-toc-treesit-cache--valid-p (list a) (list a b)))
    ;; equal, but not the same object
    (should-not (f90-ts-toc-treesit-cache--valid-p (list a) (list (list 1))))
    ;; data of another format
    (should-not (f90-ts-toc-treesit-cache--valid-p (list a) 'x))
    (should-not (f90-ts-toc-treesit-cache--valid-p (list a) '(1 . 2)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-cache-macro ()
  "The value is kept as long as all keys are `eq', and made again otherwise."
  (let ((cell  nil)
        (calls 0)
        (a (list 1))
        (b (list 2)))
    (cl-flet ((value ()
                (f90-ts-toc-treesit-cache cell (a b)
                  (cl-incf calls)
                  (list calls))))
      (let ((first (value)))
        (should (= calls 1))
        (should (eq first (value)))
        (should (= calls 1))
        ;; the place holds (KEYS . VALUE)
        (should (equal (car cell) (list a b)))
        (should (eq (cdr cell) first))
        ;; a key with equal content but another identity is stale
        (setq a (list 1))
        (should-not (eq first (value)))
        (should (= calls 2))
        (should (eq (caar cell) a))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-cache-macro-nil ()
  "A value of nil is cached, and data of another format is replaced."
  (let ((cell  nil)
        (calls 0)
        (key   (list 1)))
    (cl-flet ((value ()
                (f90-ts-toc-treesit-cache cell (key)
                  (cl-incf calls)
                  nil)))
      (should-not (value))
      (should-not (value))
      (should (= calls 1))
      ;; what a variable may still hold after loading a changed file again
      (cl-loop
       for stale in (list 'garbage '(x . 5) (cons (list key key) nil))
       for before = calls
       do (progn
            (setq cell stale)
            (should-not (value))
            (should (= calls (1+ before)))
            (should (equal (car cell) (list key))))))))


;;;-----------------------------------------------------------------------------
;; queries and kinds of the Fortran backend

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-fortran-queries-cache ()
  "The queries are `nav-queries' and the extra ones, made again if one changes."
  (let ((queries (f90-ts-toc--fortran-queries)))
    (should (eq queries (f90-ts-toc--fortran-queries)))
    (should (equal queries (append f90-ts--nav-queries
                                   f90-ts-toc--fortran-extra-queries)))
    (let ((f90-ts-toc--fortran-extra-queries nil))
      (should-not (eq queries (f90-ts-toc--fortran-queries)))
      (should (equal (f90-ts-toc--fortran-queries) f90-ts--nav-queries)))
    ;; back to the original value
    (should (equal queries (f90-ts-toc--fortran-queries)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-fortran-kinds-add-labels ()
  "The :label of a query is added to its kind, a kind with a :label keeps it."
  (should (equal (f90-ts-toc--fortran-kinds-add-labels
                  '(("a" :face fa)
                    ("b" :label "keep" :face fb)
                    ("c" :face fc))
                  '(("a" :label "A")
                    ("b" :label "B")
                    ("c")
                    ("d" :label "D")
                    ("a" :label "A2")))
                 ;; the first query of a key wins, a query without kind adds one
                 '(("a" :face fa :label "A")
                   ("b" :label "keep" :face fb)
                   ("c" :face fc)
                   ("d" :label "D")))))


;;;-----------------------------------------------------------------------------
;; node helpers for doc comments

(defconst f90-ts-mode-test--toc-doc-helper-text
  (concat "module m\n"
          "  integer :: a  ! trailing\n"
          "  ! far\n"
          "\n"
          "  ! near 1\n"
          "  ! near 2\n"
          "  type t\n"
          "    integer :: i\n"
          "  end type\n"
          "end module\n")
  "Source with a trailing comment and a doc block, separated by an empty line.")


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-comment-helpers ()
  "Comments which start a line, and comments on adjacent lines."
  (f90-ts-mode-test--toc-with-root root f90-ts-mode-test--toc-doc-helper-text
    (let ((comments (f90-ts-mode-test--toc-nodes root "comment")))
      (should (= (length comments) 4))
      ;; the trailing comment is not the first thing of its line
      (should (equal (mapcar #'f90-ts-toc-treesit-comment-starts-line-p comments)
                     '(nil t t t)))
      (cl-flet ((adjacent (i j)
                  (f90-ts-toc-treesit-comments-adjacent-p
                   (nth i comments) (nth j comments))))
        (should (adjacent 0 1))
        ;; an empty line in between
        (should-not (adjacent 1 2))
        (should (adjacent 2 3))
        (should-not (adjacent 0 2))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-prev-sibling ()
  "The direct previous sibling, or the one above a wrapper at the same start."
  (f90-ts-mode-test--toc-with-root root f90-ts-mode-test--toc-doc-helper-text
    (should-not (f90-ts-toc-treesit-prev-sibling root))
    (cl-loop
     for node in (append
                  (f90-ts-mode-test--toc-nodes root "comment")
                  (f90-ts-mode-test--toc-nodes root "variable_declaration")
                  (f90-ts-mode-test--toc-nodes root "derived_type_definition"))
     for direct = (treesit-node-prev-sibling node)
     for result = (f90-ts-toc-treesit-prev-sibling node)
     do (if direct
            (should (treesit-node-eq result direct))
          (should (or (null result)
                      (<= (treesit-node-end result)
                          (treesit-node-start node))))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-doc-start ()
  "Tests for doc comments (adjacent block, separators, predicates)."
  (let ((text f90-ts-mode-test--toc-doc-helper-text))
    (f90-ts-mode-test--toc-with-root root text
      (let* ((comment-p #'f90-ts-toc--fortran-comment-p)
             (type (car (f90-ts-mode-test--toc-nodes
                         root "derived_type_definition")))
             (decl (car (f90-ts-mode-test--toc-nodes
                         root "variable_declaration")))
             (starts (lambda (string)
                       (lambda (node)
                         (string-prefix-p string (treesit-node-text node t))))))
        ;; the block of adjacent comments, not the one above the empty line
        (should (= (f90-ts-toc-treesit-doc-start type comment-p)
                   (f90-ts-mode-test--toc-text-pos text "! near 1")))
        ;; a separator is not a doc comment and ends them
        (should (= (f90-ts-toc-treesit-doc-start
                    type comment-p (funcall starts "! near 1"))
                   (f90-ts-mode-test--toc-text-pos text "! near 2")))
        (should-not (f90-ts-toc-treesit-doc-start
                     type comment-p (funcall starts "! near 2")))
        ;; what a comment is, is up to the language
        (should-not (f90-ts-toc-treesit-doc-start type #'ignore))
        ;; no comments before the first declaration
        (should-not (f90-ts-toc-treesit-doc-start decl comment-p))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-doc-start-trailing ()
  "A trailing comment of the statement before is not a doc comment."
  (f90-ts-mode-test--toc-with-root root
      (concat "module m\n"
              "  integer :: a  ! trailing\n"
              "  type t\n"
              "    integer :: i\n"
              "  end type\n"
              "end module\n")
    (should-not (f90-ts-toc-treesit-doc-start
                 (car (f90-ts-mode-test--toc-nodes
                       root "derived_type_definition"))
                 #'f90-ts-toc--fortran-comment-p))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-fortran-expand ()
  "The expanded span starts at the doc comments, if the option asks for them."
  (let ((text f90-ts-mode-test--toc-doc-helper-text))
    (f90-ts-mode-test--toc-with-root root text
      (let* ((type    (car (f90-ts-mode-test--toc-nodes
                            root "derived_type_definition")))
             (decl    (car (f90-ts-mode-test--toc-nodes
                            root "variable_declaration")))
             (trimmed (f90-ts-toc-treesit--node-span-trimmed type)))
        (should (equal (f90-ts-toc--fortran-expand
                        type "derived_type_definition" trimmed nil)
                       (cons (f90-ts-mode-test--toc-text-pos text "! near 1")
                             (cdr trimmed))))
        ;; no doc comments implies no expanded span
        (should-not (f90-ts-toc--fortran-expand
                     decl "variable_declaration"
                     (f90-ts-toc-treesit--node-span-trimmed decl) nil))
        (let ((f90-ts-toc-include-doc-comments nil))
          (should-not (f90-ts-toc--fortran-expand
                       type "derived_type_definition" trimmed nil)))))))


;;;-----------------------------------------------------------------------------
;; pairing of captures

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-combine-captures ()
  "Names are paired with the struct before them."
  ;; the nodes are replaced by strings, they are only passed on
  (should (equal (f90-ts-toc-treesit--combine-captures
                  '((struct . "S1") (name_a . "N1")
                    (struct . "S2")
                    (struct . "S3") (name_b . "N2") (name_c . "N3")))
                 '((name_a "S1" "N1")
                   (nil "S2" nil)
                   (name_b "S3" "N2")
                   (name_c "S3" "N3"))))
  ;; captures before the first struct are dropped
  (should (equal (f90-ts-toc-treesit--combine-captures
                  '((name_x . "X") (struct . "S")))
                 '((nil "S" nil))))
  (should-not (f90-ts-toc-treesit--combine-captures nil)))


;;;-----------------------------------------------------------------------------
;; key of an entity

(defconst f90-ts-mode-test--toc-entity-text
  "module m
  type t
  contains
    procedure :: p
  end type
  interface g
    module procedure sub1
  end interface g
  interface
    module subroutine fs()
    end subroutine
  end interface
  abstract interface
    subroutine ab()
    end subroutine
  end interface
end module
"
  "Source with named, unnamed and abstract interfaces and a type-bound procedure.")


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-entity-key ()
  "Key of an entity from capture symbol, anonymous kinds and parent."
  (f90-ts-mode-test--toc-with-root root f90-ts-mode-test--toc-entity-text
    (let* ((spec   (f90-ts-mode-test--toc-spec))
           (keys   (f90-ts-toc-treesit--capture-keys spec))
           (module (car (f90-ts-mode-test--toc-nodes root "module")))
           (ifaces (f90-ts-mode-test--toc-nodes root "interface"))
           (procs  (f90-ts-mode-test--toc-nodes root "procedure_statement"))
           (in-iface (cl-find-if
                      (lambda (n)
                        (equal (treesit-node-type (treesit-node-parent n))
                               "interface"))
                      procs))
           (bound (cl-find-if-not
                   (lambda (n)
                     (equal (treesit-node-type (treesit-node-parent n))
                            "interface"))
                   procs)))
      (should (= (length ifaces) 3))
      (should in-iface)
      (should bound)
      ;; named by the capture symbol
      (should (equal (f90-ts-toc-treesit--entity-key spec 'name_module module keys)
                     "module"))
      (should (equal (f90-ts-toc-treesit--entity-key spec 'name_interface (nth 0 ifaces) keys)
                     "interface"))
      ;; no name: only the node types in the `anonymous' slot of the spec are listed
      (should (equal (f90-ts-toc-treesit--entity-key spec nil (nth 1 ifaces) keys)
                     "interface"))
      (should (equal (f90-ts-toc-treesit--entity-key spec nil (nth 2 ifaces) keys)
                     "interface"))
      (should-not (f90-ts-toc-treesit--entity-key spec nil module keys))
      ;; :parent: procedure statements count inside of an interface and as
      ;; type-bound procedures of a derived type
      (should (equal (f90-ts-toc-treesit--entity-key spec 'name_iface_proc in-iface keys)
                     "procedure_statement"))
      (should (equal (f90-ts-toc-treesit--entity-key spec 'name_iface_proc bound keys)
                     "procedure_statement"))
      ;; with another :parent the type-bound procedure is not listed
      (let ((f90-ts-toc--fortran-extra-queries
             (cons '("procedure_statement"
                     :label   "procedure"
                     :capture name_iface_proc
                     :parent  ("interface")
                     :query   "(procedure_statement (procedure_kind) declarator: (method_name) @name_iface_proc)"
                     :leaf    t)
                   f90-ts-toc--fortran-extra-queries)))
        (should (equal (f90-ts-toc-treesit--entity-key spec 'name_iface_proc in-iface
                                               (f90-ts-toc-treesit--capture-keys spec))
                       "procedure_statement"))
        (should-not (f90-ts-toc-treesit--entity-key spec 'name_iface_proc bound
                                            (f90-ts-toc-treesit--capture-keys spec))))
      ;; a capture symbol without key is a bug of the queries
      (should-error (f90-ts-toc-treesit--entity-key spec 'no_such_capture module keys)))))


;;;-----------------------------------------------------------------------------
;; position of contains

(defun f90-ts-mode-test--toc-contains-pos (node groups)
  "Return the position of the `contains' held by NODE, or nil.
GROUPS is the table of `f90-ts-toc-treesit--entity-groups', which decides which
nodes are structures.  The `contains' is held by the nearest structure above it,
see `f90-ts-toc-treesit--separator-allowed-p'.  The current buffer is the one of
the nodes."
  (let ((separators (f90-ts-toc-treesit--separator-table
                     (f90-ts-mode-test--toc-spec)
                     (treesit-buffer-root-node) groups)))
    (cl-loop
     for sep being the hash-keys of separators using (hash-values entries)
     when (treesit-node-eq
           (treesit-parent-until sep (lambda (n) (gethash n groups)))
           node)
     return (f90-ts-toc-entry-pos (car entries)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-contains-pos-nesting ()
  "Each structure has the `contains' of its own, not of nested procedures."
  (f90-ts-mode-test--toc-with-root root
      (concat "module m\n"
              "contains\n"
              "  subroutine s\n"
              "  contains\n"
              "    subroutine inner\n"
              "    end subroutine\n"
              "  end subroutine\n"
              "end module\n")
    (let* ((groups (f90-ts-toc-treesit--entity-groups (f90-ts-mode-test--toc-spec) root))
           (module (car (f90-ts-mode-test--toc-nodes root "module")))
           (subs   (f90-ts-mode-test--toc-nodes root "subroutine")))
      (should (= (length subs) 2))
      ;; the outer subroutine comes first
      (should (= (f90-ts-mode-test--toc-contains-pos module groups)
                 (f90-ts-mode-test--toc-nth-pos "contains" 0)))
      (should (= (f90-ts-mode-test--toc-contains-pos (nth 0 subs) groups)
                 (f90-ts-mode-test--toc-nth-pos "contains" 1)))
      (should-not (f90-ts-mode-test--toc-contains-pos (nth 1 subs) groups)))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-contains-pos-type ()
  "The `contains' of a derived type does not count for the module."
  (f90-ts-mode-test--toc-with-root root
      (concat "module m\n"
              "  type t\n"
              "    integer :: i\n"
              "  contains\n"
              "    procedure :: p\n"
              "  end type\n"
              "end module\n")
    (let ((groups (f90-ts-toc-treesit--entity-groups (f90-ts-mode-test--toc-spec) root))
          (module (car (f90-ts-mode-test--toc-nodes root "module"))))
      (should-not (f90-ts-mode-test--toc-contains-pos module groups)))))


;;;-----------------------------------------------------------------------------
;; entries of a struct node

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-node-table-entries ()
  "Entries of structures and lines: names, span and doc comments.
The separators are entries as well, see `f90-ts-mode-test--toc--tree-separator-entry'."
  (let ((text (concat "module m\n"
                      "  !> doc of v\n"
                      "  integer :: a, b\n"
                      "  !> doc of t\n"
                      "  type t\n"
                      "    integer :: i\n"
                      "  contains\n"
                      "    procedure :: p\n"
                      "  end type\n"
                      "contains\n"
                      "  subroutine s\n"
                      "  end subroutine\n"
                      "end module\n")))
    (f90-ts-mode-test--toc-with-root root text
      (let* ((table (f90-ts-toc-treesit--node-table (f90-ts-mode-test--toc-spec) root))
             (entries (lambda (type)
                        (mapcar (lambda (n) (gethash n table))
                                (f90-ts-mode-test--toc-nodes root type))))
             (module (car (funcall entries "module")))
             (decls  (funcall entries "variable_declaration"))
             (type   (car (funcall entries "derived_type_definition")))
             (sub    (car (funcall entries "subroutine")))
             (decl-node (car (f90-ts-mode-test--toc-nodes
                              root "variable_declaration"))))
        ;; module, two variable declarations, type, type-bound procedure,
        ;; subroutine, and the two `contains' statements
        (should (= (hash-table-count table) 8))
        ;; module
        (should (equal (mapcar #'f90-ts-toc-entry-key module) '("module")))
        (should (equal (mapcar #'f90-ts-toc-entry-name module) '("m")))
        (should (= (f90-ts-toc-entry-pos (car module))
                   (+ (f90-ts-mode-test--toc-text-pos text "module m")
                      (length "module "))))
        (should-not (f90-ts-toc-entry-expanded (car module)))
        ;; one struct node with two names: one entry each, in source order
        (should (equal (mapcar #'f90-ts-toc-entry-name (car decls)) '("a" "b")))
        (should (cl-every (lambda (e)
                            (equal (f90-ts-toc-entry-key e)
                                   "variable_declaration"))
                          (car decls)))
        (should (equal (f90-ts-toc-entry-trimmed (nth 0 (car decls)))
                       (f90-ts-toc-entry-trimmed (nth 1 (car decls)))))
        (should (equal (f90-ts-toc-entry-trimmed (caar decls))
                       (f90-ts-toc-treesit--node-span-trimmed decl-node)))
        ;; lines have no expanded span, even if there is a doc comment
        (should (f90-ts-toc-treesit-doc-start
                 decl-node #'f90-ts-toc--fortran-comment-p))
        (should-not (cl-some #'f90-ts-toc-entry-expanded (car decls)))
        ;; structures have the doc comments
        (should (equal (mapcar #'f90-ts-toc-entry-name type) '("t")))
        (should (equal (f90-ts-toc-entry-expanded (car type))
                       (cons (f90-ts-mode-test--toc-text-pos text "!> doc of t")
                             (cdr (f90-ts-toc-entry-trimmed (car type))))))
        ;; the type-bound procedure is a line, like a variable
        (let ((bound (car (funcall entries "procedure_statement"))))
          (should (equal (mapcar #'f90-ts-toc-entry-key bound)
                         '("procedure_statement")))
          (should (equal (mapcar #'f90-ts-toc-entry-name bound) '("p")))
          (should-not (cl-some #'f90-ts-toc-entry-expanded bound)))
        ;; subroutine
        (should (equal (mapcar #'f90-ts-toc-entry-name sub) '("s")))
        (should-not (f90-ts-toc-entry-expanded (car sub)))
        ;; the `contains' statements: the one of the type comes first
        (let ((contains (f90-ts-mode-test--toc-nodes root "contains_statement")))
          (should (= (length contains) 2))
          (should (equal (mapcar (lambda (n)
                                   (f90-ts-toc-entry-key (car (gethash n table))))
                                 contains)
                         (list f90-ts-toc--separator-kind
                               f90-ts-toc--separator-kind)))
          (should (equal (mapcar (lambda (n)
                                   (f90-ts-toc-entry-pos (car (gethash n table))))
                                 contains)
                         (list (f90-ts-mode-test--toc-nth-pos "contains" 0)
                               (f90-ts-mode-test--toc-nth-pos "contains" 1)))))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-node-table-interfaces ()
  "Entries of interface blocks and of procedures inside of them."
  (f90-ts-mode-test--toc-with-root root f90-ts-mode-test--toc-entity-text
    (let* ((table  (f90-ts-toc-treesit--node-table (f90-ts-mode-test--toc-spec) root))
           (ifaces (f90-ts-mode-test--toc-nodes root "interface"))
           (procs  (f90-ts-mode-test--toc-nodes root "procedure_statement"))
           (names  (lambda (node)
                     (mapcar #'f90-ts-toc-entry-name (gethash node table)))))
      ;; generic: its name, unnamed: the placeholder name, abstract: the keyword
      (should (equal (mapcar names ifaces)
                     (list '("g")
                           (list f90-ts-toc--fortran-unnamed-interface-name)
                           '("abstract"))))
      ;; without name the position is the start of the block
      (should (= (f90-ts-toc-entry-pos (car (gethash (nth 1 ifaces) table)))
                 (treesit-node-start (nth 1 ifaces))))
      (should (= (f90-ts-toc-entry-pos (car (gethash (nth 2 ifaces) table)))
                 (treesit-node-start (nth 2 ifaces))))
      ;; the procedure of the generic interface and the type-bound one are
      ;; lines, in source order: the type comes first
      (let ((listed (cl-remove-if-not (lambda (n) (gethash n table)) procs)))
        (should (= (length listed) 2))
        (should (equal (mapcar names listed) '(("p") ("sub1"))))
        (cl-loop
         for node in listed
         do (let ((entry (car (gethash node table))))
              (should (equal (f90-ts-toc-entry-key entry) "procedure_statement"))
              (should-not (f90-ts-toc-entry-expanded entry))))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-node-table-type-bound ()
  "Type-bound procedures, generic bindings and finalizers are lines.
Each name of a statement is an entry, they share the span of the statement."
  (f90-ts-mode-test--toc-with-root root f90-ts-mode-test--toc-bound-text
    (let* ((table   (f90-ts-toc-treesit--node-table (f90-ts-mode-test--toc-spec) root))
           (entries (lambda (type)
                      (mapcar (lambda (n) (gethash n table))
                              (f90-ts-mode-test--toc-nodes root type))))
           (names   (lambda (type)
                      (mapcar (lambda (es) (mapcar #'f90-ts-toc-entry-name es))
                              (funcall entries type))))
           (type    (car (f90-ts-mode-test--toc-nodes
                          root "derived_type_definition"))))
      ;; plain, several on one line, and binding `name => impl' with its name
      (should (equal (funcall names "procedure_statement")
                     '(("d") ("p" "q") ("r"))))
      ;; the name of the generic, also an operator, not the specific procedures
      (should (equal (funcall names "generic_statement")
                     '(("g") ("operator(+)"))))
      (should (equal (funcall names "final_statement")
                     '(("f1" "f2"))))
      ;; keys and kinds without structure
      (cl-loop
       for spec in '(("procedure_statement" . "procedure_statement")
                     ("generic_statement"   . "generic_statement")
                     ("final_statement"     . "final_statement"))
       do (cl-loop
           for es in (funcall entries (car spec))
           do (progn
                (should (cl-every (lambda (e)
                                    (equal (f90-ts-toc-entry-key e) (cdr spec)))
                                  es))
                (should (f90-ts-toc--non-struct-kind-p (cdr spec)))
                (should (cl-every (lambda (e)
                                    (equal (f90-ts-toc-entry-trimmed e)
                                           (f90-ts-toc-entry-trimmed (car es))))
                                  es)))))
      ;; the `contains' of the type is a separator entry, with its position
      (let ((contains (car (f90-ts-mode-test--toc-nodes
                            root "contains_statement"))))
        (should (= (f90-ts-toc-entry-pos (car (gethash contains table)))
                   (f90-ts-mode-test--toc-nth-pos "contains" 0)))
        (should (equal (f90-ts-toc-entry-key (car (gethash contains table)))
                       f90-ts-toc--separator-kind)))
      (should (gethash type table)))))


;;;-----------------------------------------------------------------------------
;; separators

(defmacro f90-ts-mode-test--toc-with-separators (specs &rest body)
  "Run BODY with SPECS as the separator specifications of the Fortran backend.
SPECS is a list of property lists, see `f90-ts-toc-treesit-spec'.  The
specifications and their compiled queries of the backend are restored
afterwards, so that they do not leak into other tests."
  (declare (indent 1))
  `(let* ((sep-spec  (f90-ts-mode-test--toc-spec))
          (sep-saved (f90-ts-toc-treesit-spec-separators sep-spec))
          (sep-cache (f90-ts-toc-treesit-spec-separator-cache sep-spec)))
     (setf (f90-ts-toc-treesit-spec-separators sep-spec) ,specs
           (f90-ts-toc-treesit-spec-separator-cache sep-spec) nil)
     (unwind-protect
         (progn ,@body)
       (setf (f90-ts-toc-treesit-spec-separators sep-spec) sep-saved
             (f90-ts-toc-treesit-spec-separator-cache sep-spec) sep-cache))))


(defun f90-ts-mode-test--toc-separator-table (root)
  "Return the separator table of the Fortran backend under ROOT.
It is made as in `f90-ts-toc-treesit--node-table'."
  (let ((spec (f90-ts-mode-test--toc-spec)))
    (f90-ts-toc-treesit--separator-table
     spec root (f90-ts-toc-treesit--entity-groups spec root))))


(defconst f90-ts-mode-test--toc-heading-spec
  '(:name "heading"
    :regexp "^!!!\\s-*\\(.+?\\)\\s-*$"
    :own-line t)
  "A separator specification for comments which are headings.")


(defconst f90-ts-mode-test--toc-heading-text
  (concat "module m\n"
          "  !!! types\n"
          "  type t\n"
          "    integer :: i  !!! trailing\n"
          "  end type\n"
          "end module\n")
  "Source with a heading comment before a type and a trailing comment.")


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-separator-entry ()
  "The `contains' statement is a separator entry with its own span."
  (let ((text (concat "module m\n"
                      "  integer :: a\n"
                      "contains\n"
                      "  subroutine s\n"
                      "  end subroutine\n"
                      "end module\n")))
    (f90-ts-mode-test--toc-with-root root text
      (let* ((seps  (f90-ts-mode-test--toc-separator-table root))
             (node  (car (f90-ts-mode-test--toc-nodes root "contains_statement")))
             (entry (car (gethash node seps)))
             (pos   (f90-ts-mode-test--toc-text-pos text "contains")))
        (should (= (hash-table-count seps) 1))
        (should (equal (f90-ts-toc-entry-key entry) f90-ts-toc--separator-kind))
        (should (equal (f90-ts-toc-entry-label entry) "---contains---"))
        (should (equal (f90-ts-toc-entry-help entry) "contains"))
        (should-not (f90-ts-toc-entry-name entry))
        (should (= (f90-ts-toc-entry-pos entry) pos))
        ;; the trimmed span of a separator is also its line based span
        (should (equal (f90-ts-toc-entry-trimmed entry)
                       (cons pos (+ pos (length "contains")))))
        (should-not (f90-ts-toc-entry-expanded entry))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-separator-nesting ()
  "A separator is a sibling of the entries it separates, under the holder."
  (f90-ts-mode-test--toc-with-root root
      (concat "module m\n"
              "contains\n"
              "  subroutine s\n"
              "  contains\n"
              "    subroutine inner\n"
              "    end subroutine\n"
              "  end subroutine\n"
              "end module\n")
    (let* ((tree   (f90-ts-toc-treesit--sparse (f90-ts-mode-test--toc-spec) root))
           (module (car (cdr tree)))
           (keys   (lambda (node)
                     (mapcar (lambda (child)
                               (f90-ts-toc-entry-key (caar child)))
                             (cdr node)))))
      ;; the module holds its `contains' and the subroutine, which holds its own
      (should (equal (funcall keys module)
                     (list f90-ts-toc--separator-kind "subroutine")))
      (should (equal (funcall keys (nth 1 (cdr module)))
                     (list f90-ts-toc--separator-kind "subroutine"))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-separator-none ()
  "Without separator specifications there are no separators."
  (f90-ts-mode-test--toc-with-separators nil
    (f90-ts-mode-test--toc-with-root root
        (concat "module m\n"
                "contains\n"
                "  subroutine s\n"
                "  end subroutine\n"
                "end module\n")
      (should (= (hash-table-count (f90-ts-mode-test--toc-separator-table root))
                 0))
      (let* ((spec  (f90-ts-mode-test--toc-spec))
             (table (f90-ts-toc-treesit--node-table spec root)))
        (should (= (hash-table-count table) 2))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-separator-heading ()
  "A comment which matches :regexp is a separator, labeled by its group 1."
  (f90-ts-mode-test--toc-with-separators
      (list f90-ts-mode-test--toc-heading-spec)
    (f90-ts-mode-test--toc-with-root root f90-ts-mode-test--toc-heading-text
      (let* ((seps  (f90-ts-mode-test--toc-separator-table root))
             (entry (caar (hash-table-values seps))))
        ;; the trailing comment is no heading, it is not on a line of its own
        (should (= (hash-table-count seps) 1))
        (should (equal (f90-ts-toc-entry-label entry) "types"))
        ;; the tooltip is the label by default
        (should-not (f90-ts-toc-entry-help entry))
        (should (= (f90-ts-toc-entry-pos entry)
                   (f90-ts-mode-test--toc-text-pos
                    f90-ts-mode-test--toc-heading-text "!!! types")))
        (should (equal (f90-ts-toc-entry-key entry)
                       f90-ts-toc--separator-kind))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-separator-ends-doc ()
  "A heading comment is not a doc comment, and ends the doc comments."
  (let ((spec (f90-ts-mode-test--toc-spec)))
    ;; without separators the heading is the doc comment of the type
    (f90-ts-mode-test--toc-with-separators nil
      (f90-ts-mode-test--toc-with-root root f90-ts-mode-test--toc-heading-text
        (let* ((table (f90-ts-toc-treesit--node-table spec root))
               (type  (car (f90-ts-mode-test--toc-nodes
                            root "derived_type_definition"))))
          (should (= (car (f90-ts-toc-entry-expanded (car (gethash type table))))
                     (f90-ts-mode-test--toc-text-pos
                      f90-ts-mode-test--toc-heading-text "!!! types"))))))
    ;; with the heading as separator the type has no doc comments
    (f90-ts-mode-test--toc-with-separators
        (list f90-ts-mode-test--toc-heading-spec)
      (f90-ts-mode-test--toc-with-root root f90-ts-mode-test--toc-heading-text
        (let* ((table (f90-ts-toc-treesit--node-table spec root))
               (type  (car (f90-ts-mode-test--toc-nodes
                            root "derived_type_definition")))
               (seps  (f90-ts-mode-test--toc-separator-table root)))
          (should-not (f90-ts-toc-entry-expanded (car (gethash type table))))
          (should-not (f90-ts-toc-treesit-doc-start
                       type #'f90-ts-toc--fortran-comment-p
                       (lambda (n)
                         (f90-ts-toc-treesit--separator-node-p n seps))))
          (should (f90-ts-toc-treesit-doc-start
                   type #'f90-ts-toc--fortran-comment-p)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-separator-in ()
  "The :in property lists the keys of the entries which may hold the separator."
  (cl-loop
   for (in count)
   in '((("module")                  1)
        (("derived_type_definition") 0)
        ((:root)                      0)
        (nil                          1))
   do (f90-ts-mode-test--toc-with-separators
          (list (append f90-ts-mode-test--toc-heading-spec
                        (and in (list :in in))))
        (f90-ts-mode-test--toc-with-root root f90-ts-mode-test--toc-heading-text
          (ert-info ((format "in %S" in))
            (should (= (hash-table-count
                        (f90-ts-mode-test--toc-separator-table root))
                       count)))))))


(defconst f90-ts-mode-test--toc-rule-spec
  '(:name "rule"
    :regexp "![=]\\{5,\\}"
    :own-line t)
  "A separator specification for comments like !==========")


(defconst f90-ts-mode-test--toc-rule-text
  (concat "module m\n"
          "!==========\n"
          "contains\n"
          "  subroutine s\n"
          "  end subroutine\n"
          "end module\n")
  "Source with a rule comment before the contains statement.")


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-separator-specs ()
  "The first specification which accepts a node wins; label, predicate, query."
  (let ((text f90-ts-mode-test--toc-rule-text))
    (cl-flet ((label-of (specs)
                (f90-ts-mode-test--toc-with-separators specs
                  (f90-ts-mode-test--toc-with-root root text
                    (let ((seps (f90-ts-mode-test--toc-separator-table root)))
                      (and (= (hash-table-count seps) 1)
                           (f90-ts-toc-entry-label
                            (caar (hash-table-values seps)))))))))
      ;; first one wins
      (should (equal (label-of '((:name "a" :type "contains_statement" :label "A")
                                 (:name "b" :type "contains_statement" :label "B")))
                     "A"))
      ;; no :label: the text of the node
      (should (equal (label-of '((:name "a" :type "contains_statement")))
                     "contains"))
      ;; :label as function of the node
      (should (equal (label-of
                      (list (list :name "a" :type "contains_statement"
                                  :label (lambda (node)
                                           (upcase (treesit-node-text node t))))))
                     "CONTAINS"))
      ;; a predicate which refuses: the next specification is tried
      (should (equal (label-of
                      (list (list :name "a" :type "contains_statement"
                                  :predicate #'ignore :label "A")
                            '(:name "b" :type "contains_statement" :label "B")))
                     "B"))
      ;; a raw query with the node captured as @sep
      (should (equal (label-of '((:name "a" :label "Q"
                                  :query "(contains_statement) @sep")))
                     "Q"))
      ;; :regexp which does not match
      (should-not (label-of '((:name "a" :type "contains_statement"
                               :regexp "^nothing$"))))
      ;; a list of types: every node of these types is a separator, here the
      ;; comment as well as the contains statement
      (f90-ts-mode-test--toc-with-separators
          '((:name "a" :label "A" :type ("comment" "contains_statement")))
        (f90-ts-mode-test--toc-with-root root text
          (let ((seps (f90-ts-mode-test--toc-separator-table root)))
            (should (= (hash-table-count seps) 2))
            (should (equal (f90-ts-toc-entry-label
                            (car (gethash (car (f90-ts-mode-test--toc-nodes
                                                root "contains_statement"))
                                          seps)))
                           "A"))))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-separator-rule-comment ()
  "A comment is a separator if its text matches :regexp, :type is comment then."
  (cl-flet ((entries-of (specs)
              (f90-ts-mode-test--toc-with-separators specs
                (f90-ts-mode-test--toc-with-root root
                    f90-ts-mode-test--toc-rule-text
                  (mapcar #'car (hash-table-values
                                 (f90-ts-mode-test--toc-separator-table root)))))))
    ;; no :label: the text of the comment, the regexp has no group
    (let ((entries (entries-of (list f90-ts-mode-test--toc-rule-spec))))
      (should (= (length entries) 1))
      (should (equal (f90-ts-toc-entry-label (car entries)) "!=========="))
      (should (= (f90-ts-toc-entry-pos (car entries))
                 (f90-ts-mode-test--toc-text-pos
                  f90-ts-mode-test--toc-rule-text "!=========="))))
    ;; with a :label
    (should (equal (mapcar #'f90-ts-toc-entry-label
                           (entries-of (list (append f90-ts-mode-test--toc-rule-spec
                                                     '(:label "-- rule --")))))
                   (list "-- rule --")))
    ;; four = are not a rule
    (f90-ts-mode-test--toc-with-separators
        (list (list :name "rule" :regexp "![=]\\{5,\\}"))
      (f90-ts-mode-test--toc-with-root root "module m\n!====\ncontains\nend module\n"
        (should (= (hash-table-count
                    (f90-ts-mode-test--toc-separator-table root))
                   0))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-separator-rule-order ()
  "A rule comment and the contains statement are siblings in source order."
  (f90-ts-mode-test--toc-with-separators
      (list f90-ts-mode-test--toc-rule-spec
            '(:name "contains" :type "contains_statement"
              :label "---contains---"))
    (f90-ts-mode-test--toc-with-root root f90-ts-mode-test--toc-rule-text
      (let* ((tree   (f90-ts-toc-treesit--sparse
                      (f90-ts-mode-test--toc-spec) root))
             (module (car (cdr tree))))
        (should (equal (mapcar (lambda (child)
                                 (f90-ts-toc-entry-key (caar child)))
                               (cdr module))
                       (list f90-ts-toc--separator-kind
                             f90-ts-toc--separator-kind
                             "subroutine")))
        ;; the rule has no label of its own, so it is the text of the comment
        (should (equal (mapcar (lambda (child)
                                 (f90-ts-toc-entry-label (caar child)))
                               (cdr module))
                       (list "!==========" "---contains---" nil)))))))


(provide 'toc-tree)

;;; toc-tree.el ends here
