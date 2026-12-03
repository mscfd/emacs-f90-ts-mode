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
;; the cache of the query specifications, pairing of captures, the key of an
;; entity, the `contains' position and the entries of a struct node.  The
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
TEXT is parsed in a temporary `f90-ts-mode' buffer, which is current in BODY."
  (declare (indent 2))
  `(with-temp-buffer
     (insert ,text)
     (f90-ts-mode)
     (let ((,root (treesit-buffer-root-node)))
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


(defmacro f90-ts-mode-test--toc-with-fresh-cache (&rest body)
  "Run BODY in an `f90-ts-mode' buffer with an empty query cache.
The query cache lives in the toc backend and not in a variable, so it cannot be
let-bound.  It is emptied for BODY and the original cache is restored
afterwards, so that redefined queries in BODY do not leak into other tests.
The backend is looked up through the major mode, hence the mode buffer."
  (declare (indent 0))
  `(with-temp-buffer
     (f90-ts-mode)
     (let* ((lang  (f90-ts-toc--lang-require))
            (saved (f90-ts-toc-lang-cache lang)))
       (setf (f90-ts-toc-lang-cache lang) nil)
       (unwind-protect
           (progn ,@body)
         (setf (f90-ts-toc-lang-cache lang) saved)))))


;;;-----------------------------------------------------------------------------
;; cache of the query specifications

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-queries-cache-reused ()
  "Queries, capture keys and compiled query are computed once and shared."
  (f90-ts-mode-test--toc-with-fresh-cache
    (should (eq (f90-ts-toc--queries-cache-get)
                (f90-ts-toc--queries-cache-get)))
    (should (eq (f90-ts-toc--queries) (f90-ts-toc--queries)))
    (should (eq (f90-ts-toc--capture-keys) (f90-ts-toc--capture-keys)))
    (should (eq (f90-ts-toc--tree-query) (f90-ts-toc--tree-query)))
    (should (equal (f90-ts-toc--queries)
                   (append f90-ts--nav-queries f90-ts-toc--fortran-extra-queries)))
    (should (equal (f90-ts-toc--capture-keys)
                   (cl-loop
                    for (key . plist) in (f90-ts-toc--queries)
                    collect (cons (plist-get plist :capture) key))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-queries-cache-stale-extra ()
  "A changed `f90-ts-toc--fortran-extra-queries' rebuilds the cache and the query."
  (f90-ts-mode-test--toc-with-fresh-cache
   (let* ((cache (f90-ts-toc--queries-cache-get))
          (query (f90-ts-toc--tree-query)))
    (should-not (f90-ts-toc--query-plist "module_alias"))
    (let ((f90-ts-toc--fortran-extra-queries
           (cons f90-ts-mode-test--toc-alias-spec f90-ts-toc--fortran-extra-queries)))
      (should-not (eq cache (f90-ts-toc--queries-cache-get)))
      (should (f90-ts-toc--query-plist "module_alias"))
      (should (equal (alist-get 'name_alias (f90-ts-toc--capture-keys))
                     "module_alias"))
      ;; the compiled query was dropped with the old cache
      (should-not (eq query (f90-ts-toc--tree-query))))
    ;; back to the original value: the alias is gone again
    (should-not (f90-ts-toc--query-plist "module_alias"))
    (should-not (assq 'name_alias (f90-ts-toc--capture-keys))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-queries-cache-stale-nav ()
  "The cache goes by identity: a new list with equal content is rebuilt."
  (f90-ts-mode-test--toc-with-fresh-cache
   (let* ((cache   (f90-ts-toc--queries-cache-get))
          (queries (f90-ts-toc--queries)))
    (let ((f90-ts--nav-queries (copy-sequence f90-ts--nav-queries)))
      (should-not (eq cache (f90-ts-toc--queries-cache-get)))
      (should (equal queries (f90-ts-toc--queries)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-query-plist ()
  "The first specification of a key wins, keys are strings."
  (f90-ts-mode-test--toc-with-fresh-cache
   (let* ((duplicate '("module"
                      :label   "duplicate"
                      :capture name_duplicate
                      :query   "(module (module_statement (name) @name_duplicate))"))
         (f90-ts-toc--fortran-extra-queries
          (cons duplicate f90-ts-toc--fortran-extra-queries)))
    (should (equal (plist-get (f90-ts-toc--query-plist "module") :label)
                   "module"))
    (should (equal (plist-get (f90-ts-toc--query-plist "procedure_statement")
                              :parent)
                   '("interface" "derived_type_procedures")))
    (should-not (f90-ts-toc--query-plist "no_such_kind"))
    ;; no conversion of symbols
    (should-not (f90-ts-toc--query-plist 'module)))))


;;;-----------------------------------------------------------------------------
;; pairing of captures

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-combine-captures ()
  "Names are paired with the struct before them."
  ;; the nodes are replaced by strings, they are only passed on
  (should (equal (f90-ts-toc--tree-combine-captures
                  '((struct . "S1") (name_a . "N1")
                    (struct . "S2")
                    (struct . "S3") (name_b . "N2") (name_c . "N3")))
                 '((name_a "S1" "N1")
                   (nil "S2" nil)
                   (name_b "S3" "N2")
                   (name_c "S3" "N3"))))
  ;; captures before the first struct are dropped
  (should (equal (f90-ts-toc--tree-combine-captures
                  '((name_x . "X") (struct . "S")))
                 '((nil "S" nil))))
  (should-not (f90-ts-toc--tree-combine-captures nil)))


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
    (let* ((keys   (f90-ts-toc--capture-keys))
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
      (should (equal (f90-ts-toc--entity-key 'name_module module keys)
                     "module"))
      (should (equal (f90-ts-toc--entity-key 'name_interface (nth 0 ifaces) keys)
                     "interface"))
      ;; no name: only the kinds in `f90-ts-toc--anonymous-kind-p' are listed
      (should (equal (f90-ts-toc--entity-key nil (nth 1 ifaces) keys)
                     "interface"))
      (should (equal (f90-ts-toc--entity-key nil (nth 2 ifaces) keys)
                     "interface"))
      (should-not (f90-ts-toc--entity-key nil module keys))
      ;; :parent: procedure statements count inside of an interface and as
      ;; type-bound procedures of a derived type
      (should (equal (f90-ts-toc--entity-key 'name_iface_proc in-iface keys)
                     "procedure_statement"))
      (should (equal (f90-ts-toc--entity-key 'name_iface_proc bound keys)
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
        (should (equal (f90-ts-toc--entity-key 'name_iface_proc in-iface
                                               (f90-ts-toc--capture-keys))
                       "procedure_statement"))
        (should-not (f90-ts-toc--entity-key 'name_iface_proc bound
                                            (f90-ts-toc--capture-keys))))
      ;; a capture symbol without key is a bug of the queries
      (should-error (f90-ts-toc--entity-key 'no_such_capture module keys)))))


;;;-----------------------------------------------------------------------------
;; position of contains

(defun f90-ts-mode-test--toc-contains-pos (node groups)
  "Return the position of the `contains' of NODE, or nil.
GROUPS is the table of `f90-ts-toc--tree-entity-groups', which decides which
nodes are structures, as in `f90-ts-toc--tree-make-entries'.  Needs a buffer
in `f90-ts-mode', since the backend is found through the major mode."
  (f90-ts-toc--separator-pos node (lambda (n) (gethash n groups))))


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
    (let* ((groups (f90-ts-toc--tree-entity-groups root))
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
    (let ((groups (f90-ts-toc--tree-entity-groups root))
          (module (car (f90-ts-mode-test--toc-nodes root "module"))))
      (should-not (f90-ts-mode-test--toc-contains-pos module groups)))))


;;;-----------------------------------------------------------------------------
;; entries of a struct node

(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-node-table-entries ()
  "Entries of structures and lines: names, span, contains and doc comments."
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
      (let* ((table (f90-ts-toc--tree-node-table root))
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
        ;; subroutine
        (should (= (hash-table-count table) 6))
        ;; module
        (should (equal (mapcar #'f90-ts-toc-entry-key module) '("module")))
        (should (equal (mapcar #'f90-ts-toc-entry-name module) '("m")))
        (should (= (f90-ts-toc-entry-pos (car module))
                   (+ (f90-ts-mode-test--toc-text-pos text "module m")
                      (length "module "))))
        (should (= (f90-ts-toc-entry-separator (car module))
                   (f90-ts-mode-test--toc-nth-pos "contains" 1)))
        (should-not (f90-ts-toc-entry-doc-beg (car module)))
        ;; one struct node with two names: one entry each, in source order
        (should (equal (mapcar #'f90-ts-toc-entry-name (car decls)) '("a" "b")))
        (should (cl-every (lambda (e)
                            (equal (f90-ts-toc-entry-key e)
                                   "variable_declaration"))
                          (car decls)))
        (should (equal (f90-ts-toc-entry-span (nth 0 (car decls)))
                       (f90-ts-toc-entry-span (nth 1 (car decls)))))
        (should (equal (f90-ts-toc-entry-span (car (car decls)))
                       (f90-ts-toc--node-span-trimmed decl-node)))
        ;; lines have neither contains nor doc comments, even if there is one
        (should (f90-ts-toc--doc-start decl-node))
        (should-not (cl-some #'f90-ts-toc-entry-separator (car decls)))
        (should-not (cl-some #'f90-ts-toc-entry-doc-beg (car decls)))
        ;; structures have the doc comments
        (should (equal (mapcar #'f90-ts-toc-entry-name type) '("t")))
        (should (= (f90-ts-toc-entry-doc-beg (car type))
                   (f90-ts-mode-test--toc-text-pos text "!> doc of t")))
        ;; the type-bound procedure is a line, like a variable
        (let ((bound (car (funcall entries "procedure_statement"))))
          (should (equal (mapcar #'f90-ts-toc-entry-key bound)
                         '("procedure_statement")))
          (should (equal (mapcar #'f90-ts-toc-entry-name bound) '("p")))
          (should-not (cl-some #'f90-ts-toc-entry-separator bound))
          (should-not (cl-some #'f90-ts-toc-entry-doc-beg bound)))
        ;; subroutine
        (should (equal (mapcar #'f90-ts-toc-entry-name sub) '("s")))
        (should-not (f90-ts-toc-entry-doc-beg (car sub)))
        (should-not (f90-ts-toc-entry-separator (car sub)))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-node-table-interfaces ()
  "Entries of interface blocks and of procedures inside of them."
  (f90-ts-mode-test--toc-with-root root f90-ts-mode-test--toc-entity-text
    (let* ((table  (f90-ts-toc--tree-node-table root))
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
              (should-not (f90-ts-toc-entry-doc-beg entry))
              (should-not (f90-ts-toc-entry-separator entry))))))))


(f90-ts-mode-test-defsub f90-ts-mode-test--toc--tree-node-table-type-bound ()
  "Type-bound procedures, generic bindings and finalizers are lines.
Each name of a statement is an entry, they share the span of the statement."
  (f90-ts-mode-test--toc-with-root root f90-ts-mode-test--toc-bound-text
    (let* ((table   (f90-ts-toc--tree-node-table root))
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
                (should-not (cl-some #'f90-ts-toc-entry-separator es))
                (should (cl-every (lambda (e)
                                    (equal (f90-ts-toc-entry-span e)
                                           (f90-ts-toc-entry-span (car es))))
                                  es)))))
      ;; the type has the position of its contains, the module has none
      (should (= (f90-ts-toc-entry-separator (car (gethash type table)))
                 (f90-ts-mode-test--toc-nth-pos "contains" 0))))))


(provide 'toc-tree)

;;; toc-tree.el ends here
