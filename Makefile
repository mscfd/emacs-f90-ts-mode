EMACS ?= emacs
EMACSFLAGS = -batch -Q -L . -L test

# Path to this Makefile.  Used by the recursive make invocation that
# creates the individual parallel ERT targets.
MAKEFILE := $(abspath $(firstword $(MAKEFILE_LIST)))

# To allow log instructions (as no-ops) run with:
#   make test-target-name DEV=1
ifdef DEV
EMACSFLAGS += --eval "(setq f90-ts-allow-log t)"
endif


# ----------------------------------------------------------------------
# Tree-sitter setup
#
# This only configures where grammars are loaded from.  It does not
# require the Fortran grammar to exist.
# ----------------------------------------------------------------------

TREE_SITTER_LOAD = \
	--eval "(progn \
	  (require 'treesit) \
	  (setq treesit-language-source-alist nil) \
	  (add-to-list 'treesit-extra-load-path \"~/.emacs.d/tree-sitter\"))"


# ----------------------------------------------------------------------
# ERT loading
#
# Unlike TREE_SITTER_LOAD, this requires the Fortran grammar.
# This variable is only used by ERT targets.
# ----------------------------------------------------------------------

LOAD = \
	$(TREE_SITTER_LOAD) \
	--eval "(unless (treesit-language-available-p 'fortran) \
	  (princ \"Fortran grammar missing\\n\") \
	  (kill-emacs 1))" \
    --eval "(setq debug-on-error t)" \
	-l ert \
	-l f90-ts-mode.el \
	-l test/f90-ts-mode-test.el

ERTFLAGS = \
	--eval '(setq ert-batch-print-length nil ert-batch-print-level nil)'

SRCS = \
	f90-ts-workaround.el \
	f90-ts-custom.el \
	f90-ts-auxiliary.el \
	f90-ts-font-lock.el \
	f90-ts-indent.el \
	f90-ts-break-join-fill.el \
	f90-ts-mark-region.el \
	f90-ts-comment-region.el \
	f90-ts-abbrev.el \
	f90-ts-xref.el \
	f90-ts-imenu.el \
	f90-ts-thing.el \
	f90-ts-fold.el \
	f90-ts-mode.el \
    f90-ts-toc-custom.el \
    f90-ts-toc-auxiliary.el \
    f90-ts-toc-core.el \
    f90-ts-toc-lang.el \
    f90-ts-toc-treesit.el \
    f90-ts-toc-fortran.el \
    f90-ts-toc-python.el \
    f90-ts-toc-render.el \
    f90-ts-toc-indicators.el \
    f90-ts-toc-operations.el \
    f90-ts-toc-references.el \
    f90-ts-toc.el \
	test/f90-ts-mode-test.el


# ----------------------------------------------------------------------
# ERT runners
# ----------------------------------------------------------------------

# Single-threaded execution: all selected tests in one Emacs process.
define run-ert-single
	@$(EMACS) $(EMACSFLAGS) $(LOAD) $(ERTFLAGS) \
		--eval '(ert-run-tests-batch-and-exit "$(1)")'
endef


# One Emacs process for one test.
#
# Buffering/filtering is intentional: running many Emacs processes in
# parallel otherwise produces a lot of interleaved output.
define run-ert-parallel
	@out=$$($(EMACS) $(EMACSFLAGS) $(LOAD) $(ERTFLAGS) \
		--eval '(ert-run-tests-batch-and-exit "^$(1)$$")' 2>&1); \
	rc=$$?; \
	if [ $$rc -ne 0 ]; then \
		echo "$$out" | grep -v \
			-e '^Running [0-9]' \
			-e '^Ran [0-9]'; \
	else \
		echo "$$out" | grep '^ *passed'; \
	fi; \
	exit $$rc
endef


# ----------------------------------------------------------------------
# Test all targets
# ----------------------------------------------------------------------

.PHONY: test-all
test-all: test-checkdoc test-byte-compile test-ert
	@echo "test-all: all checks passed"


.PHONY: test-all-parallel
test-all-parallel: test-checkdoc test-byte-compile test-ert-parallel
	@echo "test-all-parallel: all checks passed"


# ----------------------------------------------------------------------
# Lazy ERT test discovery
#
# There is deliberately NO:
#
#   ALL_TESTS := $(shell ...)
#
# here.
#
# Discovery only happens when test-ert-discover or test-ert-parallel is
# actually invoked.
#
# Missing Fortran grammar means an empty test set.
# ----------------------------------------------------------------------

.PHONY: test-ert-discover
test-ert-discover:
	@set -e; \
	grammar_rc=0; \
	$(EMACS) $(EMACSFLAGS) \
		$(TREE_SITTER_LOAD) \
		--eval "(if (treesit-language-available-p 'fortran) \
		          (kill-emacs 0) \
		        (kill-emacs 42))" \
		>/dev/null 2>&1 || grammar_rc=$$?; \
	\
	if [ $$grammar_rc -eq 42 ]; then \
		exit 0; \
	elif [ $$grammar_rc -ne 0 ]; then \
		echo "ERROR: Tree-sitter grammar availability check failed" >&2; \
		exit $$grammar_rc; \
	fi; \
	\
	$(EMACS) $(EMACSFLAGS) $(LOAD) \
		--eval '(mapc (lambda (s) (princ (format "%s\n" (ert-test-name s)))) (ert-select-tests "^f90-ts-mode-test-" t))'


# ----------------------------------------------------------------------
# Parallel ERT
#
# Discovery is performed at recipe execution time.
#
# A temporary Makefile is generated containing one target per ERT test.
# A recursive make then executes those targets in parallel.
#
# If no grammar exists, discovery produces zero tests and this target
# succeeds.
# ----------------------------------------------------------------------

.PHONY: test-ert-parallel
test-ert-parallel:
	@set -e; \
	tmp_tests=$$(mktemp); \
	tmp_make=$$(mktemp); \
	trap 'rm -f "$$tmp_tests" "$$tmp_make"' EXIT; \
	\
	grammar_rc=0; \
	$(EMACS) $(EMACSFLAGS) \
		$(TREE_SITTER_LOAD) \
		--eval "(if (treesit-language-available-p 'fortran) \
		          (kill-emacs 0) \
		        (kill-emacs 42))" \
		>/dev/null 2>&1 || grammar_rc=$$?; \
	\
	if [ $$grammar_rc -eq 42 ]; then \
		: > "$$tmp_tests"; \
	elif [ $$grammar_rc -ne 0 ]; then \
		echo "ERROR: Tree-sitter grammar availability check failed" >&2; \
		exit $$grammar_rc; \
	else \
		if ! $(EMACS) $(EMACSFLAGS) $(LOAD) \
			--eval '(with-temp-file "'"$$tmp_tests"'" (mapc (lambda (s) (insert (format "%s\n" (ert-test-name s)))) (ert-select-tests "^f90-ts-mode-test-" t)))'; \
		then \
			echo "ERROR: ERT test discovery failed (likely elisp syntax error)" >&2; \
			exit 1; \
		fi; \
	fi; \
	\
	count=$$(wc -l < "$$tmp_tests"); \
	\
	if [ "$$count" -eq 0 ]; then \
		echo "ERT RESULT: SUCCESS (0 tests)"; \
		exit 0; \
	fi; \
	\
	{ \
		echo "# Automatically generated by test-ert-parallel"; \
		echo "# Do not edit."; \
		echo; \
		while IFS= read -r test; do \
			target=$${test#f90-ts-mode-test-}; \
			printf '.PHONY: _tp-%s\n' "$$target"; \
			printf '_tp-%s:\n' "$$target"; \
			printf '\t$$(call run-ert-parallel,%s)\n\n' "$$test"; \
		done < "$$tmp_tests"; \
	} > "$$tmp_make"; \
	\
	targets=$$(sed 's/^f90-ts-mode-test-/_tp-/' "$$tmp_tests" | tr '\n' ' '); \
	\
	$(MAKE) -f "$(MAKEFILE)" -f "$$tmp_make" $$targets; \
	\
	echo "ERT RESULT: SUCCESS ($$count tests)"


# ----------------------------------------------------------------------
# checkdoc
#
# Does not require the Fortran grammar.
# ----------------------------------------------------------------------

.PHONY: test-checkdoc
test-checkdoc:
	@for file in $(SRCS); do \
		$(EMACS) $(EMACSFLAGS) \
			--eval "(require 'checkdoc)" \
	        --eval "(setq checkdoc-verb-check-experimental-flag nil)" \
			$(TREE_SITTER_LOAD) \
			-l f90-ts-mode.el \
			--eval "(with-current-buffer (find-file-noselect \"$$file\") \
			  (checkdoc-current-buffer t))" \
			--eval "(when (get-buffer checkdoc-diagnostic-buffer) \
			  (with-current-buffer checkdoc-diagnostic-buffer \
			    (let ((content (string-trim (buffer-string)))) \
			      (if (string-match-p \"\\.el:[0-9]+:\" content) \
			        (progn \
			          (princ (concat content \"\\n\") \
			            'external-debugging-output) \
			          (kill-emacs 1)) \
			        (princ (concat \"checkdoc: $$file passed\\n\") \
			          'external-debugging-output)))))" \
		|| exit 1; \
	done


# ----------------------------------------------------------------------
# Byte compile
#
# Does not require the Fortran grammar.
# ----------------------------------------------------------------------

.PHONY: test-byte-compile
test-byte-compile:
	@set -e; \
	for file in $(SRCS); do \
		echo "byte-compile: $$file"; \
		$(EMACS) $(EMACSFLAGS) \
			$(TREE_SITTER_LOAD) \
			--eval "(setq byte-compile-error-on-warn t)" \
			--eval "(condition-case err \
			          (if (byte-compile-file \"$$file\") \
			              (kill-emacs 0) \
			            (kill-emacs 1)) \
			        (error \
			         (princ (error-message-string err) \
			                'external-debugging-output) \
			         (kill-emacs 1)))"; \
	done; \
	rm -f $(foreach f,$(SRCS),$(f:%.el=%.elc)); \
	echo "byte-compile: all files passed"


# ----------------------------------------------------------------------
# Standard ERT
#
# These targets intentionally require the grammar.  They run ERT
# directly rather than using lazy discovery.
# ----------------------------------------------------------------------

.PHONY: test-ert
test-ert:
	$(call run-ert-single,^f90-ts-mode-test)


# ----------------------------------------------------------------------
# ERT by regular expression
# ----------------------------------------------------------------------

.PHONY: test-ert-rx
test-ert-rx:
	@if [ -z "$(RX)" ]; then \
		echo 'Usage: make test-ert-rx RX="emacs.*rx.*[expr]"' >&2; \
		exit 2; \
	fi
	$(call run-ert-single,$(RX))
