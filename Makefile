# llminate-emacs
#
#   make test        run the ERT suite (tests needing a real backend are skipped)
#   make test-live   also run the tests that call the real backend CLI
#   make compile     byte-compile every file and report warnings
#
# EXTRA_LOAD_PATH: colon-separated directories for optional packages the
# suite can use when present -- magit and its dependencies, markdown-mode.
# Tests needing one of them skip themselves when it cannot be loaded.

EMACS ?= emacs
EXTRA_LOAD_PATH ?=
LOAD_PATHS := -L . -L test $(foreach d,$(subst :, ,$(EXTRA_LOAD_PATH)),-L $(d))

.PHONY: test test-live compile clean

test:
	$(EMACS) -Q --batch $(LOAD_PATHS) -l test/run-tests.el

test-live:
	LLMINATE_LIVE=1 $(EMACS) -Q --batch $(LOAD_PATHS) -l test/run-tests.el

compile:
	$(EMACS) -Q --batch $(LOAD_PATHS) -f batch-byte-compile *.el; rm -f *.elc

clean:
	rm -f *.elc test/*.elc
