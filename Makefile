EMACS ?= emacs
BATCH = $(EMACS) -Q -batch -L .

.PHONY: all compile test clean

all: compile test

compile:
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile sai-mode.el

test:
	$(BATCH) -l test/sai-mode-test.el -f ert-run-tests-batch-and-exit

clean:
	rm -f *.elc test/*.elc
