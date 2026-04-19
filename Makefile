EMACS ?= emacs

.PHONY: test compile clean

test:
	$(EMACS) -Q --batch -L . -L test -l test/mode-background-tests.el -f ert-run-tests-batch-and-exit

compile:
	$(EMACS) -Q --batch -L . -l mode-background.el -f batch-byte-compile mode-background.el

clean:
	rm -f *.elc test/*.elc
