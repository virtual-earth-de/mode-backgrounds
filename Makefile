EMACS ?= emacs
PACKAGE := mode-background
MAIN_EL := $(PACKAGE).el
TEST_EL := tests/$(PACKAGE)-test.el
BATCH := $(EMACS) -Q --batch -L . -L tests

.PHONY: all compile test clean

all: compile test

compile:
	$(BATCH) -f batch-byte-compile $(MAIN_EL) $(TEST_EL)

test:
	$(BATCH) \
		-l $(MAIN_EL) \
		-l $(TEST_EL) \
		-f ert-run-tests-batch-and-exit

clean:
	rm -f *.elc tests/*.elc
