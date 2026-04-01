EMACS ?= emacs
ELPA = $(HOME)/.config/emacs/elpa
LOAD = -L . -L test -L $(ELPA)/request-0.3.3

.PHONY: test
test:
	$(EMACS) -batch $(LOAD) \
		-l ebsky-auth.el \
		-l ebsky-api.el \
		-l test/ebsky-auth-test.el \
		-l test/ebsky-api-test.el \
		-f ert-run-tests-batch-and-exit
