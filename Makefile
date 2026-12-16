EMACS ?= emacs
TESTS := $(wildcard test/*-test.el)
SOURCES := 9s-mode-common.el 9s-core-mode.el 9s-asm-mode.el 9s.el

.PHONY: test compile clean

test:
	$(EMACS) --batch -Q -L . -L test \
	  --eval "(setq load-prefer-newer t)" \
	  $(foreach t,$(TESTS),-l $(t)) \
	  -f ert-run-tests-batch-and-exit

compile:
	$(EMACS) --batch -Q -L . \
	  --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(SOURCES)

clean:
	rm -f *.elc test/*.elc
