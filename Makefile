EMACS ?= emacs

.PHONY: test compile clean

test:
	$(EMACS) -Q --batch -L lisp -l test/xide-test.el -f ert-run-tests-batch-and-exit

compile:
	$(EMACS) -Q --batch -L lisp --eval "(setq byte-compile-error-on-warn t)" -f batch-byte-compile lisp/*.el

clean:
	rm -f lisp/*.elc
