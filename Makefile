EMACS ?= emacs

.PHONY: test compile clean windows

test:
	$(EMACS) -Q --batch -L lisp -l test/xide-test.el -f ert-run-tests-batch-and-exit

compile:
	$(EMACS) -Q --batch -L lisp --eval "(setq byte-compile-error-on-warn t)" -f batch-byte-compile lisp/*.el

clean:
	rm -f lisp/*.elc

# Windows build: XIDE bundled with GNU Emacs (zip + installer in dist/).
windows:
	windows/build.sh
