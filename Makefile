EMACS ?= emacs

.PHONY: test compile clean windows

# Several at a time.  TESTS=REGEXP picks some, JOBS=N sets how many at a time.
test:
	@$(EMACS) -Q --batch -l test/run.el

compile:
	$(EMACS) -Q --batch -L lisp --eval "(setq byte-compile-error-on-warn t)" -f batch-byte-compile lisp/*.el

clean:
	rm -f lisp/*.elc

# Windows build: XIDE bundled with GNU Emacs (zip + installer in dist/).
windows:
	windows/build.sh
