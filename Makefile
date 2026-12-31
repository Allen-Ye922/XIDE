EMACS ?= emacs

.PHONY: test compile clean windows

# Several at a time.  TESTS=REGEXP picks some, JOBS=N sets how many at a time.
test:
	@$(EMACS) -Q --batch -l test/run.el

# Each file in an Emacs of its own, as Emacs does when it compiles them to
# native code: what one lacks is not made good by another that was loaded
# before it.  Several at a time, of the present sources.
compile:
	@ls lisp/*.el | xargs -P 8 -n 1 $(EMACS) -Q --batch -L lisp \
	  --eval "(setq byte-compile-error-on-warn t load-prefer-newer t)" -f batch-byte-compile

clean:
	rm -f lisp/*.elc

# Windows build: XIDE bundled with GNU Emacs (zip + installer in dist/).
windows:
	windows/build.sh
