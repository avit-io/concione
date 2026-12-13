# Commands for working on the repository without Nix. With Nix: `nix flake check`.

EMACS   ?= emacs
# Sinopia: a clone beside this one, or SINOPIA=… its lisp/.
SINOPIA ?= ../sinopia/lisp

.PHONY: test compile

test:
	$(EMACS) --batch -Q -L $(SINOPIA) -L lisp -l test/concione-test.el -l test/ob-concione-test.el -f ert-run-tests-batch-and-exit

# No warning is let through.
compile:
	$(EMACS) --batch -Q -L $(SINOPIA) -L lisp --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile lisp/*.el
	rm -f lisp/*.elc
