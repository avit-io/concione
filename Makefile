# Commands for working on the repository without Nix. With Nix: `nix flake check`.

EMACS   ?= emacs
# Sinopia: a clone beside this one, or SINOPIA=… its lisp/.
SINOPIA ?= ../sinopia/lisp
# Ocra (avit-io/ocra): a clone beside this one, or OCRA=… its lisp/.
OCRA    ?= ../ocra/lisp

.PHONY: test compile libro site

test:
	$(EMACS) --batch -Q -L $(SINOPIA) -L lisp -l test/concione-test.el -l test/ob-concione-test.el -f ert-run-tests-batch-and-exit

# No warning is let through.
compile:
	$(EMACS) --batch -Q -L $(SINOPIA) -L lisp --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile lisp/*.el
	rm -f lisp/*.elc

# The book (libro/*.org): every example evaluated again, and what Emacs answers written under
# it. The test concione-libro-is-current checks it stays so.
libro:
	$(EMACS) --batch -Q -L $(SINOPIA) -L lisp -l tools/libro.el -f concione-libro-update

# The site, in _build/concione: the book, a page a chapter, as Ocra writes a folder of Org.
site:
	$(EMACS) --batch -Q -L $(OCRA) -l ocra-libro -f ocra-libro-batch libro _build/concione
	@echo "Open _build/concione/index.html"
