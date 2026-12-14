# Commands for working on the repository without Nix. With Nix: `nix flake check`.

EMACS   ?= emacs
# Sinopia: a clone beside this one, or SINOPIA=… its lisp/.
SINOPIA ?= ../sinopia/lisp
# Ocra's palette is a data file of bottega: a clone beside this one, or OCRA=… its lisp/.
OCRA    ?= ../bottega/lisp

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

# The site, in _build/concione: the book, a page a chapter, with Org's own HTML export
# (tools/sito.el), in the colours of Ocra, which bottega writes.
site:
	mkdir -p _build/concione
	$(EMACS) --batch -Q -L $(OCRA) -l bottega-ocra -f bottega-ocra-batch css > _build/concione/ocra.css
	$(EMACS) --batch -Q -l tools/sito.el -f concione-sito-build
	@echo "Open _build/concione/index.html"
