EMACS ?= emacs

.PHONY: test check

test:
	$(EMACS) -Q --batch -L . -l test/amread-mode-test.el -f ert-run-tests-batch-and-exit

check:
	@set -eu; \
	build=$$(mktemp -d .amread-check.XXXXXXXX); \
	trap 'rm -f "$$build"/amread-mode.el "$$build"/amread-mode.elc "$$build"/amread-mode-test.el "$$build"/amread-mode-test.elc; rmdir "$$build"' 0; \
	cp amread-mode.el test/amread-mode-test.el "$$build"/; \
	(cd "$$build"; \
	 $(EMACS) -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' \
	   -f batch-byte-compile amread-mode.el amread-mode-test.el; \
	 $(EMACS) -Q --batch -L . -l amread-mode-test.elc -f ert-run-tests-batch-and-exit)
