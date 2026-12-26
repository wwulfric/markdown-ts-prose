EMACS ?= emacs
BATCH = $(EMACS) -Q --batch
VERSION := $(shell sed -n 's/^;; Version: //p' markdown-ts-prose.el)
PACKAGE := markdown-ts-prose-$(VERSION)
SOURCES := markdown-ts-prose.el markdown-ts-prose-table.el

.PHONY: test package

test:
	$(BATCH) -L . -l treesit \
	  --eval "(unless (and (treesit-ready-p 'markdown t) (treesit-ready-p 'markdown-inline t)) (error \"Install both Markdown grammars before testing\"))" \
	  -l test/markdown-ts-prose-tests.el -f ert-run-tests-batch-and-exit

package: dist/$(PACKAGE).tar

dist/$(PACKAGE).tar: $(SOURCES) README.md Makefile
	@set -eu; \
	stage=$$(mktemp -d); trap 'rm -rf "$$stage"' EXIT; \
	mkdir -p dist "$$stage/$(PACKAGE)"; \
	cp $(SOURCES) README.md "$$stage/$(PACKAGE)/"; \
	$(BATCH) -l package markdown-ts-prose.el \
	  --eval "(package-generate-description-file (package-buffer-info) \"$$stage/$(PACKAGE)/markdown-ts-prose-pkg.el\")"; \
	tar -cf "$@" -C "$$stage" "$(PACKAGE)"
