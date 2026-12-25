# familiar — standalone checks, no Doom needed.
#   make test     ERT
#   make compile  byte-compile, warnings are errors (the .elc are removed:
#                 this directory is on a live load-path, stale ones would win)
#   make melpa    what MELPA's review asks: package-lint, checkdoc, compile
#   make info     the manual (doc/familiar.org → .texi → .info)
# Dependencies (gptel; mcp-server-lib for familiar-mcp) come from -L dirs in
# LOAD_PATH, FAMILIAR_LOAD_PATH, or a Doom build (test/familiar-test-helper.el).

EMACS ?= emacs
LOAD_PATH ?=
EL := $(wildcard *.el)

.PHONY: test compile melpa info clean

test:
	EMACS="$(EMACS)" test/parallel.sh $(LOAD_PATH) -l test/familiar-test-helper.el \
	  -l test/familiar-test.el -l test/familiar-ask-test.el \
	  -l test/familiar-agent-test.el -l test/familiar-ask-agent-test.el \
	  -l test/familiar-agent-tools-test.el -l test/familiar-menu-test.el \
	  -l test/familiar-magit-test.el -l test/familiar-agent-acp-test.el \
	  -l test/familiar-babel-test.el -l test/familiar-mcp-rpc-test.el \
	  -l test/familiar-mcp-org-test.el \
	  -l test/familiar-trace-test.el -l test/familiar-mention-test.el \
	  -l test/familiar-document-test.el

compile:
	$(EMACS) -Q --batch $(LOAD_PATH) -l test/familiar-test-helper.el \
	  --eval "(setq byte-compile-error-on-warn t)" -f batch-byte-compile $(EL); \
	  status=$$?; rm -f *.elc; exit $$status

melpa:
	EMACS=$(EMACS) test/melpa-check.sh

clean:
	rm -f *.elc

# The manual: doc/familiar.org → doc/familiar.texi → doc/familiar.info.
# Both are kept in the repository, so installing needs neither Org nor makeinfo.
info: doc/familiar.info

doc/familiar.texi: doc/familiar.org
	$(EMACS) -Q --batch $< --eval "(require 'ox-texinfo)" \
	  -f org-texinfo-export-to-texinfo

doc/familiar.info: doc/familiar.texi
	makeinfo --no-split -o $@ $<
