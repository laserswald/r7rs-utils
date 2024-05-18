R7RS_LIB_DIR ?= $(HOME)/.local/lib/scm
SCHEMEFILES = $(shell find . -iname "*.scm" -o -iname "*.sld")

.PHONY: test
test:
	gosh -r7 -A. run-tests.scm

.PHONY: repl
repl:
	gosh -r7 -A.

.PHONY: install
install: $(R7RS_LIB_DIR)
	find . \( -iname "*.scm" -o -iname "*.sld" \) -print0 \
	| xargs -0 -t -I% install -Dm0644 % $(R7RS_LIB_DIR)/%

$(R7RS_LIB_DIR):
	mkdir -p $@
