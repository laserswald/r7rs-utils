R7RS_LIB_DIR ?= $(HOME)/.local/lib/scm
SCHEMEFILES = $(shell find . -iname "*.scm" -o -iname "*.sld")

.PHONY: install
install: $(R7RS_LIB_DIR)
	find . \( -iname "*.scm" -o -iname "*.sld" \) -print0 \
	| xargs -0 -t -I% install -Dm0644 % $(R7RS_LIB_DIR)/%

$(R7RS_LIB_DIR):
	mkdir -p $@

.PHONY: test
test:
	gosh -r7 -A. lazr/uuid-test.scm
	gosh -r7 -A. lazr/generic/test.scm
