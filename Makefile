
.PHONY: test
test:
	gosh -r7 -A. lazr/uuid-test.scm
	gosh -r7 -A. lazr/generic/test.scm
