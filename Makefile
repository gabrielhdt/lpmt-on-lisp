SBCL = sbcl

.PHONY: dk2lisp
bin/dk2lisp:
	${SBCL} --non-interactive --load build.lisp

.PHONY: tests
tests:
	${SBCL} --non-interactive --eval '(asdf:test-system "lpmt-on-lisp")'
