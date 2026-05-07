CL = sbcl

.PHONY: bin/dk2lisp
bin/dk2lisp:
	${CL} --non-interactive --load build.lisp

.PHONY: tests
tests:
	${CL} --non-interactive --eval '(asdf:test-system "lpmt-on-lisp")'
