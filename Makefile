SBCL = sbcl
.PHONY: dk2lisp
bin/dk2lisp:
	${SBCL} --non-interactive --load build.lisp
