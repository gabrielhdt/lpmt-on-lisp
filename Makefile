SBCL = sbcl
.PHONY: dk2lisp
dk2lisp:
	${SBCL} --non-interactive --load build.lisp
