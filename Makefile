SBCL = sbcl
.PHONY: lolcheck
lolcheck:
	${SBCL} --non-interactive --load build.lisp
