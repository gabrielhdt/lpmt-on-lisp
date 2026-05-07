(in-package :common-lisp-user)

(defpackage :dk-compiler
  (:documentation "Provide a compiler that transform Dedukti files to Lisp
forms.")
  (:nicknames :dkc)
  (:use :cl :esrap :utilities)
  (:export :process))

(defpackage :cli
  (:use :cl)
  (:export :toplevel))
