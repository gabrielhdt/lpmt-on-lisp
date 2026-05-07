(in-package :common-lisp-user)

(defpackage :utilities
  (:documentation "General purpose utilities.")
  (:use :cl)
  (:export :symb :mkstr :it :aif :awhen :acond :aif2 :acond2 :defdelim))

(defpackage :kernel
  (:documentation "Kernel of the lpmt-on-lisp program. It handles terms,
signatures, reduction and typechecking.")
  (:use :cl :utilities))

(defpackage :scope
  (:documentation "The module scope define a simple grammar to create easily
terms of the kernel. The functions defined here transform lisp expressions (or
`pre-terms') into other lisp expressions that when evaluated, create a kernel
term.")
  (:use :cl :utilities :kernel)
  (:export :scope))

(defpackage :commands
  (:documentation "This package define high-level commands which can be used as
a DSL to create signatures in the LPMT. Each declaration command has an
imperative counterpart (suffixed by a bang `!') that replaces the given
signature.")
  (:use :cl :utilities :kernel :scope)
  (:nicknames :cmd)
  (:export :*signature*
   :defaxiom :defaxiom!
   :defsym :defsym!
   :defrule :defrule!))
