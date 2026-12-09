(in-package :common-lisp-user)

(defpackage :scope/test
  (:use
   #:cl
   #:lpmt-on-lisp
   #:lpmt-on-lisp.utilities
   #:lpmt-on-lisp.terms)
  (:import-from #:parachute #:is #:isnt #:true #:finish #:fail))

(defpackage :kernel/test
  (:use
   #:cl
   #:lpmt-on-lisp.utilities
   #:lpmt-on-lisp.terms
   #:lpmt-on-lisp.evaluation
   #:lpmt-on-lisp.typing
   #:lpmt-on-lisp)
  (:local-nicknames
   (:sig #:lpmt-on-lisp.signature))
  (:import-from #:parachute #:is #:isnt #:true #:finish #:fail))

(defpackage :commands/test
  (:use
   #:cl
   #:lpmt-on-lisp.utilities
   #:lpmt-on-lisp.signature
   #:lpmt-on-lisp.evaluation
   #:lpmt-on-lisp)
  (:import-from #:parachute #:is #:isnt #:true #:finish  #:fail))

(defpackage :miscellaneous/test
  (:use
   #:cl
   #:lpmt-on-lisp.utilities
   #:lpmt-on-lisp.terms
   #:lpmt-on-lisp.signature
   #:lpmt-on-lisp.evaluation
   #:lpmt-on-lisp.typing
   #:lpmt-on-lisp)
  (:import-from #:parachute #:is #:isnt #:true #:finish #:fail))

(defpackage :ok-ko/test
  (:use #:cl #:lpmt-on-lisp.utilities)
  (:local-nicknames (:lol :lpmt-on-lisp)
                    (:sig :lpmt-on-lisp.signature))
  (:import-from #:parachute #:finish #:fail))

(defpackage :lpmt-on-lisp/dedukti
  (:use #:cl #:lpmt-on-lisp.utilities)
  (:local-nicknames (:lol :lpmt-on-lisp)
                    (:dk-ast :lpmt-on-lisp.dk-syntax)
                    (:dk :lpmt-on-lisp.dk))
  (:import-from #:parachute #:define-test #:is #:isnt #:true #:finish #:fail #:of-type))
