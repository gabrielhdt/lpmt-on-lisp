(in-package :common-lisp-user)

(defpackage :scope/test
  (:use
   #:cl
   #:lpmt-on-lisp.utilities
   #:lpmt-on-lisp.terms
   #:lpmt-on-lisp.scope)
  (:import-from #:parachute #:is #:isnt #:true #:finish #:fail))

(defpackage :kernel/test
  (:use
   #:cl
   #:lpmt-on-lisp.utilities
   #:lpmt-on-lisp.terms
   #:lpmt-on-lisp.evaluation
   #:lpmt-on-lisp.typing
   #:lpmt-on-lisp.commands)
  (:local-nicknames
   (:sig #:lpmt-on-lisp.signature))
  (:import-from #:parachute #:is #:isnt #:true #:finish #:fail))

(defpackage :commands/test
  (:use
   #:cl
   #:lpmt-on-lisp.utilities
   #:lpmt-on-lisp.signature
   #:lpmt-on-lisp.evaluation
   #:lpmt-on-lisp.commands)
  (:import-from #:parachute #:is #:isnt #:true #:finish  #:fail))

(defpackage :miscellaneous/test
  (:use
   #:cl
   #:lpmt-on-lisp.utilities
   #:lpmt-on-lisp.terms
   #:lpmt-on-lisp.signature
   #:lpmt-on-lisp.evaluation
   #:lpmt-on-lisp.typing
   #:lpmt-on-lisp.scope
   #:lpmt-on-lisp.commands)
  (:import-from #:parachute #:is #:isnt #:true #:finish #:fail))

(defpackage :ok-ko/test
  (:use #:cl #:lpmt-on-lisp.utilities)
  (:local-nicknames (:cmd :lpmt-on-lisp.commands)
                    (:sig :lpmt-on-lisp.signature))
  (:import-from #:parachute #:finish #:fail))
