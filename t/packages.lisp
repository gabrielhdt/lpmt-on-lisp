(in-package :common-lisp-user)

(defpackage :kernel/tests
  (:use
   #:cl #:utilities
   #:terms #:signature #:matching #:evaluation #:typing #:scope #:commands)
  (:import-from #:parachute #:is #:true #:finish))

(defpackage :commands/tests
  (:use #:cl #:utilities #:signature #:evaluation #:commands #:parachute)
  (:import-from #:parachute #:is #:true #:finish))

(defpackage :miscellaneous/tests
  (:use #:cl #:utilities
        #:terms #:signature #:matching #:evaluation #:typing
        #:scope #:commands)
  (:import-from #:parachute #:is #:true #:finish))
