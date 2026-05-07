(in-package :common-lisp-user)

(defpackage :kernel/tests
  (:use
   #:cl #:parachute #:utilities
   #:terms #:signature #:matching #:evaluation #:typing #:scope #:commands))

(defpackage :commands/tests
  (:use #:cl #:utilities #:signature #:evaluation #:commands #:parachute))

(defpackage :miscellaneous/tests
  (:use #:cl #:parachute #:utilities
        #:terms #:signature #:matching #:evaluation #:typing
        #:scope #:commands))
