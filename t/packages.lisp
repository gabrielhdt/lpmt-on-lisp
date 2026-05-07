(in-package :common-lisp-user)

(defpackage :terms/tests
  (:use
   #:cl #:parachute #:utilities
   #:terms #:signature #:evaluation #:typing #:scope #:commands))

(defpackage :matching/tests
  (:use #:cl #:utilities #:terms #:matching #:parachute))

(defpackage :signature/tests
  (:use #:cl #:parachute #:utilities #:signature))

(defpackage :commands/tests
  (:use #:cl #:utilities #:signature #:evaluation #:commands #:parachute))

