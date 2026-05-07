(in-package :common-lisp-user)

(defpackage :scope/test
  (:use #:cl #:utilities #:terms #:scope)
  (:import-from #:parachute #:is #:isnt #:true #:finish #:fail))

(defpackage :kernel/test
  (:use
   #:cl #:utilities
   #:terms #:signature #:evaluation #:typing #:scope #:commands)
  (:import-from #:parachute #:is #:isnt #:true #:finish #:fail))

(defpackage :commands/test
  (:use #:cl #:utilities #:signature #:evaluation #:commands #:parachute)
  (:import-from #:parachute #:is #:isnt #:true #:finish  #:fail))

(defpackage :miscellaneous/test
  (:use #:cl #:utilities
        #:terms #:signature #:evaluation #:typing
        #:scope #:commands)
  (:import-from #:parachute #:is #:isnt #:true #:finish #:fail))

(defpackage :ok-ko/test
  (:use #:cl #:utilities)
  (:import-from #:parachute #:finish #:fail))
