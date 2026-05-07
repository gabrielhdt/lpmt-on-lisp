(defpackage :commands
  (:use :cl :utilities :kernel)
  (:nicknames :cmd)
  (:export
   :scope
   :*signature*
   :defsym :defsym!
   :convertible-p :convertible-p! :not-convertible))

(in-package :commands)

(define-condition not-convertible ()
  (terms)
  (:documentation "Raised when a convertibility test fails."))

(declaim (ftype (function (* &optional list) term) scope))
(defun scope (pt &optional vars)
  "Scope pre-term PT to a term with bound variables of VARS."
  (acond
   ((and (symbolp pt) (position pt vars)) it) ;bound variable
   ((symbolp pt) pt)                    ;symbol of signature
   ((and (listp pt) (and (symbolp (car pt))) (equalp (car pt) :->))
    (destructuring-bind (l id body) pt
      (declare (ignore l))
      (make-abst (scope body (cons id vars)))))
   (t (add-args (scope (car pt) vars)
                (mapcar #'(lambda (e) (scope e vars)) (cdr pt))))))

(defparameter *signature* nil
  "Global signature holding symbol definitions.")

(defmacro defsym (sig sym pt)
  "Define symbol SYM as term PT in signature SIG."
  `(aconsf ,sig ',sym (scope ',pt)))

(defmacro defsym! (sym pt)
  "Like `defsym' but operates on the default signature."
  `(defsym *signature* ,sym ,pt))

(defmacro convertible-p (sig pt1 pt2)
  "Test if pre-terms PT1 and PT2 are convertible in signature SIG."
  (let ((nf1 (gensym))
        (nf2 (gensym)))
    `(let ((,nf1 (snf ,sig (scope ',pt1)))
           (,nf2 (snf ,sig (scope ',pt2))))
       (when (equalp ,nf1 ,nf2)
         (values ,nf1 ,nf2)))))

(defmacro convertible-p! (pt1 pt2)
  `(aif (convertible-p *signature* ,pt1 ,pt2)
        it
        (error "[~a] and [~a] are not convertible." ',pt1 ',pt2)))
