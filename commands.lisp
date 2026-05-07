(defpackage :commands
  (:use :cl :kernel)
  (:export
   :scope
   :are-convertible :not-convertible))

(in-package :commands)

(define-condition not-convertible ()
  (terms)
  (:documentation "Raised when a convertibility test fails."))

(declaim (ftype (function (* &optional list) term) scope))
(defun scope (pt &optional vars)
  (cond
    ((symbolp pt) (position pt vars))
    ((and (listp pt) (and (symbolp (car pt))) (equalp (car pt) :->))
     (destructuring-bind (l id body) pt
       (declare (ignore l))
       (make-abst (scope body (cons id vars)))))
    (t (add-args (scope (car pt) vars)
                 (mapcar #'(lambda (e) (scope e vars)) (cdr pt))))))

(defmacro are-convertible (pt1 pt2)
  (let ((nf1 (gensym))
        (nf2 (gensym)))
    `(let ((,nf1 (snf (scope ,pt1)))
           (,nf2 (snf (scope ,pt2))))
       (when (equalp ,nf1 ,nf2)
         (format nil "~a and ~a are convertible." ,nf1 ,nf2)
         (values ,nf1 ,nf2)))))
