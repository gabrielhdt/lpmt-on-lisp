(defpackage :utilities
  (:use :cl)
  (:export :aif :awhen :acond :aconsf))

(in-package :utilities)

(defmacro aif (test-form then-form else-form)
  (let ((it (intern (symbol-name 'it))))
    `(let ((,it ,test-form))
       (if ,it ,then-form ,else-form))))

(defmacro awhen (test-form &body body)
  (let ((it (intern (symbol-name 'it))))
    `(let ((,it ,test-form))
       (when ,it ,@body))))

(defmacro acond (&rest clauses)
  (if (null clauses)
      nil
      (let ((cl1 (car clauses))
            (sym (gensym))
            (it (intern (symbol-name 'it))))
        `(let ((,sym ,(car cl1)))
           (if ,sym
               (locally
                 #+sbcl(declare (sb-ext:muffle-conditions cl:style-warning))
                 (let ((,it ,sym)) ,@(cdr cl1)))
               (acond ,@(cdr clauses)))))))

(define-modify-macro aconsf (k v)
  (lambda (place k v) (acons k v place)))
