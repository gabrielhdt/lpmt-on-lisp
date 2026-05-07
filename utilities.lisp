(defpackage :utilities
  (:use :cl)
  (:export :it :aif :awhen :acond :aconsf))

(in-package :utilities)

(defmacro aif (test-form then-form &optional else-form)
  `(let ((it ,test-form))
     (if it ,then-form ,else-form)))

(defmacro awhen (test-form &body body)
  `(let ((it ,test-form))
     (when it ,@body)))

(defmacro acond (&rest clauses)
  (if (null clauses)
      nil
      (let ((cl1 (car clauses))
            (sym (gensym))
            (it (intern (symbol-name 'it))))
        `(let ((,sym ,(car cl1)))
           (if ,sym
               (let ((,it ,sym)) (declare (ignorable ,it)) ,@(cdr cl1))
               (acond ,@(cdr clauses)))))))

(define-modify-macro aconsf (k v)
  (lambda (place k v) (acons k v place)))
