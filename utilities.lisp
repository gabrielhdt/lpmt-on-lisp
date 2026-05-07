(defpackage :utilities
  (:use :cl)
  (:export :it :aif :awhen :acond :aif2 :acond2 :aconsf))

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

(defmacro aif2 (test &optional then else)
  (let ((win (gensym)))
    `(multiple-value-bind (it ,win) ,test
       (declare (ignorable it))
       (if (or it ,win) ,then ,else))))

(defmacro acond2 (&rest clauses)
  (if (null clauses)
      nil
      (let ((cl1 (car clauses))
            (val (gensym))
            (win (gensym)))
        `(multiple-value-bind (,val ,win) ,(car cl1)
           (if (or ,val ,win)
               (let ((it ,val)) (declare (ignorable it)) ,@(cdr cl1))
               (acond2 ,@(cdr clauses)))))))

(define-modify-macro aconsf (k v)
  (lambda (place k v) (acons k v place)))
