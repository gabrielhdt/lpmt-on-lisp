(in-package :utilities)

(proclaim '(inline singlep))

(defun mkstr (&rest args)
  (with-output-to-string (s)
    (dolist (a args) (princ a s))))

(defun symb (&rest args)
  (values (intern (apply #'mkstr args))))

(defun singlep (thing)
  (and (consp thing) (not (cdr thing))))

(defmacro aif (test-form then-form &optional else-form)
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
               (let ((,it ,sym)) (declare (ignorable ,it)) ,@(cdr cl1))
               (acond ,@(cdr clauses)))))))

(defmacro aif2 (test &optional then else)
  (let ((win (gensym))
        (it (intern (symbol-name 'it))))
    `(multiple-value-bind (,it ,win) ,test
       (if (or ,it ,win) ,then ,else))))

(defmacro acond2 (&rest clauses)
  (if (null clauses)
      nil
      (let ((cl1 (car clauses))
            (val (gensym))
            (win (gensym))
            (it (intern (symbol-name 'it))))
        `(multiple-value-bind (,val ,win) ,(car cl1)
           (if (or ,val ,win)
               (let ((,it ,val)) (declare (ignorable ,it)) ,@(cdr cl1))
               (acond2 ,@(cdr clauses)))))))

(defmacro defdelim (left right parms &body body)
  `(ddfn ,left ,right (lambda ,parms ,@body)))

(let ((rpar (get-macro-character #\))))
  (defun ddfn (left right fn)
    (set-macro-character right rpar)
    (set-dispatch-macro-character
     #\# left
     (lambda (stream ch1 ch2)
       (declare (ignore ch1 ch2))
       (apply fn
              (read-delimited-list right stream t))))))
