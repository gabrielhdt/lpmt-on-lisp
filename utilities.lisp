(in-package :utilities)

(proclaim '(inline singlep))

(export '(mkstr symb singlep surplus
          aif awhen aand acond aif2 acond2
          curry
          defdelim ddfn))

(defun mkstr (&rest args)
  (with-output-to-string (s)
    (dolist (a args) (princ a s))))

(defun symb (&rest args)
  (values (intern (apply #'mkstr args))))

(defun singlep (thing)
  (and (consp thing) (not (cdr thing))))

(defun surplus (l1 l2)
  "Return the sublist X of L2 such that L2 is (append Y X) and (= (length L1)
(length Y)."
  (cond
    ((null l1) (values l2 t))
    ((null l2) (values nil nil))
    (t (surplus (cdr l1) (cdr l2)))))

(defun curry (fn &rest args)
  ;; TODO use alexandria version for optimised curry
  (lambda (&rest nargs) (apply fn (append args nargs))))

(defmacro aif (test-form then-form &optional else-form)
  (let ((it (intern (symbol-name 'it))))
    `(let ((,it ,test-form))
       (if ,it ,then-form ,else-form))))

(defmacro awhen (test-form &body body)
  (let ((it (intern (symbol-name 'it))))
    `(let ((,it ,test-form))
       (when ,it ,@body))))

(defmacro aand (&rest props)
  (cond
    ((null props) t)
    ((null (cdr props)) (car props))
    (t `(aif ,(car props) (aand ,@(cdr props))))))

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
