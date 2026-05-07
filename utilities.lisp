(defmacro aif (test-form then-form else-form)
  (let ((it (intern (symbol-name 'it))))
    `(let ((,it ,test-form))
       (if ,it ,then-form ,else-form))))

(defmacro awhen (test-form &body body)
  (let ((it (intern (symbol-name 'it))))
    `(let ((,it ,test-form))
       (when ,it ,@body))))
