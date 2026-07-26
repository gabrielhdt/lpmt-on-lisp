(in-package :lpmt-on-lisp.dk)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun optional-symbol-p (sym)
    (and
     (symbolp sym)
     (plusp (length (symbol-name sym)))
     (char= (char (symbol-name sym) 0) #\?)))

  (defun strip-optional-marker (sym)
    (intern (subseq (symbol-name sym) 1) (symbol-package sym)))

  (defun generate-rhs (action symbols opt-idxs mask)
    "Generate the RHS associated to the combination of optional
    indexes MASK."
    ;; For each symbol S at index I of SYMBOLS,
    ;; if it's not an optional variable (i.e. its position in SYMBOLS
    ;; isn't in OPT-IDXS)
    ;; or it's an optional variable but it is preserved by MASK,
    ;; then it is NOT replaced by NIL
    ;; This procedures builds the vector SYMS-AND-NILS from which we
    ;; extract two pieces of data:
    ;; - the LHS which is made of SYMS-WITH-NILS without NILS
    ;; - the associated parameters of the action for that rule,
    ;;   namely one variable per symbol in the latter vector
    ;; - the parameters to call ACTION with
    (let* ((syms-and-nils
             (loop for s in symbols
                   for i from 0
                   collect (let ((pos (position i opt-idxs)))
                             (and (or (null pos) (logbitp pos mask))
                                  (if (optional-symbol-p s)
                                      (strip-optional-marker s)
                                      s)))))
           (params (mapcar (lambda (s) (and s (gensym "V"))) syms-and-nils)))
      (append (remove nil syms-and-nils)
              (list `(lambda ,(remove nil params)
                       (funcall ,@action ,@params))))))

  (defun expand-rhs (rhs)
    "Right-hand sides come in three flavors. They may be
1. a symbol,
2. a list symbols or
3. a list of symbols ended with a function.

The expansion is the function #'list on the two first cases and if
there's no symbol that starts with a question mark."
    (if (symbolp rhs)
        (list rhs)
        (let* ((action (last rhs))
               (symbols (butlast rhs))
               (opt-idxs (loop for s in symbols
                               for i from 0
                               when (optional-symbol-p s)
                                 collect i)))
          (if (null opt-idxs)
              ;; If there's no optional index, just transmit the RHS
              (list rhs)
              ;; We'll generate 2^(length symbols) rules, because we must
              ;; enumerate all the combinations of optional symbols. To
              ;; enumerate, we simply enumerate integers and consider
              ;; integers as bit vectors.
              (loop for mask from 0 below (ash 1 (length opt-idxs))
                    collect (generate-rhs action symbols opt-idxs mask)))))))

;; Tests on identity cases
(assert (eq 'foo (car (expand-rhs 'foo))))
(assert (equalp '((foo bar)) (expand-rhs '(foo bar))))
(assert (equalp '((foo bar #'list)) (expand-rhs '(foo bar #'list))))

(defmacro define-parser* (name &body clauses)
  "Syntactic extension of YACC:DEFINE-PARSER.
In right-hand-sides of the form (symbol ... action), symbols prefixed
by a question mark, such as ?foo are considered as options.

For instance, the grammar
((foo ...)
 (bar ...)
 (s (foo ?bar #'list)))

is equivalent to

((foo ...)
 (bar ...)
 (s (foo bar #'list)
    (foo (lambda (foo) (list foo nil))))

and equivalent to the following ABNF

foo = ...
bar = ...
s = foo [bar]"
  `(yacc:define-parser ,name
     ,@(mapcar (lambda (clause)
                 (if (keywordp (car clause))
                     ;; If the clause is an option, it's not changed
                     ;; (options are marked by a keyword)
                     clause
                     (list* (car clause)
                            (loop for rhs in (cdr clause)
                                  append (expand-rhs rhs)))))
               clauses)))
