(in-package :dk-parser)

(defun subst-vars (vars pat)
  "For each variable X in VARS, replace X by ?X into PAT."
  ;; Variables may be a cons of an id and a type
  (if (null vars) pat
      (subst-vars (cdr vars) (subst (symb #\? (car vars)) (car vars) pat))))

(cl-lex:define-string-lexer lexer
  ;; FIXME: doesn't handle nested comments
  "\\(;([^;]|;[^\\)])*;\\)"             ;ignore comments
  ("==" (return (values '|==| $@)))
  ("-->" (return (values '--> $@)))
  ("->" (return (values '-> $@)))
  ("=>" (return (values '=> $@)))
  (":=" (return (values '|:=| $@)))
  ("\\[" (return (values '|[| $@)))
  ("\\]" (return (values '|]| $@)))
  ("\\{" (return (values '|{| $@)))
  ("\\}" (return (values '|}| $@)))
  ("\\(" (return (values '|(| $@)))
  ("\\)" (return (values '|)| $@)))
  ("\\." (return (values '|.| $@)))
  ("," (return (values '|,| $@)))
  (":" (return (values '|:| $@)))
  ("_" (return (values '_ $@)))
  ("Type" (return (values 'star :*)))
  ("def" (return (values '|def| $@)))
  ("[a-zA-Z0-9_]+\\.[a-zA-Z0-9_!?][a-zA-Z0-9_'!?]*" (return (values 'qid $@)))
  ("[a-zA-Z0-9_!?][a-zA-Z0-9_'!?]*" (return (values 'id (symb $@)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun k-2 (a b &rest args)
    "Returns the second arguments."
    (declare (ignore a args))
    b)
  (defun term-parse-product (p1 id c dom p2 ar ran)
    (declare (ignore p1 c p2 ar))
    `(:-> ((,id ,dom)) ,ran))
  (defun gen-product (id c dom ar ran)
    (declare (ignore c ar))
    `(:-> ((,id ,dom)) ,ran))
  (defun term-parse-arrow (dom ar ran)
    (declare (ignore ar))
    `(:-> ((:_ ,dom)) ,ran))
  (defun term-parse-abst (p1 id c dom p2 ar body)
    (declare (ignore p1 c p2 ar))
    `(:=> ((,id ,dom)) ,body))
  (defun gen-rule (b1 ctx b2 lhs ar rhs)
    (declare (ignore b1 b2 ar))
    (list (subst-vars ctx lhs) (subst-vars ctx rhs)))
  (defun gen-rule-empty (b1 b2 lhs ar rhs)
    (gen-rule b1 '() b2 lhs ar rhs)))

;; Parse terms

(yacc:define-parser *term-parser*
  (:start-symbol term)
  (:terminals (star qid id |(| |)| |:| -> =>))

  (term
   (|(| id |:| sterm |)| -> term #'term-parse-product)
   (id |:| sterm -> term #'gen-product)
   (sterm -> term #'term-parse-arrow)
   (|(| id |:| sterm |)| => term #'term-parse-abst)
   sterm)
  
  (sterm
   aterm
   (sterm aterm))

  (aterm
   id
   (qid (lambda (qid)
          (declare (ignore qid))
          (error "Qualified identifiers not handled.")))
   (|(| term |)| #'k-2)
   star))

(defun dk-term-parse (inp)
  (cond
    ((stringp inp)
     (yacc:parse-with-lexer (lexer inp) *term-parser*))
    ((streamp inp)
     (yacc:parse-with-lexer
      (lexer (alexandria:read-stream-content-into-string inp))
      *term-parser*))))

(yacc:define-parser *entry-parser*
  (:start-symbol entry)
  (:terminals
   (star qid id |def|
         |:=| |.| |,| |;| |:| |(| |)| |{| |}| |[| |]|
         -> => --> |==|))

  (decl
   (id |:| term (lambda (id c te) (declare (ignore c)) (cons id te)))
   id)

  (context
   (decl #'list)
   (decl |,| context (lambda (d c ctx) (declare (ignore c)) (cons d ctx))))

  (rule
   (|[| context |]| term |-->| term #'gen-rule)
   (|[| |]| term |-->| term #'gen-rule-empty))

  (rules
   (rule #'list)
   (rule rules #'cons))

  (entry
   (|def| id |:| term (lambda (def id c ty)
                        (declare (ignore def c))
                        `(lpmt-on-lisp:defaxiom! ,id ,ty)))
   (id |:| term (lambda (id c ty)
                  (declare (ignore c))
                  `(lpmt-on-lisp:defaxiom! ,id ,ty)))
   (|def| id |:=| term (lambda (d id ce te)
                         (declare (ignore d ce))
                         `(lpmt-on-lisp:defsym! ,id ,te)))
   (|def| id |:| term |:=| term (lambda (d id co ty ce te)
                                  (declare (ignore d co ce))
                                  `(lpmt-on-lisp:defsym! ,id ,te ,ty)))
   (rules (lambda (rs) `(lpmt-on-lisp:defrules! () ,@rs))))

  (term
   (|(| id |:| sterm |)| -> term #'term-parse-product)
   (id |:| sterm -> term #'gen-product)
   (sterm -> term #'term-parse-arrow)
   (|(| id |:| sterm |)| => term #'term-parse-abst)
   sterm)

  (sterm
   aterm
   (sterm aterm))

  (aterm
   id
   (qid (lambda (qid)
          (declare (ignore qid))
          (error "Qualified identifiers not handled.")))
   (|(| term |)| #'k-2)
   star))

;; Entry point

(defun parse-entry (ent)
  (yacc:parse-with-lexer (lexer ent) *entry-parser*))

(declaim (ftype (function (&optional stream) *) dk-parse))
(defun dk-parse (&optional (in *standard-input*))
  (let ((text nil))
    (do ((line (read-line in) (read-line in nil nil)))
        ((null line))
      (push line text))
    ;; Concatenate stdin joining with newlines
    (setf text (format nil "~{~a~%~^~}" (nreverse text)))
    (let ((entries (split-sequence:split-sequence #\. text)))
      ;; Entries are split (the dot disappears)
      (mapcar #'parse-entry entries))))
