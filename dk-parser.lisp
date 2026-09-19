(in-package :lpmt-on-lisp.dk)

(define-parser* *entries-parser*
  (:start-symbol entries)
  (:terminals
   (nil
    star
    |_|
    qid
    id
    unknown-command
    def
    thm
    injective
    |:=| |.| |,| |;| |:| |(| |)| |{| |}| |[| |]| -> => --> ==))

  (decl
   (id |:| term (lambda (id c te)
                  (declare (ignore c))
                  (cons id te)))
   id)

  (rw-context
   (decl #'list)
   (decl |,| rw-context (lambda (d c ctx)
                          (declare (ignore c))
                          (cons d ctx))))

  (rule
   (|[| ?rw-context |]| term |-->| term (lambda (bl ctx br lhs arrow rhs)
                                          (declare (ignore bl br arrow))
                                          (make-dk-rewrite-rule :context ctx :lhs lhs :rhs rhs))))

  (rules
   (rule |.| (lambda (r dot)
               (declare (ignore dot))
               (list r)))
   (rule rules #'cons))

  (entry
   ((def injective nil) id |:| term |.| (lambda (mod id c ty dot)
                                          (declare (ignore c dot))
                                          (make-dk-declaration :modifiers mod :name id :type ty)))
   ((def thm injective) id |:=| term |.| (lambda (mod id ce te dot)
                                           (declare (ignore ce dot))
                                           (make-dk-definition :modifiers mod :name id :type nil :term te)))
   ((def thm injective) id |:| term |:=| term |.| (lambda (mod id co ty ce te dot)
                                                    (declare (ignore co ce dot))
                                                    (make-dk-definition :modifiers mod :name id :term te :type ty)))
   (rules (lambda (rs) `(lpmt-on-lisp:defrules! () ,@rs)))

   (unknown-command (lambda (uc)
                      (declare (ignore uc))
                      `t)))

  (entries
   (entry #'list)
   (entry entries #'cons))

  (term
   (|(| id |:| sterm |)| -> term (lambda (pl v c domain pr ar range)
                                   (declare (ignore pl c pr ar))
                                   (make-dk-dep-arrow :var v :domain domain :range range)))
   (id |:| sterm -> term (lambda (v c domain ar range)
                           (declare (ignore c ar))
                           (make-dk-dep-arrow :var v :domain domain :range range)))
   (sterm -> term (lambda (domain ar range)
                    (declare (ignore ar))
                    (make-dk-arrow :domain domain :range range)))
   (id |:| sterm => term (lambda (v c domain ar body)
                           (declare (ignore c ar))
                           (make-dk-lambda :var v :domain domain :body body)))
   (id => term (lambda (v ar body)
                 (declare (ignore ar))
                 (make-dk-lambda* :var v :body body)))
   sterm)

  (sterm
   aterm
   (sterm aterm (lambda (st at)
                  (make-dk-appl :head st :operand at))))

  (aterm
   (id (lambda (id)
         (make-dk-name :name id)))
   (|_| (lambda (u)
          (declare (ignore u))
          (make-dk-joker)))
   (qid (lambda (qid)
          (declare (ignore qid))
          (error "Qualified identifiers not handled.")))
   (|(| term |)| (lambda (pl te pr)
                   (declare (ignore pl pr))
                   (make-dk-wrapped :term te)))
   (star (lambda (star)
           (declare (ignore star))
           (make-dk-type)))))

;; Entry point

(defun whitespaces-only-p (str)
  (zerop (length (string-trim '(#\Space #\Tab #\Newline #\Return #\Page) str))))

(defun parse (inp)
  "Translate a sequence of Dedukti commands into a sequence of
LPMT-on-Lisp commands."
  (typecase inp
    (stream
     (yacc:parse-with-lexer (lex (make-lexer inp)) *entries-parser*))
    (string
     (with-input-from-string (s inp)
       (with-lexer (l s)
         (yacc:parse-with-lexer (lex l) *entries-parser*))))
    (pathname
     (with-open-file (s inp)
       (with-lexer (l s)
         (yacc:parse-with-lexer (lex l) *entries-parser*))))))
