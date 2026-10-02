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
    number
    injective
    |#require| |#infer|
    |#check| |#checknot|
    |#assert| |#assertnot|
    |#print| |#eval|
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
                                          (dk-ast:make-rewrite-rule :context ctx
                                                                    :lhs lhs
                                                                    :rhs rhs))))

  (rules
   (rule |.| (lambda (r dot)
               (declare (ignore dot))
               (list r)))
   (rule rules #'cons))

  (entry
   ((def injective nil) id |:| term |.| (lambda (mod id c ty dot)
                                          (declare (ignore c dot))
                                          (dk-ast:make-declaration
                                           :modifiers (and mod (list mod))
                                           :name id
                                           :type ty)))
   ((def thm injective) id |:=| term |.| (lambda (mod id ce te dot)
                                           (declare (ignore ce dot))
                                           (dk-ast:make-definition
                                            :modifiers (and mod (list mod))
                                            :name id
                                            :term te)))
   ((def thm injective) id |:| term |:=| term |.| (lambda (mod id co ty ce te dot)
                                                    (declare (ignore co ce dot))
                                                    (dk-ast:make-definition
                                                     :modifiers (and mod (list mod))
                                                     :name id
                                                     :term te :type ty)))
   (rules #'identity)
   ;; Hash commands
   (|#require| id |.| (lambda (kw mod dot)
                        (declare (ignore kw dot))
                        (dk-ast:make-require mod)))
   (|#infer| term |.| (lambda (kw te dot)
                        (declare (ignore kw dot))
                        (dk-ast:make-infer te)))
   (|#eval| term |.| (lambda (kw te dot)
                       (declare (ignore kw dot))
                       (dk-ast:make-eval :term te)))
   (|#eval| |[| number |]| term |.| (lambda (kw lb num rb te dot)
                                      (declare (ignore kw lb rb dot))
                                      (dk-ast:make-eval :steps num
                                                        :term te)))
   (|#eval| |[| id |]| term |.| (lambda (kw lb strat rb te dot)
                                  (declare (ignore kw lb rb dot))
                                  (dk-ast:make-eval :strat strat
                                                    :term te)))
   (|#eval| |[| number |,| id |]| term |.| (lambda (kw lb num comma strat rb te dot)
                                             (declare (ignore kw lb comma rb dot))
                                             (dk-ast:make-eval :steps num
                                                               :strat strat
                                                               :term te)))
   (|#print| term |.| (lambda (kw te dot)
                        (declare (ignore kw dot))
                        (dk-ast:make-print te)))
   ((|#assert| |#check|) sterm |:| term |.| (lambda (kw te col ty dot)
                                              (declare (ignore kw col dot))
                                              (dk-ast:make-check-type :term te :type ty)))
   ((|#assertnot| |#checknot|) sterm |:| term |.| (lambda (kw te col ty dot)
                                                    (declare (ignore kw col dot))
                                                    (dk-ast:make-check-type :negative t
                                                                            :term te
                                                                            :type ty)))
   ((|#assert| |#check|) sterm == term |.| (lambda (kw lhs eq rhs dot)
                                             (declare (ignore kw eq dot))
                                             (dk-ast:make-check-eq :left lhs :right rhs)))
   ((|#assertnot| |#checknot|) sterm == term |.| (lambda (kw lhs eq rhs dot)
                                                   (declare (ignore kw eq dot))
                                                   (dk-ast:make-check-eq :negative t
                                                                         :left lhs
                                                                         :right rhs))))
  (entries
   (entry #'list)
   (entry entries #'cons))

  (term
   (|(| id |:| sterm |)| -> term (lambda (pl v c domain pr ar range)
                                   (declare (ignore pl c pr ar))
                                   (dk-ast:make-arrow :var v :domain domain :range range)))
   (id |:| sterm -> term (lambda (v c domain ar range)
                           (declare (ignore c ar))
                           (dk-ast:make-arrow :var v :domain domain :range range)))
   (sterm -> term (lambda (domain ar range)
                    (declare (ignore ar))
                    (dk-ast:make-arrow :domain domain :range range)))
   (id |:| sterm => term (lambda (v c domain ar body)
                           (declare (ignore c ar))
                           (dk-ast:make-lambda :var v :domain domain :body body)))
   (id => term (lambda (v ar body)
                 (declare (ignore ar))
                 (dk-ast:make-lambda :var v :body body)))
   sterm)

  (sterm
   aterm
   (sterm aterm (lambda (st at)
                  (dk-ast:make-appl :head st :operand at))))

  (aterm
   (id (lambda (id)
         (dk-ast:make-name id)))
   (|_| (lambda (u)
          (declare (ignore u))
          (dk-ast:make-joker)))
   (qid (lambda (qid)
          (declare (ignore qid))
          (error "Qualified identifiers not handled.")))
   (|(| term |)| (lambda (pl te pr)
                   (declare (ignore pl pr))
                   (dk-ast:make-wrapped te)))
   (star (lambda (star)
           (declare (ignore star))
           (dk-ast:make-type)))))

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
