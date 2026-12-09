(in-package :common-lisp-user)

(defpackage :lpmt-on-lisp.utilities
  (:documentation "General purpose utilities.")
  (:use #:cl #:alexandria))

(defpackage :lpmt-on-lisp.terms
  (:documentation "Define terms of LPMT and some basic functions.")
  (:use #:cl #:lpmt-on-lisp.utilities)
  (:export
   ;; Types
   #:pattern #:pvar
   #:term #:atomos #:sort$ #:vari #:funid #:prod #:abst #:appl

   ;; Recognisers
   #:pvarp #:termp
   #:boxp #:starp #:sortp
   #:prodp #:abstp #:applp
   #:atomosp #:varip #:funidp

   ;; Sorts
   #:+star+ #:+box+

   ;; Constructors
   #:make-funid #:make-vari
   #:make-prod #:make-prod* #:make-abst #:make-abst*
   #:make-appl #:make-pvar

   ;; Accessors
   #:index #:id #:module
   #:bound #:domain #:body
   #:head #:tail
   #:destructuring-appl

   ;; Functions
   #:funid= #:eqs #:shift #:substit
   #:pvars-in))

(defpackage :lpmt-on-lisp.signature
  (:documentation "Define and interact with signatures of symbols. Signatures
contain types and rewrite rules.")
  (:use #:cl #:lpmt-on-lisp.utilities #:lpmt-on-lisp.terms)
  (:export
   #:signature #:signature-p #:make-signature #:signature-name
   #:import-sig
   #:find-name #:fetch-rules
   #:add-fun #:add-rule
   #:rhs #:lhs
   #:apply-substit-rhs #:rw-substit #:rw-substit-p
   #:*dummy*))

(defpackage :lpmt-on-lisp.evaluation
  (:documentation "Reduction using beta and user supplied rewrite rules.")
  (:use #:cl
        #:lpmt-on-lisp.utilities
        #:lpmt-on-lisp.terms
        #:lpmt-on-lisp.signature)
  (:local-nicknames (:sig #:lpmt-on-lisp.signature)))

(defpackage :lpmt-on-lisp.typing
  (:documentation "Typing algorithms.")
  (:use #:cl
        #:lpmt-on-lisp.utilities
        #:lpmt-on-lisp.terms
        #:lpmt-on-lisp.signature
        #:lpmt-on-lisp.evaluation)
  (:local-nicknames
   (:sig #:lpmt-on-lisp.signature))
  (:export
   #:context #:context-p #:convertible-p #:infer #:typecheck #:infer-sort

   ;; Conditions raised when infer or typecheck fails
   #:box-not-typable #:sort-expected #:not-convertible #:prod-expected

   ;; Access the data of conditions
   #:sort-expected-got #:sort-expected-from
   #:not-convertible-expected #:not-convertible-got
   #:prod-expected-got #:prod-expected-from))

(defpackage :lpmt-on-lisp
  (:documentation "Provide a domain specific language which allows to create
signatures of the λΠ calculus modulo. The commands allow you to
- declare a new symbol inhabiting a type
- define a symbol to be a notation for a term
- declare new computation rules.
Each command comes into two forms, a functional form that takes as parameter a
signature and returns that signature and an imperative form (suffixed by a bang
`!')  which replaces the signature.")
  (:export
   #:*signature* #:reset
   #:decaxiom #:decaxiom!
   #:defsym #:defsym!
   #:decrule #:decrule!
   #:decrules #:decrules!
   #:parse
   #:*env*)
  (:local-nicknames
   (:sig #:lpmt-on-lisp.signature))
  (:use #:cl #:lpmt-on-lisp.utilities #:lpmt-on-lisp.terms #:lpmt-on-lisp.typing))

(defpackage :lpmt-on-lisp.dk-syntax
  (:documentation "Dedukti syntax.")
  (:use #:cl)
  (:shadow #:declaration #:print #:lambda #:require #:check-type #:eval #:type #:eq)
  (:export

   #:astp #:eq

   ;; Commands

   #:command #:command-p

   #:declaration
   #:make-declaration
   #:declaration-p
   #:declaration-type
   #:declaration-name
   #:declaration-modifiers

   #:definition
   #:make-definition
   #:definition-p
   #:definition-modifiers
   #:definition-name
   #:definition-type
   #:definition-term

   #:rewrite-rule
   #:rewrite-rule-p
   #:make-rewrite-rule
   #:rewrite-rule-context
   #:rewrite-rule-lhs
   #:rewrite-rule-rhs

   #:require #:make-require #:require-p #:require-module

   #:eval #:make-eval #:eval-p #:eval-term #:eval-strat #:eval-context

   #:check-eq #:check-eq-p #:make-check-eq
   #:check-eq-negative #:check-eq-left #:check-eq-right
   #:check-type #:make-check-type
   #:check-type-negative #:check-type-term #:check-type-type

   #:infer #:infer-p #:make-infer #:infer-term
   #:print #:print-p #:make-print #:print-term

   ;; Terms

   #:term
   #:term-p

   #:type
   #:type-p
   #:make-type

   #:name #:name-p #:make-name
   #:name-name

   #:arrow
   #:arrow-p
   #:make-arrow
   #:arrow-var #:arrow-domain #:arrow-range

   #:lambda
   #:lambda-p
   #:make-lambda
   #:lambda-var #:lambda-domain #:lambda-body

   #:appl #:appl-p #:make-appl
   #:appl-head #:appl-operand

   #:joker #:joker-p #:make-joker

   #:wrapped #:wrapped-p #:make-wrapped
   #:wrapped-term))

(defpackage :lpmt-on-lisp.dk
  (:documentation "Provide a parser that transform Dedukti entries to Lisp
forms.")
  (:use #:cl #:alexandria #:lpmt-on-lisp.utilities)
  (:local-nicknames (:dk-ast #:lpmt-on-lisp.dk-syntax))
  (:shadow #:compile)
  (:export
   #:parse
   #:scope
   #:make-env
   #:add-search-path
   #:compile))
