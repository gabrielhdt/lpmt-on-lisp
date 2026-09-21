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
   #:term #:atomos #:sort$ #:vari #:name #:prod #:abst #:appl

   ;; Recognisers
   #:pvarp #:termp
   #:boxp #:starp #:sortp
   #:prodp #:abstp #:applp
   #:atomosp #:varip #:namep

   ;; Sorts
   #:+star+ #:+box+

   ;; Constructors
   #:make-name #:make-vari #:make-prod #:make-abst #:make-appl #:make-pvar

   ;; Accessors
   #:index #:id #:module
   #:bound #:domain #:body
   #:head #:tail
   #:destructuring-appl

   ;; Functions
   #:eqs #:shift #:substit
   #:pvars-in))

(defpackage :lpmt-on-lisp.signature
  (:documentation "Define and interact with signatures of symbols. Signatures
contain types and rewrite rules.")
  (:use #:cl #:lpmt-on-lisp.utilities #:lpmt-on-lisp.terms)
  (:export
   #:signature #:signature-p #:make-signature #:signature-name
   #:import-sig
   #:find-name #:fetch-rules
   #:add-name #:add-rule
   #:rhs #:lhs
   #:apply-substit-rhs #:rw-substit #:rw-substit-p))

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
   #:defaxiom #:defaxiom!
   #:defsym #:defsym!
   #:defrule #:defrule!
   #:defrules #:defrules!)
  (:local-nicknames
   (:sig #:lpmt-on-lisp.signature))
  (:use #:cl #:lpmt-on-lisp.utilities #:lpmt-on-lisp.terms #:lpmt-on-lisp.typing))

(defpackage :lpmt-on-lisp.dk
  (:documentation "Provide a parser that transform Dedukti entries to Lisp
forms.")
  (:use #:cl #:alexandria #:lpmt-on-lisp.utilities)
  (:export
   #:parse
   #:scope
   #:make-env
   #:dk-declaration
   #:make-dk-declaration
   #:dk-declaration-type
   #:dk-declaration-name
   #:dk-declaration-modifiers
   #:make-dk-definition
   #:make-dk-type))
