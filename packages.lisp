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
   #:term #:atom$ #:sort$ #:vari #:name #:prod #:abst #:appl

   ;; Recognisers
   #:pvarp #:termp
   #:boxp #:starp #:sortp
   #:prodp #:abstp #:applp
   #:atom$p #:varip #:namep

   ;; Sorts
   #:+star+ #:+box+

   ;; Constructors
   #:make-name #:make-vari #:make-prod #:make-abst #:make-appl #:make-pvar

   ;; Accessors
   #:index #:id #:module
   #:domain #:body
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

(defpackage :lpmt-on-lisp.scope
  (:documentation "The module scope define a simple grammar to create easily
terms of the kernel. The functions defined here transform lisp expressions (or
`pre-terms') into other lisp expressions that when evaluated, create a kernel
term.")
  (:use #:cl #:lpmt-on-lisp.utilities #:lpmt-on-lisp.terms)
  (:export #:scope))

(defpackage :lpmt-on-lisp.commands
  (:documentation "This package define high-level commands which can be used as
a DSL to create signatures in the LPMT. Each declaration command has an
imperative counterpart (suffixed by a bang `!') that replaces the given
signature.")
  (:use #:cl
        #:lpmt-on-lisp.utilities
        #:lpmt-on-lisp.terms
        #:lpmt-on-lisp.signature
        #:lpmt-on-lisp.typing
        #:lpmt-on-lisp.scope)
  (:local-nicknames
   (:sig #:lpmt-on-lisp.signature))
  (:export
   #:*signature*
   #:infer* #:typecheck*
   #:defaxiom #:defaxiom!
   #:defsym #:defsym!
   #:defrule #:defrule!
   #:defrules #:defrules!))

(defpackage :lpmt-on-lisp.printing
  (:documentation "Printing functions for terms.")
  (:use #:cl
        #:lpmt-on-lisp.utilities
        #:lpmt-on-lisp.terms))
