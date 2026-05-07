(in-package :common-lisp-user)

(defpackage :utilities
  (:documentation "General purpose utilities.")
  (:use #:cl)
  (:export
   #:symb #:mkstr #:singlep #:it #:aif #:awhen #:acond #:aif2 #:acond2
   #:defdelim))

(defpackage :terms
  (:documentation "Define terms of LPMT and some basic functions.")
  (:use #:cl #:utilities)
  (:nicknames #:tm)
  (:export
   ;; Types
   #:term #:sort$ #:vari #:name #:prod #:abst #:appl

   ;; Recognisers
   #:termp #:boxp #:starp #:sortp #:prodp #:abstp #:applp #:varip #:namep

   ;; Sorts
   #:+star+ #:+box+

   ;; Constructors
   #:make-name #:make-vari #:make-prod #:make-abst #:make-appl

   ;; Accessors
   #:index #:id #:module
   #:domain #:body
   #:head #:tail
   #:destructuring-appl

   ;; Functions
   #:shift #:substit))

(defpackage :signature
  (:documentation "Define and interact with signatures of symbols. Signatures
contain types and rewrite rules.")
  (:use #:cl #:utilities #:terms)
  (:nicknames #:sig)
  (:export
   ;; Signature datatype
   #:signature #:signature-p #:make-signature #:find-sig #:add-sig
   #:import-sig

   ;; Rewrite rule datatype
   #:rule #:rule-p #:rule-rhs #:rule-lhs #:rule-vars #:add-rule))

(defpackage :matching
  (:use #:cl #:utilities #:terms)
  (:export #:match #:match* #:binding #:vars-in #:var<= #:varsym-p))

(defpackage :evaluation
  (:documentation "Reduction using beta and user supplied rewrite rules.")
  (:use #:cl #:utilities #:terms #:signature #:matching)
  (:export #:whnf #:snf))

(defpackage :typing
  (:documentation "Typing algorithms.")
  (:use #:cl #:utilities #:terms #:signature #:evaluation)
  (:export
   #:context #:context-p #:convertible-p #:infer #:typecheck #:infer-sort

   ;; Conditions raised when infer or typecheck fails
   #:box-not-typable #:sort-expected #:not-convertible #:prod-expected

   ;; Access the data of conditions
   #:sort-expected-got #:sort-expected-from
   #:not-convertible-expected #:not-convertible-got
   #:prod-expected-got #:prod-expected-from))

(defpackage :scope
  (:documentation "The module scope define a simple grammar to create easily
terms of the kernel. The functions defined here transform lisp expressions (or
`pre-terms') into other lisp expressions that when evaluated, create a kernel
term.")
  (:use #:cl #:utilities #:terms #:matching)
  (:export #:scope))

(defpackage :commands
  (:documentation "This package define high-level commands which can be used as
a DSL to create signatures in the LPMT. Each declaration command has an
imperative counterpart (suffixed by a bang `!') that replaces the given
signature.")
  (:use #:cl #:utilities #:terms #:signature #:matching #:typing #:scope)
  (:nicknames #:cmd)
  (:export
   #:*signature*
   #:infer* #:typecheck*
   #:defaxiom #:defaxiom!
   #:defsym #:defsym!
   #:defrule #:defrule!
   #:defrules #:defrules!))

(defpackage :printing
  (:documentation "Printing functions for terms.")
  (:use #:cl #:utilities #:terms))
