# LPMT on Lisp

A type-checker for the λΠ calculus modulo on top of Common Lisp.

_LPMT-on-Lisp_ is a domain specific language to write specifications
and proofs in the
[λΠ-calculus modulo theory](http://www.lsv.fr/~dowek/Publi/expressing.pdf).
It is yet another minimal implementation of λΠ-calculus modulo theory
(sometimes called LF with rewrite rules or dependently typed λ-calculus modulo),
and is therefore very close to
[Dedukti](https://github.com/Deducteam/Dedukti),
[Kontroli](https://github.com/01mf02/kontroli-rs) and
[lambdapi](https://github.com/Deducteam/lambdapi)
(even though lambdapi has many more features).
Being a logical framework, it can also be compared to
[twelf](https://twelf.org) and
[beluga](https://www.cs.mcgill.ca/~complogic/beluga).

Unlike Dedukti,
- _LPMT-on-Lisp_ doesn't verify that rewrite rules preserve typing. Such a
  check is notoriously difficult to perform. Therefore in _LPMT-on-Lisp_
  you must be very careful with rewrite rules.
- _LPMT-on-Lip_ doesn't handle higher order rewrite rules.
- _LPMT-on-Lisp_ doesn't handle modules yet. This feature may be added
  in the future.

## Lisp user interface

Because the kernel is minimal, interacting with it may be frustrating. For
instance, the term `λ (x : E) (y : E → E), y x` is represented by 
`(make-abst 'E (make-abst (make-prod 'E 'E) (make-appl 0 1)))`.

### Terms

A lispy domain specific language is defined to input terms.
The following table compares the λ calculus style syntax of LPMT,
the lisp syntax of the domain specific language and Dedukti syntax.

 LPMT | LPMT-on-Lisp | Dedukti
---|---|---
`*` | `:star` or `:*` | `Type`
`λ x : E, t` | `(=> ((x E)) t)` | `(x : E) => t`
`Π x : E, T` | `(-> ((x E)) t)` | `(x : E) -> t`
`t u` | `(t u)` | `t u`
`f ` | `f` | `f`

Hence the grammar of terms is described by
```
M, N ::= :* | x | f | (=> ((x M)*) N) | (-> ((x M)*) N) | (M N)
```
where `x` is a variable and `f` a constant of the signature.

### Signature

An LPMT specification is made of axioms, definitions and theorems.
Axioms can also be seen as uninterpreted constants, and definitions and theorems
as interpreted constants. Furthermore, theorems can be seen as definitions whose
body is a proof, and whose type is a proposition.

An axiom, or uninterpreted constant is declared with the macro `defaxiom`,

``` common-lisp
(defaxiom NAME TYPE &optional SIG)
```

which declares the axiom `NAME` of type `TYPE` in signature `SIG`, and return
the new signature.

To have more compact specifications, definitions are available. The command

``` common-lisp
(defsym NAME DEFN &optional TYPE SIG)
```

defines name `NAME` to be term `DEFN` of type `TYPE` in signature `SIG`.  It
returns the signature `SIG` updated. The type is optional and can be inferred
from the definition.

Rewrite rules add computational capabilities to the calculus. Any symbol defined
with `defaxiom` can appear in rewrite rules to trigger computation and extend
the equivalence used to compare types.

``` common-lisp
(defrule LHS RHS &optional SIG)
(defrules (&optional SIG) &body RULES)
```

The command `defrule` adds a single rewrite rule mapping instances of `LHS` to
`RHS` to the signature `SIG`. The command `defrules` allows to add a bunch of
rewrite rules where `RULES` is a list of the form `((LHS RHS)*)` where `LHS`
are left-hand sides and `RHS` are right-hand sides.

**Note:** in all commands the signature is optional.
If it is not provided, the default signature `lpmt-on-lisp:*signature*` is used.

**Note:** each command have a destructive variant that doesn't
return an updated signature but modifies in-place the signature given as
argument.
These variants are suffixed with a bang `!` (`defaxiom!`, `defsym!`, `defrule!` &c.)
