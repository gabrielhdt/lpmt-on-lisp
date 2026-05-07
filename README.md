# LPMT on Lisp

A type-checker for the lambda-Pi calculus modulo on top of Common Lisp.

*LPMT-on-Lisp* allows to develop specification and proofs in the
[λΠ-calculus modulo theory](http://www.lsv.fr/~dowek/Publi/expressing.pdf)
directly in Common-Lisp. The main system `lpmt-on-lisp` is made of a kernel
that mainly defines terms, signatures and the typechecker and of a user
interface that eases the interaction with signatures and terms.
*LPMT-on-Lisp* is also compatible with
[Dedukti](https://github.com/Deducteam/Dedukti) thanks to the system
`lpmt-on-lisp/dk-compat` which contains a parser for Dedukti entries and
an executable to transform Dedukti files into Lisp files that can be checked
with LPMT-on-Lisp.

## Kernel

The kernel implements the type system LPMT. It strives to be minimal and correct.

## Lisp user interface

Because the kernel is minimal, interacting with it may be frustrating. For
instance, the term `λ (x : E) (y : E → E), y x` is represented by 
`(make-abst 'E (make-abst (make-prod 'E 'E) (make-appl 0 1)))`.

### Terms

To have a more natural syntax, a somewhat more lispy syntax is provided by the
scoper,

 LPMT | LPMT-on-Lisp | Dedukti2
---|---|---
`*` | `:star` or `:*` | `Type`
`λ x : E, t` | `(=> x E t)` | `(x : E) => t`
`Π x : E, T` | `(-> x E t)` | `(x : E) -> t`
`t u` | `(t u)` | `t u`
`f ` | `f` | `f`

Hence the grammar of terms is described by
```
M, N ::= :* | x | f | (=> x M N) | (-> x M N) | (M N)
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

To have more compact specifications, definitions are available. A name can be
defined by a term with the macro `defsym`,

``` common-lisp
(defsym NAME DEFN &optional TYPE SIG)
```

which defines name `NAME` to be term `DEFN` of type `TYPE` in signature `SIG`.
It returns the signature `SIG` updated. The type is optional and can be inferred
from the definition.

**Note:** in both `defaxiom` and `defsym`, the signature is optional. If it is
not provided, the default signature `commands:*signature*` is used.

**Note:** both `defaxiom` and `defsym` have destructive variants that do not
return an update signature but modifies in-place the signature given as
argument. These variants are named `defaxiom!` and `defsym!`.

## Dedukti2 compatibility

LPMT-on-Lisp is compatible with the syntax of Dedukti2 through the
`lpmt-on-lisp/dk-compat` system. It provides a parser transforming
Dedukti entries into LPMT-on-Lisp commands. The parser can be used
interactively from lisp through the function `dk-parser:dk-parse`,
or with the binary `dk2lisp` that takes Dedukti entries on its standard input
and write LPMT-on-Lisp commands on its standard output. Use `dk2lisp --help`
for more information.
