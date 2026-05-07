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
`λ x : E, t` | `(=> x E t)` | `(x : E) -> t`
`Π x : E, T` | `(-> x E t)` | `(x : E) => t`
`t u` | `t u` | `t u`
`constant ` | `'constant` | `constant`

### Signature

## Dedukti2 compatibility

LPMT-on-Lisp is compatible with the syntax of Dedukti2 through the
`lpmt-on-lisp/dk-compat` system. It provides a parser transforming
Dedukti entries into LPMT-on-Lisp commands. The parser can be used
interactively from lisp through the function `dk-parser:dk-parse`,
or with the binary `dk2lisp` that takes Dedukti entries on its standard input
and write LPMT-on-Lisp commands on its standard output. Use `dk2lisp --help`
for more information.
