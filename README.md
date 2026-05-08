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

Unlike Dedukti, _LPMT-on-Lisp_
- doesn't verify that rewrite rules preserve typing because it is notoriously
  difficult to perform.  Therefore in _LPMT-on-Lisp_
  you must be very careful with rewrite rules.
- doesn't handle higher order rewrite rules.
- doesn't handle modules yet. This feature may be added
  in the future.

You are free to copy, modify and distribute LPMT-on-Lisp with attribution under
the terms of Apache 2.0 license. See the [LICENSE](./LICENSE) file for details.

## Getting started

_LPMT-on-Lisp_ is distributed through [Ultralisp](https://ultralisp.org).
If [Quicklisp](https://www.quicklisp.org/beta) and
[Ultralisp](https://ultralisp.org) are correctly setup,
you can install and check _LPMT-on-Lisp_ by typing the following
queries in a Lisp REPL

```lisp
* (ql:quickload "lpmt-on-lisp")
* (defaxiom! I :*)
#S(LPMT-ON-LISP.SIGNATURE:SIGNATURE
   :NAME LPMT-ON-LISP::DEFAULT
   :DECLS (#<LPMT-ON-LISP.SIGNATURE::NAME-DECL {12050DC703}>)
   :TABLE NIL)
```

## Documentation

You can read the [manual](./MANUAL.md) to get more familiar with the
language.

## Contact

If you found a bug, want to ask for help, start a discussion please submit
a new issue on the
[issue tracker](https://forge.tedomum.net/koizel/lpmt-on-lisp/-/work_items).
