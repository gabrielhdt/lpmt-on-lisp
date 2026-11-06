# Roadmap

## Dedukti scoping

- [x] Complete AST equality `lpmt-on-lisp.dk-syntax:eq`.
      *Syntactic eq is equalp*.
- [x] Find why modifiers are parsed to NIL:
      ```lisp
      (dk:parse "injective succ: Nat -> Nat.")
      (#S(LPMT-ON-LISP.DK-SYNTAX:DECLARATION
          :MODIFIERS NIL ;<- this is not ok
          :NAME "succ"
          :TYPE #S(LPMT-ON-LISP.DK-SYNTAX:ARROW ...)))
      ```
  **The lexer did not return anything as payload so NIL was
  given to the parser**
- [x] Complete test cases for Dedukti in `t/dedukti.lisp`: for each syntactic
  construction, compare the parsing of the string with its expected output
  created in Lisp. For instance,
  ```lisp
  (is dk-ast:eq (dk:parse "Nat: Type.")
                (dk-ast:make-declaration :name "Nat" :type (dk-ast:make-type)))
  ```
- [x] Parse properly hash commands: for the moment they fail.
- [x] Complete the syntactic tree equality for scoped commands.
      Indeed, EQUALP isn't suitable for scoped terms which may be
      different. The proposed alternative is to use EQUALP for
      syntactic terms and dispatch to term's syntactic equality for terms.
- [x] Test the add-search-path function and edit tests to add the proper search
  path.
- [x] Complete the scope method.
- [ ] Write a dispatch method that maps scoped commands to kernel calls, without module management
- [ ] Finish module management in the whole codebase
- [ ] Link Dedukti module management with the kernel

## Subject reduction

- [ ] Study unification based sr checking vs Knuth-Bendix based
