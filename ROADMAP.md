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
- [ ] Complete test cases for Dedukti in `t/dedukti.lisp`: for each syntactic
  construction, compare the parsing of the string with its expected output
  created in Lisp. For instance,
  ```lisp
  (is dk-ast:eq (dk:parse "Nat: Type.")
                (dk-ast:make-declaration :name "Nat" :type (dk-ast:make-type)))
  ```
- [ ] Parse properly hash commands: for the moment they fail.
- [ ] Complete the scope method.
- [ ] Write a dispatch method that maps scoped commands to kernel calls.
