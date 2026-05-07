# Changelog

This project adheres to [Semantic versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- Basic Dedukti parsing
- Command line interface "dk2lisp" to convert Dedukti to Lisp
- `infer-sort` function that infers the type and check if it's a sort
- `defrules` command to add a bunch of rules

### Changed

- Separated kernel into different packages

## [0.1] -- 2021-08-02

### Added

Initial version,
- Three packages defined,
  - `kernel`: defines type inference (and checking), normalisation and
    signature management
  - `scope`: allows to create kernel terms easily using lisp expressions,
  - `commands`: provide a DSL to add axioms and definitions to a signature.
    Currently three commands are available, `defaxiom` to declare a new axiom
    (a non interpreted symbol), `defsym` to declare a symbol defined by a term
    and `defrule` to declare a rewrite rule.
- Tests in the `t/` folder
- An example of the encoding of Simple Type Theory in `examples/`.
