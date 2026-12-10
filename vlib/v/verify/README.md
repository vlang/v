# verify

`v.verify` generates and solves verification conditions for contracts, assertions, and
arithmetic safety in the experimental `bool`/`int`/`u32` subset used by `v verify`.

Use `v verify file.v` for end-to-end verification. See
[formal verification](../../../doc/formal_verification.md) for syntax, examples, semantics,
limitations, and solver configuration.

`generate(file, source, word_bits)` returns independent SMT-LIB obligations with source positions
and symbolic input mappings. It rejects unsupported syntax and validates the subset's scalar
types. It does **not** replace the V compiler's full type checker: callers must also validate
the same source bytes with the compiler before claiming verification of a valid V program.
`word_bits` must be 32 or 64 and must match the target's V `int` width.

Functions are checked under their `requires` clauses; `ensures` conditions bind `result` at
each return. Same-file calls prove preconditions and use the callee's postconditions.
Obligations are emitted in callee-first order. An obligation's `dependencies` identify
functions whose checks must all succeed before a caller's proof can be accepted. An isolated
caller query is conditional on those dependencies, not an unconditional verification result.

`check(obligation, SolverConfig{})` runs Z3 with a bounded execution time. Select
`SolverConfig{kind: .cvc5, executable: 'cvc5'}` to use cvc5. Its result distinguishes
`.proved`, `.disproved`, and `.unknown`; operational and protocol errors return an error.
The default result status is `.unknown`, so an uninitialized result cannot count as a proof.
The solver executable is a trusted part of the verification process.

Run the tests from the repository root:

```sh
v test vlib/v/verify
Z3_EXE=/path/to/z3 v test vlib/v/verify
CVC5_EXE=/path/to/cvc5 v test vlib/v/verify
```

Generator and fake-solver tests require no solver installation. Real-solver tests print an
explicit skip message when their selected executable is unavailable.
