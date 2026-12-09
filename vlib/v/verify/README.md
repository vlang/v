# verify

`v.verify` generates and solves assertion verification conditions for the experimental
`bool`/`int` subset used by `v verify`.

Use `v verify file.v` for end-to-end verification. See
[formal verification](../../../doc/formal_verification.md) for syntax, examples, semantics,
limitations, and solver configuration.

`generate(file, source, word_bits)` returns independent SMT-LIB obligations with source positions
and symbolic input mappings. It rejects unsupported syntax and validates the subset's scalar
types. It does **not** replace the V compiler's full type checker: callers must also validate
the same source bytes with the compiler before claiming verification of a valid V program.
`word_bits` must be 32 or 64 and must match the target's V `int` width.

`check(obligation, SolverConfig{})` runs Z3 with a bounded execution time. Its result distinguishes
`.proved`, `.disproved`, and `.unknown`; operational and protocol errors return an error.
The default result status is `.unknown`, so an uninitialized result cannot count as a proof.
The solver executable is a trusted part of the verification process.

Run the tests from the repository root:

```sh
v test vlib/v/verify
Z3_EXE=/path/to/z3 v test vlib/v/verify
```

Generator and fake-solver tests require no Z3 installation. Tests that use the real solver print
an explicit skip message when neither `Z3_EXE` nor `z3` on `PATH` resolves to an executable.
