# The verification subset

> `SKILL.md` covers the command. This reference covers what the verifier can
> actually prove, and what a skip means for the answer.

The verifier is experimental and partial by design. It lists unsupported
functions with a source location and a reason, keeps checking the supported
ones, and never turns a skipped function into a proof.

## Supported

| Area | Supported |
| --- | --- |
| Files | Selected files or module directories, plus called imported functions |
| Types | `bool`, `int`, `uint`, `isize`, signed and unsigned 8/16/32/64-bit integers |
| Inputs | Immutable scalars, scalar arrays, numeric-length fixed arrays, strings |
| Contracts | `requires`, `ensures`, implicit postcondition `result` |
| Calls | Non-recursive functions across files; public contracts across modules |
| Locals | Single-variable declarations, optional `mut`, assignments |
| Arithmetic | `+`, `-`, `*`, `/`, `%`, unary `+` and `-` |
| Bitwise | `&`, `\|`, `^`, unary `~`, `<<`, `>>`, `>>>` |
| Comparisons | `==`, `!=`, `<`, `<=`, `>`, `>=` |
| Boolean | `!`, `&&`, `\|\|`, including short-circuit guards |
| Conversions | Supported integer casts, with value-preservation obligations |
| Containers | Immutable `.len`, indexed reads, bounds checks, scalar literals |
| Constants | Lazily checked supported scalar and array initializers |
| Control flow | `if`/`else`, conditional values, blocks, early returns |
| Assertions | Ordinary `assert condition`, without a message |

`int` uses the host's 32-bit or 64-bit width; `u32` always uses 32 bits and
unsigned ordering. There is no cross-target verification: the proof model and
the compiler check use the standard C backend, and FastC, the native backends
and alternative modes that change semantics are outside it.

## Skipped, with reasons

Functions using loops, recursion, methods, generics, function values,
floating-point or 128-bit arithmetic, increment/decrement, multiple assignments,
`match`, maps, structs, pointers, globals, concurrency, `defer`, unsafe code or
compile-time constructs are skipped. Unsupported code in an unreachable branch
still causes a skip.

`inline`, `direct_array_access` and `ignore_overflow` are accepted without
suppressing the verifier's bounds or overflow goals; other function attributes
are skipped. C and compiler directives block verification of their containing
module.

A skipped function is unknown, not proved. Callers of a skipped, disproved or
unknown function are skipped too, because no trusted postcondition is available.
Recursive call graphs are skipped: termination measures are not implemented.
Functions without postconditions return an unconstrained value to their
callers.

## Obligations that are always generated

For supported code the verifier checks that integer operations cannot overflow,
that division and remainder cannot use a zero divisor, that signed division
cannot overflow at the minimum integer divided by minus one, that supported
integer casts preserve their value, and that every indexed read is in bounds.

Only executed operations need to be safe: branch conditions and the
short-circuit behavior of `&&` and `||` guard their obligations. Preconditions
may constrain inputs, and each assertion is proved before its condition is
assumed by later checks.

Immutably indexed reads of scalar arrays, fixed arrays with numeric lengths and
strings are modeled, including their lengths and elements. Mutation, aliasing
through mutable parameters, resizes, slices in static proofs and container
return values are skipped.

## Integer literal restrictions

Some C-backend constant expressions use narrower or unsigned intermediate
types. The verifier rejects ambiguous cases rather than proving a different
computation:

- Decimal literals cannot have leading zeros.
- The directly written minimum signed integer is rejected; use `~2147483647`
  on a 32-bit target or `~9223372036854775807` on a 64-bit target.
- For untyped signed literals, base-prefixed values must be at most `2147483647`.
- Decimal magnitudes from `2147483648` through `4294967295` are rejected
  because of compiler-dependent unsigned typing.
- On a 64-bit target, literal-only `+`, `-` and `*` require operands and results
  that fit in a signed 32-bit integer.
- On a 32-bit target, literal-only arithmetic is rejected; bind wide operands to
  named, typed locals first.

These rules do not restrict values held in named `int` variables. An explicit
`int(...)` or `u32(...)` cast establishes the target width and generates a
range-check obligation.

## What a proof is not

A proof depends on the V parser and checker, the translation to SMT, and the
selected solver. The command trusts the solver's result; it does not
independently check a proof certificate.

Heap safety, loop invariants, `old(...)` and `decreases` clauses are not
implemented. A successful run is not a whole-language guarantee against panics,
and a function with zero obligations is not a functional specification.
