# Formal verification

`v verify` is an experimental assertion verifier for a deliberately limited subset of V.
It proves existing `assert` statements for every possible input to each function, using Z3.
A failing assertion reports a counterexample with parameter values. Unsupported source, an
inconclusive solver result, or a solver error never counts as a successful verification.

The command analyzes the files you name. It does not prove the V compiler, a complete application,
imported code, memory safety, or termination. Its current scope is scalar, loop-free functions
under the default execution semantics of the host platform.

## Run the verifier

Install [Z3](https://github.com/Z3Prover/z3) and put its executable on `PATH`, or select it with
`--solver`. Z3 is needed only when running the verifier; ordinary V compilation is unchanged.

Save this as `properties.v`:

```v shared
module properties

pub fn select_larger(x int, y int) int {
	mut result := x
	if y > x {
		result = y
	}
	assert result >= x
	assert result >= y
	return result
}
```

Run:

```sh
v verify properties.v
v verify --solver /path/to/z3 --timeout-ms 10000 properties.v
```

Both assertions are proved for every pair of `int` inputs. You do not need to call the function
or provide test values. Each function in a selected file is checked independently, including
functions that ordinary compilation would discard as unused. Each file must contain at least
one assertion. A function without assertions still has its supported syntax and types checked,
but receives no separate functional correctness guarantee.

The verifier first checks that the complete file belongs to the supported subset. It then asks
the V compiler to type-check an isolated snapshot of those same bytes before sending queries to
Z3. No user function is run. The snapshot excludes sibling files and project configuration;
the command uses the default host semantics and clears `VFLAGS` for this check.

## Counterexamples and integer overflow

This property is false:

```v shared
module properties

pub fn increasing(x int) {
	assert x + 1 > x
}
```

On a 64-bit host, the verifier reports `x = 9223372036854775807` as a counterexample.
Adding one wraps to the minimum signed value. The verifier models `int` with a signed
32-bit or 64-bit bit-vector, matching the host's V integer width. It does not replace machine
arithmetic with unbounded mathematical integers.

An earlier return removes that execution path from subsequent assertions. Conditions on an
`if` branch restrict only the assertions reached through that branch. Assignments on both sides
of a branch are merged, so assertions after the branch see the appropriate value.

Every assertion produces its own proof obligation before it becomes a condition for continuing
execution. If an earlier assertion can fail, later assertions may still be proved conditional
on reaching them, but the command as a whole fails. A proof of an unreachable assertion is
vacuous; it does not establish that the assertion can be reached.

## Supported subset

| Area | Supported |
| --- | --- |
| Files | An optional module declaration and ordinary functions |
| Types | `bool`, host-width signed `int`, and functions returning no value |
| Inputs | Immutable named `bool` or `int` parameters |
| Literals | Boolean and integer literals satisfying the restrictions below |
| Locals | Single-variable declarations, with optional `mut`, and assignments |
| Arithmetic | `+`, `-`, `*`, unary `+` and `-`, with wrapping integer semantics |
| Bitwise operations | `&`, `\|`, `^`, and unary `~` |
| Comparisons | `==`, `!=`, `<`, `<=`, `>`, `>=` |
| Boolean operations | `!`, `&&`, `\|\|` |
| Assignment operators | `=`, `+=`, `-=`, `*=`, `&=`, `\|=`, `^=` |
| Control flow | `if`/`else`, `else if`, nested blocks, and early returns |
| Properties | Ordinary `assert condition`, without an assertion message |

All supported expressions are pure and total. Consequently, the Boolean encoding preserves
the truth value of V's short-circuit operators without evaluating user code.

Integer literals have additional conservative restrictions because the current C backend can
evaluate constant subexpressions with narrower integer types. Decimal literals cannot have
leading zeros, and their magnitude must be smaller than `2^(int_width - 1)`. Base-prefixed
literals must also be at most `2147483647`. Underscore separators are supported. The directly
written minimum signed integer is rejected; `~2147483647` on a 32-bit target or
`~9223372036854775807` on a 64-bit target expresses the same value without that ambiguity.
For portability to MSVC, decimal magnitudes from `2147483648` through `4294967295` are also
rejected, as are positive literal-only results in that range. MSVC can represent those raw
decimal literals as unsigned 32-bit values. These restrictions do not apply to values held in
named `int` variables.
See Microsoft's [C4146 explanation][msvc-literals] for the unsigned literal behavior.

In literal-only `+`, `-`, and `*` subexpressions, both operands and the result must fit a signed
32-bit integer. Negating a literal-only expression, other than a directly written negative
literal, has the same restriction. These rules apply to every intermediate subexpression.
To use wider arithmetic, first bind its operands to named `int` locals. Operations on those
locals and on function parameters use the full native integer width and wrapping semantics.
On a 32-bit target, literal-only `+`, `-`, and `*` are rejected entirely because their C
representation can widen surrounding expressions; named `int` operands avoid this ambiguity.

The initial verifier rejects loops, calls, recursion, methods, generics, function values,
floating-point and other integer types, casts, division, remainder, shifts, increment/decrement,
multiple assignments, `if` expressions used as values, `match`, arrays, maps, structs, strings,
pointers, imports, constants, globals, concurrency, `defer`, attributes, unsafe code, and
compile-time constructs. Rejection also applies to unsupported code in unreachable branches
and unused functions. This prevents an unsupported operation from being silently ignored.

Proofs do not apply to alternative compiler modes such as `-check-overflow`, which change
the arithmetic semantics. Cross-target verification is not currently exposed by the command.

## Solver results and limits

The default limit is 5,000 milliseconds per solver invocation. `--timeout-ms` accepts values
from 1 to 3,600,000. Both a Z3 query timeout and an external elapsed-time limit are enforced.
Counterexample retrieval is a separate invocation with the same limit. If retrieval fails,
the assertion remains disproved and the diagnostic explains why its input values are unavailable.

Only a successful solver process returning exactly `unsat` establishes a proof. `sat` identifies
a counterexample; `unknown` and timeouts remain inconclusive. Malformed responses, nonzero
process exits, and solver diagnostics are errors. Output is bounded to one MiB per invocation.

| Exit code | Meaning |
| --- | --- |
| `0` | Every assertion in every selected file was proved |
| `1` | At least one assertion was disproved or remains unknown |
| `2` | Invalid input, no assertions, unsupported syntax, type error, or solver/tool error |

A proof depends on the correctness of the V parser and checker, this subset translation, and
the selected Z3 executable. The verifier currently trusts Z3's result; it does not independently
check a proof certificate.

## Inspect proof queries

```sh
v verify --emit-smt properties.smt2 properties.v
z3 properties.smt2
```

`--emit-smt` also saves the independent SMT-LIB queries, separated by `reset` commands and
source-location comments. It refuses to overwrite an existing file. The verifier still runs Z3;
successfully writing a query is not a proof. Each query asks whether the assertion can be false
on a path that reaches it. An `unsat` result means no such input exists.

The implementation lives in `vlib/v/verify`; the command is `cmd/tools/vverify`.
The module tests exercise proof generation, counterexamples, unsupported syntax, solver protocol
errors, and process limits. Set `Z3_EXE` to enable the real-solver tests when Z3 is not on `PATH`.

[msvc-literals]: https://learn.microsoft.com/cpp/error-messages/compiler-warnings/compiler-warning-level-2-c4146
