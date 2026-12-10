# Contracts and formal verification

V function contracts describe what a caller must supply and what a function promises to return.
`requires` clauses are preconditions; `ensures` clauses are postconditions. The clauses use
ordinary V Boolean expressions and machine integer types.

Ordinary C-backend builds check contracts at runtime. `-prod` removes the checks after type
checking. `v verify` proves contracts, assertions, and scalar arithmetic safety for every input
allowed by a function's preconditions, using an external SMT solver. This is experimental and
supports the subset described below; unsupported code is an error.

## Specify a function

```v shared
module properties

pub fn maximum(a u32, b u32) u32
	ensures
		result >= a
		result >= b
		result == a || result == b
{
	if a >= b {
		return a
	}
	return b
}
```

`result` is an immutable, specification-only name for the actual returned value. It is available
only in `ensures`; it does not create a variable in the body. A postcondition applies to every
normal return, including early returns. The return expression is evaluated once.

The third clause is necessary to specify a maximum: merely returning a value at least as large
as both inputs would also allow always returning the largest `u32`.

Put each condition on its own line; commas are also accepted. Both clause sections appear after
the return type and before the body. `requires`, `ensures`, and `result` remain ordinary names
outside their contract contexts. A contracted function cannot also have a parameter named
`result`, `requires`, or `ensures`, since those names would make its clauses ambiguous.

Contracts currently support ordinary functions with immutable `bool`, `int`, and `u32`
parameters and a scalar or void return. A void function has no `result` binding. Conditions may
refer to parameters and, in postconditions, `result`. They must be pure expressions: literals,
scalar operators and casts, comparisons, and Boolean combinations. Function calls, globals,
heap operations, compile-time execution, and mutation are rejected. Methods, generics, multiple
returns, default parameters, attributes, and option/result return types are not supported for
contracts yet.

### Preconditions and calls

```v shared
module properties

pub fn successor(x u32) u32
	requires
		x < 100
	ensures
		result == x + 1
{
	return x + 1
}

pub fn successor_twice(x u32) u32
	requires
		x < 99
	ensures
		result == x + 2
{
	return successor(successor(x))
}
```

When verifying a function body, the verifier assumes its preconditions. Every call must prove
the callee's preconditions for the supplied arguments. After the call, the callee's
postconditions describe its returned value. The caller does not need the callee's implementation
to establish that relationship.

All functions in each selected file are checked, including unused functions. Calls currently
resolve only to functions in that same file. The verifier checks callees before callers and
does not report a dependent caller proof as successful when a callee is disproved or unknown.
Functions without postconditions return an unconstrained value to their callers. Recursive
call graphs are rejected; termination measures are not implemented.

A function's guarantee is conditional on its preconditions. An impossible precondition makes
that guarantee vacuous; verification does not prove that a precondition is satisfiable. Calls
from code outside the selected file remain the caller's responsibility.

## Runtime behavior

In ordinary builds, preconditions run at entry and postconditions run on normal return. A failed
condition reports an assertion failure at the contract's source location. Postconditions run
after user `defer` blocks. They do not run while unwinding a panic, when no normal return value
exists.

Production builds still validate the expressions and types, then erase the checks. Conditions
therefore cannot perform work the function needs. Application code needs no macros, proof
modes, or mathematical integer types. Runtime contracts currently require the standard C
backend; other backends reject contracts explicitly.

The runtime body can use ordinary V features beyond the verifier's subset. Compiling a contract
does not establish a proof; run `v verify` to check it statically.

## Run the verifier

Install [Z3](https://github.com/Z3Prover/z3) or [cvc5](https://cvc5.github.io/). Save one of the
examples above as `properties.v`, then run:

```sh
v verify properties.v
v verify --solver /path/to/z3 --timeout-ms 10000 properties.v
v verify --solver-kind cvc5 --solver /path/to/cvc5 properties.v
```

Z3 is the default. `Z3_EXE` selects its executable; `CVC5_EXE` selects cvc5 when
`--solver-kind cvc5` is used. Otherwise the selected solver is found on `PATH`. Solvers run as
separate processes using SMT-LIB input and literal arguments, without a shell. Ordinary V
compilation does not require a solver.

The verifier first rejects unsupported syntax, then asks the V compiler to type-check an
isolated snapshot of those same source bytes. No user function is executed. The snapshot
excludes sibling files and project configuration, and clears `VFLAGS` for its type check.

Successful verification means every generated obligation was proved. Failure diagnostics
identify the source location, function, condition, and concrete parameter values when the
solver supplies a model. An unsigned input is printed as an unsigned value.

For modular calls, a counterexample may exploit a value permitted by the callee's contract
even though its current body never returns that value. Diagnostics include the symbolic call
result to explain this choice. Such a result means the caller cannot be proved from the stated
contracts; strengthening an underspecified callee contract can resolve it. Input values from
this abstraction are not necessarily a reproducible failure of the whole executable.

## Automatic arithmetic safety

Assertions and contracts are optional. The verifier checks that supported integer operations
cannot overflow, division and remainder cannot use a zero divisor, signed division cannot
overflow at the minimum integer divided by minus one, and supported integer casts preserve
their value.

For example, this function needs no annotations to expose its overflow:

```v shared
module properties

pub fn increasing(x int) int {
	return x + 1
}
```

On a 64-bit host, `x = 9223372036854775807` is a counterexample. Add a suitable precondition,
handle the boundary in the implementation, or change the algorithm. The proof uses fixed-width
bit-vectors matching V's integer types; it does not substitute unbounded integers for machine
arithmetic. The automatic safety obligations require that wrapping does not occur.

Only executed operations need to be safe. Branch conditions and the short-circuit behavior of
`&&` and `||` guard their safety obligations. Preconditions may constrain inputs, and assertions
may establish intermediate facts. Each assertion is proved before its condition is assumed by
later checks. An earlier failure still makes the overall command fail.

A supported function with no assertions, contracts, or potentially unsafe scalar operations
may have zero solver obligations. Its syntax and types are still checked; this is not a claim
that it satisfies an unstated functional specification.

## Supported verification subset

| Area | Supported |
| --- | --- |
| Files | Optional module declaration and ordinary functions in one file |
| Types | `bool`, host-width signed `int`, unsigned 32-bit `u32`, void return |
| Inputs | Immutable named scalar parameters |
| Contracts | `requires`, `ensures`, implicit postcondition `result` |
| Calls | Same-file non-recursive functions, checked through their contracts |
| Locals | Single-variable declarations, optional `mut`, assignments |
| Arithmetic | `+`, `-`, `*`, `/`, `%`, unary `+` and `-` |
| Bitwise operations | `&`, `\|`, `^`, unary `~` |
| Comparisons | `==`, `!=`, `<`, `<=`, `>`, `>=` |
| Boolean operations | `!`, `&&`, `\|\|`, including short-circuit guards |
| Conversions | Supported `int`/`u32` casts, with value-preservation obligations |
| Control flow | `if`/`else`, conditional values, blocks, early returns |
| Assertions | Ordinary `assert condition`, without an assertion message |

`int` uses the host's 32-bit or 64-bit width; `u32` always uses 32 bits and unsigned ordering.
Cross-target verification is not exposed. Alternative compiler modes that change semantics
are outside the proof model.

The verifier rejects loops, recursion, methods, generics, function values, floating-point and
other integer types, shifts, increment/decrement, multiple assignments, `match`, arrays, maps,
structs, strings, pointers, imports, constants, globals, concurrency, `defer`, attributes,
unsafe code, and compile-time constructs. Rejection also applies in unreachable branches and
unused functions. It does not yet prove array bounds, heap safety, loop invariants, `old(...)`,
or `decreases` clauses. The scalar checks are not a whole-language guarantee against panics.

### Integer literal restrictions

Some C-backend constant expressions use narrower or unsigned intermediate types. The verifier
rejects ambiguous cases rather than proving a different computation. Decimal literals cannot
have leading zeros. The directly written minimum signed integer is rejected; use
`~2147483647` on a 32-bit target or `~9223372036854775807` on a 64-bit target. Underscores are
accepted as digit separators.

For untyped signed literals, base-prefixed values must be at most `2147483647`. Decimal magnitudes
from `2147483648` through `4294967295` are rejected because of compiler-dependent unsigned
typing. These restrictions do not restrict values held in named `int` variables. Explicit
`int(...)` and `u32(...)` casts of literal atoms establish the target width and generate a
range-check obligation; they can express values excluded by the untyped-literal rules.
See Microsoft's [C4146 explanation][msvc-literals] for the unsigned literal behavior.

On a 64-bit target, untyped literal-only `+`, `-`, and `*` require operands and results that
fit a signed 32-bit integer. Negating a composed literal expression has the same restriction.
On a 32-bit target, literal-only arithmetic is rejected because its C representation may widen
surrounding expressions. Bind wide operands to named, typed locals before using arithmetic.

## Solver results and trust

The default limit is 5,000 milliseconds per solver invocation. `--timeout-ms` accepts 1 through
3,600,000. Solver-specific limits and an external elapsed-time deadline are enforced.
Counterexample retrieval is a separate invocation with the same limit; retrieval failure does
not change a disproved obligation into a success. Combined solver output is limited to one MiB.

Only a successful solver process returning exactly `unsat` proves an obligation. `sat` means
a counterexample exists; `unknown` and timeouts remain inconclusive. Malformed output, nonzero
exits, and solver diagnostics are errors. Dependent callers remain unproved after a callee fails.

| Exit code | Meaning |
| --- | --- |
| `0` | All generated obligations proved and all selected source checked |
| `1` | At least one obligation disproved, unknown, or blocked by a failed callee |
| `2` | Invalid input, unsupported syntax, type error, or solver/tool error |

A proof depends on the V parser and checker, this translation, and the selected solver. The
command trusts the solver's result; it does not independently check a proof certificate.
cvc5's ability to produce certificates is separate from this backend integration. Its
[CPC proof documentation][cvc5-proofs] describes external checking and incomplete proof steps.

[Sundance][sundance] is not a supported backend: its published supported fragment excludes
bit-vectors, which this verifier uses for V machine integers. A common input format does not
make every solver compatible with every query.

## Inspect proof queries

```sh
v verify --emit-smt properties.smt2 properties.v
z3 properties.smt2
cvc5 --lang=smt2 properties.smt2
```

`--emit-smt` saves independent SMT-LIB queries separated by `reset` commands and location
comments. It refuses to overwrite an existing file. Each query asks whether a property can
fail on a path that reaches it. Emitting a query is not a proof. When replaying modular queries,
all required callee obligations must also succeed; an isolated caller query assumes its
callees' contracts.

The implementation lives in `vlib/v/verify`; the command is `cmd/tools/vverify`. Tests cover
contracts, counterexamples, scalar safety, unsupported source, solver protocol errors, process
limits, runtime behavior, production erasure, and formatting. Set `Z3_EXE` and `CVC5_EXE` to run
the real-solver tests when those executables are not on `PATH`.

[msvc-literals]: https://learn.microsoft.com/cpp/error-messages/compiler-warnings/compiler-warning-level-2-c4146
[cvc5-proofs]: https://cvc5.github.io/docs/latest/proofs/output_cpc.html
[sundance]: https://arxiv.org/html/2611.05668v1
