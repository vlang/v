# Contracts and formal verification

V function contracts describe what a caller must supply and what a function promises to return.
`requires` clauses are preconditions; `ensures` clauses are postconditions. The clauses use
ordinary V Boolean expressions and supported value types.

Ordinary C-backend builds check contracts at runtime. `-prod` removes the checks after type
checking. `v verify` proves contracts, assertions, and scalar arithmetic safety for every input
allowed by a function's preconditions, using an external SMT solver. This is experimental and
supports the subset described below. Unsupported functions are listed with reasons;
supported functions are still checked, and partial coverage is explicit.

## Integer range subtypes

Compile with `v .` and use `v verify .` to check the module with the solver.

```v ignore
type Percent = int in 0..100

fn bounded(p Percent) {
	assert p >= Percent.min && p <= Percent.max
}

fn narrow(n int) Percent
	requires n >= 0 && n <= 100
{
	return Percent(n)
}
```

Both bounds are inclusive. Use signed decimal bounds that fit a 32-bit integer.
The compiler rejects empty ranges and out-of-range positive decimal literals.
A dynamic conversion evaluates the operand once and panics if it falls outside the range.
The verifier assumes the bounds on entry to a function and checks conversions and arguments.
Removing the precondition from `narrow` lets the solver find a counterexample.

Use `pub type Percent = int in 0..100` to export the range. With `import units as u`,
use `u.Percent(n)` for a checked conversion and `u.Percent.max` for the upper bound.
The compiler checks explicit conversions, direct arguments, returns, reassignment
of locals initialized by a conversion and direct record fields. Both named and positional
record literals check field values. An omitted range field needs a declared default
if zero falls outside its bounds. Record updates inherit omitted fields from the base
and check replacement values.
It also checks named range parameters at entry so calls through function variables
cannot supply an out-of-range value unnoticed.

Use `p = Percent(int(p) + 1)` for updates. Compound assignments and increments on
these locals and indexed range elements are rejected.

For arrays and maps with a known range element type, direct indexed writes check the
stored value. The same applies to scalar array appends, explicit array initializers
and typed map values. If the range excludes zero, supply an `init` value for
fixed arrays and dynamic arrays with a nonzero or variable length.

```v
type Slot = int in 1..8

fn main() {
	mut slots := []Slot{len: 2, init: 1}
	slots[0] = 8
	slots << 3
	assert slots.len == 3
}
```

Appending a dynamic array checks all source elements before writing to the destination.
The source expression runs once. Reassigning a dynamic range array, returning one and
entering a function with a named range array parameter also check every element.
These checks take time proportional to the number of elements.

For a named dynamic array parameter such as `xs []Slot`, `v verify` assumes the
element bounds on in-bounds reads of the original array. At a direct call or return,
the solver looks for any index below the length whose element violates the bounds.
An empty array always passes this check. A counterexample reports the index and value.
The verifier also checks reassignment and appends to modeled dynamic range arrays.
After a bulk append it tracks the new length but forgets the element values.

Copies through library functions, writes through aliases and implicit values such as
missing map keys can bypass checks.
Check the verifier's coverage for indirect calls and aggregate storage.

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

### Named multiple returns

Name every return slot to reference it in a postcondition:

```v shared
module properties

pub fn minmax(a u32, b u32) (lo u32, hi u32)
	ensures
		lo <= hi
		(lo == a && hi == b) || (lo == b && hi == a)
{
	return if a > b { b, a } else { a, b }
}
```

Named return bindings are immutable and available only in `ensures`. They do not
declare variables in the body, affect the return ABI, or allow implicit returns.
Names must be distinct from each other and from parameters. Named slots currently
require at least two bool or machine-integer types and an `ensures` clause. Use the
binding names instead of the implicit `result` in these functions.

The verifier supports explicit return expressions for each slot, forwarding a call with
the same slots (`return minmax(a, b)`), and direct destructuring declarations such as
`lo, hi := minmax(a, b)` or `_, hi := minmax(a, b)`, and assignments to existing locals such
as `lo, hi = minmax(a, b)`. An `if` or `match` can supply the named results. Each arm can
give comma-separated values or forward a call with matching slots. The verifier checks
the postconditions under the condition for each arm. If an enum value matches no arm,
the verifier checks the postconditions with an unknown value for each slot.

`a, b := x, y` and `a, b = b, a` evaluate every value before storing any, as V does, for
scalar, string and struct locals. When an `if` or `match` supplies comma-separated
values, the verifier tracks compatible scalar and string slots under the same branch
condition. For example, after `lo, hi := if a > b { b, a } else { a, b }` with integer
inputs, it can prove `lo <= hi`. Other slots remain unknown.

Unnamed multiple returns such as `(u64, u64)` are verified too, and their slots may also be
`f32` or `f64`. Contracts cannot name these slots, so a caller learns nothing about the
returned values beyond their types. When a slot has another type, as in `(string, int)`, the
returned values are checked and callers know nothing about them. An `if` or `match`
expression can supply several unnamed results. For example, in
`return if d == 0 { 0, 0 } else { n / d, n % d }`, the verifier checks the division and remainder
under the condition `d != 0`.

The third clause is necessary to specify a maximum: merely returning a value at least as large
as both inputs would also allow always returning the largest `u32`.

Put each condition on its own line; commas are also accepted. Both clause sections appear after
the return type and before the body. `requires`, `ensures`, and `result` remain ordinary names
outside their contract contexts. A contracted function cannot also have a parameter named
`result`, `requires`, or `ensures`, since those names would make its clauses ambiguous.

Runtime contracts support ordinary functions with immutable value parameters and value or void
returns, including arrays, strings, structs, and numeric types. A void function has no `result`
binding. Conditions may read parameters and, in postconditions, `result`. Builtin field access,
lengths, indexing, slicing, comparisons, membership, and scalar operators are supported.
The checker rejects overloaded operators and custom indexing, including implicit calls inside
aggregate equality. Function calls, interpolation, globals, compile-time execution, and mutation
remain unsupported until they can be checked by an effect analysis. Methods require a void
return and a `modifies` clause. Generics, unnamed multiple returns, default parameters,
pointers, and option/result signatures are unsupported.
Contracted functions accept bare `inline`, `never_panics`, `no_io`, `no_nan` and `total` attributes.
The static verifier's subset is narrower than the runtime contract language.

### Reusable specification predicates

A `spec fn` declares a Boolean expression for use in contracts, not a runtime
function. Its body is a single pure return expression, and it is erased after
expansion.

```v
spec fn bounded(x u32) bool {
	return x < 100
}

spec fn successor_of(x u32, y u32) bool {
	return y == x + 1
}

fn increment(value u32) u32
	requires
		bounded(value)
	ensures
		successor_of(value, result)
{
	return value + 1
}
```

The first implementation supports earlier declarations in the same file only.
Call arguments must be immutable contract parameters or the postcondition's
`result`, with exactly the declared source types. This deliberately avoids
duplicating computations or changing integer storage/promotion semantics.
Predicates may refer to earlier predicates, not themselves, and cannot call
ordinary functions. Expressions are type-checked when applied; unused
predicates do not establish any proof. Calls outside contracts are not
provided by these declarations.

### Interface contract inheritance

A `spec interface` is a private, nominal V interface whose method signatures
carry contracts. Implementing structs explicitly name it with `implements`.
The parser installs the same preconditions and postconditions in each concrete
method; implementations cannot strengthen or replace them with local clauses.

```v
spec fn bounded(x u32) bool {
	return x < 100
}

spec interface Stepper {
	step(x u32) u32 {
		requires
			bounded(x)
		ensures
			result == x + 1
	}
}

struct Counter implements Stepper {}

fn (c Counter) step(value u32) u32 {
	return value + 1
}
```

Parameter names bind by position and types must match. Declare the interface,
struct and direct methods in that order in the same file. Mutable or pointer
receivers, generics, interface embedding, implicit structural implementation,
and multiple inherited contracts for one method are not supported. Contract
clauses refer only to explicit parameters and the result, not to the receiver.
Runtime checks and production erasure are inherited in the same way as ordinary
contracts. Module caching is disabled for these declarations until metadata can
be preserved in declaration headers.

Project-mode `v verify` can check inherited methods when their bodies do not
refer to the receiver and otherwise meet the supported scalar subset.
Receiver-dependent methods and calls through interface values are still skipped:
the verifier does not assume the interface's contract at a dynamically
dispatched call or claim whole-interface verification.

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

The verifier attempts every function in the selected files, including unused functions.
It resolves calls between selected files and through imported modules' public functions.
Imported bodies are checked only when needed by a selected function. Callees are checked before
callers; a skipped, disproved, or unknown callee cannot supply a trusted postcondition.
Ordinary functions without postconditions return an unconstrained value to their callers.

A caller depends on the callees that supply facts to it: those with an `ensures` or `modifies`
clause or a verification policy. Its goals stay unproved while one of those callees has an
unproved goal. This also holds for a callee reached through a function without a contract. When
the caller has a policy, or any loaded file declares an integer range or a struct with an
`invariant`, the caller depends on every callee. A failed goal in any other callee fails the
run, but the goals of its callers can still be proved. So a goal reported as proved in a caller
does not mean that such a callee is free of failures; only a run without failed goals does.

For immutable [struct methods](#struct-values-and-methods), explicit scalar specializations,
functions that read interface fields, functions with read-only references and workers without
contracts, the verifier expands the body to compute the result. The goals of an expanded body are
checked again for the arguments of that call. Direct recursion uses the induction rule below.

A function's guarantee is conditional on its preconditions. Each function with `requires`
gets an additional satisfiability query. `requires false` and contradictory clauses fail;
body proofs are blocked when satisfiability is disproved or unknown. This check includes the
domains of its parameters, such as nonnegative array lengths. Calls from code outside the
checked dependency closure remain the caller's responsibility.

### Direct recursion

The verifier uses the first integer parameter in declaration order as a termination
measure for a directly recursive function. Each self-call must meet the preconditions and
pass a strictly smaller, nonnegative value for that parameter. The comparison uses the
parameter's declared width and signedness. Argument evaluation still needs to be safe.

```v shared
module properties

pub fn count(n int) int
	requires
		n >= 0
	ensures
		result == n
{
	if n == 0 {
		return 0
	}
	return count(n - 1) + 1
}
```

Here the recursive branch has `n > 0`. Once the verifier proves the decrease, it can use
the contract for `count(n - 1)` as an induction hypothesis. Calling `count(n)` instead fails
the decrease check even if the postcondition would otherwise follow. All checks must pass
before callers can rely on the result.

This rules out infinite chains of direct self-calls. It makes no guarantee about available
stack space or termination of loops.

A function without an integer parameter, such as one that walks a tree, and functions that
call each other are checked too. Such a self-call, or one call of the cycle, is an abstract
call: its result is unknown, its postconditions are not assumed, and nothing is claimed about
termination. When the callee has a `requires` clause or a range-typed parameter, the function
is skipped.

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

## Focused verification and checked builds

`v verify --only down --agent .` checks one exact root name and its proof dependencies.
Use the name printed by the verifier, including any module or target suffix. The compiler
still type-checks the source selection. A missing name fails. A successful focused run
makes no claim about unrelated functions. Reuse `--cache-dir` across edits for exact proofs.

`--agent` writes one JSON report. Check `exit_code`, `result`, `only`, `checked_names` and
`omissions` before accepting it. A successful run with allowed omissions says `partial`.
`abstract_callers` lists checked functions whose effects include unseen calls.
`goals` contains unresolved results, including the source position, description, symbolic
path and condition, SMT-LIB definitions, dependency names and typed counterexample values
when available. Input symbols connect terms to source names. The `known` list gives source
expressions for recognized assumptions along this path. Use the SMT terms to distinguish
successive values of a mutable local. Unknown results can include
blocked goals. An open goal does not by itself establish a bug.

For a proof hole, `--agent` tries the assertion without its hole label. A successful
probe supplies a replacement in `suggestion`. The hole stays unknown until you edit the
source and verify again. A false assertion can produce a counterexample. For a simple
loop guard or divisor, the verifier can also suggest a candidate invariant or nonzero
assertion. These candidates are unproved. Check them before using them.

### Checking proposed edits

`v verify --agent --repair fixed.v current.v` tries to close solver-confirmed proof holes
by removing their labels. It can insert a leading loop invariant for a single increment or
decrement toward a simple bound. For example, after `for i > 1 { i-- }`, an unproved
`assert i == 1` can prompt the suggestion `assert i >= 1, 'invariant'` even when the
verifier checked one arbitrary iteration. A countdown to zero can get a decreasing measure.
These loop assertions execute at runtime. The verifier checks the entire edited file again
and writes a new copy only after type checking and all proofs succeed. Review the copy
before replacing your source. Keep the output outside the module to avoid duplicate
definitions. An existing file is never overwritten.

To infer a contract, run `v verify --agent --only successor --infer-contracts current.v`.
For a scalar function without existing contracts, the verifier can turn leading assertions
into caller requirements and a single return expression into an equality on `result`.
It also proposes guards for simple divisors, unit increments and decrements, and addition
of two `int` parameters. For example, on a 64-bit target `return x + 1` for an `int`
requires `x < 9223372036854775807`. Review the intended input domain. A stronger
precondition can exclude the very input that exposed a defect. Inference checks the
proposal for the selected function and never applies it to the source or callers.

For a file in `vlib`, both commands type-check the proposed edit in a temporary copy of
the module with its active sibling files. The original file stays unchanged.

Both commands keep the original exit status and counts. A failing input can return 1
with a verified candidate. Inspect `edits_verified` and `repair_written`. The `edits`
array gives the file, function, kind, zero-based byte offsets `start` and `end`
(exclusive), original bytes and replacement text. Apply edits against the same snapshot
in descending offset order. A plain `--agent` run can include unverified edits.
An unsuccessful proof of the proposal records `edit_error`.

### Comparing two source snapshots

Run `v verify --agent --only pick --against old.v current.v` to compare the return values
of the same function in two independently type-checked files. The verifier checks safety
on both sides and compares the results for every positional input, including paths through
branches and local assignments. A mismatch can produce a counterexample using the current
parameter names. Both versions need matching inputs and scalar results. Inputs can be built-in
integers, Booleans, strings or immutable dynamic arrays of integers or Booleans. Both
versions see the same symbolic contents and lengths. A counterexample can report a
length without listing the elements. The comparison requires total, modeled functions without
preconditions, calls, recursion or extra symbolic inputs. It excludes I/O, shared state and
allocation. It makes no claim about performance or functions outside the selection.

Add `--preserve-contracts` to `--against` to allow preconditions and check compatibility.
For every input allowed by the old preconditions, the new function must accept that input
and return the same value. On those inputs, **every** result allowed by the new postconditions
must satisfy the old ones. This catches a deleted guarantee even when the body is unchanged.
For example, replacing `ensures result == x` with `ensures result >= 0` for nonnegative
`x` fails because the new contract permits other nonnegative results. The counterexample's
`result` is a hypothetical value allowed by the contract. Each body is also checked under
its own preconditions. Postcondition expressions must be safe for arbitrary result values.

Each of these modes takes one current file. Use them separately from builds, certificates,
partial coverage, C checks, test output and `--equivalent`.

### Generating regression tests

Use `v verify --emit-tests cases_test.v checks.v` to write a new test beside a source
file with an explicit module declaration. A failed runtime assertion or explicit panic
produces a call with the failing arguments. An equivalence failure produces an equality
assertion against the reference. The verifier writes tests without running them and still
exits with failure. Review them before running them. The JSON field `tests_written`
names the output file. It stays empty if there is no supported case. This covers direct
functions with immutable built-in integer or Boolean arguments and concrete models.
Abstract values, proof-only conditions and arithmetic warnings lack a runtime oracle.

### Tracking changes across runs

Save a report and run `v verify --agent --baseline previous.json .` after an edit.
The verifier compares `query_hashes` per checked function. The `changed_queries` list
includes new functions and functions with different solver tasks. The `removed_functions`
list shows names no longer checked, including those outside the new selection.
These are changes to proof queries. A source edit may leave the queries unchanged.
The baseline never supplies proof results or disables checking.

Run `v verify --agent --incremental .proofs .` before and after an edit. Each run
regenerates the obligations and checks their dependencies. The trusted directory stores
successful exact proof and feasibility queries separately, using the identity checks
described under `--cache-dir`. Choose one cache option. In the agent report,
`reused_functions` lists functions with all goals served by the cache.
`rechecked_functions` includes functions with any uncached or blocked goals.
Functions without solver goals appear only in `checked_names`.

Use `v verify --build ./app .` to build one project snapshot only after verification succeeds.
The command rejects focused checks, allowed skips, the C comparison mode, calls with unseen
effects and existing output paths. Output must support a hard link from the temporary directory.
This gate builds the selected sources under the same host assumptions as verification.
It does not prove the compiler, executable, external code, runtime or environment correct.
Ordinary builds continue to work without a solver.

### Stronger function checks

The following attributes request additional checks in `v verify`. They restrict functions to
a subset with immutable scalar or sequence inputs, scalar or void results, local operations,
conditional loops and direct calls with matching guarantees. An unsupported annotated root
prevents success even with `--allow-skips`. Ordinary compilation does not run these proofs.

- `@[never_panics]` requires every explicit panic to be unreachable under the preconditions.
- `@[no_io]` restricts the body and its callees to modeled computation without I/O calls.
- `@[total]` requires both guarantees and termination. It assumes sufficient stack and memory.
- `@[no_nan]` checks binary floating-point arithmetic and returned floats for NaN.
  Inputs may still be NaN, so returning an input directly can fail the check.

An invariant loop in a total function needs a leading `assert i >= 0, 'decreases'`.
This is a runtime assertion like other loop invariants. The verifier also checks that the
integer binding strictly decreases on each continuing iteration.

```v
@[total]
fn down(n int)
	requires
		n >= 0
{
	mut i := n
	for i > 0 {
		assert i >= 0, 'decreases'
		i--
	}
}
```

### Checking effects and worker lifetimes

Use `v verify --require no_alloc,no_write,no_io --only compute .` to require guarantees
on a function and every reachable callee. The list accepts the four attribute names above
and the following additional checks. A skipped function prevents success. These checks use
a conservative subset with immutable built-in integer and Boolean inputs, scalar or void
results, and no references, global storage, sequences, explicit panic or unseen calls.

- `no_alloc` excludes source-level heap allocation, including spawning workers.
  The runtime, compiler-generated temporaries and stack usage are outside this check.
- `no_write` excludes mutation after initialization, including writes to local variables.
- `isolated` allows a named worker spawned in a top-level local declaration. Workers
  receive scalar copies and have no shared mutable storage. Each handle must be joined
  exactly once on every returning path. Copies, detached workers, nested spawn bindings,
  loops and recursion are excluded. This covers worker handles only. It makes no claim
  about locks, channels, scheduler progress or arbitrary shared-memory programs.

### Local proof steps

Use a dedicated `$if v_proof ?` block for immutable scalar bindings and assertions.
Ordinary builds omit it unless you explicitly pass `-d v_proof`. The verifier checks its
expressions on the current path. Names and assumptions stay inside the block. A literal
label beginning with `hole:` leaves a goal open, even if a solver could prove it. Remove
the prefix to require a proof. Holes never establish facts for later steps.

```v
fn check_sign(x int) {
	$if v_proof ? {
		nonnegative := x >= 0
		assert nonnegative || x < 0, 'hole: sign'
	}
}
```

A proof block can check every index of an exclusive integer range. The solver chooses
an arbitrary index in the range. An empty range satisfies the assertion vacuously.
Use immutable `int` bounds, nonnegative integer literals or array lengths.

```v
fn check_indices(items []int) {
	$if v_proof ? {
		for i in 0 .. items.len {
			assert i >= 0 && i < items.len
		}
	}
}
```

Use a separate `@[total]` function with immutable scalar parameters, no result and an
`ensures` clause as a lemma. Call it as a statement inside a proof block. The verifier checks
the lemma as a dependency, checks its preconditions at the call and makes its postconditions
available to subsequent steps in the block.

### Comparing a function with a reference

Run `v verify --only optimized --equivalent reference .` to prove equality at every return.
Use matching immutable Boolean or integer inputs, in order, and a matching scalar result.
Both functions must be nonrecursive and have no preconditions or calls. The implementation
must meet the totality checks. The reference is a single expression over its parameters
and literals. It can live in a different source file in the same module.

```v
fn reference(x u32) u32 {
	return x & 3
}

fn optimized(y u32) u32 {
	return 3 & y
}
```

### Replaying finite proofs without a solver

For a small function such as `fn positive(x u8) requires x > 0 { assert x != 0 }`,
use `v verify --emit-certificate checks.proof checks.v`. Replay with
`v verify --check-certificate checks.proof checks.v`. Use the same selection each time.
Both commands require one source file with fully modeled goals and no holes or omissions.

Replay regenerates every query. An independent evaluator checks each possible input for
proof goals and finds a witness for each feasible precondition. The file records source and
query hashes, row counts and witness indices. The evaluator supports Boolean logic, integer
comparisons, addition, subtraction, multiplication, bitwise operations, extension, extraction
and conditionals. Each query can declare up to 16 input bits with intermediates up to 64 bits.
Query size, depth and total work are bounded. Unsupported or over-budget checks fail with
exit 2. This checks the generated queries and still trusts their translation from V.

### Replaying bitwise equivalence without a solver

Save just the two functions above as `masks.v`. Generate a certificate with the solver,
then check it against the same source bytes on a machine with V.

```sh
v verify --only optimized --equivalent reference --emit-certificate masks.proof masks.v
v verify --only optimized --equivalent reference --check-certificate masks.proof masks.v
```

The file must contain exactly two functions in module `main`. Each takes one to eight
parameters and returns a single expression. Use the same type throughout, either `u32` or
`u64`. Expressions can use parameters, parentheses, integer masks from 0 to 2147483647,
and `&`, `|`, `^` and `~`. Calls, shifts, arithmetic and contracts are outside this subset.

Each output bit depends only on the input bits at its position. For each row, bit zero
of the row number selects the first parameter, bit one the second, and so on. A set bit
assigns an all-ones word to that input, and a clear bit assigns zero. This covers every
input combination at each bit position, even with position-dependent masks.

The certificate records a format version, source digest, function names, word type,
parameter count and the common result for every row. Replay type-checks the snapshot
and recomputes both expressions from the V syntax tree. It checks the exact table bytes
without consulting a solver or the proof cache. A changed source or table fails with exit 2.
With `--agent`, successful replay sets `certificate_checked`. Generation requires a new file.
The parser and type checker remain trusted. This check covers source equivalence only.

## Run the verifier

Install [Z3](https://github.com/Z3Prover/z3) or [cvc5](https://cvc5.github.io/). Save one of the
examples above as `properties.v`, then run:

```sh
v verify properties.v
v verify --solver /path/to/z3 --resource-limit 1000000 properties.v
v verify --solver-kind cvc5 --solver /path/to/cvc5 properties.v
v verify path/to/module
v verify --cache-dir .vproof-cache path/to/module
```

Z3 is the default. `Z3_EXE` selects its executable; `CVC5_EXE` selects cvc5 when
`--solver-kind cvc5` is used. Otherwise the selected solver is found on `PATH`. Solvers run as
separate processes using SMT-LIB input and literal arguments, without a shell. Ordinary V
compilation does not require a solver.

Pass a directory to select its host-compatible C-backend source files, or pass individual files
to select only those files. Explicit files must also match the host C-backend selection; test
files and excluded platform/define suffixes are rejected so the compiler cannot omit a proved
source from its check. Unsupported declarations such as unions do not prevent independent
functions from being checked. Unsupported functions are listed with source locations and
reasons; callers of skipped functions are skipped too. Nothing from a partially translated
function is retained as a proof. Top-level script execution is reported as an unverified entry;
imported modules containing it cannot supply verified contracts. Top-level conditional
declarations and duplicate declarations remain skipped. See [target-specific
code](#target-specific-code) for `$if` statements and declarations that differ by file suffix.
C function prototypes such as `fn C.puts(s &char) int` have no V body and are not counted as
functions; a call to one that the verifier does not model skips its caller.

The V compiler type-checks snapshots of the same selected source bytes and modeled dependency
files. Individual file inputs do not include unselected siblings. Import resolution uses the
compiler's module lookup rules, and modeled imported modules are copied into the snapshot.
`VFLAGS` is cleared; custom targets and defines are outside the current command's proof model.
The discovery parser preserves compile-time syntax rather than executing it. The compiler
check uses normal V semantics, including ordinary compile-time processing in skipped code.

Partial coverage exits with status `3` by default. `--allow-skips` permits status `0` when the
checked subset succeeds and at least one selected function was checked; the skip list remains
visible.
An entirely skipped selection never succeeds, even with that option.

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
overflow at the minimum integer divided by minus one, and supported integer casts preserve their
value. A function with a result must also return on every path.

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

## Array and string bounds

Immutable scalar arrays, fixed arrays with numeric lengths, and strings can be parameters.
The verifier tracks their lengths and elements. Every indexed read requires a nonnegative
index smaller than the length, including reads inside contracts. String indexing operates
on bytes, as in V. Conditions and short-circuit operators can establish the bound:

```v shared
module properties

pub fn read(values []int, index int) int
	requires
		index >= 0
		index < values.len
	ensures
		result == values[index]
{
	return values[index]
}
```

Counterexamples report lengths, scalar indices, and observed element values; they do not dump
an entire symbolic array.

### Mutable local arrays and strings

```v shared
module properties

pub fn update() {
	mut values := []int{len: 2}
	values[1] = 3
	saved := values.clone()
	values[1] += 1
	values << 5
	assert saved[1] == 3
	assert values[1] == 4
	assert values[2] == 5

	mut text := 'v'
	text += 'é'
	assert text.len == 3
	assert text == 'vé'
}
```

Indexed writes have the same bounds checks as reads. Compound updates also check arithmetic
safety. Start a mutable dynamic array with an array literal of scalars, an initializer such as
`[]int{len: n, cap: m, init: v}`, or a dynamic array's `.clone()`. A length or capacity must
not be negative; `[N]T{init: v}` fills a fixed array. The elements are unknown when `init` uses
`index` or calls a function, and it is then checked for one arbitrary element. Reassignment
follows the same rules. Fixed arrays support element updates and
copies of the same shape.

For a scalar array, `a << x` appends one scalar and `a << b` appends every element of
an array `b` of the same type as `a`. The verifier tracks the new length and keeps the
contents when `b` has a known length of at most 16 elements.
When you append a list of integer or decimal literals directly to a plain
`[]f32` or `[]f64`, the verifier rounds each value to the destination precision.
Individual literals can have signs and parentheses. For example, after
`mut a := [f32(0)]` and `a << [(-16777217.0), 0.25, 16777217]`, it can prove
`a.len == 4`, `f64(a[1]) == -16777216.0` and `f64(a[3]) == 16777216.0`.
Parentheses around the entire list can change its storage width, so the
verifier does not assume this conversion for `a << ([16777217.0, 0.25])`.

For `mut rows := [[1], [2]]`, both `rows << [3, 4]` and `rows << []int{}` add one row.
The same rule applies to a cloned slice of a fixed array of rows.

For arrays of sum types, a matching array variant takes precedence. With
`type Flag = []bool | bool`, appending `[true, false]` to `[]Flag` adds one element.
With `type Item = []int | bool`, the same literal adds two elements to `[]Item`.
An explicitly typed `[]Flag{}` adds zero elements to `[]Flag`, since the source
already has the destination's element type.
The verifier recognizes these cases for sums of builtins and their dynamic arrays,
including after cloning a slice of `[1]Flag[false]` or `[1]Flag{init: false}`.
The verifier uses the declaring file's imports for both `items.Item` and a bare `Item`
introduced by `import items { Item }`. If a top-level `$if` selects the type declaration,
controls a selective import or gives one import name different targets, the verifier
allows both lengths. It also allows both when a variant is an alias.

With `interface Entry {}` and `mut a := []Entry{}`, the literal in
`a << [true, false]` takes its element type from `a` and adds two entries.
Given `flags := [true, false]`, `a << flags` adds the array as a single entry,
and `a << ...flags` adds its two elements. Even `a << []bool{}` adds one entry.
These append counts also apply to `[]View` for `type View = Entry`, and to
`flags := Flags([true, false])` for `type Flags = []bool`. A named matrix such as
`rows := [[true], [false]]` contributes one entry in `a << rows`.
The verifier counts the elements inside a literal too. For example,
`a << [...flags, false]` adds three entries. Both `a = flags` and
`a = [true, false]` replace the contents of `a` with two entries.
When assigning literals to several arrays at once, each array keeps its own
element type. This also applies to arrays of sums. For `type Flag = []bool | bool`
and `mut b := []Flag{}`, `b = [true, false]` sets the length to two, and a
subsequent `b << [true, false]` increases it to three.

The verifier also tracks these lengths after cloning a slice of a fixed array of
`Entry`. It leaves the stored values unknown. When a type alias, a conditional
declaration or a generic function makes the append count uncertain, the verifier
allows either count.

For a local dynamic array, the C backend saves the index in `a[p.x] = f(mut p)` before
calling `f`. The verifier uses that index for a direct call with simple arguments, so
changing `p.x` in the call does not redirect the write. The same rule applies to
compound integer updates, including bitwise operations, shifts, division and remainder.
For `f32` and `f64` elements, `+=`, `-=`, `*=` and `/=` also use the saved index.
The verifier still checks the shift count or divisor returned by the call.
For `[]string`, both `=` and `+=` use the saved index. String contents remain unknown,
so the verifier can still report that the result of concatenation might be too large.
For dynamic arrays of structs, plain assignment uses the saved index for bounds checks.
This also applies when the element type is an alias of a struct.
The verifier tracks the length but leaves the written element's fields unknown.
When replacing a row of a dynamic array such as `[][]int` or `[][2]int`, the verifier
checks the original index against the outer length. This also applies to `[]Row` when
`Row` is an alias of a dynamic or fixed array. The new row's contents are unknown.
For an outer array selected by `if` or `match`, the verifier checks the saved index
against the length of the chosen array. One branch can use a typed initializer
such as `[][]int{len: 2}` and another an inferred literal such as `[[1], [2]]`.
When writing directly to a fixed outer array, the call can run first. This applies
to both `[a, b]!` and explicitly typed literals such as `[2]int[1, 2]`.
Slicing a fixed array of rows produces a dynamic array. For example, after
`mut rows := source[1..].clone()`, the verifier checks the saved index against
`rows.len`, which is one less than `source.len`.
In `a[i] = f(mut a)`, the saved index must still fit the array after the call.
Similarly, `a << f(mut a)` appends to the array left by `f`.

For a local, unshared `[]int`, the verifier follows the order of built-in
`pop()` calls in stores such as `a[a.pop()] = a.pop()`. The first call supplies
the index and the second supplies the value. The store checks the index against
the length left by both calls. With `+=`, `-=` or `*=`, the operation also
checks and reads the old element before evaluating the right operand.

C leaves the order of other operands open. In `p.x + f(mut p)` or `g(p.x, f(mut p))`,
one compiler can read `p.x` before the call and another after it. Similarly, the read
in `a[f(mut a)]` can use the length from either side of the call. An operand has an
unknown value when a call in another operand can change it. A check of such an operand
must hold in both orders. In `10 / p.x + f(mut p)`, the verifier must prove that `p.x`
is nonzero before the call and for any value after it. The
precondition of `needs(p.x)` in `needs(p.x) + f(mut p)` is checked for both too. When such an
operand can leave the function, or its checks differ after the call, the goal `value does not
depend on the evaluation order` is reported, which is never proved: evaluate the operands in
statements of their own. The divisor of `n / 2` is the same in either order. What `needs` ensures
about `p.x` is not assumed after such an expression. Nothing that one operand establishes, such as
the postcondition `n != 0` of `needs(n)`, is used to check another one, as in `needs(n) + 10 / n`.
The same holds for a struct literal that lists its fields in another order than their declaration,
or that has an array or map literal in a field, which V builds first.

Mutable string variables support reassignment, `+` and `+=`. Concatenation checks that the
length and trailing zero fit in an `int`. Indexing and iteration read UTF-8 bytes.
In `for i, c in s`, the loop checks the current `s.len` and reads `s[i]` at the start
of each iteration. If the body reassigns `s`, the next iteration uses the new string
at the next index. Shortening the string can end the loop and extending it can add
iterations. When the length changes, the verifier uses the remaining loop expansion
budget to check the successive bounds.

A loop over a string literal visits its bytes in order. In `for i, c in a + b`, V
concatenates the strings once before the loop. The first byte of a nonempty `b` has
index `a.len` in the joined string. Reassigning either operand in the body leaves the
joined bytes unchanged. Parentheses around the iterable preserve how V reads it.
For example, `(a + b)` still captures the concatenation and `(s)` still reads the current
value of the variable `s` on each iteration.

A loop over a checked string slice also captures its bytes before the first iteration.
In `for i, c in s[1..]`, the first byte has index `i == 0` and value `s[1]` from before the
loop. Reassigning the source or changing a bound in the loop body leaves the captured
bytes unchanged.

In `for i, c in if flag { a } else { b }`, V selects a string once before the loop.
The same applies to a `match` expression that returns a string. Only the selected branch
runs, so a slice in that branch needs to be in bounds only when the branch is taken.
Changing the condition or reassigning either string in the loop leaves the selection
unchanged. If the body might write to shared storage, the verifier keeps the selected
length and treats the bytes as unknown.

Equality and inequality are exact when one byte length is known and at most 256 or both
operands are ordinary string literals. Otherwise,
the solver can disprove equality by finding a length difference or any in-bounds byte that
differs. This lets it prove, for example, that `s[..] == s`. Different lengths or different
first or last bytes also establish inequality.

String ordering (`<`, `<=`, `>`, `>=`) compares unsigned bytes. The first differing byte
decides the order. If one string is a prefix of the other, the shorter string sorts first.
The verifier checks ordering exactly when either operand has a known length of at most
256 bytes, when both are ordinary literals, or when both refer to the same byte sequence.

For other strings, the verifier can use ordering in contracts and assertions. It considers
where the common prefix could end, either at a differing byte or at the end of a string.
It checks agreement at the first and last bytes of the prefix and at tracked positions
read by the program. A difference at an unchecked position can leave the order unproved.
The comparisons respect equality and transitivity, so `a < b && b <= c` proves `a < c`.
Repeated ordering comparisons of the same values share one entry in the symbolic
comparison limit below. After that limit, ordering new pairs gives an unknown result in
function bodies and is unsupported in contracts and constant initializers.

Repeated comparisons of the same symbolic string values agree even when the operands
are reversed. Equality is transitive, so `a == b && b == c` proves `a == c`. Two strings
that both differ from a third can still be equal to each other.

Equality and ordering chains can include literals. For example, `a == b && b == 'abc'`
proves `a == 'abc'`, and `a <= 'abc' && 'adc' <= b` proves `a < b`. The verifier orders
literals by their decoded bytes, so `'abc'` and `'a\x62c'` have the same value.

Per function, the verifier links up to 256 exact byte comparisons to symbolic chains,
including comparisons between two fixed-length slices. Equality and ordering share this
limit. Comparisons between two ordinary literals do not count toward it. Further exact
comparisons still check every byte, but the verifier may miss a connection to another
comparison.

The verifier also checks positions read from either string. For example, if `a[i] != b[i]`
then `a != b`, and if `a == b` then `a[i] == b[i]` at any checked index. To bound the work,
the verifier tracks up to 256 byte reads, 256 symbolic string comparisons and 256 links
between them per function. Beyond these limits, or when the program never reads a differing
interior byte, inequality can remain unproved.

An `if` expression can choose between strings. A symbolic byte lookup can expand up to 256
concatenations and conditional choices, counting reused parts each time.
A string slice such as `s[1..3]`, `s[..n]` or `s[i..]` checks that its bounds are not
negative, in order and at most the length, and reads the same bytes. The verifier keeps
the slice length when both bounds are known. An omitted lower bound is zero. An omitted
upper bound uses the source length when known. For example, if both strings have at least
five bytes and `a[2] != b[2]`, the verifier can prove `a[1..5] != b[1..5]` by comparing
all four bytes. The same 256-byte limit applies to exact slice comparisons.

A slice written as `s#[i..j]` of a string or an array has no checks. Its result is at most
as long as `s`.

The branches of an `if`, `match` or `or` that gives a value can run statements and calls, and the
value can be a number, a string, a struct or an opaque value. A `match` over an enum without `else`
gives an unknown value for a subject outside the members, which a cast can produce.

The verifier tracks lengths and contents across branches, loop iterations and deferred blocks.
Two names of one array, as after `mut b := unsafe { a }`, can both be mutable. When the verifier
cannot identify the affected cells, it treats a direct write as a write by unseen code.
It keeps array lengths unless the write can change them and forgets the elements of exposed
arrays and strings. String byte writes
such as `s.str[i] = b` in `unsafe` forget the bytes too. Array mutation inside value branches is
skipped; a string variable can get a new value there.

A checked slice `part := a[lo..hi]` of a fixed array copies the selected elements into a
dynamic array. For scalar elements and bounds without side effects, the verifier relates
`part[i]` to the value of `a[lo + i]` at the time of the copy. Later writes to either array
leave the other unchanged. The bounds and index can be symbolic.

For a named dynamic array of scalars, the verifier relates `part[i]` to `a[lo + i]`
at the time of slicing. The bounds and index can be symbolic. Use side-effect-free
bounds and put the slice directly on the right of `:=`.

Outside `unsafe`, V copies the selected elements if either binding is mutable.
For example, after `mut a := [1, 2, 3]` and `part := a[1..]`, setting `a[1] = 9`
leaves `part[0] == 2`. A write to `mut part := a[1..]` likewise leaves `a` unchanged.
The verifier also tracks built-in copies such as `a[1..].clone()` and `part.clone()`.
When slicing a copy again, a read uses the values at the time of the second slice,
including any intervening writes.

Two immutable bindings can share storage. For example, `tail := part[1..]` can
share `part`'s buffer. In the example above, both use the copy, so writing to
`a[2]` leaves `tail[0] == 3`. The verifier keeps these values across an indexed
write or append to a separate local scalar array when it can identify both buffers
and the operands have no side effects. The index and the stored or appended value
can use built-in integer arithmetic. For example, with `i := 1`, both
`a[i + 1] = tail[0] + 5` and `a << tail[0] + 2` leave `tail[0] == 3`.

Parentheses or `unsafe` around the slice expression can leave the buffer shared.
For example, given `mut a := [1, 2, 3]` and either `part := (a[1..])` or
`part := unsafe { a[1..] }`, setting `a[1] = 9` makes `part[0] == 9` and leaves
`part[1] == 3`. A clone taken before the write still contains `2` and `3`.
The verifier follows direct indexed writes with side-effect-free operands while
it can identify the source array and the slice's offset. This also works for
nested slices and for branches that preserve the same relationship.

Inside an `unsafe` block, a direct slice declaration also shares the buffer.
For a mutable view such as `mut part := unsafe { a[1..] }`, the verifier follows
indexed writes in both directions while it can identify the same local buffer
and the exact source of the view. Given `mut a := [1, 2, 3]`, `part[0] += 5`
sets `a[1]` to `7`, and then `a[2] = 9` sets `part[1]` to `9`. The verifier
checks each index against the length of the array being indexed.

An append can move the source to a new buffer. A plain array literal starts
full. With `mut a := [1, 2, 3]` and `part := (a[1..])`, appending `a << 4`
before setting `a[1] = 9` leaves `part[0] == 2`. With
`mut a := []int{len: 3, cap: 4, init: 2}`, the same append fits exactly, so
the write also sets `part[0]` to `9`.

The verifier tracks unused slots for local scalar arrays initialized with a
plain literal or literal sizes. It accounts for single elements and small
known batches with side-effect-free operands. When sharing becomes uncertain,
the verifier keeps the slice's length and treats its elements as unknown.

The built-in `a.pop()` leaves a saved slice intact. When a managed local array
has outstanding slices, the runtime detaches the shortened array. For example,
after `mut a := [1, 2, 3]`, `part := (a[1..])` and `a.pop()`, setting `a[1] = 8`
and appending `9` leave `part[0] == 2` and `part[1] == 3`. The verifier requires
known storage and an intact array header to track this separation.

For a local scalar array with an independent header, a direct assignment to
`a.offset`, `a.flags` or `a.cap` preserves known elements of the array and its
views when the right-hand side has no side effects. For example, after
`unsafe { a.offset = 0 }` on an array literal, `a.pop_left()` still returns
the original first element. Changing `a.offset` or `a.flags` can prevent the
verifier from tracking whether a later write reaches a view. Assigning to
`a.data` or `a.element_size` makes the element values unknown. Assigning to
`a.cap` discards the known spare capacity. The verifier leaves the new capacity
after growth and the result of reading `a.cap` unknown.

If a pointer holds the address of a local scalar array's header, a direct
assignment to `offset`, `flags` or `cap` with a side-effect-free right-hand
side still preserves that array's length. The verifier can use this length
to check a subsequent index or pop. It can lose track of the elements and
of the length after a call that might resize the array.

The verifier also tracks the new length after an append with a side-effect-free
operand, even when a local scalar array has both a writable view and a pointer
to its header. Starting with `mut a := [3, 7]`, `mut part := unsafe { a[..] }`
and `ptr := &a`, the appends `a << 11` and `a << [13, 17]` leave `a.len == 5`
and `part.len == 2`. The verifier can check the bounds of `a[4]` while leaving
the element values and reads through `ptr` unknown.

If `unsafe` code assigns directly to `src.data` or increases `src.len` on
an empty array without allocating storage, the source pointer may be `nil`
even when `src.len > 0`. The runtime skips a bulk append from a `nil` pointer.
The verifier allows `a << src` to add either zero or `src.len` elements when
the pointer could be `nil`.

For a direct write to `a.len` with a side-effect-free right-hand side, the
verifier checks that the new length is nonnegative and uses it for later
bounds checks, even after `ptr := &a`. It also tracks `a.len++` and `a.len--`.
For example, shortening a four-element array with `unsafe { a.len = 2 }`
makes `a[2]` out of bounds. A saved view keeps its own length. A successful
built-in `pop()` or `pop_left()` then reduces `a.len` to one. The verifier
leaves exposed element values unknown and does not check that a new length
fits the allocation.

Reassigning a local array to a fresh literal, an initializer such as
`[]int{len: 2, init: 5}` or a built-in clone also leaves a saved slice on
the old buffer. The verifier tracks these replacements when the operands
have no side effects. If just one branch replaces the array or calls `pop()`,
later indexed writes reach the slice only on the path that kept the original
buffer. For example, after `part := (a[1..])` on `[1, 2, 3]`, executing
`if flag { a.pop() }` followed by `a[1] = 9` gives `part[0] == 2` when
`flag` is true and `part[0] == 9` otherwise.

The verifier also tracks writes made inside the branches. A saved slice
keeps any writes made before its branch detached the array. A view taken
after the branches rejoin shares the selected buffer, so an indexed write
reaches that view on either path. If both paths then execute a built-in
`pop()`, the shortened array separates from all these views. This requires
known managed buffers on both paths and an intact header.

A local declaration or reassignment such as `a = [...part, 6]` copies the
current elements of `part` into a new buffer and puts `6` at index `part.len`.
Even `a = [...a]` leaves existing slices on the old buffer. The verifier
tracks one leading spread of a named dynamic array of integers or Booleans,
including a saved slice. The remaining items can be plain literals or local
variables of the element type. The source and destination must have matching
element types. If an inferred element type could hide a custom array method
on an alias such as `[]Score`, the verifier leaves the spread abstract.
For a symbolic length, it checks that the extra items fit within the range
of `int`.

The built-in methods `a.first()` and `a.last()` require a nonempty array. The verifier
checks this at each call on a modeled array. For tracked scalar elements, it reads
the stored value at index zero or `a.len - 1`, even if the array has a custom getter.
Each read from a string array gives a fresh string.

The built-in `a.pop()` also checks that the array is nonempty, even when you
discard its result. For a mutable local array of integers, Booleans or floating-point
values, the verifier reads the old last element, reduces the length by one and keeps
the remaining elements. For a string array, it tracks the shorter length and returns
a fresh string. It leaves the effects of a call on a potentially shared array header
or an array of records abstract.

The built-in `a.pop_left()` checks for a nonempty array even when you discard
the result. On a mutable local array of tracked scalars, it returns the first
element and shortens the array by one. For example, after
`mut a := [3, 7, 11]` and `x := a.pop_left()`, the verifier proves `x == 3`,
`a.len == 2` and `a[0] == 7`. If only one branch removes the first element,
the verifier can track which element comes first when both branches keep
the same underlying data.

A live slice saved before `pop_left()` keeps its original start and length.
For example, save `part := (a[..])` before removing `3` above. Then `a[0] = 9`
changes `part[1]` to `9` and leaves `part[0] == 3`. The verifier follows these
writes while it can identify the shared buffer and the offsets. Removing the
first element reduces length and capacity together, so the same number of
appended elements will still fit.

For a writable view such as `mut part := unsafe { a[..] }`, the verifier
tracks direct indexed writes in both directions while the buffer and offsets
are known. Starting with `mut a := [3, 7, 11]`, save this view and call
`a.pop_left()`. Now `part[1] = 9` sets `a[0]` to `9`. Calling `part.pop_left()`
removes `3` from the view alone. Both arrays now start at `9` and have length
two. If the array header itself may be shared, the verifier keeps the
call's effects abstract.

Calling `a.pop()` at this point returns `11` and leaves `a` with just `9`.
The shortened array has its own buffer, so `part[0] = 6` leaves `a[0] == 9`.
The same separation occurs if you call `pop()` on the writable slice.
The verifier tracks this when a live slice identifies the shared managed
buffer. Copying an array header alone does not establish that separation.

Even if the verifier loses track of the buffer, it can still follow the
length of each independent local array. Both `pop()` and `pop_left()` shorten
only the receiver and return the removed element when its value is known.
After a write through a possible alias, the verifier keeps the lengths but
treats any elements that might have changed as unknown.

For `type Values = []int`, the verifier tracks a fresh array created with
`Values{}`, `Values([])`, `Values{len: 2, init: 7}` or `Values([1, 2])`. In the last case,
the built-in `pop()` returns `2` and leaves `[1]`. An alias can define or inherit
its own `pop()`, so the verifier checks which method runs before applying this rule.

For a nonempty list of numeric literals, a direct array alias supplies the element
type even when the name is qualified or imported. With `type Bytes = []u8`,
`main.Bytes([1, 255])` stores two bytes. With `type Samples = []f32`,
`main.Samples([16777217.0])` stores the rounded value `16777216.0`.
The C backend can retain the original width of the literal through a second
alias, with extra parentheses around the list, or with a `callconv` attribute.
For types in `main`, V can also find this attribute on a same-named type in an
imported module. When the widths can differ, the verifier leaves indexed reads
unknown because direct indexing can use the declared width.

Built-in `pop()` and `pop_left()` use the stored element size and shorten the
array by one. Given `type More = Bytes` and `mut a := More([1, 255])`, the verifier
proves `a.len == 1` after `x := a.pop()`. On little-endian hosts it also proves
`x == 255`. The first byte of each stored integer holds its low eight bits.
This rule applies to a fresh local byte array alias initialized with bare integer
literals from 0 to 255, before a possible write or escape. Otherwise the verifier
still knows the result is a `u8`. For lists of up to 16 elements, successive pops
can use either end. In the example above, a following `a.pop_left()` returns 1.

For an array alias parameter or a local initialized with a fresh alias constructor,
the verifier can use a method's single unconditional return. The method must take
no arguments beyond the receiver and return an `int` literal, a `bool` literal or
the receiver's `len` as an `int`. For example, `fn (mut a Values) pop() int { return 9 }`
returns `9` even on an empty `Values` and leaves its length and elements unchanged.
This also works for an inherited method. A closer override takes precedence.
If the body also modifies the receiver, the verifier leaves the result and
the new receiver value unknown.

For a direct local alias of a scalar array, the declaration determines how
the C backend handles indexed reads and writes. With `mut a := Values([1, 2])`,
`a[i]`, `a[i] = x` and `a[i] += x` use the underlying array and its bounds checks.
With `mut a := Values{len: 2, init: 7}`, reads can call `Values.[]` and writes can
call `Values.[]=`. Reassigning `a` does not change this choice.

For a local declared with a named initializer or a parameter of type `Values`,
a custom getter receives the key without a built-in bounds check. For example, with
`fn (a Values) [] (i int) int { return i }`, the verifier can prove
`a[6] == 6` even when `a` is empty. The verifier evaluates the key once.
For an `int` key, it can use a single unconditional return of the key,
the receiver's `len` or an `int` or `bool` literal. With a more complex body
or uncertain dispatch, the verifier leaves the result unknown or skips
unsupported calls, including getters that return buffers. If a call can resize
the array, its length becomes unknown. A copy made before the call keeps its
own length when only the original header can change.

For a plain assignment `a[i] = x` that calls a custom setter on a named
initializer or a `mut` alias parameter, the key need not be in bounds.
The verifier checks both arguments. For example, `a[6] = values.pop()` still
requires a nonempty `values`, even when the setter ignores both arguments.

When `Values` defines both operators, a compound assignment such as `a[i] += x`
can use the getter result as the left operand and pass the sum to the setter.
The verifier supports an `int` key and value when the getter simply returns the
key, the receiver's length or an `int` literal. It evaluates the key and right
operand once each, without requiring the key to be in bounds. Even an empty
setter requires the sum to fit in `int`.

In `a[a.pop()] += a.pop()`, the C backend saves the key before the second
call to `pop()`. The verifier checks the second call against the shortened
array. For a one-element array, the first pop succeeds and the second fails.
The verifier still checks for order dependence when the right operand can
run earlier, as with an `if` expression. The getter itself can read the
receiver's length before or after a call on the right.

For both forms of assignment, a known empty setter preserves the array's
length, elements and shared views after the arguments have run. If the alias
defines a getter, subsequent indexed reads still call it.
For other custom setters, including those on arrays of a local element type,
the verifier leaves the resulting length and contents unknown and forgets
the contents of shared views. If dispatch is uncertain, the verifier checks
the possible built-in store for a plain assignment without assuming its bounds
hold for subsequent statements. It skips compound assignments when it cannot
resolve a possible custom getter.

Casting an existing array can share storage with the original. Use a direct,
unqualified alias for `Values{}`. The verifier leaves elements unknown when a
qualified or chained initializer may omit the element size. A bare `[]` inside a cast
gets its element type from the alias. For example, with `type More = Values`,
`mut a := More([])` followed by `a << 7` establishes `a[0] == 7`.

In a literal assigned or appended to an array of empty interfaces, each spread uses
the source length when V evaluates it. If `nums` starts with two integers,
`[...nums, nums.pop()]` contributes three entries. Starting from the same two
integers, `[nums.pop(), ...nums]` contributes two. Store the result of `pop()` in
a separate statement when an assertion also reads the array's length.

For `interface Entry {}` and `type Items = []Entry`, `mut a := Items{}` starts
empty. Appending `[]bool{}` adds one entry, while appending another `Items` array
adds its length. The declared destination affects how V infers a literal's type.
For `mut a := []Entry{}`, `a << [true, false]` adds two entries. For `mut a := Items{}`
or a mutable `Items` parameter, the same append adds one entry holding the whole
Boolean array. The verifier also counts one entry for a nonempty list of integer,
float or ordinary string literals of one kind. To add two entries to `Items`, write
`a << [Entry(true), Entry(false)]`. The count can remain unknown in generic code
or when an alias in another module makes the element type ambiguous.

Printing `a.len` with a built-in print function preserves the facts about `a`,
including when `a` is a mutable array parameter.

In a fixed array literal `[N]T[...]`, the verifier converts each scalar to `T` on storage.
For example, `[1]f32[16777217.0]` stores `16777216.0`, and incrementing the element of
`[1]u8[255]` triggers an overflow check.

For inferred floating-point array literals, `[1, 0.25]` stores two `f64` values.
In `[0.1, f32(1)]`, the decimal rounds to `f32` on storage. An explicit `f64` element
makes the array `[]f64` even when another element is `f32`. If the verifier cannot
determine the precision or the elements can interact through side effects, it keeps
the length and leaves the values unknown.

For integer, Boolean and floating-point arrays, the verifier checks `x in values`,
`x !in values` and `values.contains(x)`. It tracks the first match with `values.index(x)`
and the last with `values.last_index(x)`. Both methods return `-1` when the value is absent.
The search requires side-effect-free operands and built-in equality. Integer array
searches require a value-preserving conversion.

When searching a floating-point array, integer values and decimal literals convert to
the element precision. An `f32` search value widens exactly for an `f64` array. For a
named `f32` array, a plain `f64` variable can match only if its value is representable
as `f32`. For example, if `a := [f32(0.1)]` and `x := 0.1`, then `a.contains(0.1)` is
true and `a.contains(x)` is false. V stores a parenthesized variable, a negated
variable or the result of `+`, `-`, `*` or `/` in an `f32` temporary before the search.
Thus `a.contains((x))` and `a.contains(x + 0.0)` are both true. The conversion happens
after evaluating the expression. Prefer `a.contains(f32(x))` to make the conversion
explicit, since `v fmt` can remove parentheses.

The subscript can also affect precision. With the same `a`, let `b := [0.1, 0.1]`
and `i := 0`. V compares `b[i]` directly as an `f64`, so `a.index(b[i])` returns `-1`.
For `a.index(b[i + 1])`, V stores the element in an `f32` temporary and finds it at
index zero. An explicit `f64(b[i + 1])` keeps the full precision. The verifier checks
the source index bounds in each case. It may leave search results unknown when it
cannot determine the comparison precision.
Both signs of zero match each other. A NaN matches nothing, including another NaN.

With a known upper bound of at most 16 elements, the verifier compares each element.
It retains small exact lengths across appends. If branches select arrays of different
lengths, only the selected elements count.
Membership directly in a literal such as `x in [1, 2, 3]` is checked separately.

For larger arrays and runtime lengths, a successful search requires an in-bounds index
whose element equals `x`. The verifier uses reads and writes to identify matches, so it
can prove `values[i] in values` after checking the index and ruling out NaN for a
floating-point element. If `x !in values`, a later
read from the same array state must differ from `x`. If `values[i] == x` at a checked
index, the first match is at or before `i` and the last is at or after `i`.
Writes produce a new array state.
The verifier keeps up to 256 earlier cell observations per function. It can still report
a counterexample if the only match is in a cell it has not tracked.

Successful bounds proofs do not currently remove runtime checks. Such an optimization needs
a compiler-integrated proof artifact tied to the exact source, dependencies, target, and build
options. This command does not enable `direct_array_access` or change ordinary build output.

### Local maps and fallible calls

```v shared
module properties

pub fn find(key int) ?int {
	values := {
		1: 7
	}
	value := values[key] or { return none }
	return value
}

pub fn require_value(key int) !int {
	value := find(key) or { return error('missing') }
	return value
}

pub fn check(key int) {
	value := require_value(key) or { 0 }
	assert key != 1 || value == 7
	assert key == 1 || value == 0
}
```

An ordinary missing-key read yields zero or `false`. A guarded lookup such as
`if value := values[key] { ... }` or a lookup with `or` tests presence, so a stored zero
still takes the success path. The verifier tracks `in`, `!in`, `.len`, indexed reads and
writes, including overwrites through equal symbolic integer keys.

Start with a map literal or an empty typed map. Keys must be `int` expressions or unescaped
string literals. Values must be integers or Booleans. A map with other keys or values, such as
`{ 'a': [1, 2] }` or `seen[name] = 1`, is opaque: the entries are checked and reads are unknown.
Each local map supports up to 64 entries and writes combined, counting both sides of a branch
and unrolled iterations. A function that goes beyond this, or changes a map in a loop that is
checked for one arbitrary iteration, is checked with maps whose contents are unknown.

Functions returning `?T` or `!T` can return an integer or Boolean payload. They can also return
`none` or `error('message')`, respectively. Handle a direct call with an `if` binding, an `or`
block, or a matching `?` or `!` inside another fallible function. An `or` block can run
statements before its fallback expression, and can end in `return`, `break`, `continue`,
`panic(...)` or `exit(...)` instead. Only the failure path evaluates the fallback. Propagation
checks deferred assertions on the failure exit. In a handler or `else` branch, `err` is the
callee's `IError`, an opaque value: `return err` in a `!T` function fails, `err.msg()` is an
abstract call and `'${err}'` runs its `str` method like an abstract call. `f() != none` of an
option call is its success. The verifier skips fallible parameters and contracts on fallible
functions.

`a.filter(e)`, `a.any(e)`, `a.all(e)`, `a.count(e)` and `a.map(e)` with an expression over
`it` check the expression once for an arbitrary element of the array's type, which covers every
element; the result is a fresh Boolean, count or opaque array. When the expression changes
something, as in `a.map(f(mut p))`, it is checked like a loop with one arbitrary iteration.

A database query `sql db { ... }` is unseen code with an unknown result. Its operands are checked
when they are names, fields or literals; a query with calls or arithmetic is skipped.

## Check an emitted C function

Save this example as `mix.v` and run `v verify --check-c-backend mix.v`.

```v shared
module main

fn mix(x u32, y u32, z u32) u32 {
	return (x ^ y) & ~z
}
```

The verifier asks the standard C backend to print the function from the checked source
snapshot. It reads the return expression using C operator precedence and asks the solver
whether any inputs make the V and C results differ. A mismatch produces a counterexample.
The query also works with `--emit-smt` and `--cache-dir`.

Use one file in module `main` containing just one function. The parameters and result must
all be `u32` or all be `u64`. Use at least one parameter and a single return expression built
from parameters, parentheses, `~`, `&`, `^`, `|`, `+`, `-` and `*`. For example,
`(x & y) + (x ^ y)` also requires a separate source overflow proof.
The check accepts source expressions up
to 64 levels deep and emitted expressions up to 256 tokens. Contracts, other statements,
renamed symbols and unrecognized C output are unsupported. A requested check that cannot
be performed fails even with `--allow-skips`.

This proves equivalence of the two expressions under the standard unsigned type widths.
It assumes the printed function and type definitions match the generated translation.
It does not check preprocessing, linking, machine code or the rest of the compiler.
The command stops at C source generation without running the user program.

## Supported verification subset

| Area | Supported |
| --- | --- |
| Files | Selected files or module directories, plus called imported functions |
| Types | `bool`, `int`, `uint`, `isize`, 8/16/32/64-bit integers, `rune`, `f32`, `f64` |
| Float arrays | `f32` and `f64` elements in arrays and array fields, zero `+0.0` |
| Generics | One explicit scalar type argument, scalar arguments and result |
| Interfaces | Read-only fields and statically resolved zero-argument methods |
| Inputs | Immutable scalars, plain structs, scalar arrays, fixed arrays, strings |
| Mutable inputs | `mut` plain structs and scalar arrays, including receivers |
| Other types | Opaque parameters, fields, results, payloads and array elements |
| Contracts | `requires`, `ensures`, implicit `result` or named scalar return slots |
| Calls | Direct recursion, cross-file calls, public contracts, abstract calls |
| Locals | Declarations, optional `mut`, assignments, `++`/`--`, multiple-return destructuring |
| Arithmetic | `+`, `-`, `*`, `/`, `%`, unary `+` and `-` |
| Bitwise operations | `&`, `\|`, `^`, unary `~`, `<<`, `>>`, `>>>` |
| Comparisons | `==`, `!=`, `<`, `<=`, `>`, `>=` |
| Boolean operations | `!`, `&&`, `\|\|`, including short-circuit guards |
| Conversions | Integer casts with value-preservation obligations, `bool` to integer |
| Containers | Bounds checks, local updates, appends, concatenation, string and array results |
| Maps | Local scalar values, int or literal string keys, membership, reads and writes |
| Options and results | Scalar, void and opaque payloads, handlers and propagation |
| Constants | Lazily checked supported scalar and array initializers |
| Compile time | Type sizes, statement `$if` for the host target, target-specific files |
| C interoperability | Standard C `abs` and GCC/Clang `clz`, `ctz` and `popcount` builtins |
| Inline assembly | AArch64 `mul`, `umulh`, `adds` and `adc`; `asm volatile` as unseen code |
| Unsafe code | `unsafe` blocks of supported code, scalar reinterpretation `*unsafe { &T(&x) }` |
| Enums | Literal members, `.member` in typed contexts, `@[flag]`, matches without `else` |
| Type aliases | Aliases of scalar, string and array types, as `type Duration = i64` |
| Alias resolution | Each alias and abstract result type resolves in its declaring module |
| C translation | Optional equivalence check for a single unsigned expression function |
| Control flow | `if`/`else`, conditional values, integer `match`, blocks, returns, `panic` |
| Loops | Bounded literal and symbolic ranges, immutable arrays and conditional loops |
| Loop jumps | `break` and `continue` in expanded loops, also of a labelled outer loop |
| Defer | `defer` in function bodies and nested blocks |
| Function literals | Bodies with captured values, checked where they are written |
| Structs | Scalar, string, fixed array and nested struct fields, literals, updates |
| References | Local addresses, read-only parameters, dereferences and plain struct allocations |
| Concurrency | Private buffered scalar channels and isolated scalar workers |
| Assertions | Ordinary `assert condition`, also with a message |

`int` uses the host's 32-bit or 64-bit width; `u32` always uses 32 bits and unsigned ordering.
Cross-target verification is not exposed. The proof model and compiler check use the standard C
backend; FastC, native backends, and alternative modes that change semantics are outside it.

Functions using unsupported loop forms, 128-bit arithmetic,
other multiple assignments, unsupported `match` forms, globals, shared memory, unsupported
`defer` forms, other unsafe code, or other compile-time constructs are skipped.
This also applies to unsupported code in unreachable branches.
Unrelated declarations remain available to the compiler check.
The `inline`, `direct_array_access`, and `ignore_overflow` attributes are
accepted without suppressing verification's bounds or overflow goals. The `noinline`,
`manualfree`, `markused`, `unsafe`, `must_use`, `deprecated`, `deprecated_after`,
`no_profile`, `no_trace` and `reused` attributes do not change a body's meaning and are
accepted too. Verification attributes add the stronger checks described above.
A call to a `noreturn` function is treated as a call that can return. The body
of an `@[if flag ?]` function is checked, and its calls, with their arguments, can happen or not.
Functions with other attributes are skipped. The `has_globals`, `generated`,
`manualfree`, `deprecated` and `deprecated_after` module attributes are accepted; uses of
globals are still skipped. Other module attributes, such as `translated`, block verification of
the file.

`#include`, `#preinclude`, `#postinclude`, `#insert`, `#pkgconfig` and `#flag` directives
belong to the trusted C toolchain, like the headers of the default C preamble. Raw C
conditionals (`#if`, `#ifdef`, `#ifndef`, `#elif`, `#else`, `#endif`), `#error` and `#warning`
are emitted into the C directive section and only guard other directives. V emits lowercase
local names and module-prefixed global names, so a `#define`, `#undef` or `#flag -D`/`-U` of
a macro without lowercase letters, such as `-DGC_THREADS`, cannot rename them. Nor can a macro
`V_<MODULE>_NAME` of the C code of that module, or a `-D` flag for an x86 intrinsic, as in
`-D_mm_pause=yield`. `CUSTOM_DEFINE_`
macros carry `-d` flags, which `$if flag ?` already leaves undecided, and a `#define` of a name
that the same file declares as `fn C.name` is a shim reached only through `C.name(...)`. Other
macros, `-include`, `-imacros`, `#pragma` and unknown directives block verification of their
containing module. Headers and C inputs must not define macros that rename identifiers in the
generated C.

A parameter or struct field of a type outside the subset, such as `[]string`, `voidptr` or
an unsupported struct, is opaque. A function that never reads or writes it is checked, and
it can pass an opaque value on to an opaque parameter of a call, copy it to a new local or
return it. Literals leave opaque fields at their defaults.

A few reads of an opaque value give a fresh value of the declared type: `.len` of an array, map
or string, a comparison with `nil` or `0`, an integer cast such as `u64(p)`, a comparison of two
opaque values, `f() != none` for an option call, `x is T` (after which methods of `x` are
skipped, since V smart-casts it), `p[i]` of a pointer to a builtin scalar such as `s.str[i]` or
of a `&u8` parameter, `key in m` for a map or array, and an integer, Boolean or float field of
its struct type, as in `list.count` for a generic `List[T]`. An opaque dynamic array, such as a
field `buf []u8`, reads as an array, so `b.buf[i]` is checked against `b.buf.len`; elements of
other types are opaque and keep their type, as in `t.nodes[i].left`. An element of a nested
array such as `[][]u8` is an opaque array whose `len` is unknown on every read. Fields of an
embedded struct are promoted, as `e.depth` from `Options` in `struct Enc { Options }`, and
`e.Options` reads the embedded value; a reference such as `&Node[T]` reads its target's fields.
`m[key]` and `m[key] or { ... }` of an opaque map give a fresh value, a literal of an opaque
struct such as `Box[int]{ v: x }` is opaque unless a default can run code, and `for x in
s.items` loops over an opaque array. When the body can write memory, every iteration reads a new
length and element, as V reads the field again. Reads of one path without an index agree until
the next call or write that can change memory, such as an element or field assignment, an append
or an interpolation of a struct, whose `str` method can run any code; each loop iteration starts
over. `s.items << x`, `s.items[i] = x`, `s.items[i]++` and `m[key] << x` write to places like
these: the index is checked, `x++` of an unknown number can overflow, and unknown lengths and
values follow. Sending to or receiving from a channel in a struct runs like an abstract call.
Operator overloads on opaque values, `in` on opaque arrays or maps of struct elements,
reads of missing struct values and `str` methods run like abstract calls, and so does a
comparison of opaque values that are not both pointers.
`p + i` and `p - i` of an opaque pointer are opaque pointers again; a
write through them reaches only memory that already escaped. A struct literal whose omitted
fields have defaults that run code, also inside nested, embedded or generic field types, runs
that code like an abstract call before and after its explicit initializers; `[]T{len: n}` with
such defaults is skipped. Union fields and promoted fields of embedded structs stay unread; an
enum field is a fresh value of its backing type, which can lie outside the members, and an
opaque field of an opaque value is opaque. Methods of opaque values and struct fields, such as
`b.timer.stop()` or `m.keys.clear()`, are abstract calls; a `mut` receiver field gets fresh
field values. So are methods of interface values and of enums. `has` and `all` of a `@[flag]`
enum are exact, and an element of `[]string`, such as a part of `s.split(',')`, and a string
field of an opaque struct value, as in `attr.name`, are strings of unknown bytes. Methods of an
array declared with an alias, such as `b.write_u8(x)` on a `strings.Builder`, are the alias's
methods, and `a.str()` of an array of builtin scalars is a string of unknown bytes that runs no
V code.

A value can also become opaque: a cast to a pointer or another unmodeled type, such as
`voidptr(&x)`, an initializer of an opaque field and `items << value` on an opaque array.
The value is checked first; a map or handle cannot become opaque. A local that it points to,
or an array that shares its buffer, escapes. An opaque local or
field can be named, copied, compared, returned and passed on. Where V needs a number or a `bool`,
it is an unknown value of that type. So are `f32`, `f64` and `string` fields of opaque values,
whose operators have their usual goals, such as a nonzero divisor. An integer cast of an opaque
number has a value-preservation goal that is not provable, since neither its type nor its value is
known; a pointer or a C value casts to any integer. Arithmetic on two opaque values of unknown
types gives an unknown value. `p + n` of a reference to a number gives an opaque
pointer, and the number escapes.

A function whose result type is outside the subset is checked too. Its return expressions are
evaluated with their obligations and must produce an opaque value, such as the result of an
abstract call or a forwarded opaque value; callers receive an opaque value.

An array whose elements are outside the subset, such as `[]string`, keeps its length: `.len`,
bounds checks, `for` loops, appends and `[]T{}` work, and reading an element gives an opaque
value.

A `!` or `?` function without a payload, or with an opaque or string payload, is checked like a
scalar one: `return` or reaching the end succeeds, and `return none` or returning a call of a
function that returns `IError`, such as `error('${x} failed')`, fails. So does returning a
struct, as in `return io.Eof{}`, from a `!` function with a scalar, string, array or no
payload. `return f(x)` of another `?` or `!` call forwards its success or failure. A returned
string is checked and then opaque to callers. Calls are expanded as before. Handlers of such
calls can be statement blocks, and `f()!` and `f() or { ... }` can be statements. A propagated
call fails the current function whenever the callee fails, whatever the callee is. A fallback
for an opaque payload is checked and then opaque too. `x or { ... }` and `if y := x { ... }`
also work for an option variable or field `x`: whether it has a value, and the value, are
unknown.

A `mut` parameter of a plain struct or scalar array type is a mutable local of the function's own
proof. By default a call gives the mutable local a fresh value of the same shape. An option or
result call with `mut` arguments is an abstract call through its signature, unless a parameter has
a range type or a struct `invariant`, which only an expanded call checks. A write frame can
preserve fields and constrain the new value. A `mut` parameter can share memory with another
`mut`, reference, array or interface parameter when one is a struct with a field or nested struct
of the other's type, a reference to a scalar of an array or field, or an array of the same element
type. Every direct write in such a function then gives all of them unknown values, so
`a[0] = 1; b[0] = 2` proves nothing about `a[0]`; the function is skipped when one of them holds a
struct with an `invariant`. Parameters whose types rule out sharing do not affect each other, and
an immutable array of unmodeled elements, such as `args []string`, never does. A place such as
`mut b[n..]`, `mut b[i]` or `mut s.items` as an argument is checked like a read, and the memory
behind it gets unknown values. Void functions with a `modifies` clause can check preconditions and
postconditions on mutable record parameters. A range loop over `.len` of an array is skipped when
its body can change that array's length, and a loop over an array's elements reads them again on
every iteration, also for a mutable array that the body writes or reassigns, as V does. `for x in
[a, b]` loops over the literal, and `for x in f()` over a call result, which V evaluates once,
also with `!` or an `or` block. An unmodeled local, constant or field of an array type is read the
same way when the body cannot write memory. When the body can write memory, the elements of a call
result are unknown, since its buffer can be shared.

In `for i, x in a[lo..hi]`, V evaluates the slice once. The verifier checks the bounds,
which must not write memory. The index starts at zero, and `x` corresponds to `a[lo + i]`
using the original value of `lo`. A fixed array slice copies its elements, so writes to the
source leave the loop values unchanged. A dynamic slice used directly in the loop can
share its buffer. If the body might write shared memory, the verifier keeps the length
and treats the elements as unknown.

`for k, v in m` over an unmodeled map binds a key and a value of unknown
contents in every iteration, for an unknown number of entries; when the body can write memory,
every iteration reads that number again. `r == nil` for a reference is unknown.

In `for i, x in if flag { a } else { b }`, V selects the array once before the loop.
The same rule applies to a `match` expression. The index and length refer to the selected
array even if the body changes the condition. V copies a fixed array, so writing to the
source leaves the loop's elements unchanged. A dynamic array can share its buffer with
the source. If the body might write to that buffer, the verifier keeps the selected
length and treats the elements as unknown.

Functions can return strings and scalar arrays, including fixed arrays of the declared length.
Calls to them are never expanded: the caller receives a fresh sequence of the declared type,
constrained only by the callee's postconditions.

### Abstract calls

A call to a function whose body is skipped, to a `fn C.name` prototype, or to a builtin method
of a string, array or scalar receiver, such as `s.starts_with('a')`, is an abstract call when
the callee has one unambiguous signature; types that mention a generic type parameter are
opaque. The caller checks its arguments with their own obligations and receives a fresh value of
the declared result type. A variable passed to a `mut` parameter or receiver, as in
`buf.clear()`, gets a fresh value too. The caller's proof does not depend on the callee, which
is reported as skipped on its own when it belongs to the selection. A call of a function that no
loaded file declares, as one of another target, runs like such a call with a result of an
unknown type. A callee that panics or never returns only removes paths. `a, b := f(x)` of a
callee with several results gives each binding a fresh value. A call through a function-typed
parameter or struct field, as `predicate(x)` for `predicate fn (int) bool` or
`options.handle(x)`, is an abstract call through the declared type, or the function type its
alias names, that can write any memory the caller exposed. A call of a function value or an
interface method is skipped when a parameter's type has a range or a struct `invariant`: the
function that runs assumes them, and no check of the argument would establish them. V accepts
such a function for a type that declares the plain `int`, so the call is also skipped when the
program has a function with as many parameters and such a type. The `requires` clause of a
function stored in such a value is not known at the call and is not checked; only its runtime
check applies. A call that would have to be abstract, but whose callee has a `requires` clause
or a range-typed parameter, is skipped.

A struct with an `invariant` must satisfy it wherever the proof stops modeling it: as an
argument of an abstract call, an operand of an overloaded operator, an interpolated value, or
a value stored in an unmodeled field. Passing such a struct to an abstract call by reference
or as `mut`, writing its fields through an unmodeled value, and an unmodeled struct literal
with range-typed fields, such as `Box[Percent]{ v: n }`, are skipped. So are calls of a
function value that takes a type parameter `T` when the program declares any range or
invariant.
Named arguments such as `f(x, n: 4)` are fields of the trailing `@[params]` struct, an omitted
trailing argument only runs its defaults, and extra arguments go to a variadic tail; each one
is handled like a separate argument. A call to a checked function without `requires` clauses
or range-typed parameters that names, omits or adds variadic arguments is an abstract call too.
A struct value passed to a `&T` parameter or receiver, as in `c.add()` for
`fn (c &Counter) add()`, passes its address like `&c`; such a call to a checked function is an
abstract call too.

The result of an abstract call is a fresh value of its declared type, also the payload of an
option or result, so `c := acquire()!` keeps `c`'s type for its methods. `return c.exec(q)`
in a fallible function forwards the failure of a method that only the receiver's type resolves.
A scalar alias such as `time.Duration` keeps its name, so `sw.elapsed().microseconds()` calls
the alias's method. A method of a range-typed alias, as `type Small = int in 0..10`, is not
called on such a value: V checks the receiver's range when the method is entered.
A `rune` is a `u32` in the model, and its methods, such as `c.to_upper()`, are abstract calls.
A method of `[]u8` or `[]rune`, such as `buf.bytestr()`, is found for a local array by its
element type.

An abstract call does not see the callee, so it assumes the callee writes all memory it can
reach, whatever V's mutability says: V lets a callee store an immutable array in a `mut`
field and write through it, and any callee can hand a pointer to C code.

- A local array argument shares its buffer: its elements get fresh values, its length stays.
  So does a string argument, whose bytes unseen code can write through `unsafe` or C, and,
  since a pointer kept from `s.str` reaches any string, every string local. Methods of
  `builtin`, such as `s.contains(t)`, are trusted not to write strings.
- An address argument such as `&x`, `&s.field` or `&s.items[i]` is checked like a read, and
  the local behind it gets a fresh value; `&a` of a whole array also refreshes its length.
  `&r.field` of a reference `r` refreshes the target of `r`.
- The target of a reference argument gets a fresh value, and so does every other reference
  target, which can be the same local.
- An opaque argument, such as a `voidptr`, a struct with unmodeled fields or an array of
  unmodeled elements, can carry a pointer into any array parameter, `mut` struct parameter
  or local whose memory an earlier call received; all of them get fresh values.
- Arrays that share a buffer, as after `c := b`, get the same fresh value.
- A callee that assigns a `mut` array parameter, as `b = unsafe { a }` does, can give it the
  buffer of another argument. The caller then has two names for one array, as after
  `mut b := unsafe { a }`.
- A map that a function passes on or captures in a literal is opaque in that function. Channel and
  thread handles cannot be passed.
- An array or string result can share storage with a mutable local, such as an argument
  `buf` or `&buf[0]`. Later unseen calls and every later write to a local array or struct
  give such results, and all strings, unknown contents of the same length. Inside a loop with
  an invariant, such a call is skipped.
  A `defer` that writes memory also makes the contents of a returned array or string unknown.
  A string that a function receives beside a `mut` parameter can be such a view too, so its
  bytes, but not its length, are unknown after a direct write.

These effects do not apply to a function that plainly only reads, such as
`fn (s &Scanner) peek() u8 { return s.text[s.pos] }`: what the caller knows about its arguments
still holds after the call. Such a function returns a number, a boolean or an enum value. Its body
can read fields and elements and assign its own local variables. Every function or operator
overload that it can reach has to only read too, and a call of a name that a field, a constant or
an interface method also has does not count, since any function can be behind it. Pointer
writes, appends, closures, string interpolation, struct literals, `for x in y` loops, `defer`,
`spawn` and C calls rule a function out.

A local escapes when a call receives its address or buffer, or when a cast or an opaque
field takes it, and so does `s` after `s.str` or `a` after `a.data`. Code that is not seen can
keep the pointer, so every escaped local gets a fresh value after every later abstract call,
even one without arguments; a string keeps its length. A caller can have handed out such a
pointer too, so array parameters, `mut` parameters, interface values and reference targets
also get fresh values after every abstract call, keeping array lengths. A checked function
that can write
memory it shares with its caller, by passing it to such a call, has the same effects on its
caller's arguments. One that lets an argument escape, or calls code that is not seen, makes
the caller's arguments escape or refreshes the caller's escaped locals.

A call with reference parameters to a checked function is expanded, also without a result,
and the callee's view of each target is written back; when it returns an array, a string or
an opaque value it is not expanded and the targets get fresh values. Passing one local by
reference twice is skipped.

An array literal of strings or other opaque values has a known length; its elements are checked
and forgotten, and string elements read back as fresh strings. `&Foo{...}` is an opaque value of
type `Foo`. A write to a field or element of an opaque value, such as `p.next = q`, checks the
value and runs like an abstract call, since that memory can alias any exposed local; an element
write is checked against the array's length, and an update such as `p.x += 1` or `p.x++` starts
from an unknown value, so it can overflow. Writes to range-typed fields and elements of opaque
values are skipped. A comparison with a C constant such as `ch == C.EOF` is unknown, since C
compares in the constant's own type. A constant of an imported module, as `time.second`, is
evaluated from its initializer in its own module. The pseudo variables `@FN`, `@METHOD`, `@MOD`,
`@STRUCT`, `@FILE`, `@LINE`, `@COLUMN`, `@FILE_LINE`, `@LOCATION` and `@DIR` are strings of
unknown bytes. A read of a `__global` with a declared type is a fresh value each time, since any
thread or call can change it. A method with a `mut` receiver on an unmodeled global, as
`default_rng.u32()`, is an abstract call that can write any memory the caller exposed. A C
global or macro such as `C.stdout` is an opaque value, and a cast such as `int(C.EOF)` is a
fresh value. `_ = x` checks `x` and drops it, `sizeof(T)` of a struct is a fresh `u32`, and an
opaque parameter of a checked callee accepts any value, such as `none`, after checking it.
`a.sort()`, `a.sort_with_compare(f)` and `a.reverse_in_place()` give a mutable local array fresh
elements of the same length. The built-in `a.sorted()` and `a.reverse()` return such an array,
except that `reverse()` preserves the fields of tracked struct elements in reverse order.
A comparison that can call code runs like an abstract call, and so does a closure as the
comparator of `sort_with_compare`. When element equality is unknown, as for `[]string`,
`a.contains(x)` is a fresh Boolean and `a.index(x)` and `a.last_index(x)` are `-1` or
an unknown index inside the array.
`a.join(sep)`, `a.join_lines()`, `[]u8.bytestr()`, `[]u8.hex()` and `[]rune.string()` return new
strings, which share no memory with a mutable array. An enum shorthand argument such as
`.not_found` takes the enum of the parameter, and `x in [a, b]` compares `x` with each element.

`x as T` gives an unknown value of type `T`. V panics when `x` holds another type, so the
assertion is a goal, which nothing in the model can prove. The literal of a map whose keys or
values are outside the model, as `map[string]string{}`, is an opaque map.

A branch of an `if` or `match` value can leave the function or the program, as in
`x := if n > 0 { n } else { return error('empty') }`. An `if` value also accepts a guard, as
`x := if y := find(n) { y } else { 0 }`.

A constant whose initializer calls a function, as `const started = time.now()`, has one unknown
value of the function's result type. The name of a function that is not called, as in
`at_exit(cleanup)`, is an opaque pointer, and `&x` of a local gives an opaque pointer through
which `x` escapes. Such a name is skipped when the function has a `requires` clause or a
parameter with a range type or a struct `invariant`. `Type.make(x)` and `mod.Type.make(x)` call
a static method, which is checked like a function. Literals of C structs and of unions are
opaque, and their fields are checked first. An index into a value of unknown type, such as an
element of a nested array, is checked against an unknown length, so its goal is only provable
after a comparison with that `.len`.

V initializes a constant after the constants that its initializer reads, also through direct
calls, but it does not see a read behind a function value or an interface method. In `const
first = apply(last)`, `last` can run before `const items = [4, 5, 6]` has its elements. For a
function that can run this way, a constant of its module whose value needs code at startup has
an unknown value; numbers and string literals are read as usual.

A method of a value whose type is not known where it is called, as in `x.name()` below `x is T`,
can be any method of that name. The call is an abstract call with an unknown result. It is
skipped when the methods of that name differ in having a result or in being fallible, or when
one of them has a `requires` clause or a range-typed parameter.

A method call on an opaque value or field, such as `c.mu.lock()` or `sb.write_string(s)`,
resolves by the value's declared type and is an abstract call. `v verify` reads the
signatures of imported modules that are used only for their types. A method through a
reference, `p.method()` with `p &T`, calls `T.method` and dereferences `p` for a value
receiver. A fallible callee gives a fresh presence flag; its scalar, string or array payload
is fresh, and other payloads are opaque. A callee with several results gives
one unknown value for each, in `a, b := f()`, `a, b := f()!` and
`a, b := f() or { return }`, whose handler must leave the block. A method called with explicit
type arguments, as in `r.decode[T]()`, is an abstract call too. A result of an unmodeled type is
opaque. `v verify` reads builtin signatures from the
compiler's `vlib`; it type-checks unchanged `vlib` files in place and fails when one changes
during verification.

In `unsafe` code, `*p` and `p[i]` of an opaque pointer read any value of the type that it
points to. The writes `*p = v` and `p[i] = v` run like an abstract call, since the memory can
belong to any exposed local. V does not check such an index, so the proof does not claim that
it is valid. A `bool` always holds `true` or `false`, also after a raw write. The proof assumes
that no code writes a constant number, string or struct. V lets code write a constant array, as
in `mut t := Table{items: values}` and `t.items[0] = 9`, so the elements of a constant array
are known only when the whole program just reads it: `values[i]`, `values.len`, `x in values`,
`for x in values` and methods such as `values.clone()`. A C string literal such as `c'text'`, C
constants combined with `|`, `&` or `^`, and the address of a `__global` are opaque values, and
comparing an opaque value with a number gives an unknown result.

`lock x { ... }` and `rlock x { ... }` of an opaque shared object, such as a `shared` field, run
their block after an abstract call: other threads can have changed the object before the lock
was taken. Values read under one lock say nothing about the next one. The value of a lock that is
used as an expression is unknown.

One C function can be declared with different V types, for example in `$if` branches. The
declarations are merged when they have the same number of parameters: a parameter is `mut` if
any declaration says so, and a result whose declared types disagree is opaque. A value
converted to an unmodeled type, such as a struct payload of a `!T` result, becomes opaque, and
`unsafe { nil }` is an opaque pointer. An opaque value converted to a number or `bool`, such as
`x = C.errno`, is an unknown value of that type. V widens `f32` arguments to `f64` parameters
exactly, and an integer literal such as the `0` in `return 0` converts to a float that
represents it exactly. An opaque value also becomes an unknown string, array or struct where
one is expected, and the empty literal `[]` takes the type of its destination. Arithmetic on a
number and an opaque value has the usual goals and an opaque result, since the opaque value can
have a wider type.

Shift expressions preserve V's fixed-width results, including signed and unsigned right shifts.
Safety additionally requires the count to be nonnegative and less than the operand width.
Narrow `+`, `-`, `*`, `<<`, negation, and complement wrap in their own type, like the C
backend; other narrow operators account for C integer promotion before storage. A bit
algorithm that intentionally wraps or truncates can fail the no-overflow or
value-preserving-cast policy even when that behavior is intentional. This is not a functional
specification of the algorithm.

Ordinary assertions also model operand captures used by C-backend failure diagnostics;
contract clauses evaluate their expressions directly. Some promoted narrow expressions mixed
with conditional values are skipped because their temporary-storage boundaries are ambiguous.
Use explicitly typed local variables to establish the intended width in these cases.

In `assert a.len == a.pop()`, V captures the length before the call.
In `assert a.len == [a.pop()][0]`, V builds the dynamic array literal first,
so the verifier compares the shortened length with the popped value.
For example, the second assertion succeeds when `a` starts as `[0]`.
The verifier also follows this order when reading the literal with `first()`,
`last()` or `.len`.

In `assert a.len == [a.pop()][a.pop()]`, the C backend captures the length
between the two calls. With `mut a := [8, 0, 2]`, the first pop
builds `[2]` and leaves two elements in `a`. V saves that length, then pops
the index `0`. The assertion succeeds and `a` contains just `8`. The verifier
checks each pop against the length at that call and the index against the literal.

Both `assert a.len == [1][a.pop()]` and `assert a.len == [1]int[a.pop()][0]`
use the original length. For an explicitly typed fixed `int` array, the verifier
follows this order with a single built-in pop from a local `[]int`, integer
literals for the other elements and an integer literal index.

The message of `assert condition, message` runs only when the assertion fails. Its goals, such
as the bounds of an index in it, are checked for that case, and its effects do not reach the
code after the assertion.

### Enums, interpolation and struct operators

An enum whose members have literal or implicit values is an integer of its backing type,
`i32` unless declared otherwise; `@[flag]` members double. A value is not limited to the
members, because a cast such as `Color(5)` can produce any integer. `Color.red` is always
resolved; `.red` is resolved against the other operand of a comparison, a `match` subject,
an assigned variable, a parameter, a struct field or the function result. A statement `match`
over an enum can omit `else`: a value outside the listed members runs no arm, as in C. Enums
with computed member values, such as `ip = C.AF_INET`, stay opaque, and so do their members.

A string interpolation such as `'${n + 1}'` checks every interpolated expression and gives a
fresh string.

For two values of the same declared struct or struct alias, the verifier can expand a
directly declared operator such as `a + b` or `a < b`. It evaluates each operand once.
The overload must take both operands by value and return a Boolean comparison or a
record with the same layout. A local assignment such as `a += b` can use the same
overload as `a + b` when evaluating `b` has no side effects.

V derives `a != b` from `!(a == b)`, `a > b` from `b < a`, `a <= b` from `!(b < a)`
and `a >= b` from `!(a < b)`. Each comparison uses the overload declared on the
operand type. The verifier does not assume that an alias inherits the underlying
struct's equality operator. It leaves results unknown when it cannot resolve the
overload or safely expand its body, including calls through references or calls
that may write shared memory.

### Scalar matches

In function bodies, `match` statements and value expressions can match an integer or `bool` subject
against literal values. Integers also support inclusive literal ranges such as `0 ... 49`. For an
`int` range subtype, the verifier can prove that every reachable value matches an arm without an
explicit `else`. It checks the final pattern on the path where all earlier patterns failed. Integer
patterns are restricted to unambiguous signed 32-bit magnitudes that fit the subject type; ASCII
rune literals such as `` `a` `` and the escapes `\n`, `\t`, `\r`, `\0`, `\x1b`, `\\` and quotes are
accepted as patterns and in expressions. Comma-separated literals are supported. The subject is
evaluated once and only the chosen arm's effects and obligations are reachable. A match value must
give a number, a `bool`, a string, a struct or an opaque value in every arm. The verifier rejects
patterns with calls, aggregate patterns, and matches with more than 512 arms.
When every possible result is a dynamic array of rows, the verifier tracks the outer length.
Other array results remain opaque unless a loop consumes them directly.
Unsupported syntax in any arm still skips the function.

A `match` over a string compares it with string literals and constants, as `==` does, and needs
a final `else` arm.

A variadic parameter `...T` is an array `[]T` of unknown length and contents in the callee.
A call to a variadic function is an abstract call: its result is unknown and it may change
anything the arguments reach.

A `match` over an immutable local of an unmodeled type, such as a sum type, can run any arm; V
checks that the arms cover every variant. A `match` over any other unmodeled value, whose
patterns are literals or enum members, can run any arm too, or none if it has no `else`. In an
arm of one type, the local is that variant, as V smart-casts it: a builtin scalar or string of
unknown value, or an unmodeled value of the variant type, whose fields and methods are its own.
Such an arm cannot `break` or `continue`. A mutable local is only smart-cast by `match mut x`. A
`match` over a field, such as `h.value`, runs any arm without a smart cast. `unsafe { p }` of an
unmodeled local is that value. `match true { a < b { ... } else { ... } }` checks its conditions
in order, like `else if`.

### Bounded range loops

The verifier can exactly unroll `for i in 0 .. 4 { ... }` when both exclusive range bounds
are nonnegative integer literal atoms no greater than 2147483647 and the upper bound is
at least the lower bound. The iteration variable is immutable and scoped to the loop body.
The proof checks each iteration's assertions, arithmetic safety and updates to outer locals.
A zero-iteration loop still has its body checked for unsupported syntax but contributes no
reachable body effects. Nested ranges count toward a shared budget of 64 expanded iterations
per function (an empty range consumes one step for validation). Expansion during deferred
block validation and on each translated exit also counts toward this same budget. A loop that
does not fit is checked for [one arbitrary iteration](#loops-beyond-the-expansion-budget).

Symbolic bounds may be immutable `int` bindings or `.len` of immutable arrays. The verifier
expands a guarded iteration for every remaining step in the shared budget and emits a
separate obligation that no running path can enter another iteration. This is a bounded
proof, not an arbitrary-loop induction rule. Use a precondition such as `0 <= n && n <= 64`
to have `for i in 0 .. n` expanded. When the verifier finds values for which the steps are not
enough, as for any `n` without a bound, it checks [one arbitrary
iteration](#loops-beyond-the-expansion-budget) instead. That search is incomplete, so an expansion
obligation can still fail. This means that the bound was not proved, not necessarily that the
program has a runtime error. An expanded symbolic loop reserves all remaining steps, so later
loops are checked for one arbitrary iteration, and so is a symbolic loop with an expanded loop in
its body.

Immutable scalar arrays support `for value in values` and `for index, value in values`. Fixed
arrays use exact expansion; dynamic arrays are treated like symbolic ranges. A
loop over any other array, a map, an unmodeled string or an iterator, and `for mut item in
items`, is checked for one arbitrary iteration with unknown elements. A loop that assigns to the
binding of `for mut` itself, as in `item = Item{}`, is skipped.

The iteration variable has the type of the first bound; when only that one is a literal, as in
`for i in 0 .. n`, it has the type of `n`. A range that is not one of `int` bounds is checked
for one arbitrary iteration between the bounds. The goal `range bounds fit in the type of the
loop variable` covers bounds of different types. In C, the `i` of `for i in 0 .. n` is an
`int` also for a `u32` `n`, so its value is unknown in a loop that uses `~i`, `-i` or `i << k`
without a cast.

`break` and `continue` in expanded loops capture the current path and values. Break
paths rejoin after the loop; continue paths rejoin before the next iteration. Early returns
still check their contracts. A jump can also end a branch that gives a value, as in `x := if ok
{ v } else { continue }`. With a label, as in `break outer`, a jump leaves or continues that outer
loop. A jump runs the `defer` blocks of all the blocks that it leaves. Jumps in invariant loops or
deferred blocks remain unsupported. A `goto` can jump to a label further down in the same list of
statements or in one around it. A `goto` back, one that leaves a block with a `defer`, and one
over a declaration in the statements of the label skip the function.

### Conditional loops and invariants

Start a `for condition` body with one or more assertions carrying the literal message
`'invariant'`. For example, this function counts up to a symbolic limit.

```v shared
module properties

pub fn count_to(limit int) int
	requires
		limit >= 0
	ensures
		result == limit
{
	mut i := 0
	for i < limit {
		assert i >= 0, 'invariant'
		assert i <= limit, 'invariant'
		i += 1
	}
	return i
}
```

The verifier checks each invariant before testing the guard, even for zero iterations.
It then gives every potentially modified local or field a fresh symbolic value. Assuming
the invariants and the guard, it checks the body and proves the invariants again on each
path that reaches the next iteration. Early returns must satisfy the function's contract.
After the loop the invariants hold and the guard is false.

At runtime these are ordinary assertions inside the body. Verification also checks the
loop head on exit. It proves partial correctness and makes no termination claim. Calls in
invariants, value branches in invariants or guards, `break` and `continue` are unsupported.

### Conditional loops without invariants

An empty loop body can leave all the work to the condition. For example, in
`for reader.next()! {}` the call may change the reader, propagate an error or return a Boolean.
The verifier checks [one arbitrary iteration](#loops-beyond-the-expansion-budget), including the
call that returns false on normal exit. It makes no termination claim.

For a nonempty body without leading invariants, the verifier first tries to expand the loop.
Each of at most eight iterations evaluates the guard and runs the body on the paths where it
holds. Paths that leave by a false guard or a `break` merge after the loop, and `continue`
joins the next guard test. A separate goal, `loop exits within 8 iterations`, proves that the
guard is false after the last expansion, so the expansion covers every execution.
A loop that can run longer is checked for [one
arbitrary iteration](#loops-beyond-the-expansion-budget) when its condition compares a local with
a bound that the loop does not write and every iteration steps the local towards that bound by a
literal, as in `for i < s.len && s[i] == x { i++ }`. For another loop with a comparison of locals
and fields in its condition, such as `lo < hi` or `i + 1 < n`, the goal `every iteration gets
closer to the end of the loop` has to show that the distance between the two sides shrinks. A
binary search passes it, and one that assigns `lo = mid` fails. Other expanded loops keep the
exit goal.
A C-style loop `for init; condition; post {}` follows the same rules. The `init` statement runs
once in the loop's scope and `post` runs after the body and after every
`continue`. A `for {}` without a condition is expanded when its body can leave through `break` or
`return`; otherwise one arbitrary iteration is checked, and the code after the loop is never
reached. A range `for i in low .. high` evaluates `low` once. Like V, it reads a bound `high` that
is a variable, a field chain such as `a.len`, or a cast or index of those again before every
iteration, so a body that changes it changes the iteration count; any other bound, such as `n - 1`
or a call, is evaluated once before the loop.

```v shared
module properties

pub fn halvings(a u32) u32 {
	mut q := a
	mut n := u32(0)
	for q > 0 {
		q >>= 1
		n++
		if n == 3 {
			break
		}
	}
	assert n <= 3
	return n
}
```

Without the `break`, a large `a` needs up to 32 iterations and the exit goal fails with a
counterexample; add invariants to such a loop. Expanded iterations share the function's
64-step budget with literal ranges. Labelled jumps and jumps out of range or invariant loops
are unsupported. `x++` and `x--` on a mutable integer local check overflow like `x += 1`.

### Loops beyond the expansion budget

The verifier checks one arbitrary iteration when a range exceeds the 64 steps, when a symbolic
loop contains another symbolic loop, or when an earlier loop used up the budget. It can also
retry a loop this way if expanding its body exhausts the function's loop translation budget.
This iteration starts in a state that stands for every iteration. A
local, field, array content or length that an iteration can change has an unknown value there, and
everything else keeps its value from before the loop. All goals of the body are checked in that
state, and the code after the loop starts from it with a false guard, or from a `break`. An opaque
local whose type is not known to be the same in every iteration, as `node` in `node = node.next`,
is a value of an unknown type there.

```v shared
module properties

pub fn count_equal(a []int, b []int) int {
	limit := 100
	mut pairs := 0
	for x in a {
		for y in b {
			if x == y && pairs < limit {
				pairs++
			}
		}
	}
	assert limit == 100
	assert pairs >= 0
	return pairs
}
```

`limit` does not change, so its value is known after the loops. `pairs` is unknown, apart from a
lower bound: a signed local that a loop only increments, or only adds literals to, stays at or
above its value before the loop, and one that it only decrements stays at or below it. For a
counter that starts at a constant and increases by at most one per iteration, the verifier can
also bound its increase by the number of iterations. For example, after
`mut n := 0` and `for x in a { if x > 0 { n++ } }`, it can prove `n <= a.len`.
A comparison that ends the loop, as `if n > 1000 { return }` in the body, also bounds `n` in the
next iteration if nothing writes `n` after it and the loop has no `continue`. After a loop such
as `for i < s.len { i++ }` that starts below the bound, `i <= s.len` holds. Larger steps and
conditions such as `i + 1 < n` get a similar bound. The same holds for a direct field of a local
struct, as `s.pos` in `for s.pos < s.text.len { s.pos++ }`, unless the loop calls a method of `s`
or passes `s` on. In a loop that narrows a range, as a binary search does with
`mid := lo + (hi - lo) / 2`, `lo` and `hi` stay inside the first range, and `mid` is known to be
between them. The sum in `(lo + hi) / 2` can overflow for an array without a known limit for its
length, which is a goal too. A number built as in ``n = n * 10 + int(c - `0`)`` stays at or above
zero. The calls `c.is_digit()`, `is_letter()` and the other predicates of `u8` are exact. Each
such guess is a goal of its own, such as `the loop keeps x at or above its first value`. A claim
that needs more, such as `pairs <= limit`, fails here; use a conditional loop with invariants to
prove it. Like invariants, one arbitrary iteration proves partial correctness. It makes no
termination claim, apart from the goal about the distance above. Changing a map, channel or thread
in such a loop skips the function. A loop inside a `defer` block follows the same rules.

An iteration can also change the variable or the bound of a range, through a pointer or in an
`unsafe` block. The goal `the loop variable keeps its value` fails for the first; the verifier
skips a function with the second.

After `if line.starts_with(prefix)`, `ends_with` or `contains`, the verifier knows that `line.len >=
prefix.len`, so `line[prefix.len..]` is in range. The argument must be a literal, a constant of
the module with a literal value, a local string, or one of these joined with a literal, as in
`name + '.'`. If `index`, `last_index` or `index_after` find such an argument, all of it is inside
of the string, so `line[at + 2..]` is in range after `at := line.index('*/') or { return '' }`.
`index_u8`, `last_index_u8` and `index_any` give -1 or an index of the string. The results of
`trim_space`, `all_before`, `all_after` and similar methods are not longer than the string, and
`s.split(',')` has at least one element. These facts about `builtin` are trusted, like its
signatures; `vlib/v/verify/text_calls_test.v` compares them with the functions.

The length of an array constant, such as `os.args.len`, is the same in all of a function, also
after calls whose effects are unknown.

```v
module main

import os

fn parse_number(text string) i64 {
	mut n := i64(0)
	for c in text {
		if !c.is_digit() {
			return -1
		}
		n = n * 10 + i64(c - `0`)
		if n > max_i32 {
			return -1
		}
	}
	assert n >= 0 && n <= max_i32
	return n
}

fn main() {
	if os.args.len == 2 {
		println('parsing')
		println(parse_number(os.args[1]))
	}
}
```

### Panics

A call of the builtin `panic(message)` ends its path. The message is evaluated, but no defer
or postcondition runs after it, since the program terminates. By default, an explicit panic ends
that path. Use `@[never_panics]` or `@[total]` to prove it unreachable. Implicit
panics, such as an out-of-bounds index, remain proof obligations.

### Scalar sizes and C absolute value

Use `sizeof(T)` for a supported integer type or `bool` directly in a comparison, integer cast
or local declaration. The result is a `u32` byte count. Machine-sized types use the selected
word width. The model assumes eight-bit bytes and a one-byte Boolean. Use a local variable
before a left shift, a negation or a complement: in C an uncast size has the type `size_t`, which
is wider than `u32`, so these operations are skipped, also on a constant initialized with a size.
Other arithmetic, such as `2 * sizeof(int)`, is supported. The size of a struct is an unknown
`u32`, and expression operands are skipped.

Save the following example as `magnitude.c.v` and run `v verify magnitude.c.v`.

```v shared
module main

fn C.abs(x i32) i32

fn magnitude(x i32) {
	assert sizeof(i32) == 4
	if x == min_i32 {
		return
	}
	y := C.abs(x)
	assert y >= 0
}
```

Declare `C.abs` once in a `.c.v` file in the same module, without attributes or directives.
The verifier assumes the standard C library implementation with a 32-bit C `int`.
It checks that each argument differs from `min_i32` because its positive magnitude does
not fit. Removing the guard above produces a counterexample. The foreign declaration
supplies a trusted model and is excluded from the count of verified functions. Other C
calls, calls in contracts and custom implementations are outside this model.

The GCC and Clang bit-counting builtins are modeled the same way. Declare them exactly as
`fn C.__builtin_clz(x u32) i32`, `__builtin_ctz` with the same types, `__builtin_popcount`
with the same types, or the `ll` variants with a `u64` argument. The verifier checks that the
argument of a `clz` or `ctz` call is nonzero, because those results are undefined for zero.

## Target-specific code

The verifier models the standard C backend on the host. A statement `$if` chain in a function
body is evaluated for that target before translation. Operating-system and endianness flags
are decided by the host. A host architecture flag can still be false, because the compiler
disables it around assembly that the selected C compiler cannot build; other architectures
are false. `msvc` and `mingw` are false except on Windows, and `native` is false.

Other flags, such as `tinyc`, `clang`, `debug`, `prod` and `-d` defines, are not decided by
the proof. Each becomes a free Boolean, so every branch it allows must verify, and the
result holds for every C compiler and define that selects the same source files. Branches
that the host target cannot compile are not translated. `@BACKEND == 'c'` is true and
`@BACKEND != 'c'` is false, because the proof models the C backend. `$if T is int`, `$if T in
[int, string]` and comparisons of metadata, as `T.name == 'x'`, hold for some instantiations of a
generic function, so both branches are checked, and `T` stays an unknown type in them. Two
calls of one function can take different branches. An `$if` with an `$else` is also accepted as a
value, as in `flags := $if debug { 1 } $else { 0 }`: an undecided one can have the value of either
branch, and both branches must have the same type. When a function returns only inside `$if`
blocks, as in `$if foo ? { return 1 }` and `$if !foo ? { return 2 }`, one goal checks that they
cover every build.

The body of `$for field in T.fields`, and of the loops over `methods`, `params`, `values`,
`variants` and `attributes`, is checked once for an arbitrary member, like a [loop beyond the
expansion budget](#loops-beyond-the-expansion-budget). `field.name` and the other metadata have
unknown values, `x.$(field.name)` is a field of an unknown type, and a `break` or `continue` out
of the body skips the function. `$d('name', 5)` is any value of the type of its default, which
`-d` can replace, and `$zero(T)`, `$new(T)` and `$embed_file` give an opaque value. A branch
that reaches `$compile_error` belongs to no program, so nothing after it is a goal there.
`x.$method(a)` of a local `x` runs unknown code that receives `x` and the arguments; the
function is skipped if a method with a precondition exists. `$env` and `$tmpl` are unsupported.

Code under a flag can call functions of a file that this build leaves out, such as
`impl_d_flag.v`. `v verify` reads only the signatures of these files. A call to such a
function is an abstract call, and its body is not checked.

`builtin` can be verified like other modules, with `v verify vlib/builtin/`. V accepts code there
that a program may not contain. Rules about names, attributes and `unsafe` blocks are ignored; a
function with any other type error is skipped with the error as the reason.

The compiler accepts one declaration of a function per file of a family that differs only by
a backend or architecture suffix, such as `bits.v`, `bits.c.v` and `bits.arm64.v` in the
same module. The verifier checks each declaration separately and reports it as `name@file`.
A call that uses the contract depends on every declaration, so its proof holds whichever one the
build selects.
The declarations must have the same parameters, result types and contract text.
Functions declared in the branches of a top-level `$if` chain are checked the same way,
whichever branch the target selects; a repeated name is reported as `name@file:line`.
Range loops whose upper bound is `.len` of a `mut` array are expanded only when the body
cannot change that length: element writes are allowed, appends and reassignments are not.

An `asm arm64` block is modeled on arm64 hosts when it uses only `mul`, `umulh`, `adds` and
`adc` on its operands or `xzr`, inputs with the `r` constraint and outputs with `=&r`, which
never share a register with an input. Every output must be written before it is read, and
only the `cc` clobber is accepted. An `asm volatile` block is unseen code: its outputs and
everything that its pointers can reach are unknown afterwards. Other assembly is unsupported.

An `unsafe` block or `unsafe { value }` expression of otherwise supported code is checked like
a plain block. V drops bounds checks inside it, so an out-of-bounds index there is undefined
behavior; the verifier still requires every index to be in bounds. Pointer operations stay
unsupported. The only supported pointer form is a same-size reinterpretation of a local
fixed-width scalar, `*unsafe { &u32(&f) }`, as in `math.bits.f32_bits`. Reading float bits
gives the unique encoding of a non-NaN value and an arbitrary NaN encoding for NaN. The model
trusts the C compiler to keep the bytes of this pointer reinterpretation, which ISO C strict
aliasing does not guarantee.

### Struct values and methods

```v shared
module properties

struct Reading {
	value int
	valid bool
}

fn (r Reading) or_default(fallback int) int {
	if r.valid {
		return r.value
	}
	return fallback
}

fn read(value int) int
	ensures
		result == value
{
	r := Reading{ value: value, valid: true }
	return r.or_default(0)
}
```

Structs can be parameters, results and local values. The verifier models integer, Boolean,
floating-point, string, fixed scalar array and nested struct fields. Other fields are opaque.
You can read and replace whole fields, update scalar fields in place and assign array
elements with a bounds check, as in `s.items[i] = 1`. Named literals use literal scalar
defaults such as `y int = 3` and zero-initialize other omitted fields. Fixed arrays longer
than 64 elements start with unknown contents. A copy keeps its own values when a mutable
field of the original changes. Ordinary function contracts can read fields of parameters
and `result`.

The verifier checks built-in `==` and `!=` field by field, including in contracts.
For example, `a == b` implies `a.pos.x == b.pos.x` when `pos` is a plain struct.
Strings compare by length and contents. Fixed scalar arrays of up to 64 elements
compare at each index. Floating-point fields and array elements follow IEEE equality,
so signed zeros compare equal and a struct containing NaN can differ from itself.

In function bodies, built-in equality compares fields in declaration order and stops
at the first mismatch. A nested struct can define its own `==`. The verifier checks
that operator as a dependency and can expand it on the two field values. For example,
if `Key.==` compares only `id`, two entries can be equal even when their keys differ
in another field. If the field type is an alias of `Key`, the enclosing comparison
uses the underlying struct's equality. Comparing the fields directly can instead
use the alias's own [operator](#enums-interpolation-and-struct-operators).

For struct values, `x in [a, b]` compares `x` with `a` first and stops at the first
match. `x !in [a, b]` negates the result. Both use the underlying struct's equality,
including for aliases. V can construct a later struct before the first comparison,
so the verifier checks each initializer for safety even after a guaranteed match.
Use side-effect-free operands and an equality operator the verifier can expand.

For immutable locals initialized with up to 16 struct values, such as
`items := [a, b, a]` or `items := [a, b, a]!`, the verifier saves each value when
the array is built. Changing a source variable later leaves the copy unchanged.
`items[i]` checks the index and selects all fields of the same element, even
when `i` is a function parameter. The built-in `items.first()` and `items.last()`
check that the array is nonempty and return the corresponding saved values.

In `for i, item in items`, the verifier binds `item` to the saved value at index
`i`. It also tracks short struct literals directly in the loop header, such as
`for item in [a, b]` and `for item in [a, b]!`. V builds the literal once, so
assigning to `b` in the first iteration leaves the second element unchanged.
For a checked slice like `items[lo..]`, the first iteration uses the element at
the original `lo`. A fixed array slice copies its elements. The verifier treats
elements of a dynamic slice as unknown if the body might write shared memory.

For an immutable fixed array of up to 16 saved structs, the verifier also
tracks a copy stored in a local such as `part := items[lo..hi]`. It checks the
bounds and captures them when the slice is made. Indexing, endpoint reads,
loops and searches use the copied values. Search results are relative to
`part`, so a match at `items[lo]` gives index zero. An empty slice has no
matches and still requires a nonempty check before an endpoint read.

For a tracked dynamic array of structs, `saved := items.clone()` keeps the
fields in an independent buffer. The verifier also tracks clones of inline
literals and checked slices such as `part := items[lo..hi].clone()`.
A search in `part` returns an index relative to `lo`. A loop over
`items.clone()` sees the copied values even if the body writes to `items`.
This applies to the built-in method. A user-defined `clone` can return
different elements.

The built-in `reverse()` copies a tracked dynamic array of structs in reverse
order. For example, `part := items[lo..hi].reverse()` checks the slice bounds
and keeps the length `hi - lo`. If the slice is nonempty, `part.first()`
has the fields of `items[hi - 1]` at the time of the call. Searches and loops
use the reversed order. A user-defined `reverse` can change the length or
return different elements.

For a dynamic array of structs, the verifier can resolve a custom
`clone()` or `reverse()` from the element type. It uses the declared result
type. If the method returns a dynamic array, the result has its own unknown
nonnegative length. A guard such as `if part.len > 0` justifies `part[0]`
and `part.first()`. Checking the source length alone is insufficient.

The declared element type determines which array method runs. With
`type Draft = Entry`, a method on `[]Draft` does not override the built-in
method on `[]Entry`. The verifier keeps this distinction for array parameters
and tracked literals. For example, `[Entry{1}, Draft{2}]` has type `[]Entry`,
while `[Draft{1}, Entry{2}]` has type `[]Draft`. A leading spread supplies
the element type even when it contributes no elements. An explicit fixed
array type takes precedence. Fixed array slices and built-in copies keep
the element type. If the type is ambiguous, the call can remain unknown.

The same rules apply to a call directly on a literal or its slice. For
example, `[Entry{1}, Draft{2}].reverse()` uses the method on `[]Entry`,
while `[...[]Draft{}, Entry{2}].clone()` uses the method on `[]Draft`.
The empty spread determines the element type before any elements are copied.

In a chain such as `items.reverse().clone()`, the return type of
`reverse()` selects the next method. Built-in copies preserve the element
type. If a custom `reverse()` on `[]Draft` returns `[]Entry`, the next call
uses `clone()` on `[]Entry`. Check the final result's length before reading
an element when a custom method can change the length.

A call can also start the chain. If `drafts()` returns `[]Draft`,
`drafts().clone()` uses the custom method on `[]Draft`. The verifier
uses the declared return type of a known function or method, even when
it cannot prove how many elements the call returns.

When a local struct literal stores an array in a dynamic array field,
the verifier tracks the initializer's length by field path. For example,
`book.left.ids` and `book.right.ids` can have different lengths even
when both inner structs have the same type. An immutable local can keep
these lengths across calls that receive it by value. Passing its address
can invalidate them. Shared elements can change even when the length stays
the same.

Copying a local struct by value preserves the known lengths of its array
fields. For example, if `page.ids` has two elements, then after
`book := Book{left: page}` and `saved := book.left`, the verifier can
prove that `saved.ids.len == 2`. Replacing `page.ids` later leaves the
lengths in `book` and `saved` unchanged.

A copy of a struct parameter can also use a length that is unknown on
entry. For example, after `saved := src`, a guard on `src.ids.len > 0`
can prove that `saved.ids.last()` is safe. The guard can also precede
the copy if nothing changes the source in between.

After `mut dst := src`, a guard such as `src.ids.len > 0 && src.ids[0] == 1`
can protect a write to `dst.ids[0]`. Assigning a scalar literal or local
variable to an element preserves the lengths of both arrays. The verifier
discards earlier element values because the two arrays can share storage.
The same length tracking applies when the assigned value comes from
another array field. For example, `dst.ids[0] = src.ids[i]` checks
both indices. A read of `src.ids.len` or a built-in scalar read such
as `src.ids.last()` also preserves the destination length. The latter
still requires a nonempty source.

In `page.ids[take(mut other)]`, the verifier can use the saved length
of a local scalar array field when the direct call cannot replace it.
For example, if `take` returns a `u8`, a length of 256 covers every
possible index. The call can still change elements through a shared
array. Passing `mut page` or `&page` can also change the length, making
the order of evaluation matter.

The same check applies to writes such as `page.ids[take(mut other)] = 9`.
When the call cannot replace `page.ids`, later reads can still use its
length. In `dst.ids[0] = page.ids[take(mut other)]`, the verifier checks
whether the call can resize the source and destination separately.

In `dst.ids[0] = clear(mut src)`, a direct call that only
clears another local's array leaves the length of `dst.ids` unchanged.
The verifier can use that length to check the write and later reads.
Passing `mut dst` instead can empty the destination before the write.

For a scalar array field write, the C backend saves the destination
index before evaluating the right side. In
`dst.ids[dst.ids.len - src.ids.len] = clear(mut src)`, the verifier
uses the original length of `src.ids` in the index. If the lengths
start at two and one, the write uses index one even when the call
empties `src.ids`. The saved index must still fit the destination
after the call.

In `dst := Page{ids: src.ids}`, the verifier uses the current length of
`src.ids` for `dst.ids`. A guard on `src.ids.len` can prove that
`dst.ids.first()` is safe. Replacing `src.ids` later leaves the copied
length unchanged. A write to a shared element can affect both arrays.

A mutable local can also keep these lengths across a direct function
call with simple arguments that leave the struct unexposed. For example,
after `mut page := Page{ids: ids}`, a call to `touch(mut ids)` can
change the elements that `page.ids` shares with `ids`. The length of
`page.ids` stays the same.

Passing `page.ids.len` to an `int` parameter by value also preserves
the known length. For example, after `mut page := Page{ids: [1, 2]}`
and `println(page.ids.len)`, the verifier can prove that `page.ids[1]`
is in bounds. Printing `page.ids[0]` also preserves the length. The verifier
checks the index before the call. For scalar elements passed by value,
the index can use built-in integer arithmetic on literals, local integers
and array lengths. For example, after `println(page.ids[page.ids.len - 1])`,
the verifier still knows that `page.ids` has two elements. A call inside
the index or a `mut page` argument can invalidate the length.

Passing the scalar result of a built-in `first()` or `last()` by value
also preserves the length. For example, `println(page.ids.first())`
checks that the array is nonempty and leaves its length available for
`println(page.ids.last())`. This works with nested fields such as
`book.page.ids`. A custom method can change its receiver.

A call to `inspect(page)` with a parameter declared as `page Page`
also preserves the length. The callee receives its own copy of the
array header, even when the caller declared `mut page`. A write to a
shared element can still reach the caller. Passing `mut page` or taking
its address can invalidate the length.

Slicing a dynamic array field of an immutable local preserves the
field's known length. For example, if `book.left.ids` has three elements,
`tail := book.left.ids[1..].clone()` gives `tail` two elements and
`book.left.ids.last()` remains safe. A slice can share elements with its
source, so a write through another name can still change their values.

The initializer can also be a slice. After checking
`0 <= i && i <= items.len`, the field in `box := Box{ items: items[i..] }`
has length `items.len - i`. The elements can still be shared with `items`.

An omitted dynamic array field starts empty unless it has a declared
default. If `Book` declares `left Page` without an initializer, `Book{}`
uses the array defaults from `Page` for `left`. Supplying `left` explicitly
leaves the defaults of an omitted `right Page` unchanged.

The verifier counts ordinary list elements and adds the length of each
spread. For example, `[0, ...[1, 2]]` has three elements.
The spread can also use a fixed array literal, a constant declared with
one in the same module, or an array initializer with a constant length.
`[]int{len: 3}` contributes three elements and `[]int{cap: 3}` contributes
none. A spread of unknown length contributes at least zero elements.
For example, `[0, ...load_ids(), ...[1, 2]]` has at least three elements.
This lower bound applies to field defaults and explicit initializers.
The exact length still depends on what `load_ids()` returns.

In a local struct literal, `p := Page{ids: [...ids]}` copies the current
length of the local array or parameter `ids`. A later append to `ids`
leaves `p.ids.len` unchanged. The verifier can also add lengths from several
spreads, including nested lists. For `[7, ...ids, 8]`, a guard such as
`ids.len < 100` lets it prove that the length is `ids.len + 2`.
If an initializer can change the source or the sum might overflow, only
the lower bound is guaranteed.

A struct literal alongside a spread contributes one element. For example,
if `Entry` has a single integer field and `xs.len < 100`, the verifier can
prove that `Page{items: [...xs, Entry{7}]}` has `xs.len + 1` items.
If an entry calls a function or has a default that can run code, the
verifier may only know the minimum length.

A spread can also use an array initializer. For example,
`p := Page{ids: [...ids, ...[]int{len: n}]}` gives `p.ids.len == ids.len + n`
when the length is valid and the sum fits. A capacity-only initializer such
as `[]int{cap: n}` adds no elements. The verifier still checks the capacity.

When a local struct literal initializes several fields, the verifier can keep
each array length if the initializers cannot change the inputs of other fields.
For example, in `Page{ids: [...xs], spare: []int{len: n}}`, the two lengths
are `xs.len` and `n`. The verifier still checks that `n` is valid. A call
that might clear `xs` in another field can make the copied length unknown.

The source can also be a dynamic array field. For example,
`p := Page{ids: [...source.ids]}` copies the current length of `source.ids`.
A guard on `source.ids.len` can then prove that `p.ids.first()` is safe.
This also works for nested fields such as `book.page.ids`. Replacing the
source field later leaves the copy's length unchanged.

A checked slice such as `...ids[lo..hi]` contributes `hi - lo` elements.
For example, with `0 <= start && start < ids.len`, the field in
`p := Page{ids: [...ids[start..]]}` has a first element. The verifier
checks the slice bounds even when another spread has an unknown length.

Parentheses around a spread operand preserve its length. For example,
`[...(ids), ...([7, ...(more)])]` contributes one element plus the lengths
of `ids` and `more`. If nested lists exceed the verifier's depth limit,
it keeps a lower bound and discards the incomplete sum.

An explicit field initializer replaces the default, even if it is empty.
A default such as `items []Item = [Item{1}, Item{2}]` can leave another
field's length known. If `Item` has only an integer field and `ids` is a
mutable array with two elements, `p := Page{ids: ids}` still gives
`p.ids.len == 2`. Calls in the list or in an omitted field of `Item`
can change shared data.
The built-in `box.items.first()` and `box.items.last()` check that the
field is nonempty. A guard such as `if box.items.len > 0` can prove this
even when the length is unknown.

The same check applies to temporary records, as in `page().ids.last()`.
If `page` consists of `return Page{ids: [...[7, 8], ...[9, 10]!]}`, the
verifier counts four elements. It follows nested literals, known field
defaults and spreads of array initializers such as `...[]int{len: 6}`.
On 64-bit targets, a length such as `2 * 3` also works. On 32-bit targets,
the usual restriction on literal-only arithmetic still applies.
A field initialized with `[7, ...ids]` is nonempty even when `ids` is empty.
For `[...ids]`, save the result in a local and guard the read.
Calling `page()` again can return a different array.

The declared field type determines which method runs. For example,
a custom `first()` on `[]Draft` can handle an empty array. A field of
type `[]Entry` still needs a nonempty check for its built-in `first()`.
Likewise, a method on `type Numbers = []int` leaves the built-in methods
on `[]int` unchanged.

For a dynamic array field such as `box.items`, the declared element
type selects the copy method. Built-in copies keep the field's length
at the time of the call. A custom method can return an empty array
even when the field is nonempty, so check the copy's own length.

For an immutable local initialized with an array of structs, the verifier
can use the element type even when it cannot save the fields. For example,
if an initializer changes a local or the array exceeds 16 elements, a
built-in copy still has the source length. A custom copy still needs its
own length check. Neither case implies a particular field value.

A spread such as `joined := [a, ...items, b]` copies the elements of `items`
into a new array. Changing the source later leaves the copied fields unchanged.
The verifier can combine multiple tracked arrays and checked slices. In
`[...items[lo..hi], b]`, the index of the appended element is `hi - lo`, even
when the slice is empty. For symbolic bounds the verifier uses the source
length as an upper bound. It keeps the fields when the combined upper bound
is at most 16 and the operands have no unmodeled effects.

A spread or built-in copy can also use a slice of a literal, a previous
copy or another slice. For example, `items[1..][..2].clone()` copies the
second and third elements. The verifier checks the first range against
`items.len` and the second against the remaining length.

A slice of a fixed array uses the dynamic array's copy methods. For example,
if `items` has type `[3]Draft`, then `items[1..].clone()` calls the same
method on `[]Draft` as saving the slice in a local and cloning it. A custom
`clone()` can return an empty array even when the slice has two elements.

A spread known to be empty counts as zero towards this limit. For example,
`joined := [a, ...items[i..i], b]` keeps the fields of `a` and `b` even
when `items` is a parameter with unknown contents. The verifier still
checks that `0 <= i && i <= items.len`. A leading empty spread still
determines the element type.

For an immutable local, the verifier can still add up the lengths of
struct arrays and checked slices when the sources are parameters or the
result exceeds 16 elements. It checks that the sum fits in an `int`.
For example, after `if items.len > 1000 { return }`, it can prove that
`joined := [...items, b]` has length `items.len + 1`. The first operand
still determines which copy methods run, even when the fields are unknown.

For a named array, `x in items`, `x !in items` and `items.contains(x)`
compare each element with `x` on the right, even after a match. `items.index(x)`
and `items.last_index(x)` stop comparing at the first match from the respective
end and return `-1` on a miss. Mutable arrays, escaped storage and comparisons
with unknown effects remain conservative.

An opaque field, a longer array or a nested overload that cannot be expanded can
leave the comparison unknown. Contracts support built-in field comparisons only.

A plain struct alias such as `type Sample = Reading` uses the fields, defaults and
invariant of `Reading`. The verifier follows alias chains across imports and checks
literals, updates, nested fields and result contracts using the underlying struct.
It resolves methods on the declared alias first. For example, `s.or_default(0)`
on a `Sample` calls `Reading.or_default` unless `Sample` defines its own
`or_default`.

A floating-point field stores values at its declared precision, including numeric literal
defaults. For example, if `s.x` is an `f32` and `s.y` is an `f64`, storing `0.1` in both
makes `f64(s.x) != s.y` true. Searching a named `f32` array for `s.y` compares the full
`f64` value. Use `f32(s.y)` to round it first.

For floating-point field defaults, the verifier also accepts parentheses, negation,
`f32` and `f64` casts and basic arithmetic on numeric literals. Each `+`, `-`, `*` or `/`
needs a floating-point operand. With an `f32` operand, a decimal literal or an untyped
decimal expression rounds to `f32` before the operation. An explicit `f64` operand
widens the operation instead. For example, `f32(16777216) + 1.0` gives `16777216`,
while `f32(16777216) + f64(1)` gives `16777217` before storage.

The field type determines the final rounding step.
For example, `x f32 = 16777217.0 - 16777216.0` stores `1`. Casting both operands to
`f32` before subtraction stores `0`. The verifier checks division by zero when the
literal uses the default. An explicit initializer replaces that default, including
when it supplies an entire nested struct. Defaults that call functions stay opaque.

For scalar structs, the verifier assumes the declared invariant on entry. It checks
construction, direct arguments, ordinary struct returns and mutable parameters after
deferred blocks run. Callers can use the invariant on the result and on updated mutable
records after a verified direct call. This also applies to `static_predicate` and
`dynamic_predicate` declarations.

A private field of a private struct that only grows, such as the position of a scanner, needs no
invariant. The verifier assumes that it is not negative if it is an `int`, `i32`, `i64` or `isize`
and every write to a field of that name in the module is `++`, or adds or assigns a literal, a
length, or a sum or product of them:

```v shared
module properties

struct Cursor {
	text string
mut:
	pos int
}

fn (mut c Cursor) next() u8 {
	if c.pos >= c.text.len {
		return 0
	}
	c.pos++
	return c.text[c.pos - 1]
}
```

Any other write, such as `c.pos = n` or `c.pos--`, in any function of the module ends that, and so
does taking the address of the field. The same goes for a field of that name in an interface or
one that a generic function of any module writes. A module that casts pointers, calls C functions,
decodes JSON or uses SQL, assembly or a union with more than numbers gets no such assumption. It
relies on the overflow goals of all functions that write the field, so it is not made with
`--only` or when only some files of the module are given. With `--allow-skips`, an overflow in a
skipped function that writes the field goes unnoticed. Test files are not looked at, and
`unsafe` code of other modules is trusted not to change such a field.

The `heap`, `params`, `noinit`, `markused`, `deprecated`, `aligned`, `_pack` and `minify`
struct attributes and field attributes such as `required` or `json` leave field values
unchanged and are accepted. Structs of imported modules, as in `t time.Time`, are modeled
too. The verifier skips other defaults, unions, generic, C and `typedef` structs, embedded
structs. A positional literal such as `Size{w, h}` sets the fields
in declaration order. `Size{ ...base, h: v }` copies `base`, a value of the same type, before
it evaluates `v`; the literal must satisfy the struct's `invariant`. Use a separate
local for an `if` or `match` value in a field initializer or in a call that takes a struct.

Methods with a receiver of any parameter type, including operator overloads such as `==`,
are checked as functions. Calls resolve struct receivers, and builtin methods of other
receivers are abstract calls. The verifier checks the method
independently and expands value-returning calls with the actual receiver and arguments.
A function can expand up to 64 calls across methods, fallible calls, generic specializations,
interface consumers, functions with reference parameters and workers without contracts,
including nested calls. Further expansion skips that function.
Calls to struct methods with `mut` receivers give the receiver a fresh value.
Pointer and static receivers, recursion and contracts on methods remain unsupported.

### Scalar generics and interfaces

```v shared
module properties

interface Getter {
	get() int
}

struct Counter {
	value int
}

fn (c Counter) get() int {
	return c.value
}

fn identity[T](x T) T {
	return x
}

pub fn check_counter(n int) {
	c := Counter{ value: n }
	view := Getter(c)
	assert identity[int](view.get()) == n
	assert identity[f64](0.5) + 0.25 == 0.75
}
```

A generic function needs one type parameter used directly by a parameter. Use explicit
calls such as `identity[int](n)`. The verifier checks every requested specialization over
all inputs of that type. A failure in any of them fails the run. This
provides no guarantee for types absent from the checked calls, so a template that is also called
without a type argument, as in `identity(x)`, is checked the way described next.

Any other generic function, such as one with aggregate types or several type parameters, or a
template without explicit calls, is checked once with every type parameter opaque, which
covers every instantiation: values of a type parameter can only be forwarded, and `[]T` is an
array of opaque elements, which can alias any array or reference parameter. A method of a
generic struct, such as `fn (l List[T]) get() T`, is checked this way too. A type parameter
never names a type, even when a type of the same name exists. Calls to such functions, and
to generic methods such as `l.push(x)` on a
`List[int]`, are abstract calls, and so are inferred calls such as `same(x)`, whose result
`T` takes the type of the first non-literal scalar argument of type `T`, and explicit calls
with any other type argument, such as `decode[Config](s)`. A scalar template called that way,
used as a function value, or public in a module verified on its own, whose importers can
instantiate any type, is checked with its type parameter opaque, like one with inferred
calls. Generic contracts are unsupported.

A parameter can use a local interface containing only immutable integer and Boolean fields.
Its body is checked for arbitrary values of those fields. For an interface with methods,
convert a struct literal or immutable struct variable explicitly, as in `Getter(c)` above.
The concrete receiver must be known. Methods must take no additional arguments and return
an integer or Boolean. Interface returns, mutable bindings, embedded interfaces, dynamic
dispatch through parameters and contracts on interface consumers are unsupported.

### Floating-point arithmetic

The verifier models `f32` and `f64` using IEEE 754 binary32 and binary64 with round-to-nearest,
ties-to-even. It supports unary minus, `+`, `-`, `*`, `/`, comparisons and explicit conversions
between these formats. An integer operand converts to the floating-point type, as in C.
Decimal literals start as `f64`. Literals with an exponent or more than 15 digits are
rounded once from their exact rational value.

In arithmetic and comparisons with an `f32`, an untyped decimal expression rounds to
`f32` as a whole. An `f64` variable or cast widens the operation to `f64`. For example,
with `x := f32(0.1)` and `y := 0.1`, both `x == 0.1` and `x != y` hold. The verifier
checks the divisor after conversion. For an `f32` parameter `x`, the divisor in
`x / 1.0e-50` rounds to zero, while the one in `x / f64(1.0e-50)` stays nonzero.

A named decimal constant can also take the precision of its `f32` operand. With
`const tenth = 0.1`, `const wide = f64(0.1)` and `x := f32(0.1)`, the verifier proves
both `x == tenth` and `x != wide`. It follows plain aliases and looks up imported
constants in their declaring module.

Where you compute a constant can affect rounding on the C backend. With
`const derived = tenth + 0.0`, the comparison `x == derived` uses `f64` and is false.
Writing `x == (tenth + 0.0)` directly rounds the sum to `f32` and is true. The same
distinction matters for division. Given `const tiny = 1.0e-50` and `const small = -tiny`,
`x / small` uses a nonzero divisor, while `x / -tiny` divides by negative zero.
The verifier checks the divisor even when it cannot determine how the quotient
will round on storage.

For arithmetic with a computed constant, the verifier tracks the precision of a
direct assignment, return or cast. With the same `x` and `derived`, `sum := x + derived`
adds in `f64` and rounds the result to `f32` on storage. This makes `sum == f32(0.2)`
true. `f64(x + derived)` preserves the sum in `f64` and equals
`f64(x) + 0.1`.

Unary `+` and `-` preserve these rounding rules. With the same constants,
`negated := -(x + derived)` stores `-0.2` in `f32`, while `f64(-(x + derived))`
keeps the full negated sum. In a comparison such as
`exact := -(x + derived) == -(f64(x) + 0.1)`, the sum stays in `f64` and
`exact` is true. An ordinary assertion can still round a signed operand
when it stores the value for diagnostics.

For a call with a known floating-point parameter, the verifier tracks the
precision at which the function receives the argument. Passing `x + derived`
directly to an `f64` parameter keeps the full sum. An `f32` parameter receives
the rounded sum. This applies when checking preconditions as well.

Argument order can affect the result. Suppose `first(v f64, tag int)` returns
`v`. In `first(x + derived, 0)`, the function receives the full sum. In
`first(x + derived, if flag { 0 } else { 1 })`, V saves the sum in an inferred
`f32` temporary before evaluating the branch. The function receives that
rounded value widened to `f64`. A later `match` expression or a nested call
with a `mut` argument can also cause this early rounding. To keep the full
sum in either call, pass `f64(x + derived)` explicitly.

The same distinction applies to fields in named and positional struct literals.
Suppose `Reading` has fields `value f64` and `tag int`. With the same `x` and
`derived`, `Reading{value: x + derived}` stores the full sum. In
`Reading{value: x + derived, tag: if flag { 1 } else { 0 }}`, V first saves
the sum in an `f32` temporary. An explicit `f64(x + derived)` keeps the full
sum. A direct assignment to `r.value` or a struct update such as
`Reading{...r, value: x + derived, tag: if flag { 1 } else { 0 }}` writes
the sum directly to the `f64` field.

For an imported constant, the verifier reads the value in its declaring module.
When V infers the type of a local, it looks up bare names inside the initializer
in the module declaring the local. This can affect rounding. For example, with
`import math` and no local declaration of `pi`, V stores `f32(1) + math.pi_2` in
an inferred `f64` local. The initializer of `math.pi_2` refers to `pi`.

The same lookup affects comparisons with a plain alias. Suppose `amounts`
declares `const unit = 0.1` and `pub const copied = unit`. In `main`, with
`x := f32(0.1)` and no `unit` in scope, `x + amounts.copied > 0.2` holds.
The addition rounds in `f32` and the comparison widens the sum to `f64`.
If `main` declares `const unit = 0.3`, the comparison stays in `f32` and
`x + amounts.copied == 0.2` holds. The addition still uses the value from
`amounts`.

When the caller has no matching declaration, V also checks builtin constants.
For example, replace `unit` in both declarations in `amounts` with `max_load_factor`.
The builtin declaration uses a decimal literal, so the comparison and the
inferred local `sum := x + amounts.copied` both use `f32`. The addition still
uses `0.1` from `amounts`. A builtin integer literal instead gives an `f64`
comparison and local.

The verifier also follows signs, parentheses and arithmetic on numeric literals.
For example, suppose `amounts` declares `const offset = 0.1` and
`pub const mixed = offset + 0.0`. With `const offset = -3` in the caller,
`sum := x + amounts.mixed` stores an `f32`. With `const offset = u32(3)` or
`const offset = 1 << 2`, the cast or shift makes V infer `f64`. In each case
the arithmetic uses the value from `amounts`.

Conditional and duplicate builtin declarations remain unresolved. If `main`
shadows a builtin name that another module uses in a constant initializer,
V can infer the builtin type for the alias. For example, storing a decimal in
an inferred integer local can truncate it. The verifier leaves the value
unknown when it cannot rule out this type mismatch. When the numeric types
agree, the verifier keeps the declaring module's value. For example, if the
builtin and the module both use `u32` casts, an alias of the module constant
keeps its `u32` value even when `main` declares the same name with a different type.

An ordinary `assert` can store an arithmetic operand in a temporary before
comparing it. Suppose `amounts` declares `const max_load_factor = f64(0.1)` and
`pub const rate = max_load_factor`, while `main` declares `const max_load_factor = 0.3`.
With `x := f32(0.1)`, the C backend evaluates `x + amounts.rate` in `f64`.
In `assert x + amounts.rate == 0.2`, the temporary rounds the sum to `f32`.
In `exact := x + amounts.rate == f64(x) + 0.1`, the comparison uses the full
sum and `exact` is true. Use an explicit cast to choose where rounding occurs.

The temporary can also affect arithmetic with a constant in the same module.
Given `const tenth = 0.1`, `const derived = tenth + 0.0` and `x := f32(0.1)`,
the C backend adds `x + derived` in `f64`. In a library module, the temporary
rounds this sum to `f32`, so `assert x + derived == 0.2` passes. In `main` with
no matching names in other modules, the temporary keeps the full sum and
`assert x + derived > 0.2` passes. If an unconditional import supplies both
names, `derived` and `tenth`, the temporary rounds to `f32` in `main` too.
The values still come from `main`.

In a condition or a Boolean assignment such as `below := x + derived < 0.2`,
the sum stays in `f64`. In the library example, V rounds the literal `0.2`
to `f32`, so `below` is true. In `main` without matching names, the literal
stays in `f64` and `below` is false. To compare the full sum against a fixed
threshold in either module, write `f64(x + derived) < f32(0.2)` or
`f64(x + derived) < f64(0.2)`.

For comparisons and assertion temporaries, V qualifies names inside imported
arithmetic initializers. If `amounts` declares `const tenth = 0.1` and
`pub const derived = tenth + 0.0`, the type of `tenth` comes from `amounts`.
Even if `main` has no `tenth`, both `below := x + amounts.derived < 0.2` and
`assert x + amounts.derived == 0.2` succeed. A plain alias such as
`pub const copied = derived` still uses the caller's lookup for the bare target
when determining precision.

Comparing an expression directly can also differ from comparing a stored result.
In `module main`, with `const tenth = 0.1` and `x := f32(0.1)`, the C backend adds
`x + tenth` in `f32`, then widens the rounded sum for comparison with `0.2`. This
makes `x + tenth > 0.2` true. With `sum := x + tenth`, the comparison `sum == 0.2`
rounds the literal to `f32` and is also true. An imported decimal constant can keep
the direct comparison in `f32`.

A matching constant name in another module can also affect this comparison.
Suppose `main` imports `amounts`, which declares its own `tenth`. The C backend
still reads the value from `main`, but now rounds the comparison literal to
`f32`, so `x + tenth == 0.2` holds. The same rule applies if `main` imports
`prices` and `prices` imports `amounts`. The verifier follows unconditional
imports across files and modules. It stays conservative if every path to the
matching constant includes a conditional import or the declaration is unresolved.
Use an explicit cast such as `x + tenth == f32(0.2)` to specify the comparison precision.

Both signs of zero compare equal. NaN compares unequal to itself, so `assert x == x` can fail for a
floating-point parameter. Counterexamples include the input bit pattern. Division must exclude both
signs of zero. Infinity and NaN are possible results. The verifier assumes separate rounded
operations and does not model fused operations, fast-math optimizations or other rounding modes. An
integer converts to a float with the nearest value, as in `f64(n)`. The result of `x ** y` is
unknown. A float to integer cast such as `int(x)` truncates toward zero and checks that the result
fits the target type, since C leaves other values undefined. Symbolic multiplication can exhaust
the default solver budget. If a query returns `unknown`, retry with a larger budget such as
`--resource-limit 20000000`.

### Function literals

The body of a function literal is checked once where it is written, for all values of its
parameters. A captured name is a copy with an unknown value: what the function knows about it at
that point can be false when the literal runs. A captured array shares its buffer, so the original
escapes. The value of the literal is opaque, and a call of it is an abstract call.

```v shared
module properties

fn apply(f fn (int) int, x int) int {
	return f(x)
}

fn next_below(limit int, x int) int {
	next := fn [limit] (n int) int {
		if n < limit {
			assert n + 1 <= limit
			return n + 1
		}
		return n
	}
	return apply(next, x)
}
```

### References and local heap objects

A local reference to an integer, Boolean or plain struct reads the current value of its target.
Each `&Cell{...}` creates a distinct object. Copying a reference creates an alias, while copying
`*p` snapshots the value. Writes through a mutable struct reference update its mutable fields
for all aliases, including across branches and in deferred assertions.

```v shared
module properties

struct Cell {
mut:
	value int
}

fn read_cell(p &Cell) int {
	return p.value
}

fn check_alias(n int) {
	mut p := &Cell{ value: n }
	alias := p
	copy := *p
	p.value = 4
	assert read_cell(alias) == 4
	assert copy.value == n
}
```

Reference parameters assume live, non-null, read-only targets. Pass an explicit reference to a
function without contracts or named returns. The model assumes successful allocation and skips
escaping or nested references, pointer comparisons and manual deallocation. A reference that is
assigned again, as in `r = &q` or `p++`, is an opaque pointer. A write `*p = x`, `*(p + i) = x`
or `p[i] = x` runs like an abstract call. It does not prove general memory safety.

### Private channels and isolated workers

```v shared
module properties

fn echo(x int) int {
	return x
}

fn round_trip(n int) {
	ch := chan int{cap: 1}
	ch <- n
	x := <-ch
	t := spawn echo(x)
	y := t.wait()
	assert y == n
}
```

A private channel holds integer or Boolean values in FIFO order. Give it a positive literal
capacity with buffer sizes that fit a signed 32-bit byte count. The verifier tracks `.len`
and `.cap` and checks for space on each send and data on each receive. A possible full send
or empty receive fails verification.

A named `spawn` takes a snapshot of scalar arguments to a direct function with a scalar result.
The verifier checks preconditions at launch and makes the result available at `.wait()`.
A second wait on the same path fails verification. Bind the channel and worker handles to
immutable locals. Use receives and waits as the entire right side of a local declaration or
assignment. Invariant loops cannot perform channel operations, spawn, wait
or write through references.

A statement `spawn f(x)` checks the arguments and preconditions of `f` and forgets the memory that
`f` can reach, and so does `spawn x.run()` of a local `x` for methods without preconditions and
`spawn fn (n int) { ... }(x)`. `s.worker = spawn f(x)` stores a handle that is not modeled, and so
does `t := spawn f(x)` when `f` takes or returns other values than numbers. A `select` can run any
of its arms; a value that it receives is unknown. A channel with another element type or a capacity
that is not a positive literal, and one that is closed, stored or selected, is not modeled, like
one that a function literal captures: values received from it are unknown. So are `static` and
`shared` variables. The verifier skips other handle aliases and calls that pass a modeled channel.
It assumes successful worker creation and makes no guarantee about scheduling, termination, races
or deadlocks between threads.

### Defer

Ordinary `defer { ... }` declarations can use supported scalar statements and assertions. One in a
nested block, such as an `if` or a loop body, runs when that block ends. The verifier registers
each declaration in source order and runs only the already registered blocks on each normal exit,
in reverse order. A block observes the latest values of the locals visible at its declaration. The
verifier captures the return value before running deferred blocks. Deferred assertions and safety
checks precede postconditions. Unsupported constructs are still checked at registration on an
unreachable path. The body of a `defer(fn)`, which runs when the function returns, is checked once
where it is written, for any values that the locals can have by then. It must be the first defer of
its function, and the function cannot have an `ensures` clause. Deferred result access, a jump that
runs a `defer` and also leaves a branch in which a variable has a narrower type, and control
transfers from deferred blocks are not modeled. This does not prove unwinding behavior on panic.

A void method can combine `requires c.value < 10`, `modifies c.value` and
`ensures c.value == old(c.value) + 1`. The runtime checks the precondition before
the method body. The verifier assumes it at entry and checks it at direct calls.

Use `decreases n` to select an integer parameter for the recursive descent proof.
Without this clause, the verifier uses the first integer parameter.
In postconditions, `old(x)` names the entry value of an immutable parameter.
For a void method, put `modifies self.len` before `ensures self.len >= old(self.len)`
to capture the scalar field on entry and check it on return. At a direct call, the verifier
uses the postcondition with the entry value from that call. A field named by `modifies`
can change arbitrarily unless a postcondition constrains it. Integer and Boolean fields
outside the write frame keep their entry values. For example, after a call with
`modifies c.n` and `ensures c.n == old(c.n) + 1`, a caller can prove that `c.n`
increased by one and that an integer field `c.cap` stayed unchanged.
Use scalar snapshots. Pointer and container copies can retain mutable storage.

On a method with a mutable receiver, `modifies self.len` restricts direct writes
to that field. A frame can also name a mutable parameter or a global in the same module.
A local variable can be reassigned without appearing in the frame. The compiler checks
indexed writes, appends and each destination in a multiple assignment against the frame.
Calls and unsafe blocks are rejected. The solver does not model globals or
indirect writes, and a frame alone does not establish a postcondition.
These checks are not a whole-language guarantee against panics.

### Integer literal restrictions

Some C-backend constant expressions use narrower or unsigned intermediate types. The verifier
does not prove a different computation in ambiguous cases: contracts and constants reject them,
and in a function body such a literal has an unknown value. A shift of an untyped literal that
does not fit 32 bits, as `1 << 40`, is a goal that always fails. Decimal literals cannot have
leading zeros. The directly written minimum signed integer is rejected; use `~2147483647` on a
32-bit target or `~9223372036854775807` on a 64-bit target. Underscores are accepted as digit
separators.

For untyped signed literals, base-prefixed values must be at most `2147483647`. Decimal
magnitudes from `2147483648` through `4294967295` are ambiguous because of compiler-dependent
unsigned typing. These restrictions do not restrict values held in named `int` variables.
Explicit `int(...)` and `u32(...)` casts of literal atoms establish the target width and
generate a range-check obligation; they can express values excluded by the untyped-literal
rules. A hexadecimal, octal or binary literal above `2147483647` can take the other operand's
integer type when it fits. This applies to arithmetic, bitwise operations and comparisons,
including `word & 0x8080808080808080` and `mask &= 0xffffffff`.

An explicit `f32` or `f64` cast of a positive integer literal uses its full magnitude
through `18446744073709551615`, even on a 32-bit target. Parentheses and unary `+`
preserve that magnitude. For example, `f64(0xffffffffffffffff)` rounds to
`18446744073709551616.0`. For large integers near an `f32` rounding boundary,
the verifier allows both direct rounding and rounding through `f64` first.
This also applies when the C compiler can fold a typed integer expression, as in
`f32(i64(2305843146652647424) + 1)` or `f32(0) + i64(2305843146652647425)`.
Storing the integer in a local variable before conversion uses direct rounding.

In an explicit float cast, negation happens at the integer operand's width before rounding.
For magnitudes from `2147483648` through `9223372036854775807`, the C backend uses signed
64-bit negation on a literal. Parentheses preserve this rule. For example, `f64(-(0xffffffff))`
is `-4294967295.0`. An intervening unary `+` keeps the unsigned 32-bit type of `0xffffffff`,
so `f64(-(+0xffffffff))` is `1.0`. Constants declared in `@[translated]` files also retain
the C unsigned type for nondecimal literals in the unsigned 32-bit range above `2147483647`.

For magnitudes from `9223372036854775808` through `18446744073709551615`, negation wraps
at 64 bits. For example, `f64(-0xffffffffffffffff)` is `1.0`. The decimal spelling
`9223372036854775808` is an exception. Its C type depends on the compiler, so its negation
can give an unknown floating-point value. An intervening unary `+` can also make a decimal
magnitude from `2147483648` through `4294967295` ambiguous.

In a function body, a direct comparison of an integer variable or a built-in `a.pop()` result
with a bare hexadecimal, octal or binary literal also works when it exceeds that type's maximum.
The verifier follows the C conversion to `u32`, `i64` or `u64` according to the literal's
value. For example, a local holding `i32(-1)` compares equal to `0xffffffff`. A local
holding `i64(-1)` compares less than the same literal. The result for an `int` depends on
the target width. See Microsoft's [C4146 explanation][msvc-literals] for unsigned literals.
When comparing an `f64` variable or `a.pop()` result with such a literal through `0xffffffff`,
the conversion to `f64` is exact. The verifier evaluates the pop once in either operand order.

On a 64-bit target, untyped literal-only `+`, `-`, and `*` require operands and results that
fit a signed 32-bit integer. Negating a composed literal expression has the same restriction.
On a 32-bit target, literal-only arithmetic is rejected because its C representation may widen
surrounding expressions. In a function body, `the literal result fits its type` is then a goal
that always fails. Bind wide operands to named, typed locals before using arithmetic.

A comparison such as `y >= 1 << 8` with a typed operand is supported when the composed
literal's value fits that type, because the C backend compares it by its exact value.
Arithmetic that mixes a composed literal with a narrower typed operand still needs a cast.

## Solver results and trust

`v verify` runs one solver process per CPU; `--jobs N` or the `VJOBS` environment variable sets
another number. Results are always reported in source order. The number of jobs does not change the
work budget of a query, but an overloaded machine can make the `--timeout-ms` watchdog fire.

The primary budget is `--resource-limit`, defaulting to 1,000,000 solver work units per query.
Allowed values are 1 through 4,294,967,295. Z3 receives `:rlimit`; cvc5 receives `--rlimit-per`.
These count solver work rather than elapsed time. Units are specific to a solver build and
cannot be compared across backends or versions. See the [Z3 parameters][z3-limits] and
[cvc5 resource-limit documentation][cvc5-limits]. Resource exhaustion is inconclusive.

`--timeout-ms` is a separate emergency watchdog for stuck processes, defaulting to 60,000 ms
and accepting 1 through 3,600,000. It can still interrupt a severely delayed run; it is not
the deterministic proof budget. Counterexample retrieval is a separate invocation with the
same limits. Retrieval failure never changes a disproved obligation into success. Combined
solver output is limited to one MiB. The solver also gets a time limit of its own, ten seconds
above the watchdog, so that it stops even when the verifier was killed.

Ordinary proof obligations require a successful process returning exactly `unsat`; `sat`
means a counterexample exists. The precondition satisfiability query instead requires `sat`;
`unsat` reports impossible requirements. Unknown answers and watchdog interruptions remain
inconclusive. Malformed output, nonzero exits, and solver diagnostics are errors. Callers that
use the contract of a failed callee remain unproved.

`--cache-dir DIR` opts into a trusted local cache of successful exact `unsat` proof queries.
The key covers the final query bytes, schema, solver backend, executable content and reported
version, limits, working directory, and effective environment. Feasibility, counterexample,
unknown, and error results are not cached. A verification session reuses solver identity work;
each new session rehashes the executable, and observable changes invalidate the session identity.
Keep the solver installation and its external dependencies stable during a run.

Cache records are bounded and published atomically. Corrupt or mismatched entries are misses.
Unix entries and directories must belong to the current user and cannot be writable by others;
symlink entries are ignored. On Windows, directory ACLs remain the user's responsibility.
Anyone who can alter the cache is trusted, just as the solver installation is trusted; these
records are memoized answers, not independently checkable certificates. Summaries show cache hits.

| Exit code | Meaning |
| --- | --- |
| `0` | Checked obligations succeeded; coverage complete unless `--allow-skips` was explicit |
| `1` | At least one obligation disproved, unknown, or blocked by a failed callee |
| `2` | Invalid input, malformed syntax, type error, or solver/tool error |
| `3` | Incomplete coverage, or no functions checked, without a proof/tool failure |

Ordinary SMT proofs depend on the V parser and checker, this translation and the selected
solver. The two certificate modes independently check their supported subsets.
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
comments. Each query also states its expected answer: `unsat` for a proof, `sat` for precondition
feasibility. It refuses to overwrite an existing file. Emitting a query is not a proof. When
replaying modular queries,
all required callee obligations must also succeed; an isolated caller query assumes its
callees' contracts.

The implementation lives in `vlib/v/verify`; the command is `cmd/tools/vverify`. Tests cover
contracts, counterexamples, scalar safety, unsupported source, solver protocol errors, process
limits, runtime behavior, production erasure, and formatting. Set `Z3_EXE` and `CVC5_EXE` to run
the real-solver tests when those executables are not on `PATH`.

[msvc-literals]: https://learn.microsoft.com/cpp/error-messages/compiler-warnings/compiler-warning-level-2-c4146
[cvc5-proofs]: https://cvc5.github.io/docs/latest/proofs/output_cpc.html
[sundance]: https://arxiv.org/html/2611.05668v1
[z3-limits]: https://microsoft.github.io/z3guide/programming/Parameters/
[cvc5-limits]: https://cvc5.github.io/docs/latest/resource-limits.html
