# Compile-time execution

V supports explicit execution of V expressions during compilation. The expression can
call ordinary V functions, including functions that use loops, recursion, local mutation, and
collections. The compiler replaces a successful evaluation with its value before generating the
program. A failed evaluation is a compilation error.

```sh
v run main.v
v -o program main.v
```

Compile-time execution is available in the regular compiler without an additional flag or helper
compiler. Evaluation is enabled when the program contains compile-time requests.

## Explicit expressions

Use `$comptime(expression)` to require compile-time evaluation. Functions called from the
expression need no special attribute.

```v
fn fibonacci(n int) int {
	if n < 2 {
		return n
	}
	return fibonacci(n - 1) + fibonacci(n - 2)
}

const answer = $comptime(fibonacci(12))

fn main() {
	assert answer == 144
	assert $comptime(fibonacci(10)) == 55
}
```

Use `$comptime { ... }` to split a computation into steps. The last expression supplies the
value of the block. Local bindings are scoped to the block.

```v
fn main() {
	text := $comptime {
		n := 6 * 7
		n.str()
	}
	assert text == '42'
}
```

The arguments and everything the evaluation reads must be available during compilation.
Constants and values created by the evaluated functions are available. Runtime parameters and
runtime local variables are not available, even when their initializers happen to be literals.
A type query such as `sizeof(value)` can still use a runtime binding's statically checked type
without reading its value.

```v failcompile
fn add_one(value int) int {
	return $comptime(value + 1)
}

fn main() {
	println(add_one(7))
}
```

Evaluation registers the program's declarations and invokes the requested expression. It does
not run the program's `init` functions or `main`.

To validate data while compiling, call a function returning no value with a `$comptime(...)`
statement at module scope or inside a function. Its loops and assertions execute during
compilation without adding a runtime call.

## Functions marked `@[comptime]`

A constant or enum initializer containing an `@[comptime]` call or an explicit
`$comptime(...)` expression is evaluated as a whole during compilation. This preserves normal
conditional and short-circuit evaluation: an attributed call in an untaken branch is not executed.
All inputs to such an initializer must be available at compile time.
Initializers without either marker retain their normal runtime behavior.

An attribute is useful for functions whose main purpose is preparing constant data:

```v
@[comptime]
fn triangular(n int) int {
	mut total := 0
	for i in 1 .. n + 1 {
		total += i
	}
	return total
}

const total = triangular(10)

fn main() {
	assert total == 55
}
```

Ordinary calls outside constant and enum initializers still execute at runtime. Use `$comptime(...)`
at an individual call site when evaluation is required there.

An enum initializer can read a member of an enum declared later, including an implicitly
numbered member. Compile-time evaluation follows these dependencies by member. A reference
back to a different member is valid if the initializers do not form a cycle.

C values are known only to the C compiler. In an initializer that reads a `C.` name, the parts
reading it are left to the C compiler, and each other part containing an `@[comptime]` call is
evaluated separately. This includes both branches of a condition that reads a C value:

```v
#include <stdio.h>

@[comptime]
fn triangular(n int) int {
	mut total := 0
	for i in 1 .. n + 1 {
		total += i
	}
	return total
}

enum Offset {
	end  = C.SEEK_END + triangular(4)
	pick = if C.SEEK_END > 0 { triangular(5) } else { triangular(6) }
}

fn main() {
	assert int(Offset.end) == C.SEEK_END + 10
	assert int(Offset.pick) == if C.SEEK_END > 0 { 15 } else { 21 }
}
```

An initializer that reads a constant or enum member computed from a C value is not evaluated as a
whole; only the `$comptime(...)` expressions inside it are. Functions called during evaluation
cannot read C values.

## Returning a type

An `@[comptime]` function can declare `type` as its return type. Return a type from each
branch. Use `$comptime(...)` where a declaration needs a type, including an alias, a struct
field, a parameter, or a function result. All arguments must be known at compile time.

```v
@[comptime]
fn word(bits int) type {
	if bits <= 32 {
		return u32
	}
	return u64
}

type Word = $comptime(word(32))

struct Packet {
	data $comptime(word(64))
}

fn widen(x $comptime(word(32))) $comptime(word(64)) {
	return u64(x)
}

fn main() {
	p := Packet{ data: widen(u32(42)) }
	assert typeof(p.data).name == 'u64'
	assert sizeof(Word) == 4
}
```

The compiler resolves each call separately. `Word` follows the usual rules for a V type alias.
A function returning `type` cannot be called at runtime.

For a fixed layout, return an anonymous struct directly. When exporting a type from a public
function, place the fields that callers can access under `pub:`. A generic function can use
its type parameters in the fields. Each call substitutes the supplied types into the layout.

For a computed layout, start with `mut s := $struct()` and call `s.add_field(name, type)`
in an ordinary `for` loop. Names must be unique V field identifiers. Fields keep their
insertion order.

```v
@[comptime]
pub fn point_type[T]() type {
	return struct {
	pub:
		x T
	}
}

@[comptime]
fn columns(n int) type {
	mut s := $struct()
	for i in 0 .. n {
		s.add_field('col_${i}', int)
	}
	return s
}

type Point = $comptime(point_type[int]())
type SmallPoint = $comptime(point_type[u16]())
type Row = $comptime(columns(2))

fn main() {
	assert sizeof(SmallPoint) == 2
	p := Point{ x: 20 }
	row := Row{ col_0: p.x, col_1: 22 }
	assert row.col_0 + row.col_1 == 42
}
```

## Constructing data

Compile-time functions can build arrays, maps, and structs using normal V statements. The result
must be a value the compiler can represent in the generated program.
Numeric evaluation follows V's runtime operator and conversion rules, including intermediate
promotion and narrowing at typed boundaries.

This example computes a CRC32 table using fixed-width integer operations and nested loops:

```v
fn crc32_table(poly u32) [256]u32 {
	mut table := [256]u32{}
	for i in 0 .. 256 {
		mut crc := u32(i)
		for _ in 0 .. 8 {
			crc = if crc & 1 == 1 { (crc >> 1) ^ poly } else { crc >> 1 }
		}
		table[i] = crc
	}
	return table
}

const ieee_table = $comptime(crc32_table(0xedb88320))

fn main() {
	assert ieee_table[0] == 0
	assert ieee_table[1] == 0x77073096
	assert ieee_table[255] == 0x2d02ef8d
}
```

The table-building loops execute while compiling. A generator used only by meta expressions is
removed by the usual unused-code elimination. The resulting array, map, or struct follows the
backend's normal rules for literal storage and initialization; precomputing a value does not
promise that every collection has a static, allocation-free runtime representation.

Computed integer constants can also determine fixed-array sizes and enum values:

```v
fn power_of_two(n int) int {
	mut value := 1
	for _ in 0 .. n {
		value *= 2
	}
	return value
}

const capacity = $comptime(power_of_two(3))

enum Capacity {
	large = $comptime(power_of_two(4))
}

fn main() {
	buffer := [capacity]u8{}
	assert buffer.len == 8
	assert int(Capacity.large) == 16
}
```

## Loops and mutation

Loops inside an evaluated function follow the same iteration rules as runtime loops. An array or
string variable used as a loop source is read again at each step, including its current length.
The loop observes elements written before it reaches them, array appends, and reassignment of the
source variable. Shortening the source can end the loop early. Updates made through a mutable loop
value before an append are preserved. The appended elements remain in the array and are visited:

```v
fn double_and_grow() []int {
	mut values := [1, 2, 3]
	for mut value in values {
		value *= 2
		if values.len < 5 {
			values << 1
		}
	}
	return values
}

fn main() {
	assert double_and_grow() == [2, 4, 6, 2, 2]
	assert $comptime(double_and_grow()) == double_and_grow()
}
```

An ordinary map loop also observes updates to values and newly inserted entries. A loop containing
a direct deletion from the iterated map uses a snapshot of its entries, following the runtime
compiler's rules.

A range end such as `end` or `values.len` is read again for each loop condition. Function calls and
arithmetic expressions used as range ends, such as `bound()` or `end + 0`, are evaluated once before
the loop.
Calls and slices used as collection sources are also evaluated once: `text.split(',')` keeps its
original result, and `values[..end]` keeps its original slice bounds. Keep changes to live sources
and bounds finite; a nonterminating compile-time loop fails when it exhausts the evaluation budget.

## Strings and formatting

Compile-time evaluation supports formatted interpolation and string conversion of arrays, maps,
and structs. Formatting follows the same rules as an ordinary runtime expression, including
numeric bases, width and precision, and nested aggregate values. Pure V custom `str` methods
also participate when a value is nested in an array, map, or struct.
Use an explicit `.str()` call for a method with a mutable receiver; implicit conversion rejects
such methods so their receiver updates cannot be lost.

```v
struct Entry {
	name  string
	score int
}

fn make_report() string {
	code := u32(42)
	values := [1, 2, 3]
	counts := {
		'v': 2
	}
	entry := Entry{'V', 3}
	return '${code:04x}\n${values}\n${counts}\n${entry}'
}

const report = $comptime(make_report())

fn main() {
	assert report == make_report()
	assert report.starts_with('002a\n[1, 2, 3]\n')
}
```

Formatting still requires compile-time inputs. A width or precision computed inside an evaluated
function is available; a runtime parameter at the `$comptime` call site is not. String results
are limited to 16 MiB, including padding and repeated text. Aggregate rendering counts toward
the evaluation budget.

String conversion requires a supported value representation. Pointer fields, unions, generic
structs, scalar interface values, and sum values with an ambiguous concrete variant produce
diagnostics. Non-ASCII C `char` values are also rejected because their signedness depends on the
target C compiler; use `rune` for Unicode characters.

## Checks and limits

Meta expressions remain subject to ordinary V type and visibility checking. Evaluation does not
make an invalid function argument, an inaccessible declaration, or an invalid branch legal.
Diagnostics retain the source location of the expression that requested evaluation.

Evaluation is bounded. The default budget is 1,000,000 evaluation steps per expression. Increase it
for larger computations with `-meta-limit`:

```sh
v -meta-limit 5000000 main.v
```

The evaluator also limits recursive call depth to 64 frames. Exceeding a limit reports a compilation
error instead of leaving compilation running indefinitely. A panic, failed assertion, division by
zero, or out-of-bounds access encountered during evaluation is also a compilation error.

Compile-time evaluation with `-check-overflow` is currently unsupported. The compiler rejects
programs containing compile-time requests when this option is set because the evaluator does not
yet implement its panic-on-overflow behavior. Programs without such requests can still use it.

The evaluator supports ordinary pure V computation. Access to mutable globals, operating-system
builtins, and native C functions is rejected. Imported pure V functions can participate; a call
that reaches an unsupported runtime operation fails instead of becoming a runtime initializer.

Evaluation uses the selected target's source files and conditional branches. Supported layout
queries, such as `sizeof(voidptr)`, use the compilation target selected by `-os` and `-arch`.
Portable C output (`-os cross`) has no fixed target layout, so layout queries are rejected there.
Layouts that depend on the selected C compiler are rejected. This includes empty aggregates and
aggregates containing them; evaluation reports an unsupported layout instead of guessing a size.

Function values and other execution-only objects cannot escape into the generated program as
meta results. Optional values can be materialized in both their present and absent forms. Handle
a fallible function's `!T` result inside the compile-time expression before returning its payload.
Conversions of type aliases implementing `IError` to interfaces produce a compilation error
during evaluation. This applies to aliases of scalar and aggregate types.
A native pointer cannot be transferred from the compiler process to the generated program.

A function [returning a type](#returning-a-type) can supply the type for a declaration.
The evaluator cannot generate syntax trees.

## Testing meta code

Compare a function's compile-time result with its runtime result when testing algorithms that
depend on numeric widths, shifts, floating-point rounding, or mutation during iteration.
Compiler regression tests also inspect generated C to verify that compile-time calls do not remain
as startup computations.

Check the examples in this document with:

```sh
v check-md doc/meta.md
```

The integration suites cover execution, diagnostics, and comparisons with runtime behavior:

```sh
v vlib/v/compiler_tests/meta_test.v
v vlib/v/tests/android_eval_failing_tests_and_meta_review_test.v
```
