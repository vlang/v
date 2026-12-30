---
name: v-lang
description: V language rules for options, results, sum types, mutability, generics, and comptime.
license: MIT
---

# The V rules that bite

Most mistakes an agent makes in V are not algorithmic. They are these rules, and
each one fails in a way that does not look like the mistake.

The V language rules that make code which looks right fail to compile or behave wrongly - ?T
versus !T, sum types and match exhaustiveness, mut receivers, module names matching directories,
comptime $ forms, and explicit type conversion. Use when writing or reviewing any V code that
uses an Option, a Result, a sum type, a match, generics, or a custom flag, and when a V compiler
error names an option, a result, exhaustiveness, mutability, or a module. Does not cover the
build and test loop (see v-workflow), writing tests (see v-testing), reading a V project through
the MCP server (see v-mcp), scripting in V (see v-scripts), or the wider command surface (see
v-tools).

## Resource Routing

- `references/OPTION-RESULT.md` - Read when deciding whether a function returns
  `?T` or `!T`, or when an `or {}` block is not doing what you expected.
- `references/SUMTYPES.md` - Read when modelling a closed set of states, or when
  `match` reports a non-exhaustive match.
- `references/COMPTIME.md` - Read when a symbol only exists on some platforms, or
  when reaching for reflection, `$embed_file`, or compile-time execution with `$comptime`.
- `references/MUTABILITY.md` - Read when an assignment is rejected, or when a
  mutation to a field does not reach the caller.

## Quick Reference

| You want | Write | Not |
| --- | --- | --- |
| A value that may be absent | `fn f() ?int` | `return 0` as a sentinel |
| An operation that can fail | `fn f() !int` | `return -1` |
| Propagate an error | `x!` in a function returning `!T` | `x or { panic(err) }` |
| Unwrap, with a default | `x or { 0 }`, on an option or a result | a sentinel return |
| Branch on a closed set | `enum` + a `match` on every variant | a string constant |
| Mutate an argument | `fn f(mut x T)`, called as `f(mut x)` | `x = ...` on a plain one |
| Mutate the receiver | `fn (mut t T)` | `fn (mut t &T)` (rejected) |
| Select or repeat code at compile time | `$if`, `$for` | a runtime `if` |
| Execute a V function at compile time | `$f(args)` or `$comptime(expression)` | an ordinary call |
| State what a caller must supply | `requires` | a comment |
| State what a function promises | `ensures` over `result` | a comment |

## `?T` is not `!T`

`?T` holds a value or `none`. `!T` holds a value or an error. They unwrap
differently, and using one where the other belongs is a type error rather than a
logic error.

```v ignore
// An option: absence is part of the answer.
fn find_port(cfg Config) ?int {
    if !cfg.has_port {
        return none
    }
    return cfg.port
}

// A result: the operation can fail, and the failure carries why.
fn read_port(path string) !int {
    lines := os.read_lines(path) or {
        return error('cannot read ${path}: ${err.msg()}')
    }
    ...
}
```

The `or { ... }` block supplies a fallback value or leaves with `return`,
`break`, `continue` or `panic`; a `return` there follows the enclosing function's
return type. When assigning to an option, the fallback may be `none` or an
optional value. See the executable example in `references/OPTION-RESULT.md`.
`err` exists only in the block of a **result**. To pass an error up unchanged,
write `x!`.

**Default**: return `!T` for anything that touches the outside world, and `?T` for
a lookup that is legitimately absent. Full detail, including how to propagate and
when a default is honest, in `references/OPTION-RESULT.md`.

## Sum types and match

V enums and sum types plus `match` are the way to model a closed set. A `match`
over a sum type is checked for exhaustiveness, which is the point: adding a
variant turns every incomplete `match` into a compile error instead of a silent
fallthrough. Plain (non-flag) enum matches whose conditions name enum variants
are checked too: cover every declared value or add `else`.

The diagnostic names what is missing: ``match must be exhaustive (add match
branches for: `string` or `else {}` at the end)``. Two ways out — handle every
variant, or add an `else` branch and accept that a new variant changes nothing.

```v ignore
enum Status {
	pending
	running
	done
	failed
}

fn label(s Status) string {
	return match s {
		.pending { 'queued' }
		.running { 'in progress' }
		.done { 'finished' }
		.failed { 'could not finish' }
	}
}

fn main() {
	assert label(.done) == 'finished'
}
```

Variants are shared: `type Job = Status | string` is a sum type, and a `match`
over it must handle both sides. See `references/SUMTYPES.md`.

A public enum or sum type marked `@[non_exhaustive]` opts into an open contract:
code in other modules must add an `else` branch even when it lists every current
variant, so the defining module can add one later without breaking them. Inside
the defining module, matching stays exhaustive without a fallback.

## mut is not optional

Function arguments are immutable. A receiver is immutable unless it is declared
`mut`. This is the single most common V compile error, and it always has the same
cause: the author assumed mutation was the default.

```v ignore
struct App {
mut:
	port int // a field is assignable only in a `mut:` section
}

// Rejected: `app` is immutable.
// fn serve(app App) { app.port = 8080 }

// Rejected too: a pointer does not make it writable.
// fn serve(app &App) { app.port = 8080 }

// Accepted, and the caller sees the change: call it as `serve(mut app)`.
fn serve(mut app App) {
	app.port = 8080
}
```

Changes to a `mut` parameter or receiver reach the caller. A parameter declared
as `mut n int` is rejected. A generic `mut n T` can specialize to `int` and update
the caller's variable. A closure capture is a copy. See `references/MUTABILITY.md`
for examples of both parameter declarations.

When `T` is inferred from a `fn (mut T)` callback, it is the callback parameter's
value type. The reference used to pass the mutable parameter does not add a pointer
to `T`. `generic_mut_callback_test.v` checks that the callback updates its caller.

A callback declared to return `[]T` must return an array even when `T` still needs
inference. Return `[value]`, or use `maps.to_array` for one value per map entry:

```v failcompile
import maps

fn main() {
	values := {
		'a': 1
	}
	_ = maps.flat_map(values, fn (key string, value int) int {
		return value
	})
}
```

## Generic numeric casts

Use an explicit cast to convert a method result to the specialized numeric type.

```v
fn parse_float[T](text string) T {
	return T(text.f64())
}

fn main() {
	assert parse_float[f32]('2.5') == f32(2.5)
}
```

## Required fields in generic literals

A generic struct literal must satisfy the required fields of the concrete struct type.
Code that intentionally needs a default value before populating those fields can use `$zero(T)`.

```v failcompile
struct Config {
	name string @[required]
}

fn make_default[T]() T {
	return T{}
}

fn main() {
	_ = make_default[Config]()
}
```

For a struct type, `?T{}` is `none`. Return `$zero(T)` as `?T` to create a present
option containing the default value, including declared field defaults.
`generic_optional_default_test.v` checks this example.

```v ignore
struct Config {
	count int = 42
}

fn present_default[T]() ?T {
	return $zero(T)
}

fn main() {
	value := present_default[Config]() or { panic('missing value') }
	assert value.count == 42
}
```

## Fixed arrays returned by generic callbacks

When an imported generic struct stores a callback returning a fixed array, the array element
keeps its original module even if the struct's module declares a type with the same name.
See `generic_fixed_array_module_test.v`.

## Returning a generic struct with another value

Use concrete type arguments in the return signature.

```v
struct Box[T] {
	value T
}

fn pair(n int) (Box[int], int) {
	return Box[int]{n}, n + 1
}

fn main() {
	box, next := pair(4)
	assert box.value == 4
	assert next == 5
}
```

## Raw pointers passed to generic callbacks

`array.pointers()` requires `unsafe` and returns raw pointers. A callback taking `T`
needs a value of `T`: convert a pointer to `&T` and dereference it first.
`generic_raw_pointer_callback_test.v` checks this example.

```v ignore
struct Item {
	value int
}

fn any_value[T](values []T, pred fn (T) bool) bool {
	for raw in unsafe { values.pointers() } {
		typed := unsafe { &T(raw) }
		if pred(*typed) {
			return true
		}
	}
	return false
}

assert any_value([Item{2}], fn (item Item) bool { return item.value == 2 })
```

Putting the array access in `unsafe` does not convert its `voidptr` elements to `T`.
Passing an element directly to the callback is a type error when `T` is `Item`:

```v failcompile
struct Item {
	value int
}

fn any_value[T](values []T, pred fn (T) bool) bool {
	for raw in unsafe { values.pointers() } {
		if pred(raw) {
			return true
		}
	}
	return false
}

assert any_value([Item{2}], fn (item Item) bool { return item.value == 2 })
```

## Module names must match directories

`module foo` must live in a directory named `foo`. `import foo` of a directory
whose files say `module bar` fails with *"bad module definition: ... imports
module "foo" but ... is defined as module `bar`"*. The `module` line carries no
hierarchy — the directory nesting supplies it.

This is why a file named after a directory does not make a module: the
directory does.

## Type aliases in nested generic calls

An alias passed to a generic function keeps its identity. A separate call with a
plain integer inside the same function infers `int`.

```v
type Id = int

fn kind[T](_ T) string {
	return T.name
}

fn describe[T](item T) string {
	return kind(item) + ' ' + kind(1)
}

fn main() {
	assert describe(Id(7)) == 'Id int'
}
```

## Generic pointer comparisons

For a generic value parameter `value T`, substituting `T = &Struct` keeps the value
comparison used by struct pointer locals. Two distinct pointers with equal struct
contents compare equal. An explicit reference parameter `value &T` keeps its reference
semantics. `generic_pointer_equality_test.v` checks both forms.

## Function fields in generic structs

Calling a field of type `fn () T` preserves the concrete return type across modules.
For example, `generic_fn_field_result_test.v` checks arrays of two distinct types named
`Loop` returned through the same generic method.

## Generic methods and pointer fields

A generic method can share the name of a `voidptr` field on its receiver.
`slot.state` reads the field and `slot.state[State]()` calls the method.

```v ignore
struct State {
	value int
}

struct Slot {
	state voidptr
}

fn (slot &Slot) state[T]() &T {
	// The caller uses the same type as the original pointer.
	return unsafe { &T(slot.state) }
}

fn main() {
	data := State{ value: 42 }
	slot := Slot{ state: &data }
	assert slot.state == voidptr(&data)
	assert slot.state[State]().value == 42
}
```

## Names in generic return expressions

In an unconditional arithmetic return expression, V reports an undeclared name even if
the other operand has a generic type and the function is never called.

```v failcompile
fn add[T](a T) T {
	return a + missing
}

fn main() {}
```

## Comptime is `$`, and it excludes branches

A generic callback's return type can be `void`. An explicit `call[void]` creates a
specialization, and `$if T is void` selects its branch without treating `void` as an
unresolved type parameter. See `generic_void_callback_test.v` for an executable example.

Anything starting with `$` runs while the compiler runs. The branches of an
`$if` are **excluded entirely** on a platform that does not match, which is the
only reason a platform-specific import inside one is safe.

```v ignore
$if windows {
    import sys.windows as wsys
}
$if linux {
    import sys.linux
}
```

A runtime `if` that mentions a platform-specific symbol will not compile on the
other platforms, because there is no exclusion. Available in `$if` (among many
others): `windows`, `linux`, `macos`, `ios`, `js`, `freebsd`, `android`, `termux`,
`debug`, `prod`, any condition negated with `!`, and your own
`$if custom_flag ? { ... }`, enabled with `-d custom_flag` — note the `?`: without
it, a build that does not pass the flag fails with `undefined ident`.
Follow the diagnostic's `-d custom_flag` or `$if custom_flag ?` suggestion. Use the optional
form's `$else` branch for behavior enabled by default. `custom_flag_diagnostic_test.v`
checks the diagnostic and both flag states.
`$d('name', default)` is different: it reads the value of `-d name=value`.

Reflection is `$for` over type metadata: inside `$if field.typ is $sumtype`,
`$for variant in field.typ.variants` visits each variant. See `references/COMPTIME.md`.

## Contracts are checked, and can be proved

`requires` and `ensures` are clauses of a function signature, not statements in
its body. They use ordinary V Boolean expressions, and `result` exists only in
`ensures`:

```v
fn successor(x u32) u32
	requires
		x < 100
	ensures
		result == x + 1
{
	return x + 1
}

fn main() {
	assert successor(41) == 42
}
```

A normal build checks preconditions at entry and postconditions on return;
`-prod` erases the checks after type checking. `v verify` proves them for every
allowed input with an SMT solver. See [v-verify](../v-verify/SKILL.md) for the
prover and its subset: a contract the checker accepts may still be outside what
the verifier can prove.

## Numeric conversions

An integer widens implicitly to a larger integer type, as in `i8 + i64`, and an
integer mixes with a float in arithmetic. A float is never assigned to an integer
implicitly: `int(x)` says where the fraction is dropped. `int` follows the
pointer width with the C backend, so 64 bits on a 64-bit target; use `i32` or
`i64` when the width matters, as in a file format or a protocol.

On C, AMD64 and ARM64, use a fixed-width integer such as `u24` or `u257` for arithmetic
that wraps at that precision. Use `bitsof` for the declared width and `sizeof` for the
number of bytes in storage. Use `packed: true` to store adjacent elements across byte
boundaries. Both forms below create a fixed-size array of eight elements.

```v
fn main() {
	assert bitsof(u24) == 24
	assert sizeof(u24) == 3
	assert sizeof(u257) == 33
	assert (u257(1) << 256) * 2 == 0
	mut samples := [8]u7{packed: true}
	samples[0] = 127
	samples[1] = 65
	assert samples[0] == 127 && samples[1] == 65
	other := []u7{len: 8, packed: true}
	assert sizeof(samples) == 7
	assert sizeof(other) == 7
	assert u24(0xff_ffff) + 1 == 0
	assert f64(i24(-123)) == -123.0
}
```

Direct floating-point casts are unsupported for custom integers wider than 64 bits.

```v failcompile
fn main() {
	x := i65(1)
	println(f64(x))
}
```

Be explicit at the boundary, and prefer `strconv` over hand-rolled parsing.

## Validation

After changing V code, prove it rather than reading it again:

```bash
v -check path/to/file.v        # type-check only, no binary
v fmt -verify path/to/file.v  # would the formatter change it?
```

For library code rather than a `main` module, `-check` alone fails with *"project
must include a `main` module"*; use `v -check -shared path/to/file.v`.

Run both before you report the change done. See `v-workflow` for the full loop.

## Related Skills

- **The build and test loop**: see [v-workflow](../v-workflow/SKILL.md) for
  `v.mod`, dependencies, when `./v self` is required, and the flags that go
  before the subcommand.
- **Writing tests**: see [v-testing](../v-testing/SKILL.md) when the change needs
  a `_test.v` file, or when `?T` and `!T` need asserting.
- **Asking the compiler**: see [v-mcp](../v-mcp/SKILL.md) when you want the
  declarations, references or diagnostics of a file without reading it, or when
  you want to edit through an AST-aware rename.
- **Memory and GC**: see [v-memory](../v-memory/SKILL.md) for GC modes, ownership
  checking and `unsafe`.
