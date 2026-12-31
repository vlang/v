# Sum types in depth

> The exhaustiveness rule is in the parent skill. This reference covers: sum
> types, `match` as an expression, `is` and `as`, and enums at a boundary.

V's answer to "this is one of a fixed set, and I want the compiler to know" is a
sum type, or an enum when no variant carries data.

```v ignore
// A sum type: a number, or the text that explains it.
type Id = int | string

// An enum: a closed set with no payload.
enum Status {
	pending
	running
	done
}

// A sum type whose variants carry different data.
type Node = int | string | []int
```

## Fixed arrays of sum types

When assigning a literal to a fixed array of sum types, you can supply the
variant values directly. Here the same element holds an array and then a Boolean.

```v
type Item = []int | bool

fn main() {
	mut items := [Item(false)]!
	items = [[1, 2]]!
	assert (items[0] as []int) == [1, 2]
	items = [true]!
	assert items[0] as bool
}
```

## match is an expression

Every branch produces a value, so `match` can be returned directly. Inside each
branch of a `match` over a sum type, the value is already narrowed to that
branch's type:

```v
type Id = int | string

fn describe(id Id) string {
	return match id {
		int { 'numeric id ${id + 1}' }
		string { 'text id ${id.len}' }
	}
}

fn main() {
	println(describe(41))
}
```

The subject of `match` is a full expression; parentheses may enclose only part of it.
Separate `match` from a parenthesized subject with whitespace. An adjacent `match(...)`
calls a function named `match`:

```v
fn match() int {
	return 18
}

fn main() {
	a := 1
	b := 2
	result := match (a << 4) | b {
		18 { 'ok' }
		else { 'else' }
	}
	assert result == 'ok'
	assert match() == 18
}
```

## Exhaustiveness

A `match` over a sum type must cover every variant. The diagnostic names what is
missing: ``match must be exhaustive (add match branches for: `string` or `else {}`
at the end)``. There are two responses, and which one is right depends on the
intent:

| Situation | Response |
| --- | --- |
| Every variant is meaningful here | add the missing branch |
| A new variant should not change this code | add `else { ... }` |

An `else` branch is a decision to be open-ended, not a convenience. Reaching for
it to silence the error turns a compile-time guarantee into a runtime `else`.

Plain (non-flag) enum matches whose conditions name enum variants are checked
for exhaustiveness too: cover every declared value or add `else`. This statement
match is rejected because `.done` is missing:

```v failcompile
enum Status {
	pending
	running
	done
}

fn main() {
	status := Status.done
	match status {
		.pending { println('queued') }
		.running { println('in progress') }
	}
}
```

A `match` on a public enum marked `@[non_exhaustive]` requires an `else` branch
outside the enum's defining module. The diagnostic asks for that fallback
whether the match lists some or all of the known variants.

## Alias variants

If an alias and its base type are declared as separate sum variants, `is` keeps
them distinct, just like `match`.

```v
type Version = string
type Value = Version | string

fn is_version(value Value) bool {
	return value is Version
}

fn main() {
	assert !is_version(Value('plain'))
	assert is_version(Value(Version('go1')))
}
```

## Narrowing with is and as

```v
type Value = int | string

fn f(v Value) string {
	if v is int {
		return 'int ${v + 1}'
	}
	if v is string {
		return 'text ${v.len}'
	}
	return ''
}

fn main() {
	println(f(1))
}
```

`is` tests a variant and narrows the value inside the branch, so `as` is rarely
needed; `v as string` unwraps explicitly, and panics on the wrong variant.

## Common fields in generic functions

Reading a field from a sum-typed local or parameter requires that every variant have the field
with the same type. Generic functions and methods apply that rule when their concrete types are
known. Narrow the value with `is` or `match` before reading a variant-specific field.

```v failcompile
struct FieldNumber {
	value int
}

struct FieldNegation {
	inner int
}

type FieldExpr = FieldNegation | FieldNumber

fn read_field[T](e T) int {
	return e.value
}

fn main() {
	println(read_field(FieldExpr(FieldNumber{3})))
}
```

## Pointer casts

Take `&value` to refer to an existing sum. A cast to a pointer to the same sum would
point to a copy and is rejected outside `unsafe`.

```v failcompile
type Value = int | string

fn main() {
	value := Value(42)
	_ = &Value(value)
}
```

Dereference an ordinary struct pointer with `*p`. An `as` cast cannot remove its pointer layer:

```v failcompile
struct Item {
	value int
}

fn main() {
	p := &Item{1}
	_ := p as Item
}
```

## Enums are not strings

An enum variant is `.running`, not `'running'`. Comparisons like
`status == 'running'` do not compile, which is the point: the compiler is holding
you to the closed set.

Use an enum where the set is closed. Use a string only where the value crosses a
boundary you do not control — a JSON field, a command line flag, an environment
variable — and convert at that edge. `from_string` returns an option:

```v
import os

enum Status {
	pending
	running
}

fn main() {
	status := Status.from_string(os.getenv_opt('STATUS') or { 'pending' }) or {
		eprintln('unknown status')
		return
	}
	println(status)
}
```

## Reassigning a narrowed value

A multiple-return assignment replaces a sum variable as a whole, even inside a branch
where that variable was narrowed to another variant:

```v
type Value = int | string

fn next_value() (string, int) {
	return 'updated', 1
}

fn main() {
	mut value := Value(1)
	mut count := 0
	if value is int {
		value, count = next_value()
	}
	assert value is string
	assert (value as string) == 'updated'
	assert count == 1
}
```

## Aliases versus structs

A generic sum constructed inside an imported module keeps the caller's type argument.
For example, passing a `main` struct to a module's `leaf[T]` preserves that struct in
the returned `Node[T]`, including when the function explicitly casts `Node[T](Leaf[T]{...})`.
The runnable example is `generic_sum_module_argument_test.v` in the parent skill directory.

| Need | Use |
| --- | --- |
| A closed set with no payload | `enum` |
| A closed set where some carry data | sum type |
| A fixed set of named fields | `struct` |
| An open set of string keys | `map[string]T` |

A struct with an `is_valid bool` field where every other field is meaningless
when it is false is a sum type written the long way, and it will not be checked.

## Testing them

An exhaustive `match` needs no test to prove the compiler checked it. Test the
behaviour at the boundary instead — the conversion from the outside world, which
is where a sum type actually goes wrong:

```v ignore
fn test_status_from_string_rejects_an_unknown_value() {
	status := Status.from_string('running') or { panic('rejected a valid name') }
	assert status == .running
	assert Status.from_string('sideways') == none
}
```

See [v-testing](../../v-testing/SKILL.md) for assertion forms.
