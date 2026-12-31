# Options and Results in depth

> The decision table is in the parent skill. This reference covers: the unwrapping
> forms, propagating an error, and when a default value is honest.

`?T` is an **option**: the value may be absent, and absence is a normal answer.
`!T` is a **result**: the operation can fail, and the failure carries a reason.

## Choosing one

| Question | Answer | Type |
| --- | --- | --- |
| Can this legitimately have no value? | absence is a normal answer | `?T` |
| Does this touch the filesystem, network or a caller? | it can fail | `!T` |
| Does the caller need to know *why* it failed? | `!T` | `!T` |
| Is absence a bug rather than an outcome? | use `!T` and say so | `!T` |
| Is this a lookup in a map or a struct field? | `?T` | `?T` |

Prefer `!T` as the default. An option forces every caller to invent a meaning for
`none`; a result at least makes them read the message.

## Returning a reference and a status

Use an optional reference for the value that may be missing. The status remains available
in both cases.

```v
struct Entry {
	id int
}

fn first(entries []Entry) (?&Entry, int) {
	if entries.len == 0 {
		return none, 404
	}
	return &entries[0], 200
}

fn main() {
	entries := [Entry{7}]
	found, status := first(entries)
	assert status == 200
	entry := found or { panic('missing entry') }
	assert entry.id == 7
	missing, code := first([])
	assert missing == none
	assert code == 404
}
```

## Converting strings and numbers

Convert the value before wrapping it in an option.

```v
number := ?int('42'.int())
text := ?string(42.str())
assert (number or { 0 }) == 42
assert (text or { '' }) == '42'
```

```v failcompile
println(?int('42'))
```

```v failcompile
println(?string(42))
```

## Accessing the payload

An option has no `.ok` or `.value` fields. Use a guard to access the payload.

```v failcompile
number := ?int(42)
println(number.ok)
println(number.value)
```

```v
number := ?int(42)
if value := number {
	assert value == 42
}
```

The branches determine the type of a guard expression. Here `limit` is a `time.Time`,
and subtracting another `time.Time` gives a `time.Duration`.

```v
import time

deadline := ?time.Time(time.unix(15))
delay := if limit := deadline { limit - time.unix(10) } else { time.second }
assert delay == 5 * time.second
```

## Taking the address of an option field

`&token.letter` points to the whole option, even when it holds `none`. Use `*field` in a guard
to read the option. Only the assignment through the pointer requires `unsafe`.

```v
struct Token {
mut:
	letter ?rune
}

fn set_letter(field &?rune) {
	unsafe {
		*field = `é`
	}
}

fn main() {
	mut token := Token{}
	field := &token.letter
	assert *field == none
	set_letter(field)
	if letter := *field {
		assert letter == `é`
	} else {
		assert false
	}
}
```

## The unwrapping forms

Inside an imported generic function, `or` keeps the caller's concrete type when a local
type has the same name. For example, this `FlagConfig` stays distinct from `flag.FlagConfig`:

```v
import flag

struct FlagConfig {}

fn main() {
	config, rest := flag.to_struct[FlagConfig](['app'], skip: 1) or { panic(err) }
	assert config == FlagConfig{}
	assert rest.len == 0
}
```

```v
import os

fn config_size(path string) !int {
	// 1. Propagate as is: `!` hands the error to the caller unchanged. It needs the
	//    enclosing function to return a result.
	text := os.read_file(path)!
	return text.len
}

fn checked_size(path string) !int {
	// 2. Propagate with context. `err` is in scope inside the block of a result.
	return config_size(path) or { return error('config ${path}: ${err.msg()}') }
}

fn main() {
	// 3. Handle and leave: the block exits the enclosing function.
	size := checked_size('app.conf') or {
		eprintln('skipping: ${err.msg()}')
		return
	}
	// 4. Default: the block supplies a replacement value. This works on a result
	//    as well as on an option.
	limit := checked_size('limits.conf') or { 100 }
	// 5. Abort, only where a value is needed unconditionally, and never in a
	//    library that a caller depends on.
	home := os.getenv_opt('HOME') or { panic('HOME is not set') }
	println('${size} ${limit} ${home}')
}
```

Use `err.msg()` in a Result's `or` block. The `IError` interface has no `message` field.

```v failcompile
fn fail() ! {
	return error('test')
}

fn main() {
	fail() or { println(err.message) }
}
```

The block of `or` supplies a fallback value or leaves with `return`, `break`,
`continue` or `panic`. A `return` there follows the enclosing function's return
type, not the type of the call that failed. `err` exists only in the block of a
result: an option has no error to name, so its block cannot use `err`.

When assigning a result to an option, use `or { none }` to turn failure into
absence. This sets the option and continues the enclosing function:

```v
fn build(fail bool) !int {
	if fail {
		return error('cannot build')
	}
	return 7
}

fn run(fail bool) !int {
	mut value := ?int(99)
	value = build(fail) or { none }
	return value or { -1 }
}

fn main() {
	assert (run(false) or { panic(err) }) == 7
	assert (run(true) or { panic(err) }) == -1
	mut value := ?int(none)
	value = build(true) or { ?int(13) }
	assert (value or { -1 }) == 13
}
```

## Propagating without adding noise

`!` (or `?` for an option inside an option-returning function) is the short form,
and correct when the error already says everything. When it does not, add what the
caller cannot see:

```v ignore
// Not useful: the message already names the file.
f(path)!

// Useful: the caller does not know which of three files failed.
f(path) or { return error('config: ${err.msg()}') }
```

## `?T` returning `!T`

`?` only propagates out of a function that returns an option, and `!` only out of
one that returns a result: neither shape converts implicitly. `main` and test
functions are the exception: there, `x!` and `x?` unwrap or end the program with
the error. Anywhere else, make the boundary explicit:

```v ignore
// A lookup that is absent is an error here, because this caller requires a value.
port := find_port(cfg) or { return error('no port configured') }
```

## Operators on unwrapped values

Unwrapping with `!`, `?`, or `or {}` preserves operator overloads on an alias,
including an alias of a sum type:

```v
type Value = int | string

type Ordered = Value

fn (a Ordered) < (b Ordered) bool {
	return (a as int) < (b as int)
}

fn result_value(value Ordered) !Ordered {
	return value
}

fn option_value(value Ordered) ?Ordered {
	return value
}

fn main() {
	a := Ordered(Value(1))
	b := Ordered(Value(2))
	assert a < result_value(b)!
	assert option_value(a)? < b
	assert a < (option_value(b) or { a })
}
```

## Smart casts

Inside `if x != none`, V narrows `x`, so the unwrapped value is available without
a second unwrap:

```v
struct Config {
	port ?int
}

fn main() {
	cfg := Config{
		port: 8080
	}
	if cfg.port != none {
		println(cfg.port + 1) // int, not ?int
	}
	// An `if` guard does the same and skips the body when there is no value:
	if port := cfg.port {
		println(port)
	}
}
```

Plain integer and string variables cannot be compared with `none`.

```v failcompile
number := 1
println(number == none)
```

```v failcompile
text := 'x'
println(text != none)
```

A comparison with `none` still checks the original option inside a smart cast, even when
parentheses surround the variable.

```v
fn main() {
	value := ?int(42)
	if value != none {
		// vfmt off
		assert (value) != none
		// vfmt on
	}
}
```

Use the narrowed value on the right of `value == none || ...`, where that operand
runs only when the option is present. The `else` branch of `if value == none`
also reads the payload:

```v
fn exceeds(value ?int, limit int) bool {
	return value == none || value > limit
}

fn with_default(value ?int) int {
	return if value == none { 0 } else { value }
}

fn main() {
	assert exceeds(none, 3)
	assert exceeds(5, 3)
	assert !exceeds(2, 3)
	assert with_default(none) == 0
	assert with_default(5) == 5
}
```

An optional pointer prints the reference marker inside the option.

```v
fn main() {
	x := 1
	pointer := ?&int(&x)
	missing := ?&int(none)
	assert '${pointer}' == 'Option(&1)'
	assert '${missing}' == 'Option(none)'
}
```

Dereference a narrowed optional pointer to read its payload, including inside
an array mapper:

```v
type Value = int | string

fn copies(pointer ?&Value) []Value {
	if pointer != none {
		return [1, 2].map(*pointer)
	}
	return []
}

fn main() {
	assert copies(&Value(1)) == [Value(1), Value(1)]
	assert copies(none) == []Value{}
}
```

## Rules that are not negotiable

- In a function returning `!` (no value), a bare `return` means success; failure
  is `return error(...)`.
- Do not return `0`, `''` or `-1` to mean failure. A caller cannot tell that apart
  from a real value, and neither can a test.
- Do not swallow an error with an empty `or {}` unless a comment says why it is
  safe.

## Testing them

Assert on presence or absence, not on the message text, which is free to change:

```v ignore
assert find_port(cfg) == none
// or, when you need the value:
if port := find_port(cfg) {
	assert port == 8080
}
```

See [v-testing](../../v-testing/SKILL.md) for the rest of the assertion forms.
