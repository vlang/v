# Ownership in depth

> The flag and the shape are in the parent skill. `doc/ownership.md` in the V
> repository is the authoritative reference; this is the summary an agent needs
> before reaching for it.

V's ownership system is optional, off by default, and still narrow in what it tracks.
What is tracked today: **strings created with `.to_owned()` or `.clone()`**, ordinary string
slices, and the `Owned` / `Copy` / `Drop` struct markers. Not yet covered: arbitrary structs,
maps and slices tracked as owned on their own.

## Enabling it

```bash
v -ownership file.v          # check and compile with ownership checking
v -ownership -o out main.v
```

Enabling it also defines the `ownership` compile-time flag, which selects
branches and files:

```v ignore
$if ownership ? {
    println('moving values')
}
```

and

```
// thing_d_ownership.v    included only in ownership builds
// thing.v                the default
```

## What counts as owned

Use `.to_owned()` or `.clone()` to create an owned string copy. Ordinary string slices
also create owned storage. A string literal and primitive values are not owned:

```v ignore
s := 'hello'.to_owned()   // owned: tracked by the compiler
t := 'world'              // a plain string: not tracked
n := 42                   // not tracked
```

Assigning an owned string to another variable moves it. Assigning a plain string
copies it as usual.

In ownership mode, structs can use the `Owned`, `Copy`, and `Drop` markers in their
`implements` list. These enable move tracking, copying, and custom destruction,
respectively. Declared types with these names still follow the usual interface checks.

## Move semantics

Assigning an owned value to another variable moves it, and the source becomes
unusable:

```v ignore
fn main() {
	s1 := 'hello'.to_owned()
	s2 := s1        // moved
	println(s1)     // error: use of moved value: `s1`
}
```

The compiler catches this at compile time, which is the entire point: a class of
bug that in most languages shows up as a corrupted read.

## Borrowing

When you only need to read an owned value, take a reference instead of taking
ownership:

```v ignore
fn length(s &string) int {
	return s.len
}

fn main() {
	s := 'hello'.to_owned()
	println(length(&s))   // borrows; s is still usable
	println(s)
}
```

Taking `s` rather than `&s` would move it into the function, and the caller would
be unable to use it afterwards.

## Return value ownership

A function that returns an owned value transfers it to the caller. A function that
receives an owned value and returns it passes ownership through: the caller's original
variable remains moved, and the returned value has a new owner.

```v ignore
// Transfers ownership through the function.
fn take_and_return(s string) string {
	return s
}

// Borrows the source and returns a new string.
fn shout(s &string) string {
	return s.to_upper()
}
```

## Autofree filter results

The builtin array `.filter()` creates an owned result. With `-autofree`, a local result
is released at scope exit, while returning it transfers cleanup to the caller. The
source array remains usable. Custom methods named `filter` keep their own ownership
behavior.

```v
fn small_values(values []int) []int {
	return values.filter(it < 10)
}

fn main() {
	source := [3, 11, 1]
	{
		selected := small_values(source)
		assert selected == [3, 1]
	}
	assert source == [3, 11, 1]
}
```

## Autofree anonymous functions

With `-autofree`, an anonymous function releases its owned local values when the call
exits. This includes the fresh array and strings returned by `words` below. Captured
values remain available to subsequent calls; returning a local transfers its value
to the caller instead of destroying it inside the callback.

```v
fn words(n int) []string {
	return ['a'.repeat(n), 'b'.repeat(n)]
}

fn main() {
	n := 3
	length := fn [n] () int {
		values := words(n)
		return values[0].len
	}
	assert length() == 3
	assert length() == 3
	produce := fn () []string {
		values := words(2)
		return values
	}
	assert produce()[1] == 'bb'
}
```

## Autofree temporary method receivers

With `-autofree`, a fresh temporary receiver is released after a method call
when the compiler proves that its storage does not escape. The final owned
result retains its normal cleanup at scope exit. A named receiver remains
usable, and `@[manualfree]` suppresses automatic receiver cleanup.

```v
struct Num {
	digits []u64
}

fn new_num(x u64) Num {
	return Num{
		digits: [x]
	}
}

fn (n Num) twice() Num {
	return Num{
		digits: [n.digits[0] * 2]
	}
}

fn main() {
	value := new_num(10).twice().twice()
	assert value.digits[0] == 40
}
```

The same rule releases an allocating string slice used by builtin `.split()`.
Do not apply it to returned receiver storage, references into that storage
(including optional pointers inside containers or structs), or borrowed views
such as `.substr_unsafe()`. The runtime lifetime checks are in
`vlib/v/compiler_tests/autofree_temporary_receiver_test.v` and
`vlib/v/compiler_tests/ownership_stdlib_string_borrows_test.v`.

## Enabling the check in your own build

```bash
v -ownership -o out main.v
v -ownership file.v          # check and compile
```

Ownership code is selected per file with the `_d_ownership` suffix, so the same
source tree builds both ways. The suffix selects source files; it does not mark every
other file as incompatible with owned arguments. User functions with by-value string
parameters consume owned strings, while supported standard APIs borrow arguments
that cannot escape through their return values.

## Is it worth turning on

- **Yes** when a long-lived string is passed through several layers and a
  use-after-move is a plausible mistake.
- **Know the limits before you promise anything.** Arbitrary structs, maps and slices are
  not tracked as owned on their own, and coverage of stdlib APIs that hand out owned
  values is still incomplete. Some vlib modules carry `@[manualfree]` or
  `@[autofree_bug]` to work around gaps, so a clean compile does not prove a module is
  ownership-clean.
- **It is off in the shipped compiler.** The standard `v3` executable is built without
  `-d ownership`. The launcher builds and starts a separate ownership-enabled compiler
  for an explicit `v -ownership`; the driver rejects ownership mode if reached without
  that support compiled in.

Read `doc/ownership.md` for the current scope before promising more than the
checker delivers.
