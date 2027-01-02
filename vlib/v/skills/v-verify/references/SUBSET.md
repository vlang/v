# The verification subset

> `SKILL.md` covers the command. This reference covers what the verifier can
> actually prove, and what a skip means for the answer.

The verifier is experimental and partial by design. It lists unsupported
functions with a source location and a reason, keeps checking the supported
ones, and never turns a skipped function into a proof.

## Integer range subtypes

Use `v verify .` to check a module including declarations in sibling files.
Use qualified public ranges such as `u.Percent(n)` with imported functions.
For dynamic arrays of range aliases, such as `xs []Slot`, the verifier uses
element bounds on in-bounds reads at entry. It checks direct arguments,
including mutable ones, and returns for every index. It also checks
reassignment and appends to modeled range arrays. Look for the failing
element index in a counterexample. Avoid relying on indirect calls,
writes through references or arbitrary aggregate storage.
The compiler checks direct indexed writes such as `slots[0] = n` for `mut slots := []Slot{}`
with a range element type. Appending an array also checks its elements at runtime.
Check the verifier report separately for proof coverage.

Use inclusive literal patterns such as `0 ... 49` and `50 ... 100` in a
`match` on a `Percent` parameter. Without `else`, look for a proof that the
patterns cover every reachable value.

For `type Percent = int in 0..100`, the verifier assumes both inclusive bounds
on a `Percent` parameter at function entry. It checks that arguments and conversions
such as `Percent(n)` satisfy those bounds. For an unrestricted `int` input, guard
the conversion or add `requires n >= 0 && n <= 100` to the converting function.

## Examples of supported features

| Area | Supported |
| --- | --- |
| Files | Selected files or module directories, plus called imported functions |
| Types | `bool`, `int`, `uint`, `isize`, signed and unsigned 8/16/32/64-bit integers |
| Inputs | Immutable scalars, scalar arrays, numeric-length fixed arrays, strings |
| Contracts | `requires`, `ensures`, implicit postcondition `result` |
| Calls | Non-recursive functions across files; public contracts; abstract calls |
| Locals | Single-variable declarations, optional `mut`, assignments |
| Arithmetic | `+`, `-`, `*`, `/`, `%`, unary `+` and `-` |
| Bitwise | `&`, `\|`, `^`, unary `~`, `<<`, `>>`, `>>>` |
| Comparisons | `==`, `!=`, `<`, `<=`, `>`, `>=` |
| Boolean | `!`, `&&`, `\|\|`, including short-circuit guards |
| Conversions | Supported integer casts, with value-preservation obligations |
| Containers | `.len`, indexed reads, string slices, bounds checks, string and array results |
| Constants | Lazily checked supported scalar and array initializers |
| Control flow | `if`/`else`, conditional values, blocks, early returns |
| Assertions | Ordinary `assert condition`, without a message |

`int` uses the host's 32-bit or 64-bit width; `u32` always uses 32 bits and
unsigned ordering. There is no cross-target verification: the proof model and
the compiler check use the standard C backend, and FastC, the native backends
and alternative modes that change semantics are outside it.

String slices check that their bounds are in order and within the string, and
read the same bytes. With known bounds, the verifier can compare all bytes of
a slice up to 256 bytes long. The verifier can prove string equality for symbolic
lengths by checking whether any in-bounds byte can differ. A mismatch at a checked index
can prove that two strings differ. The verifier also follows chains of string
equalities that include string literals. With a literal of at most 256 bytes,
string ordering compares unsigned bytes and puts a shorter prefix first.
Ordering contracts can also relate strings of unknown length. The verifier can
combine bounds on different strings by comparing their literal bounds.
A checked slice of a fixed scalar array copies the selected elements. With
side-effect-free bounds, the verifier tracks their values even after writes to the
original array. For a named dynamic scalar array, use side-effect-free bounds
and declare `part := a[lo..hi]` directly. Outside `unsafe`, if either binding is
mutable, V copies the elements. The verifier also tracks the built-in `.clone()`
on a slice. A built-in `a.pop()` preserves the saved slice. A slice of the copy
can share its buffer. The verifier keeps the nested slice's elements across
simple indexed writes and appends to the original array. The index and the
value can use built-in integer arithmetic without side effects.

Parentheses or `unsafe` around a slice expression can leave it sharing the
original buffer. The verifier follows a built-in indexed write through a saved
view when the source and offset are known and the operands have no side effects.
For a managed local array, the built-in `pop()` separates the shortened array
from existing views, so later stores and appends leave those views intact.
Reassigning the local to a fresh literal or built-in clone with side-effect-free
operands also leaves a saved view on the old buffer. If only one branch calls
`pop()`, a later indexed write reaches the view on the other branch.
The view keeps writes made before that `pop()`. A view saved after the
branches rejoin follows writes on either path until a further `pop()`
separates the shortened array from both views.

A slice declared inside an `unsafe` block can share its local array's buffer.
For a mutable view, the verifier follows direct indexed writes in both
directions while the source and offset remain known. Keep the index within
the bounds of the view.

```v compile
module main

fn main() {
	mut a := [1, 2, 3]
	// Share the buffer so writes through either name reach the same cells.
	unsafe {
		mut part := a[1..]
		part[0] += 5
		assert a[1] == 7
		a[2] = 9
		assert part[1] == 9
	}
}
```

To check a shared slice after an append, use a plain array literal or literal
`len` and `cap` values. A plain literal starts full. An append that fits exactly
keeps the buffer shared. Once an append exceeds capacity, the saved slice
keeps the old elements.

```v compile
module main

fn main() {
	mut a := [1, 2, 3]
	part := (a[1..])
	a << 4
	a[1] = 9
	assert part[0] == 2

	mut b := []int{len: 3, cap: 5, init: 2}
	tail := (b[1..])
	b << [4, 5]
	b[1] = 7
	assert tail[0] == 7
	b << 6
	b[1] = 9
	assert tail[0] == 7 && b[1] == 9
}
```

A direct assignment to `offset`, `flags` or `cap` on an independent local
array header can preserve the known elements of a shared slice. Use a
right-hand side without side effects.

```v compile
module main

fn main() {
	mut a := [3, 7, 11, 13]
	// Keep a view of the original elements while updating the header.
	saved := (a[1..])
	unsafe {
		a.offset = 0
		a.cap = a.len
		a.flags = .noshrink
	}
	first := a.pop_left()
	assert first == 3 && a[0] == 7
	assert saved.len == 3 && saved[0] == 7 && saved[2] == 13
}
```

Even after taking the address of a local array, the verifier can use
its length to check a pop after a direct assignment to `offset`, `flags`
or `cap` with a side-effect-free right-hand side.

```v compile
module main

fn main() {
	mut a := [3, 7, 11, 13]
	// Keep a writable view and a pointer to the original header.
	mut part := unsafe { a[..] }
	ptr := &a
	unsafe {
		a.offset = 0
		a.cap = a.len
		a.flags = .noshrink
	}
	assert a.len == 4 && part.len == 4
	a.pop()
	_ = ptr
}
```

After taking a local array's address, a direct write to `a.len` with a
side-effect-free right-hand side changes the bounds used for later reads and
pops. A saved slice keeps its own length.

```v compile
module main

fn main() {
	mut a := [3, 7, 11, 13]
	mut part := unsafe { a[..] }
	ptr := &a
	unsafe {
		a.len = 3
		a.len--
	}
	assert a.len == 2 && part.len == 4
	_ = a[1]
	a.pop()
	assert a.len == 1
	_ = ptr
}
```

With a writable view and a pointer to the local array's header, the verifier
can still check the length and bounds after appending a scalar and a list
of literals. The view keeps its original length.

```v compile
module main

fn main() {
	mut a := [3, 7]
	mut part := unsafe { a[..] }
	ptr := &a
	a << 11
	a << [13, 17]
	assert a.len == 5 && part.len == 2
	_ = a[4]
	_ = ptr
}
```

When appending integer or decimal literals to a plain `[]f32` or `[]f64`, put
the list directly after `<<`. Individual literals can have signs or parentheses.
Check the stored values at the precision of the destination.

```v compile
module main

fn main() {
	mut a := [f32(0)]
	a << [(-16777217.0), 0.25, 16777217]
	assert a.len == 4
	assert f64(a[1]) == -16777216.0
	assert a[2] == 0.25
	assert f64(a[3]) == 16777216.0

	mut b := []f64{}
	b << [-16777217, (+2)]
	assert b.len == 2
	assert b[0] == -16777217.0 && b[1] == 2.0
}
```

To copy a named dynamic integer or Boolean array, put a single spread first
in a local declaration or reassignment. You can follow it with plain literals
or local variables of the element type. A spread copies the current elements
of a saved slice. Later writes to the new array leave the slice unchanged.

```v compile
module main

fn main() {
	mut a := [1, 2, 3, 4]
	part := (a[1..])
	a[1] = 8
	a = [...part, 6]
	a[1] = 9
	assert a.len == 4 && a[0] == 8 && a[3] == 6
	assert part[1] == 3 && a[1] == 9

	flags := [true, false]
	last := true
	more := [...flags, last]
	assert more.len == 3 && !more[1] && more[2]
}
```

```v compile
module main

fn conditional_pop(flag bool) {
	mut a := [1, 2, 3, 4]
	part := (a[1..])
	if flag {
		a[1] = 6
		a.pop()
	} else {
		a[1] = 7
	}
	middle := (a[1..])
	a[1] = 9
	a.pop()
	a[1] = 10
	assert part[0] == if flag { 6 } else { 9 }
	assert middle[0] == 9 && a[1] == 10
}

fn main() {
	mut a := [1, 2, 3, 4]
	part := a[1..]
	tail := part[1..]
	a[1] = 9
	i := 1
	a[i + 1] = tail[0] + 5
	a << tail[0] + 2
	assert a[2] == 8 && a.last() == 5
	assert part[0] == 2
	assert tail[0] == 3

	mut other := tail.clone()
	other[0] = 6
	assert tail[0] == 3 && other[1] == 4

	mut b := part[..2]
	b[0] = 7
	assert part[0] == 2 && b[0] == 7
	saved := b[..].clone()
	b[1] = 8
	assert saved[0] == 7 && saved[1] == 3

	mut values := [1, 2, 3]
	view := (values[1..])
	all := unsafe { values[..] }
	assert view[0] == 2 && all[2] == 3
	values[1] = 6
	assert view[0] == 6 && all[1] == 6
	values.pop()
	values[1] = 8
	values << 9
	assert view[0] == 6 && view[1] == 3
	assert all[1] == 6 && all[2] == 3

	mut src := [1, 2, 3]
	first := (src[1..])
	src = [4, 5]
	second := (src[1..])
	src = src.clone()
	src[1] = 8
	assert first[0] == 2 && second[0] == 5 && src[1] == 8
	conditional_pop(true)
	conditional_pop(false)
}
```

Struct fields store floating-point values at their declared precision. Defaults can
use numeric literals, float casts and arithmetic such as `1.0 / 4.0`. Cast operands to
`f32` before subtraction to round them individually. Adding a decimal literal to
an `f32` uses `f32` precision. Cast the other operand to `f64` to add in `f64`.
In comparisons with an `f32`, a decimal literal rounds to `f32`. An `f64` variable
keeps its precision in both comparisons and arithmetic. A constant such as
`const tenth = 0.1` rounds like the literal when compared with an `f32`.
In the `properties` module below, `const copy_tenth = tenth` keeps the comparison
`x + copy_tenth == 0.2` in `f32` for `x := f32(0.1)`.
Avoid reusing a builtin name for the target of a constant alias across modules.
For a fixed decimal value, you can use `const tenth = 0.1` directly. To choose
the comparison precision, compare the rounded sum with `f32(0.2)` or `f64(0.2)`.
On the C backend, `const derived = tenth + 0.0` keeps the comparison in `f64`.
Writing `tenth + 0.0` directly in the comparison rounds the sum to `f32`.
With `x := f32(0.1)`, `sum := x + derived` rounds the sum to `f32` on storage.
In the `properties` module below, `assert x + derived == 0.2` also rounds the
sum to `f32` before comparison. In `below := x + derived < 0.2`, the sum stays in
`f64` and only the literal `0.2` rounds to `f32`, so `below` is true.
Use `f64(x + derived)` to retain the sum in `f64` inside an assertion.
The same rounding rules apply through unary `+` and `-`. In `properties`,
`assert -(x + derived) == -0.2` rounds the negated sum to `f32`, while
`f64(-(x + derived))` keeps the full negated sum.
In `same_sum(x + derived, full)` below, the first `f64` parameter receives the
full sum. If the second argument is an `if` expression, V first saves the sum
in an `f32` temporary. Pass `f64(x + derived)` to keep the full sum in both calls.
A later `if` in a struct literal can also round the sum before it reaches an
`f64` field. In the `Measurement` example, the struct update and the direct
assignment to `value` both preserve the full sum.
Use `const wide_tenth = f64(0.1)` to keep the comparison in `f64`.
For an assertion about a sum, make the rounding point explicit. Store
`f64(x) + wide_tenth` for the full sum or cast that sum to `f32` to round it.
With `import math` and no declaration of `pi` in your module, the inferred local
`sum := f32(1) + math.pi_2` retains the sum in `f64`.
When searching a named `f32` array for an `f64` field, use
`f32(s.value)` if you want the field rounded before comparison.
For inferred floating-point array literals, an `f32` element makes decimal literals
round to `f32` on storage. An explicit `f64` element takes precedence.
In `[N]T[...]`, the declared type `T` sets the precision. Widening a stored `f32`
to `f64` preserves the rounded value, as in `check_storage` below.
Guard the built-in `a.first()` and `a.last()` with a nonempty check. On integer
arrays they read the stored elements at index zero and `a.len - 1`, respectively.
Guard the built-in `a.pop()` the same way, even if you discard the result. Save the old length
before the call to check that the array shrinks by one.
For a dynamic array alias with the built-in `pop()`, construct a fresh array
from a literal or with `len` and `init`. A bare `[]` takes its element type from
the alias, including through a chain such as `More` below. You can also slice
the saved copy again and check its elements after a pop.

```v compile
module main

type Values = []int
type More = Values

fn main() {
	mut a := More([1, 2])
	part := a[..]
	tail := part[1..]
	last := a.pop()
	assert last == 2
	assert a.len == 1 && a[0] == 1
	assert tail.len == 1 && tail[0] == last

	mut b := Values{ len: 2, init: 7 }
	item := b.pop()
	assert item == 7 && b.len == 1

	mut c := More([])
	c << 3
	c << 257
	assert c[0] == 3 && c[1] == 257
}
```

Guard the built-in `a.pop_left()` against an empty array even when discarding
its result. On a local integer array, it returns the first element and
leaves the remaining elements in order. A live slice keeps its original
start and length. After one removal, writing to `a[0]` updates `saved[1]`
in the full view saved below.

```v compile
module main

fn main() {
	mut a := [3, 7, 11]
	saved := (a[..])
	x := a.pop_left()
	assert x == 3 && a.len == 2
	assert a[0] == 7
	a[0] = 9
	assert saved.len == 3 && saved[0] == 3 && saved[1] == 9
	if a.len > 0 {
		a.pop_left()
	}
	assert a.len == 1 && a[0] == 11
}
```

For a writable view of the same local buffer, `pop_left()` shortens only
the receiver. Use each array's own bounds when writing a shared element.
A subsequent `pop()` detaches the shortened array from the live view.

```v compile
module main

fn main() {
	mut a := [3, 7, 11]
	// Keep a writable view of the original buffer.
	mut part := unsafe { a[..] }
	first := a.pop_left()
	part[1] = 9
	assert first == 3 && a.len == 2 && part.len == 3
	assert a[0] == 9
	x := part.pop_left()
	a[1] = 12
	assert x == 3 && part.len == 2 && a.len == 2
	assert part[0] == 9 && part[1] == 12
	last := a.pop()
	part[0] = 6
	assert last == 12 && a.len == 1 && part.len == 2
	assert a[0] == 9 && part[0] == 6
}
```

When two locals have separate headers, each built-in pop shortens only
its receiver. Even if the verifier cannot tell whether the arrays still
share storage, a write through the copy preserves both lengths.

```v compile
module main

fn main() {
	mut a := [3, 7, 11, 13]
	// Copy the header while keeping the same buffer.
	mut b := unsafe { a }
	last := a.pop()
	first := a.pop_left()
	assert last == 13 && first == 3 && a[0] == 7
	b[1] = 9
	assert a.len == 2 && b.len == 4
}
```

For a qualified alias declared directly as a numeric array, pass the list of
literals directly to the cast. The verifier uses the declared element width,
including the rounding of a stored `f32`.

```v compile
module main

type Bytes = []u8
type Samples = []f32

fn main() {
	mut a := main.Bytes([1, 255])
	assert a.pop() == 255
	assert a.len == 1 && a[0] == 1

	b := main.Samples([16777217.0])
	assert f64(b[0]) == 16777216.0
}
```

With a second alias, the literal can keep its original storage width.
For a fresh local `[]u8` alias, use bare integer literals from 0 to 255.
On little-endian hosts the verifier can prove the byte returned by a built-in
`pop()` or `pop_left()` before a possible write or escape. You can still use
the shorter length and the result's declared range on other hosts.

```v compile
module main

type Bytes = []u8
type More = Bytes

fn main() {
	mut a := More([1, 255])
	x := a.pop()
	assert int(x) >= 0 && int(x) <= 255
	assert a.len == 1
	y := a.pop_left()
	$if little_endian {
		assert x == 255
		assert y == 1
		mut b := More([128, 1])
		assert b.pop_left() == 128
	}
	assert a.len == 0
}
```

In an assertion, a direct `a.pop()` on the right runs after V captures `a.len`.
When the pop supplies an element of a dynamic literal, V builds the literal
first. The verifier then compares the shortened length with the selected element.
For a local `[]int`, a pop in the index runs after the length is captured.
With a pop in both positions, the comparison uses the length between the calls.
The single pop in the fixed array example below also runs after the capture.

```v compile
module main

fn main() {
	mut a := [1]
	assert a.len == a.pop()

	mut b := [0]
	assert b.len == [b.pop()][0]
	assert b.len == 0

	mut c := [8, 5, 2]
	assert c.len == [7, c.pop()].last()

	mut d := [0]
	assert d.len == [1][d.pop()]
	assert d.len == 0

	mut e := [8, 0, 2]
	assert e.len == [e.pop()][e.pop()]
	assert e.len == 1

	mut f := [1]
	assert f.len == [1]int[f.pop()][0]
	assert f.len == 0
}
```

When a local array alias defines `[]`, use a named initializer or an alias
parameter to call the getter on the C backend. Here the getter returns its
`int` key even outside the array bounds. A direct cast of a literal uses the
underlying array for indexed reads.

```v compile
module main

type Keys = []int

fn (a Keys) [] (i int) int {
	return i
}

fn check(a Keys) {
	assert a[6] == 6
}

fn main() {
	mut a := Keys{ len: 2, init: 7 }
	assert a[1] == 1
	assert a.first() == 7 && a.last() == 7
	x := a.pop()
	assert x == 7
	check(a)

	b := Keys([7, 7])
	assert b[1] == 7
}
```

When a local scalar array alias defines `[]=`, the declaration matters on the
C backend. A direct cast of a literal uses the underlying array for indexed
assignment. A named initializer or a `mut` alias parameter calls the alias
setter. The key can be outside the array bounds. Both arguments still run.
With an empty setter and no custom getter, the verifier keeps the elements
of the array and its shared views.

```v compile
module main

type Scores = []int

fn (mut scores Scores) []= (index int, value int) {
}

fn set(mut scores Scores) {
	n := scores.len
	scores[n] = 9
	assert scores.len == n
}

fn main() {
	mut a := Scores([1, 2])
	part := (a[1..])
	a[1] = 9
	assert part[0] == 9

	mut b := Scores{ len: 2, init: 7 }
	view := (b[1..])
	mut keys := [0, 6]
	mut values := [3, 4]
	b[keys.pop()] = values.pop()
	assert keys.len == 1 && values.len == 1
	assert b[1] == 7 && view[0] == 7
	set(mut b)
}
```

When a local array alias defines both operators with an `int` key and value,
a compound assignment such as `b[i] += x` can use a getter that simply returns
its key. The verifier evaluates the key and right operand once each and checks
the addition even when the setter ignores the sum. Use `b.last()` to check
the stored value when `b[1]` calls the getter. In `b[b.pop()] += b.pop()`,
the C backend saves the first pop as the key. The second pop uses the
shortened array, so the operation needs at least two elements.

```v compile
module main

type Scores = []int

fn (scores Scores) [] (index int) int {
	return index
}

fn (mut scores Scores) []= (index int, value int) {
}

fn main() {
	mut a := Scores([1, 2])
	a[1] += 3
	assert a.last() == 5

	mut b := Scores{ len: 2, init: 7 }
	mut keys := [0, 6]
	mut values := [3, 4]
	b[keys.pop()] += values.pop()
	assert keys.len == 1 && values.len == 1
	assert b[1] == 1 && b.last() == 7
	b[b.pop()] += b.pop()
	assert b.len == 0
}
```

An array alias can define or inherit its own `pop()`. For an alias parameter or
a local created with an alias constructor, the verifier can use a method that
takes only the receiver and whose entire body returns an `int` or `bool` literal
or the receiver's `len` as an `int`. Here the custom `pop()` leaves the array
unchanged even though its receiver is `mut`.

```v compile
module main

type Values = []int
type More = Values

fn (mut a Values) pop() int {
	return 9
}

fn (a Values) amount() int {
	return a.len
}

fn (a Values) ready() bool {
	return true
}

fn check(mut items More) {
	n := items.len
	x := items.pop()
	assert x == 9 && items.amount() == n
}

fn main() {
	mut a := Values{}
	x := a.pop()
	assert x == 9 && a.len == 0 && a.ready()
	mut b := More([1, 2])
	y := b.pop()
	assert y == 9 && b.amount() == 2 && b[1] == 2
	check(mut b)
}
```

For integer, Boolean and floating-point arrays, use side-effect-free operands and
built-in equality with `in` and `!in`. When searching a named `f32` array, decimal
literals and integers round to `f32`. A plain `f64` variable keeps its precision.
V rounds a negated variable and the result of basic arithmetic to `f32` before
searching that array. Use `f32(x)` to request rounding explicitly.
For an `f64` array `b` and a local integer `i`, searching for `b[i]` keeps full precision.
Searching for `b[i + 1]` rounds the element to `f32`. Use `f64(b[i + 1])` to keep it wide.
Both signs of zero match.
A NaN never matches, so rule out NaN before asserting that a value read from a
floating-point array occurs in it. For arrays bounded by 16 elements the
verifier compares each element. With larger arrays or runtime lengths, a checked
read can establish membership and a negative search can rule out a value at a
later read of the unchanged array. For these arrays, `a.contains(x)` agrees with
`x in a`. The methods `a.index(x)` and `a.last_index(x)` return the first and last
matching indices, or `-1` if the value is absent.

```v shared
module properties

import math

pub fn check_storage() {
	a := [2]f32[16777217.0, 16777217]
	assert f64(a[0]) == 16777216.0
	assert f64(a[1]) == 16777216.0
	b := [1]f64[16777217.0]
	assert b[0] == 16777217.0
}

pub fn check_pop(mut a []int) {
	if a.len == 0 {
		return
	}
	n := a.len
	last := a.last()
	item := a.pop()
	assert item == last
	assert a.len == n - 1
}

pub fn check_slice(s string) {
	assert s[..] == s
	if s.len < 3 {
		return
	}
	middle := s[1..3]
	assert middle.len == 2
	assert middle[0] == s[1]
}

pub fn check_byte(a string, b string, i int) {
	if a.len >= 5 && b.len >= 5 && a[2] != b[2] {
		assert a[1..5] != b[1..5]
	}
	if i >= 0 && i < a.len && i < b.len && a[i] != b[i] {
		assert a != b
	}
}

pub fn check_chain(a string, b string, c string) {
	if a == b && b == c {
		assert c == a
	}
	if a == b && b == 'abc' {
		assert a == 'abc'
	}
	if a <= 'abc' && 'adc' <= b {
		assert a < b
	}
}

pub fn check_order(s string) {
	if s == 'ab' {
		assert s < 'abc'
		assert s > 'aa'
	}
}

pub fn ordered(a string, b string, c string) bool
	requires
		a < b && b <= c
	ensures
		result
{
	return a < c
}

pub fn check_membership(flags [16]bool) {
	assert flags[15] in flags
	mut values := [1, 2, 3]
	values[1] = 5
	assert 5 in values
	assert 2 !in values
}

pub fn check_dynamic_membership(values []int, i int, x int) {
	if i < 0 || i >= values.len {
		return
	}
	assert values[i] in values
	if x !in values {
		assert values[i] != x
	}
}

struct Measurement {
mut:
	narrow f32 = 0.1
	value  f64
	step   f64 = 1.0 / 4.0
	diff   f32 = 16777217.0 - 16777216.0
	early  f32 = f32(16777217.0) - f32(16777216.0)
	small  f64 = f32(16777216) + 1.0
	large  f64 = f32(16777216) + f64(1)
}

pub fn check_float_fields() {
	mut s := Measurement{ value: 0.1 }
	assert s.step == 0.25
	assert s.diff == f32(1)
	assert s.early == f32(0)
	assert s.small == 16777216.0
	assert s.large == 16777217.0
	saved := s
	a := [s.narrow]
	assert s.value !in a
	assert f32(s.value) in a
	s.value = 0.25
	assert s.value == 0.25
	assert saved.value == 0.1
}

const tenth = 0.1
const copy_tenth = tenth
const wide_tenth = f64(0.1)
const derived = tenth + 0.0

fn same_sum(value f64, expected f64) bool
	ensures
		result == (value == expected)
{
	return value == expected
}

pub fn check_float_precision() {
	x := f32(0.1)
	y := 0.1
	assert x == 0.1
	assert x != y
	assert x == tenth
	assert x + tenth == f32(0.2)
	assert x + copy_tenth == 0.2
	assert x + copy_tenth == f32(0.2)
	assert x + copy_tenth > f64(0.2)
	assert x != wide_tenth
	full := f64(x) + wide_tenth
	rounded := f32(full)
	assert rounded == 0.2
	assert f64(rounded) != full
	assert same_sum(x + derived, full)
	saved := same_sum(x + derived, if x > 0 { f64(rounded) } else { full })
	kept := same_sum(f64(x + derived), if x > 0 { full } else { 0.0 })
	assert saved
	assert kept
	mut m := Measurement{
		value: x + derived
		step:  if x > 0 { 1.0 } else { 0.0 }
	}
	assert m.value == f64(rounded)
	updated := Measurement{
		...m
		value: x + derived
		step:  if x > 0 { 1.0 } else { 0.0 }
	}
	assert updated.value == full
	m.value = x + derived
	assert m.value == full
	assert x != derived
	assert x + derived == 0.2
	assert x + derived != full
	assert +(x + derived) == 0.2
	assert -(x + derived) == -0.2
	assert f64(-(x + derived)) == -full
	below := x + derived < 0.2
	exact := x + derived == full
	assert below
	assert exact
	sum := x + derived
	assert sum == f32(0.2)
	assert f64(x + derived) == f64(x) + 0.1
	assert f64(sum) != f64(x + derived)
	assert x == (tenth + 0.0)
	assert x - 0.1 == f32(0)
	assert x - y > 0.0
}

pub fn check_imported_precision() {
	x := f32(1)
	sum := x + math.pi_2
	assert sum == f64(x) + math.pi_2
	assert sum != f64(f32(sum))
}

pub fn check_float_arrays() {
	narrow := [16777217.0, f32(1)]
	assert f64(narrow[0]) == 16777216.0
	wide := [f32(1), f64(16777217.0)]!
	assert wide.last() == 16777217.0
}

pub fn check_endpoints(a []int) {
	if a.len == 0 {
		return
	}
	assert a.first() == a[0]
	assert a.last() == a[a.len - 1]
}

pub fn check_float_search(a []f64, x f64) {
	zeros := [-0.0, 1.0, 0.0]
	assert zeros.index(0.0) == 0
	assert zeros.last_index(-0.0) == 2
	if x != x {
		assert x !in a
		assert !a.contains(x)
	}
	if a.len > 0 && a[0] == a[0] {
		assert a[0] in a
	}
}

pub fn check_search_precision() {
	a := [f32(0.1), 16777216.0]
	x := 0.1
	assert a.contains(0.1)
	assert x !in a
	assert a.contains(x + 0.0)
	assert -x !in a
	assert a.index(16777217) == 1
	assert a.last_index(f32(x)) == 0
	b := [0.1, 0.1]
	i := 0
	assert b[i] !in a
	assert a.index(b[i + 1]) == 0
	assert a.index(f64(b[i + 1])) == -1
}

pub fn check_search(a []int, x int) {
	first := a.index(x)
	last := a.last_index(x)
	assert a.contains(x) == (x in a)
	if !a.contains(x) {
		assert first == -1 && last == -1
		return
	}
	assert first >= 0 && first <= last && last < a.len
	assert a[first] == x && a[last] == x
}

pub fn check_fixed_slice() {
	mut a := [10, 20, 30, 40]!
	mut part := a[1..3]
	a[1] = 0
	part[1] = 7
	assert part[0] == 20
	assert a[2] == 30
	assert part[1] == 7
}
```

In this standalone program, V adds in `f32` and widens the rounded sum for the
first comparison. Cast the literal to `f32` or store the sum in a local to compare
in `f32`.

```v compile
module main

const tenth = 0.1

fn main() {
	x := f32(0.1)
	assert x + tenth > 0.2
	assert x + tenth == f32(0.2)
	sum := x + tenth
	assert sum == 0.2
}
```

An indirect import can affect comparison precision. Here `math.vec` imports
`math`, which also declares `pi`. V uses the local value for `pi` and compares
in `f32`. The explicit `f64` cast keeps the last comparison wide.

```v compile
module main

import math.vec

const pi = 0.1

fn main() {
	x := f32(0.1)
	assert vec.vec_epsilon > 0.0
	assert x + pi == 0.2
	assert pi + x == 0.2
	assert x + pi > f64(0.2)
}
```

## Bounded loops

The verifier expands loops over immutable arrays and ranges with immutable `int`
bounds when their length is known to be small, as after `requires n <= 8`.
When it finds inputs that exceed the expansion budget, it can check one arbitrary
iteration, as in `matching` below. A local that the loop changes is then unknown
after it, apart from simple bounds on counters, accumulators and the ends of a binary
search, as in `first_word`, `parse_number` and `first_above`. Each of these bounds is a
goal of its own. They also hold for counters in fields, as in `Reader.number`, unless
the loop calls a method of the struct or passes it on. In `first_above`, another goal is
that every iteration gets closer to the end of the loop. Use `lo + (hi - lo) / 2`,
because `lo + hi` can overflow.
A private `int`, `i32`, `i64` or `isize` field of a private struct is known not to be
negative if all its writes in the module are `++` or add or assign literals and lengths,
like `pos` of `Reader`. Any other write, its address, a pointer cast or a C call in the
module ends that, and so do `--only` and a run on some files of a module.
Here the first loop visits a fixed array. The second exits on its first iteration
even when the upper bound is large. Loops over string literals and checked string
slices visit bytes, with indices starting at zero. A loop over a mutable string
reads its current length and bytes on each iteration. In `check_reassigned_string`,
the loop visits `a`, then `y` and `z` from the replacement string.
A loop over `a + b` captures the joined bytes once. Parentheses around the
expression preserve that behavior, as shown in `check_joined_string`.
An `if` or `match` expression selects a string once before the loop. Changing the
condition in the body leaves the selected string unchanged.
The same selection rule applies to arrays. The loop gets a copy of a fixed array.
A dynamic array can share its elements with the source, so the verifier keeps the
length but treats elements as unknown when the loop might write shared memory.

When a loop iterates `a[lo..hi]` directly, index zero refers to the original `a[lo]`.
A dynamic array slice shares its buffer, so the same rule for writes applies.
A fixed array slice copies the selected elements before the loop.

```v
fn first_above(sorted []int, limit int) int {
	mut lo := 0
	mut hi := sorted.len
	for lo < hi {
		mid := lo + (hi - lo) / 2
		if sorted[mid] <= limit {
			lo = mid + 1
		} else {
			hi = mid
		}
	}
	assert lo >= 0 && lo <= sorted.len
	return lo
}

struct Reader {
	text string
mut:
	pos int
}

fn (mut r Reader) number() string {
	if r.pos > r.text.len { return '' }
	start := r.pos
	for r.pos < r.text.len && r.text[r.pos].is_digit() {
		r.pos++
	}
	return r.text[start..r.pos]
}

fn first_word(text string) string {
	mut i := 0
	for i < text.len && text[i] != ` ` {
		i++
	}
	assert i <= text.len
	return text[..i]
}

fn parse_number(text string) i64 {
	mut n := i64(0)
	for c in text {
		if !c.is_digit() {
			return -1
		}
		n = n * 10 + i64(c - `0`)
		if n > 1000000 {
			return -1
		}
	}
	assert n >= 0 && n <= 1000000
	return n
}

fn main() {
	println(first_word('ab c'))
	println(parse_number('42'))
}
```

```v shared
module properties

pub fn check_loops(values [2]int, n int) {
	for i, value in values {
		if value == 0 {
			continue
		}
		assert value == values[i]
	}
	for i in 0 .. n {
		assert i == 0
		break
	}
}

pub fn check_string_loops(s string) {
	for i, c in 'ab' {
		assert c == 'ab'[i]
	}
	if s.len >= 4 {
		for i, c in s[1..4] {
			assert c == s[i + 1]
		}
	}
}

pub fn check_reassigned_string() {
	mut s := 'ab'
	mut last := u8(0)
	for i, c in s {
		last = c
		if i == 0 {
			s = 'xyz'
		}
	}
	assert last == u8(122)
}

pub fn check_joined_string() {
	mut suffix := 'cd'
	for i, c in ('ab' + suffix) {
		suffix = 'xy'
		assert c == 'abcd'[i]
	}
}

pub fn check_selected_string(flag bool) {
	mut take := flag
	for i, c in if take { 'ab' } else { 'xy' } {
		take = !take
		if flag {
			assert c == 'ab'[i]
		} else {
			assert c == 'xy'[i]
		}
	}
	mut count := 0
	for _ in match flag {
		true { 'ab' }
		else { '' }
	} {
		count++
	}
	assert count == if flag { 2 } else { 0 }
}

pub fn check_selected_arrays(flag bool, a []int, b []int) {
	mut left := [1, 2]!
	right := [3, 4]!
	for i, x in if flag { left } else { right } {
		left[1] = 9
		if i == 1 {
			assert x == if flag { 2 } else { 4 }
		}
	}
	for i, x in match flag {
		true { a }
		else { b }
	} {
		if flag {
			assert x == a[i]
		} else {
			assert x == b[i]
		}
	}
}

pub fn check_array_slice(a []int, lo int, hi int) {
	if lo < 0 || lo > hi || hi > a.len {
		return
	}
	for i, x in a[lo..hi] {
		assert x == a[lo + i]
	}
	mut fixed := [1, 2, 3]!
	for i, x in fixed[1..] {
		fixed[2] = 9
		assert x == i + 2
	}
}
```

```v shared
module properties

pub fn matching(values []int, wanted int) int {
	mut n := 0
	for value in values {
		if value == wanted {
			n++
		}
	}
	assert n >= 0
	assert n <= values.len
	return n
}
```

When only the first bound of a range is a literal, the loop variable has the
type of the last bound: `i` is a `u32` below, so `i < n` needs no cast. Loops
over other ranges, unmodeled arrays and maps, `for mut` loops and endless loops
are checked for one arbitrary iteration, without a termination claim.

```v shared
module properties

struct Item {
mut:
	n int
}

pub fn check_typed_range(n u32, mut items []Item) {
	for i in 0 .. n {
		assert i < n
	}
	for mut item in items {
		item.n = 0
	}
}
```

A loop can do all its work in the condition. The verifier checks one arbitrary
iteration of this loop, including the fallible call, without proving termination.

```v shared
module properties

struct Reader {
mut:
	left int
}

fn (mut r Reader) next() !bool {
	if r.left < 0 {
		return error('invalid count')
	}
	if r.left == 0 {
		return false
	}
	r.left--
	return true
}

pub fn drain(mut r Reader) ! {
	for r.next()! {
	}
}
```

`break` and `continue` can end a branch that gives a value, and `match true`
checks its conditions in order:

```v shared
module properties

pub fn check_branches(limit int) {
	mut last := 0
	for i in 0 .. 4 {
		value := if i != 1 { i } else { continue }
		last = value
		assert i != 1
	}
	assert last == 3
	kind := match true {
		limit < 0 { -1 }
		limit == 0 { 0 }
		else { 1 }
	}
	assert kind != 1 || limit > 0
}
```

An `if` or `match` can return several unnamed values. The verifier checks each
expression under the condition for its branch.

```v shared
module properties

pub fn divide(n u32, d u32) (u32, u32) {
	return if d == 0 { 0, 0 } else { n / d, n % d }
}

pub fn describe(s string) (int, string) {
	return match s {
		'' { 0, 'empty' }
		else { int(s[0]), 'first byte' }
	}
}
```

An assignment can take several values from an `if` or `match`. The verifier uses
the branch condition for each scalar or string value.

```v shared
module properties

pub fn check_pairs(a int, b int) {
	lo, hi := if a > b { b, a } else { a, b }
	assert lo <= hi
	label, same := match lo == hi {
		true { 'equal', true }
		else { 'different', false }
	}
	assert (label == 'equal') == same
}
```

A jump can name an outer loop, and runs the `defer` blocks of the blocks that it leaves:

```v shared
module properties

pub fn check_labelled_jump() {
	mut visited := 0
	mut left := 0
	outer: for i in 0 .. 3 {
		defer { left++ }
		for j in 0 .. 3 {
			if j == 1 {
				continue outer
			}
			if i == 2 {
				break outer
			}
			visited++
		}
	}
	assert visited == 2
	assert left == 3
}
```

## Unmodeled values and `mut` parameters

A parameter, field, result or array element of a type outside the subset is
opaque. The function is checked while it only stores, returns or forwards that
value; arrays of opaque elements keep their length. The `.len` of an opaque
array, map or string, a `nil` comparison, `key in m` and a scalar field of an
opaque struct are fresh values; reads of one path agree until the next call or
write. `size` and `empty` below are checked, and `top` proves its index is in
bounds. `has` and `all` of `@[flag]` enums are exact. A `mut` struct or scalar
array parameter is a mutable local of the function's own proof; a caller's
variable gets a fresh value by default. A write frame can preserve integer
and Boolean fields outside the declared write set. Rune literals compare and match as
character constants. Here all three functions are checked; `fill` proves its
writes are in bounds because the loop cannot change `buf.len`.

```v shared
module properties

struct Entry {
	name  string
	count int
}

fn (e Entry) has_count() bool {
	return e.count > 0
}

struct Stack[T] {
	items []T
	count int
}

fn size(s Stack[int]) int {
	return s.items.len
}

fn empty(s Stack[int]) bool {
	return s.count == 0
}

struct Bytes {
	data []u8
}

fn top(b Bytes) u8 {
	if b.data.len == 0 {
		return 0
	}
	return b.data[b.data.len - 1]
}

fn fill(mut buf [8]u8, names []string) {
	for i in 0 .. buf.len {
		buf[i] = `0`
	}
}

fn digit(c u8) int {
	return match c {
		`0` { 0 }
		`1` { 1 }
		else { -1 }
	}
}
```

## Struct equality

For plain structs, `==` compares fields and `!=` tests whether any field
differs. Here the verifier checks a nested point, a string and a fixed array.

```v compile
module main

struct Point {
	x int
	y int
}

struct Marker {
	pos   Point
	label string
	color [2]u8
}

fn main() {
	a := Marker{Point{2, 3}, 'top', [u8(1), 2]!}
	b := Marker{Point{2, 3}, 'top', [u8(1), 2]!}
	assert a == b
	assert a != Marker{ ...b, label: 'end' }
	assert a != Marker{ ...b, pos: Point{2, 4} }
	assert a != Marker{ ...b, color: [u8(1), 3]! }
}
```

## Nested equality operators

When comparing two `Entry` values, V resolves the `Code` field to its underlying
struct and uses `Key.==`. Comparing `a.key` and `b.key` directly uses `Code.==`.
In `a.key in [b.key]`, V uses `Key.==` again. The verifier also checks `in` and
`!in` on the complete entries, including the other field, `rev`. For immutable
local arrays like `items` and `fixed` below, it can also check `contains`, the
first and last matching indices and the `-1` result for a missing entry.
Indexing, `first()` and `last()` expose the stored fields, including `tag` even
though `Key.==` ignores it. Loop variables keep these fields when iterating
over a local array, an inline literal or a checked slice as shown below.
An immutable local holding a slice of a fixed array keeps the copied fields.
Search indices start at zero in the slice.
Cloning a tracked dynamic array or a checked slice with the built-in
`clone()` also preserves the fields and the relative search indices.
With the built-in `reverse()`, fields and search indices follow the reversed
order, including when the receiver is a checked slice.
A spread copies the saved entries into the new array in order. An empty
slice contributes no entries. A copy can use a slice of a literal or of
another copy. In chained slices, each range is relative to the previous slice.

```v compile
module main

struct Key {
	id  int
	tag int
}

fn (a Key) == (b Key) bool {
	return a.id == b.id
}

type Code = Key

fn (a Code) == (b Code) bool {
	return a.tag == b.tag
}

struct Entry {
	key Code
	rev int
}

fn main() {
	a := Entry{Code{1, 2}, 0}
	b := Entry{Code{1, 3}, 0}
	assert a == b
	assert a.key != b.key
	assert a.key in [b.key]
	assert a in [b]
	assert a != Entry{ ...b, rev: 1 }
	assert a !in [Entry{ ...b, rev: 1 }]

	other := Entry{ ...b, rev: 1 }
	items := [a, other, b]
	assert b in items
	assert items.contains(b)
	assert items.index(b) == 0
	assert items.last_index(b) == 2
	assert items[items.index(b)].key.tag == 2
	assert items.last().key.tag == 3
	fixed := [a, b]!
	assert fixed.first().key.tag == 2
	assert fixed[1].key.tag == 3
	assert other !in fixed
	assert fixed.index(other) == -1

	for i, entry in items {
		assert entry.key.tag == items[i].key.tag
	}
	for entry in [a, b] {
		assert entry.rev == 0
	}
	for entry in fixed[1..] {
		assert entry.key.tag == 3
	}

	part := fixed[1..]
	assert part.first().key.tag == 3
	assert part.index(b) == 0
	assert part[0].key.tag == 3

	saved := items.clone()
	assert saved[1].rev == 1
	tail := items[1..].clone()
	assert tail[0].rev == 1
	assert tail.index(b) == 1
	assert tail.last().key.tag == 3

	reversed := items.reverse()
	assert reversed.first().key.tag == 3
	assert reversed.last().key.tag == 2
	back := items[1..].reverse()
	assert back.index(b) == 0
	assert back.index(other) == 1

	joined := [other, ...fixed, ...items[1..]]
	assert joined.len == 5
	assert joined[2].key.tag == 3
	assert joined.last_index(other) == 3
	middle := items[1..][..1].clone()
	assert middle.first().rev == 1
	suffix := [...items.reverse()[1..], ...[a, b][1..]]
	assert suffix[0].rev == 1
	assert suffix.last().key.tag == 3

	empty := [...items[1..1], b]
	assert empty.len == 1
	assert empty.first().key.tag == 3
}
```

## Custom array copies

A custom `reverse()` or `clone()` on a struct array can return a
different number of elements. Guard reads with the returned array's length.
An override on `[]Draft` applies to that alias. In a mixed literal, the first
element sets the array type. A leading spread of `Entry` values selects the
built-in methods here even if the spread is empty. An empty slice such
as `entries[i..i]` still needs valid bounds. The verifier keeps the fields
of the other elements even when `entries` is a parameter.

Calling a copy method directly on a literal uses the same element type as
saving the literal first. In `[...[]Draft{}, Entry{2}].clone()`, the empty
spread selects the custom method on `[]Draft`.

A fixed array slice has a dynamic array type. In the example below,
`fixed[1..].reverse()` uses the built-in method on `[]Entry`, while
`drafts[..].clone()` calls the custom method on `[]Draft`.

In `items.reverse().clone()`, the custom `reverse()` on `[]Draft` returns
`[]Entry`, so the second call uses the built-in `clone()` on `[]Entry`.
Guard the final read because the custom method can change the length.

The return type of a function also selects the copy method. Here
`load_drafts().clone()` calls the custom method on `[]Draft`.

For a dynamic array field, the declared element type selects the method.
Below, `box.entries.reverse()` uses the built-in copy and
`box.drafts.clone()` calls the custom method, which returns an empty array.

A local struct literal can keep a checked slice's length. In `copy_tail`,
the field and its built-in copy both have length `entries.len - i`.

Copying a local struct by value keeps the known lengths of its array fields.
Here `book.left` gets the length from `page`, and `right := saved.right`
keeps the length of the other page. Passing the immutable `book` by value
to `inspect` preserves both lengths. When `Book` omits a page, its `ids`
use the default declared in `Page`. Cloning a slice preserves the original
field's length, so the final `last()` is safe.

```v compile
module main

struct Page {
	ids []int = [4, 5, 6]
}

struct Book {
	left  Page
	right Page
}

fn inspect(book Book) {
	_ = book.left.ids.len
}

fn main() {
	page := Page{ ids: [1, 2] }
	book := Book{
		left:  page
		right: Page{ ids: [3] }
	}
	inspect(book)
	assert book.left.ids.len == 2
	assert book.right.ids.len == 1
	_ = book.left.ids[1]
	_ = book.right.ids.last()

	saved := book
	right := saved.right
	assert right.ids.len == 1

	partial := Book{ left: Page{ ids: []int{} } }
	assert partial.left.ids.len == 0
	assert partial.right.ids.len == 3
	_ = partial.right.ids[2]

	tail := partial.right.ids[1..].clone()
	assert tail.len == 2
	assert partial.right.ids.len == 3
	_ = partial.right.ids.last()
}
```

A guard on a struct parameter's array length can protect reads through
a local copy and a copy stored in another struct.

```v compile
module main

struct Page {
	ids []int
}

struct Book {
	page Page
}

fn checked(src Page) {
	book := Book{ page: src }
	saved := src
	if src.ids.len > 0 {
		_ = book.page.ids.first()
		_ = saved.ids.last()
	}
}

fn main() {
	checked(Page{})
	checked(Page{ ids: [3, 5] })
}
```

A short-circuit guard can protect a write through a copy. Assigning a
scalar literal to an element preserves both array lengths.

```v compile
module main

struct Page {
mut:
	ids []int
}

fn update(mut src Page) {
	mut dst := src
	if src.ids.len > 0 && src.ids[0] == 1 {
		dst.ids[0] = 9
		assert src.ids.len == dst.ids.len
		_ = src.ids[0]
	}
}

fn main() {
	mut page := Page{ ids: [1, 2] }
	update(mut page)
}
```

Assigning the last element or the length of an array field to one of
its elements keeps the array length unchanged.

```v compile
module main

struct Page {
mut:
	ids []int
}

fn main() {
	mut page := Page{ ids: [2, 3] }
	page.ids[0] = page.ids.last()
	page.ids[1] = page.ids.len
	assert page.ids.len == 2
	_ = page.ids[1]
}
```

A call in the index can clear a different local's array. Here the
256 elements of `page.ids` cover every possible `u8` index for both
reads and writes. The write keeps the length for the next read.

```v compile
module main

struct Page {
mut:
	ids []int
}

fn take(mut other Page) u8 {
	other.ids = []int{}
	return 7
}

fn main() {
	mut other := Page{ ids: [1] }
	mut page := Page{ ids: []int{len: 256} }
	_ = page.ids[take(mut other)]
	page.ids[take(mut other)] = 9
	assert page.ids.len == 256
	_ = page.ids.last()
}
```

A call on the right side can clear a separate local's array while the
destination keeps its length.

```v compile
module main

struct Page {
mut:
	ids []int
}

fn clear(mut p Page) int {
	p.ids = []int{}
	return 7
}

fn update() {
	mut src := Page{ ids: [1] }
	mut dst := Page{ ids: [2] }
	dst.ids[0] = clear(mut src)
	assert dst.ids.len == 1
	_ = dst.ids.last()
}

fn main() {
	update()
}
```

A local dynamic array also uses the index saved before a direct call.
Here `advance` changes the cursor, but each write targets index zero
and leaves the second element unchanged. This also holds for the
floating-point update to `weights`. Adding to zero keeps the integer
sum in range for any `int` returned by `advance`.

```v compile
module main

struct Cursor {
mut:
	pos int
}

fn advance(mut c Cursor) int {
	c.pos = 100
	return 1
}

fn main() {
	mut c := Cursor{ pos: 0 }
	mut a := [5, 6, 7]
	a[c.pos] = advance(mut c)
	assert a[1] == 6

	c.pos = 0
	mut b := [0, 6, 7]
	b[c.pos] += advance(mut c)
	assert b[1] == 6

	c.pos = 0
	b[c.pos] ^= advance(mut c)
	assert b[1] == 6

	c.pos = 0
	mut weights := [1.0, 2.0]
	weights[c.pos] *= advance(mut c)
	assert weights[1] == 2.0
}
```

For an unshared local `[]int`, a built-in `pop()` in the index runs once.
A plain store checks the index after the right operand. With `+=`, `-=` or
`*=`, the verifier also checks the old element before the right operand.

```v compile
module main

fn main() {
	mut a := [8, 3, 5, 1]
	a[a.pop()] += a.pop()
	assert a.len == 2 && a[1] == 8

	mut b := [3, 6, 0]
	b[b.pop()] = b.pop()
	assert b.len == 1 && b[0] == 6
}
```

For a local `[]string`, the bounds check also uses the original index.
Here `reset` sets the divisor to zero after the index has been computed.

```v compile
module main

struct Cursor {
mut:
	pos int
}

fn reset(mut c Cursor) string {
	c.pos = 0
	return 'new'
}

fn main() {
	mut c := Cursor{ pos: 2 }
	mut names := ['a', 'b']
	names[2 / c.pos] = reset(mut c)
	assert names.len == 2
}
```

A plain assignment to a local dynamic array of structs also uses the original index.
The element type can be an alias such as `Draft` below. The write uses index one
even though `advance` moves the cursor past the end.

```v compile
module main

struct Cursor {
mut:
	pos int
}

struct Item {
	id int
}

type Draft = Item

fn advance(mut c Cursor) Draft {
	c.pos = 100
	return Draft{9}
}

fn main() {
	mut c := Cursor{ pos: 1 }
	mut items := [Draft{1}, Draft{2}]
	items[c.pos] = advance(mut c)
	assert items.len == 2
}
```

When replacing a row of a local dynamic array, the bounds check uses the original
index even when the row type is an alias. Here `match` selects an array with two
or three rows. Index one fits either length, and `advance` changes `c.pos` only
after the write has selected that row.
In `main`, slicing a fixed array also gives a dynamic array. The saved index
selects the second of the two rows in `tail`.

```v compile
module main

struct Cursor {
mut:
	pos int
}

type Row = []int

fn advance(mut c Cursor) Row {
	c.pos = 100
	return Row([9])
}

fn replace(key int) {
	mut rows := match key {
		0 { []Row{len: 2} }
		else { [Row([1]), Row([2]), Row([3])] }
	}
	mut c := Cursor{ pos: 1 }
	rows[c.pos] = advance(mut c)
	assert rows.len >= 2
}

fn main() {
	replace(0)
	replace(1)

	source := [Row([1]), Row([2]), Row([3])]!
	mut tail := source[1..].clone()
	mut c := Cursor{ pos: 1 }
	tail[c.pos] = advance(mut c)
	assert tail.len == 2
}
```

Appending a row to an inferred matrix increases its length by one, even for
an empty `[]int{}`. This also works after cloning a slice of a fixed array.

```v compile
module main

fn main() {
	mut rows := [[1], [2]]
	rows << [3, 4]
	assert rows.len == 3

	source := [[1], [2]]!
	mut cloned := source[..].clone()
	cloned << []int{}
	assert cloned.len == 3
}
```

For a destination declared as `[]Entry` with an empty interface `Entry`, a bare
literal takes its element type from the destination. Appending a named `[]bool`
or an explicit `[]bool{}` adds one entry.
Use `...` to append the elements of the named array. Assigning the named array
directly replaces the entries with its elements.

```v compile
module main

interface Entry {}

fn main() {
	source := [1]Entry[false]
	mut entries := source[..].clone()
	entries << [true, false]
	assert entries.len == 3

	flags := [true, false]
	entries << flags
	assert entries.len == 4
	entries << ...flags
	assert entries.len == 6
	entries << []bool{}
	assert entries.len == 7

	entries = flags
	assert entries.len == 2
	entries << [...flags, false]
	assert entries.len == 5
	entries = [true, 2]
	assert entries.len == 2

	mut nums := [1, 2]
	entries = [...nums, nums.pop()]
	assert entries.len == 3
	assert nums.len == 1
}
```

An alias of the empty interface keeps these append counts. A named array of
Booleans or a named matrix contributes one entry without a spread.

```v compile
module main

interface Item {}

type Entry = Item
type Flags = []bool

fn main() {
	mut entries := []Entry{}
	entries << [true, false]
	assert entries.len == 2
	flags := Flags([true, false])
	entries << flags
	assert entries.len == 3
	entries << ...flags
	assert entries.len == 5
	rows := [[true], [false]]
	entries << rows
	assert entries.len == 6
}
```

With `type Items = []Entry`, appending `[true, false]` to a local created with
`Items{}` or a mutable `Items` parameter adds one entry holding the Boolean array.
Cast each value to `Entry` to append two entries. The built-in `println` receives
a copy of the length, so a mutable array parameter keeps its known length after
`println(a.len)`.

```v compile
module main

interface Entry {}

type Items = []Entry

fn update(mut a Items) {
	if a.len != 0 {
		return
	}
	a << []bool{}
	println(a.len)
	assert a.len == 1
	mut b := []Entry{}
	b << Items{}
	assert b.len == 0
	b << a
	assert b.len == 1
	a << [true, false]
	assert a.len == 2
	a << [Entry(true), Entry(false)]
	assert a.len == 4
}

fn main() {
	mut a := Items{}
	update(mut a)
	mut local := Items{}
	local << [true, false]
	assert local.len == 1
}
```

For an array of sums, check whether the entire literal matches a variant.
Here `[true, false]` adds two items to the first array and one to the second.
An explicit `[]Flag{}` adds zero items to `[]Flag`.

```v compile
module main

type Item = []int | bool
type Flag = []bool | bool

fn main() {
	mut items := []Item{}
	items << [true, false]
	assert items.len == 2

	source := [1]Flag[false]
	mut flags := source[..].clone()
	flags << [true, false]
	assert flags.len == 2
	flags << []Flag{}
	assert flags.len == 2

	filled := [1]Flag{init: false}
	mut cloned := filled[..].clone()
	cloned << [true, false]
	assert cloned.len == 2
}
```

When a top-level `$if` selects the sum declaration, check both possible lengths.

```v compile
module main

$if macos {
	type Entry = []bool | bool
} $else {
	type Entry = []int | bool
}

fn main() {
	source := [1]Entry[false]
	mut entries := source[..].clone()
	entries << [true, false]
	assert entries.len == 2 || entries.len == 3
}
```

An array field's destination index is saved before the call. Here the original
length of `src.ids` selects index one even though the call clears
`src.ids`.

```v compile
module main

struct Page {
mut:
	ids []int
}

fn clear(mut src Page) int {
	src.ids = []int{}
	return 7
}

fn main() {
	mut src := Page{ ids: [1] }
	mut dst := Page{ ids: [2, 3] }
	dst.ids[dst.ids.len - src.ids.len] = clear(mut src)
	assert dst.ids.len == 2
}
```

An omitted dynamic array field starts empty unless the declaration sets
a default. The verifier distinguishes length from capacity. An explicit
empty array replaces a nonempty default. A spread of a two-element
literal contributes two elements. The resulting length lets the verifier
prove that the built-in `first()` and `last()` calls are safe.

```v compile
struct Batch {
	pending []int
	ids     []int = [0, ...[1, 2]]
	slots   []int = []int{len: 3}
	spare   []int = []int{cap: 4}
}

fn main() {
	b := Batch{}
	assert b.pending.len == 0
	assert b.ids.len == 3
	_ = b.ids.first()
	_ = b.ids.last()
	assert b.slots.len == 3
	assert b.spare.len == 0
	reset := Batch{ ids: []int{} }
	assert reset.ids.len == 0
}
```

A default list of plain struct literals lets the verifier keep the
length copied from a mutable array into another field. Clearing the
source array leaves the field's length unchanged.

```v compile
module main

struct Item {
	id int
}

struct Page {
	items []Item = [Item{1}, Item{2}]
	ids   []int
}

fn main() {
	mut ids := [1, 2]
	p := Page{ ids: ids }
	assert p.ids.len == 2
	assert p.items.len == 2
	ids.clear()
	assert p.ids.len == 2
}
```

A mutable local can keep its array field's length across a call that
takes only the source array. Here `touch` writes a shared element,
and the verifier can still prove that index zero is in bounds.
Passing `page` by value to `inspect` also preserves the length, even
though `page` is mutable in the caller. The verifier keeps the length
when printing it or an indexed element. It also keeps the length when
printing the result of the built-in `first()` or `last()` on `page.ids`.

```v compile
module main

struct Page {
mut:
	ids []int
}

fn touch(mut ids []int) {
	if ids.len > 0 {
		ids[0] = 7
	}
}

fn inspect(page Page) {
	_ = page.ids.len
}

fn main() {
	mut ids := [1, 2]
	mut page := Page{ ids: ids }
	touch(mut ids)
	assert page.ids.len == 2
	_ = page.ids[0]
	inspect(page)
	assert page.ids.len == 2
	println(page.ids.len)
	println(page.ids[0])
	println(page.ids[page.ids.len - 1])
	println(page.ids.first())
	println(page.ids.last())
	_ = page.ids[1]
	page.ids = []int{}
}
```

The verifier checks that a temporary array field is nonempty before
`first()` or `last()`. Here the two ordinary elements guarantee a length
of at least two, even when the spread is empty.

```v compile
module main

struct Page {
	ids []int
}

fn page(ids []int) Page {
	return Page{ ids: [7, ...ids, 8] }
}

fn checked(ids []int) {
	_ = page(ids).ids.first()
	_ = page(ids).ids.last()
	p := Page{ ids: [7, ...ids, 8] }
	assert p.ids.len >= 2
}

fn main() {
	checked([]int{})
	checked([9])
}
```

A spread in a local struct literal copies the source array's length.
A guard on the source can prove a read from the copy is safe. When the
length fits in an `int`, the verifier also counts surrounding elements.

```v compile
module main

struct Page {
	ids []int
}

fn checked(ids []int) {
	p := Page{ ids: [...ids] }
	assert p.ids.len == ids.len
	if ids.len > 0 {
		_ = p.ids.first()
	}
	if ids.len < 100 {
		q := Page{ ids: [7, ...ids, 8] }
		assert q.ids.len == ids.len + 2
	}
}

fn main() {
	checked([]int{})
	checked([9])
}
```

A local struct can take an array field directly or spread its elements
into a new array. Both fields start with the source length, so the same
guard protects both reads.

```v compile
module main

struct Page {
	ids []int
}

fn checked(source Page) {
	shared_ids := Page{ ids: source.ids }
	copy := Page{ ids: [...source.ids] }
	assert shared_ids.ids.len == source.ids.len
	assert copy.ids.len == source.ids.len
	if source.ids.len > 0 {
		_ = shared_ids.ids.first()
		_ = copy.ids.first()
	}
}

fn main() {
	checked(Page{})
	checked(Page{ ids: [3, 5] })
}
```

Spreading a checked slice into a field copies just the selected range.
A guard on the start index can prove that the copy is nonempty.

```v compile
module main

struct Page {
	ids []int
}

fn checked(ids []int, start int) {
	if start >= 0 && start < ids.len {
		p := Page{ ids: [...ids[start..]] }
		assert p.ids.len == ids.len - start
		_ = p.ids.first()
	}
}

fn main() {
	checked([3, 5, 8], 1)
}
```

Parentheses around a spread operand preserve the length of an array or
a checked slice.

```v compile
module main

struct Page {
	ids []int
}

fn checked(src Page) {
	p := Page{ ids: [...(src.ids)] }
	assert p.ids.len == src.ids.len
	if src.ids.len > 0 {
		q := Page{ ids: [...(p.ids[1..])] }
		assert q.ids.len == src.ids.len - 1
	}
}

fn main() {
	checked(Page{})
	checked(Page{ ids: [4, 5] })
}
```

Spreading an array initialized with `len: n` adds `n` elements to the
field. Here a positive `n` guarantees a first element even if `xs` is empty.

```v compile
module main

struct Page {
	ids []int
}

fn checked(xs []int, n int) {
	if xs.len < 100 && n > 0 && n < 100 {
		p := Page{ ids: [...xs, ...[]int{len: n}] }
		assert p.ids.len == xs.len + n
		_ = p.ids.first()
	}
}

fn main() {
	checked([3, 5], 2)
}
```

A spread and a sized array can initialize separate fields of the same
local struct. Here neither initializer changes the other's inputs, so
the verifier can prove both lengths.

```v compile
module main

struct Page {
	ids   []int
	spare []int
}

fn checked(xs []int, n int) {
	if n >= 0 && n < 100 {
		p := Page{
			ids:   [...xs]
			spare: []int{len: n}
		}
		assert p.ids.len == xs.len
		assert p.spare.len == n
	}
}

fn main() {
	checked([3, 5], 1)
}
```

A plain struct literal alongside a spread adds one element. Here the
guard ensures that the sum fits in an `int`.

```v compile
module main

struct Entry {
	id int
}

struct Page {
	items []Entry
}

fn checked(xs []Entry) {
	if xs.len < 100 {
		p := Page{
			items: [...xs, Entry{7}]
		}
		assert p.items.len == xs.len + 1
	}
}

fn main() {
	checked([Entry{1}, Entry{2}])
}
```

A custom `first()` on `[]Draft` can run on an empty field. The `[]int`
field still uses the built-in method, so guard the read with a length check.

```v compile
module main

struct Draft {
	id int
}

fn (drafts []Draft) first() Draft {
	return Draft{0}
}

struct Page {
	ids    []int
	drafts []Draft
}

fn check(page Page) {
	if page.ids.len > 0 {
		id := page.ids.first()
		assert id == page.ids[0]
	}
	_ = page.drafts.first()
}

fn main() {
	check(Page{})
	check(Page{ ids: [7, 8] })
}
```

When an initializer changes a local, the verifier can still prove the length
of a built-in copy without relying on the field values. For a spread of a
struct array parameter, bound the input length so that the total fits in an `int`.

```v compile
module main

struct Entry {
mut:
	id int
}

type Draft = Entry

fn (items []Draft) reverse() []Entry {
	return [Entry{9}]
}

fn (items []Draft) clone() []Entry {
	return []Entry{}
}

struct Box {
	entries []Entry
	drafts  []Draft
}

fn copy_tail(entries []Entry, i int) {
	if i < 0 || i > entries.len {
		return
	}
	box := Box{ entries: entries[i..] }
	assert box.entries.len == entries.len - i
	tail := box.entries.clone()
	assert tail.len == entries.len - i
}

fn copy_fields(box Box) {
	back := box.entries.reverse()
	if back.len > 0 {
		_ = back.first()
	}
	cloned := box.drafts.clone()
	if cloned.len > 0 {
		_ = cloned.last()
	}
}

fn load_drafts() []Draft {
	return [Draft{1}]
}

fn next_entry(mut entry Entry) Entry {
	entry.id = 3
	return entry
}

fn append_entry(entries []Entry) {
	if entries.len > 1000 {
		return
	}
	joined := [...entries, Draft{3}]
	assert joined.len == entries.len + 1
	back := joined.reverse()
	assert back.len == joined.len
	_ = back[entries.len]
}

fn empty_slice(entries []Entry, i int) {
	if i < 0 || i > entries.len {
		return
	}
	joined := [Entry{1}, ...entries[i..i], Entry{2}]
	assert joined[1].id == 2
}

fn main() {
	entries := [Entry{1}, Draft{2}]
	copy_tail([Entry{1}, Entry{2}], 1)
	copy_fields(Box{ entries: [Entry{2}], drafts: [Draft{1}] })
	loaded := load_drafts().clone()
	if loaded.len > 0 {
		_ = loaded.first()
	}
	chained := entries.clone().reverse()
	assert chained.first().id == 2
	back := entries.reverse()
	assert back[0].id == 2
	cloned := entries.clone()
	assert cloned.len == 2
	head := entries[..1][..1].reverse()
	assert head.first().id == 1
	append_entry(entries)
	empty_slice(entries, 1)

	direct := [Entry{1}, Draft{2}].reverse()
	assert direct.first().id == 2
	custom := [...[]Draft{}, Entry{2}].clone()
	if custom.len > 0 {
		_ = custom.first()
	}

	fixed := [Entry{1}, Draft{2}]!
	tail := fixed[1..].reverse()
	assert tail.first().id == 2
	drafts := [Draft{1}, Draft{2}]!
	draft_copy := drafts[..].clone()
	if draft_copy.len > 0 {
		_ = draft_copy.first()
	}

	joined := [...entries[..0], Draft{3}, Draft{4}]
	flipped := joined.reverse()
	assert flipped[0].id == 4

	mut entry := Entry{2}
	more := [Entry{1}, next_entry(mut entry)]
	reversed := more.reverse()
	assert reversed.len == 2

	items := [Draft{1}, Entry{2}]
	result := items.reverse().clone()
	if result.len > 0 {
		_ = result.first()
	}
	part := items.reverse()
	if part.len > 0 {
		_ = part[0]
	}
	saved := items.clone()
	if saved.len > 0 {
		_ = saved.first()
	}
}
```

## Struct aliases

A plain struct alias keeps the original fields and defaults. When an alias
declares its own method, the verifier uses that method on values of the alias.
Here `Quoted` inherits `amount` and overrides `is_free`. The verifier uses
the alias's own `==` and `<` operators for comparisons, including `!=` and `>=`.

```v compile
module main

struct Price {
	cents int = 10
}

type Quoted = Price

fn (p Price) amount() int {
	return p.cents
}

fn (p Price) is_free() bool {
	return p.cents == 0
}

fn (q Quoted) is_free() bool {
	return q.cents <= 0
}

fn (a Quoted) == (b Quoted) bool {
	return a.cents == b.cents
}

fn (a Quoted) < (b Quoted) bool {
	return a.cents < b.cents
}

fn main() {
	q := Quoted{}
	assert q.amount() == 10
	discount := Quoted{
		...q
		cents: -1
	}
	assert discount.is_free()
	assert discount != q
	assert discount < q
	assert q >= discount
	assert !Price{ cents: -1 }.is_free()
}
```

## Abstract calls

A call to a skipped function, a `fn C.name` prototype or a builtin method of a
string, array or scalar is abstract: the arguments are checked and the result
is a fresh value of the declared type. Nothing is assumed about what the callee
returns, so `has_prefix` below is checked, while its result is unconstrained.

```v shared
module properties

fn has_prefix(s string, limit int) bool {
	if s.starts_with('v') {
		return s.len <= limit
	}
	return false
}
```

Some results of builtin string methods have known bounds: `starts_with`, `ends_with` and
`contains` return true only if the string is long enough, and all of a text that `index`,
`last_index` or `index_after` finds is inside of the string. So the slices below need no
other checks.

```v shared
module properties

fn after_comment(line string) string {
	at := line.index('*/') or { return line }
	return line[at + 2..]
}

fn without_prefix(line string) string {
	return if line.starts_with('module ') { line[7..] } else { line }
}
```

An abstract call can write what its references and arrays point to, except if the function
plainly only reads: it returns a number, a boolean or an enum value, assigns only its own
variables, and so does all that it calls. Here `pos` keeps its value during `at_end`.

```v shared
module properties

struct Input {
	text string
mut:
	pos int
}

fn (s &Input) at_end() bool {
	return s.pos >= s.text.len
}

fn (mut s Input) skip() {
	if s.pos < 0 || s.pos > s.text.len { return }
	before := s.pos
	if !s.at_end() { s.pos = before }
	assert s.pos == before
}
```

Named `@[params]` fields, omitted trailing arguments, variadic tails and
explicit generic calls with a non-scalar type argument are matched to the
declared signature, so the call to `strconv.atof64` below, which omits its
options struct, is abstract too.

```v
import strconv

fn positive(s string) bool {
	x := strconv.atof64(s) or { return false }
	return x > 0
}
```

A generic result `T` takes the type of the first non-literal scalar argument
declared as `T`, so `math.abs(x)` below is an `f64` of unknown value.

```v
import math

fn small(x f64) bool {
	return math.abs(x) < 1.0
}
```

## Skipped, with reasons

Check the diagnostics for each function and its callers. See the
[verification guide](../../../../../doc/formal_verification.md) for the current
restrictions on loops, recursion, methods, generics and heap objects.

## Obligations that are always generated

For supported code the verifier checks that integer operations cannot overflow,
that division and remainder cannot use a zero divisor, that signed division
cannot overflow at the minimum integer divided by minus one, that supported
integer casts preserve their value, and that every indexed read is in bounds.

Only executed operations need to be safe: branch conditions and the
short-circuit behavior of `&&` and `||` guard their obligations. Preconditions
may constrain inputs, and each assertion is proved before its condition is
assumed by later checks.

## Integer literal restrictions

For `>>>`, the compiler shifts an untyped left operand at the width of `int`.
Use an explicit cast such as `i64(-1)` to fix the width for verification.

```v
assert (-1 >>> 1) == (int(-1) >>> 1)
assert i64(-1) >>> 60 == 15
```

Some C-backend constant expressions use narrower or unsigned intermediate
types. The verifier rejects ambiguous cases rather than proving a different
computation:

- Decimal literals cannot have leading zeros.
- The directly written minimum signed integer is rejected; use `~2147483647`
  on a 32-bit target or `~9223372036854775807` on a 64-bit target.
- For untyped signed literals, base-prefixed values must be at most `2147483647`.
- Decimal magnitudes from `2147483648` through `4294967295` are ambiguous
  because of compiler-dependent unsigned typing.
- Contracts and constants reject these literals. In a function body they have
  an unknown value, and an untyped shift that does not fit 32 bits, as
  `1 << 40`, is a goal that always fails.
- On a 64-bit target, literal-only `+`, `-` and `*` require operands and results
  that fit in a signed 32-bit integer.
- On a 32-bit target, literal-only arithmetic is rejected; bind wide operands to
  named, typed locals first.

These rules do not restrict values held in named `int` variables. An explicit
`int(...)` or `u32(...)` cast establishes the target width and generates a
range-check obligation.

To convert a large positive integer literal to a float, cast it directly to
`f32` or `f64`. The verifier uses the full magnitude and accounts for rounding
at the destination precision.

```v compile
module main

fn main() {
	large := f64(0xffff_ffff_ffff_ffff)
	assert large == 18446744073709551616.0
	assert f64((+4294967295)) == 4294967295.0
	assert f64(f32(0xffffffff)) == 4294967296.0
}
```

Negation happens before float conversion. Parentheses around `0xffffffff`
keep the signed negation. An intervening unary `+` lets it wrap at 32 bits.
Negating `0xffffffffffffffff` wraps at 64 bits.

```v compile
module main

fn main() {
	assert f64(-(0xffffffff)) == -4294967295.0
	assert f64(-(+0xffffffff)) == 1.0
	assert f64(-0xffffffffffffffff) == 1.0
}
```

Near an `f32` midpoint, a typed integer constant can round directly or through
`f64`. Use an explicit `f64` cast to select the two-step conversion.

```v compile
module main

fn main() {
	x := f64(f32(i64(2305843146652647425)))
	assert x == 2305843009213693952.0 || x == 2305843284091600896.0
	y := f32(f64(i64(2305843146652647425)))
	assert f64(y) == 2305843009213693952.0
}
```

For a direct comparison with a large hexadecimal literal, the stored integer's
width affects how C compares a negative value. Use a fixed-width variable when
the comparison should behave the same on both targets. A built-in `pop()` in
either operand runs once.

```v compile
module main

fn main() {
	small := i32(-1)
	large := i64(-1)
	assert small == 0xffffffff
	assert large < 0xffffffff
	mut bytes := [u8(1), 2]
	assert bytes.pop() != 0x80000000
	assert bytes.len == 1
	mut numbers := [f64(1), 2147483648.0]
	assert 0x80000000 == numbers.pop()
	assert numbers.len == 1
}
```

## What a proof is not

A proof depends on the V parser and checker, the translation to SMT, and the
selected solver. The command trusts the solver's result; it does not
independently check a proof certificate.

Check the number of obligations and skipped functions before reporting coverage.

## Required module coverage

With `@[verify: 'silver']` before the module declaration, a skipped function still gives
exit 3 under `v verify --allow-skips`. Run verification on the whole module for CI.

Under `--allow-skips`, Stone permits skipping a public function with a checked peer.
Bronze requires public coverage. Gold requires postconditions on public functions returning
values and Platinum also requires them on private functions returning values. For example,
a function returning its integer parameter can specify `ensures result == n`.

## Struct predicates

For a scalar struct with `} invariant lo <= hi`, `} static_predicate lo <= hi`
or `} dynamic_predicate lo <= hi`, the verifier assumes the
ordering on record parameters and checks it when constructing or returning a record.
After a verified direct call, use the ordering on the returned record and on updated
mutable record arguments. Check coverage
and look for a counterexample when the field values come from unrestricted inputs.
