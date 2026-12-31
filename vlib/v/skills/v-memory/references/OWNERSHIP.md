# Ownership in depth

> The flag and the shape are in the parent skill. `doc/ownership.md` in the V
> repository is the authoritative reference; this is the summary an agent needs
> before reaching for it.

V's ownership system is optional, off by default, and still narrow in what it tracks.
What is tracked today: **strings created with `.to_owned()` or `.clone()`**, ordinary string
slices, and the `Owned` / `Copy` / `Drop` / `MustConsume` struct markers. Not yet covered:
arbitrary structs, maps and slices tracked as owned on their own.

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

With `-v`, the driver warns when `-autofree` runs with explicit `-gc none`. Without
`-v`, this combination is silent. The driver always warns when `-d autofree` selects
target code without enabling ownership analysis.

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

In ownership mode, structs can use the `Owned`, `Copy`, `Drop`, and `MustConsume` markers
in their `implements` list. These enable move tracking, copying, custom destruction, and
required consumption before leaving scope, respectively. Declared types with these names
still follow the usual interface checks.

Under `-ownership`, a struct local whose fields own storage, such as a string field, and an
array of owned values are destroyed at scope exit, like an owned string. A field that the
function passes on, returns, or stores belongs to its new owner; scope cleanup releases
only the remaining fields (checked by `vlib/v/skills/ownership_aggregate_cleanup_test.v`):

```v
struct Request {
	name  string
	label string
}

fn read_name(name string) int {
	return name.len
}

fn main() {
	request := Request{
		name:  'a'.clone()
		label: 'b'.clone()
	}
	assert read_name(request.name) == 1
	// With -ownership, scope exit releases only `request.label` here.
}
```

Under `-ownership`, scope cleanup for an owned `shared` local acts on the wrapped value.
A `shared` parameter borrows that storage. Join all workers before the declaring scope
exits and runs the destructor. Tests for shared parameters and embedded destructors are in
`vlib/v/skills/ownership_shared_cleanup_test.v`.

## Move semantics

Assigning an owned value to another variable moves it, and the source becomes
unusable:

```v ignore
fn main() {
	s1 := 'hello'.to_owned()
	s2 := s1        // moved under -ownership
	println(s1)     // error under -ownership: use of moved value: `s1`
	println(s2)
}
```

The compiler catches this at compile time, which is the entire point: a class of
bug that in most languages shows up as a corrupted read.

With `-autofree`, the ownership checker allows both reads in this example. Combining
`-ownership` and `-autofree` also selects this compatibility policy. The flag comparison
runs in `vlib/v/skills/ownership_autofree_policy_test.v`.

In builtin array expressions, `sort(a < b)` and `sorted(a > b)` bind `a` and `b` locally.
Likewise, `filter(it > 1)` binds `it`. A moved outer variable with the same name stays
moved after the call.

## Borrowing

Builtin array searches and `[]string.join()` borrow their inputs under `-ownership`:

```v
fn main() {
	item := 'one'.clone()
	values := ['one', 'two']
	assert values.contains(item)
	assert values.index(item) == 0
	assert values.last_index(item) == 0
	assert item == 'one'
	separator := ', '.clone()
	assert values.join(separator) == 'one, two'
	assert separator == ', '
	assert values.len == 2
}
```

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

A local reference can stop borrowing after its last read. A direct copy of the reference
has its own last read. Here the move is valid because both `r` and `t` have been read
for the last time.

```v
fn main() {
	text := 'hello'.clone()
	r := &text
	t := r
	println(*r)
	println(*t)
	moved := text
	println(moved)
}
```

An optional-field guard through a pointer or `mut` parameter copies its owning payload
in ownership mode. The field stays present for later calls:

```v
struct Holder {
mut:
	name ?string
}

fn (mut holder Holder) has_name() bool {
	mut found := false
	if name := holder.name {
		found = name.len > 0
	}
	return found
}

fn main() {
	mut holder := Holder{
		name: 'abc'.clone()
	}
	assert holder.has_name()
	assert holder.has_name()
}
```

An immutable receiver can unwrap a borrowed optional interface field with `or` when
its implementations can be copied independently. The field stays available for later calls.

```v
interface Signer {
	name() string
}

struct EdSigner {}

fn (s EdSigner) name() string {
	return 'Ed'
}

struct Context {
	signer ?Signer
}

fn (ctx &Context) signer() !Signer {
	return ctx.signer or { error('missing signer') }
}

fn main() {
	ctx := Context{
		signer: EdSigner{}
	}
	assert ctx.signer()!.name() == 'Ed'
	assert ctx.signer()!.name() == 'Ed'
}
```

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

## Autofree multi-value declarations

With `-autofree`, each owned output of a multi-value declaration keeps its cleanup
through `or` blocks and `!` or `?` propagation. Discarded owned outputs are released;
retained aliases are copied before an owning output can be discarded.
The regression in `vlib/v/tests/autofree_multi_return_cleanup_test.v` checks cleanup
for successful results, fallbacks, and aliases.

```v
struct Payload {
	name string
}

fn values(n int) !(string, Payload, string) {
	return 'a'.repeat(n), Payload{'b'.repeat(n)}, 'c'.repeat(n)
}

fn main() {
	_, payload, last := values(3) or { return }
	assert payload.name == 'bbb'
	assert last == 'ccc'
}
```

If temporary arguments have ambiguous return aliases, bind them to named locals
before the multi-value declaration so their outputs can receive independent copies.

If one return slot mixes fresh values with parameter aliases, make each branch return
an independent copy. The declaration cannot otherwise select a single cleanup rule:

```v
fn choose_copy(source string, first bool) (string, int) {
	if first {
		return source.clone(), 1
	}
	return source.clone(), 0
}

fn main() {
	source := 'sss'.clone()
	value, marker := choose_copy(source, true)
	assert value == 'sss' && marker == 1
	assert source == 'sss'
}
```

## Autofree filter results

With `-autofree`, the builtin array `.filter()` creates an owned result: a local result
is released at scope exit, while returning it transfers cleanup to the caller. The
source array remains usable. Custom methods named `filter` keep their own ownership
behavior. Plain `-ownership` does not track filter results.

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

## Autofree map results

With `-autofree`, the builtin array `.map()` also creates an owned result that is released
at scope exit or transferred by a return. Fresh values from `it.str()` on integers and
`it.bytes()` on strings are stored without another copy. Borrowed values, including
a single interpolated string, are cloned into the result. The source array remains usable.

```v
fn labels(values []int) []string {
	return values.map(it.str())
}

fn main() {
	source := [3, 11]
	{
		names := labels(source)
		copies := names.map(it)
		assert copies == ['3', '11']
		bytes := names.map(it.bytes())
		assert bytes[1] == [u8(49), 49]
		word := 'hello'.clone()
		repeated := names.map('${word}')
		assert repeated == ['hello', 'hello']
		assert word == 'hello'
	}
	assert source == [3, 11]
}
```

## Autofree temporary struct fields

With `-autofree`, a cloneable aggregate copied from a local into a temporary struct
uses the same independent-copy rules as a named struct literal. The local keeps
its cleanup owner, including when the temporary is inside a branch that is not
taken. A temporary receiver with independent storage is released after a method
call that only reads it.

If a later field propagates an error or `none`, V releases the string copies it already
made for the unfinished literal. The original local keeps its usual cleanup.
See `vlib/v/tests/autofree_struct_field_propagation_test.v`.

```v
struct Name {
	s string
}

struct Entry {
	name Name
}

fn (entry Entry) length() int {
	return entry.name.s.len
}

fn use_name(with_entry bool) int {
	name := Name{ s: 'x'.repeat(3) }
	mut total := name.s.len
	if with_entry {
		total += Entry{ name: name }.length()
	}
	return total
}

fn main() {
	assert use_name(false) == 3
	assert use_name(true) == 6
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

## Autofree array replacement

With `-autofree`, replacing an owned array element with a fresh value releases its
compiler-managed fields after evaluating the replacement. This applies to elements without
custom destruction. The array releases its remaining elements and backing storage when its
owner leaves scope.

```v
struct Column {
	name string
}

fn main() {
	mut columns := [Column{
		name: 'old'.clone()
	}]
	columns[0] = Column{
		name: 'new'.clone()
	}
	assert columns[0].name == 'new'
}
```

For these elements, an indexed move clears its source slot, and a copied borrow receives
independent storage before the old destination is released. Retaining an aggregate field from
an array element clones that field while preserving the element's other fields. A retained
custom resource needs a compatible `clone()` method or the explicit `IClone` structural opt-in.
A struct update that retains fields from its base must preserve those fields during replacement.

Indexed replacements involving custom destructors, including nested custom resources, retain
their existing conservative behavior. This change does not fix their replacement leaks or make
arbitrary indexed custom-resource moves safe. Functions marked `@[manualfree]` remain responsible
for their own cleanup.

## Autofree array growth

With `-autofree` and no garbage collector, an array that outgrows its buffer keeps the old
buffer until the array itself is released, and then releases both. A copy of the array taken
before the growth, such as a by-value argument, stays readable until then. This applies to
struct fields and arrays grown through `mut` parameters as well as to locals. A local array
that is never copied, sliced or borrowed releases each outgrown buffer at once.

Copying a field out of an owned local struct copies the field's storage, because the local
still releases that field when it leaves scope.

```v
struct Bag {
mut:
	items []int
}

fn read_while_growing(view []int, mut bag Bag) int {
	for i in 0 .. 100 {
		bag.items << i
	}
	return view[0] + view.len
}

fn main() {
	mut bag := Bag{}
	bag.items << 7
	assert read_while_growing(bag.items, mut bag) == 8
	assert bag.items.len == 101
}
```

`vlib/v/compiler_tests/autofree_array_grow_chain_test.v` checks that these buffers are
released.

## Autofree branch that gives back the assigned variable

An assignment whose value is an `or` block, an `if` or a `match` may give back the variable
being assigned on one branch. With `-autofree` that branch yields a copy, so the old value can be
released before the new one is stored.

```v
fn find(key string) ?string {
	if key == 'k' {
		return 'found'.clone()
	}
	return none
}

fn main() {
	mut s := 'start'.clone()
	s = find('x') or { s }
	assert s == 'start'
	s = find('k') or { s }
	assert s == 'found'
}
```

The copy is made only when the branch's value is the variable itself, also in parentheses or in a
nested block such as `unsafe { s }`, and its type can be copied. Otherwise the old value is kept
instead. Examples are an interface value, a type with its own `free()` and no `clone()`, a value
list such as `a, b = f() or { a, b }`, a branch that passes the variable through a cast, `dump()`
or a call that returns its argument, and an `if` or `or` that is itself inside `unsafe {}`,
`dump()` or a `lock` expression. Under `-ownership` without `-autofree` the old value is always
kept. A kept value is not released when another branch replaces it, so these forms can leak.

A branch that gives back a by-value parameter, instead of a local of the function, yields a copy
too, so dropping the result does not release the caller's value. This includes a type whose
`free()` only frees its own fields, even without a `clone()`.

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

Under `-ownership`, `sha256.sum` and `crc32.sum` borrow the same byte array without consuming it.

```v
import crypto.sha256
import hash.crc32

fn main() {
	data := [u8(97), 98, 99]
	assert sha256.sum(data).len == 32
	assert crc32.sum(data) == 0x352441c2
	assert data.len == 3
}
```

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

## Thread boundaries

With `-ownership`, check `spawn` arguments, receivers, captures, results and channel sends for
Send, including values forwarded through generic functions. A pointer nested in a struct can
prevent transfer. An `rlock` requires Sync, including automatic read locks on shared maps.
Use `lock` for a Send-only value. An `arc.Arc[T]` also requires Sync
for its payload. Use `@[no_send]` or `@[no_sync]` to restrict a struct. The positive overrides
`@[send]` and `@[sync]` are author guarantees. See `ownership_threads_test.v` in `vlib/v/skills/`.

Sending `unsafe { &value }` through a channel still requires Send and Sync for the pointee.
The same checks apply to an immutable local initialized with that expression.
