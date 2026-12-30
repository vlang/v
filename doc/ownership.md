# Ownership

V has an optional ownership system inspired by Rust that tracks owned values and prevents
use-after-move bugs at compile time. It tracks strings and other owning values, including
aggregates, and is enabled with the `-ownership` flag.

Use [`-autofree`](autofree-semantics.md) for the experimental compatibility policy
of the same checker. It infers cleanup while preserving ordinary V copies where possible.
The default memory manager remains the GC.

## Quick start

```v okfmt
fn main() {
	s1 := 'hello'.to_owned()
	s2 := s1 // s1 is moved to s2
	println(s1) // error: use of moved value: `s1`
}
```

Compile with ownership checking:

```
v -ownership -o out main.v
```

Ownership mode defines the target-visible custom option `ownership`. Code can use
`$if ownership ? {}` to select ownership-specific branches, and files named
`*_d_ownership.v` are included in ownership builds.

Ownership inference follows function calls, including long acyclic call chains. Its convergence
limit grows with the number of functions; if inference still does not converge, the compiler
reports the function being analyzed instead of continuing indefinitely.

Ownership checking uses disposable arenas for function batches and recursive storage-source
queries, so temporary snapshots and query state are released throughout large compilations,
including compiler builds. Query results, inferred metadata, and diagnostics survive arena release.

Recursive storage-source queries share a cache for one outer query. It retains at most 32,768
completed entries and 64 MiB of estimated payload. Existing entries remain usable when a limit is
reached; additional results are computed without adding another cache entry. The cache and
temporary query state are released when the outer query finishes.
Membership conditions are stored as exact lists of present and absent declaration IDs. The
estimate covers cache keys, paths, source indexes, entry and array headers, and eight bytes per
membership condition; it is separate from the compiler's process-memory limit.
Entries for the same declaration and parameter share a retained result when their storage paths
and source-parameter sets match, regardless of traversal order.
Each entry still retains its own membership conditions;
shared paths and source indexes are charged once. Previously retained allocations stay charged
until the query finishes.
If a completed query and a retained entry prove the same result under complementary
conditions for one declaration ID, a certificate can omit it when its other conditions include
the partner's conditions. An existing certificate can be updated even after the cache reaches
its limits, without allocating another buffer or refunding its original charge. Retained results
remain immutable. Parent queries use the current incoming proof, and lookups prefer matching
entries with fewer conditions.
The current incoming proof can repeat this step with other retained forward partners, removing
one condition at a time. These additional steps leave retained certificates unchanged and stop
when no further partner applies. Parent queries receive the final proved conditions.
After that parent copy, one known equal-result entry can use the final proof when every
condition of that proof also occurs in the entry with the same expectation.
Filtering the existing buffers preserves their allocated capacity and cumulative charge;
otherwise the original one-condition update remains available.

Serial ownership checks reuse resolved call information during return analysis, as parallel
checks do. This avoids false moved-value diagnostics from rechecking an earlier chained-call
initializer after its receiver has moved in a return.
Return analysis can first prove a superset of binding sources harmless in an isolated observer.
This optional proof stops after 65,536 observer steps. Its history cache retains at most 4,096
entries, with an estimated 4 MiB allocation charge. Completed proofs retain the incoming ancestor
conditions they used; reference checks preserve their cycle diagnostics.
The observer reads completed call and type information only while its checked context is unchanged,
leaving the original caches intact. Any uncertainty, diagnostic, or request to recheck a node falls
back to the original storage-source analysis.

If the compiler memory limit is exceeded,
it reports the limit and exits with status 1, without running cleanup against active workers.

Local owned values declared after a `match` keep their lexical cleanup scope, including
inside loops with `continue` statements.
In a C-style `for` loop, body defers and owned locals are cleaned before the update clause.
An update that exits through `break`, `return`, or error propagation cleans only values still live.
Map insertion and replacement cleanup preserves the lexical scopes of neighboring locals,
including assignments through map-indexed fields and owned keys.
Assigning `&item` to a `map[string]Item` entry copies the value. If `Item` contains only
plain scalar fields and has no ownership obligations, you can immediately modify `item`.
A `map[string]&Item` stores the pointer and keeps the borrow active.

Map `clear()` and `free()` release owned entries through their stored values, including
when the map is accessed through a pointer or a generic pointer parameter.
String map keys retain their cloned storage until the map releases it. Boxed values use the
selected allocator during ownership cleanup, including VGC.
Map runtime callbacks release string keys, including nested fixed arrays and aliases, exactly once.

## Creating owned values

Call `.to_owned()` on a string to create an owned copy. Copies made with `.clone()` also
participate in ownership tracking. A standalone string literal does not become an owned value
just by binding it to a variable. Primitive scalar types (int, f64, bool, ...) remain copyable.
These value-level rules do not disable ownership inference for aggregate types.
Returning a scalar field or scalar array element copies its value, including when accessed through
a pointer to local storage. Scalar copies do not keep a reference to that storage.
Interpolation with multiple parts copies their storage. A sole string part can pass through
unchanged, and closures retain their captured references.
Capturing an owned aggregate transfers its root and owned descendants together. Earlier moves
and active borrows still prevent capture, and the transferred source cannot be reused afterward.
Lambdas may capture nested arrays and combine their elements in the same expression.
Escaped interpolation text stays literal through compile-time reflection and promoted defaults.
Literal text supplied by reflected attributes or source-location variables follows the same rule.

```v okfmt
s := 'hello'.to_owned() // s is owned
t := 'world' // t is a normal string, no ownership tracking
```

Ordinary string slices allocate independent storage and are owned in ownership mode. Assigning,
passing, or returning a slice transfers its ownership, and its buffer is freed when the owner
leaves scope. The source remains usable. Addressed string ranges such as `&text[start..end]`
borrow the original bytes in ownership mode and retain a stable slice header. The source must
remain alive while the reference is used. A local dereference of a borrowed string or a builtin
`string.substr_unsafe()` result retains a view of its source, including dereferences of
pointer-returning calls; the source cannot be moved or reassigned while that view is live.
Use `.to_owned()` or
`.clone()` to create an owned copy. Borrowed views stored in owned aggregates or returned
by value are copied so they can outlive the source.
Reassigning a borrowed view releases its loan without freeing the source bytes.

Dynamic and fixed array `init:` expressions clone borrowed owning projections for each element,
including projections indexed by `index` and those inside struct or array literals and conditional
branches. Each element gets independent storage and leaves the source usable. Fresh returned values
are evaluated once per element without an additional clone; a zero-length initializer does not
evaluate its expression.

Standard string methods, numeric parsers, UTF-8 validation, path inspection and joining functions,
and string-builder writes borrow string arguments that cannot escape through the return value.
They also borrow when the compiler loads their declarations from the module cache.
Signed numeric parsing preserves the caller's string while removing a leading sign.
The standard MD5, SHA-1, SHA-2, SHA-3, BLAKE2, BLAKE3, Adler-32, CRC-32/64, FNV/FNV-1a and
wyhash sum functions borrow their input bytes. For example, you can pass the same array to
`sha256.sum(data)` and then `crc32.sum(data)` without cloning it.
The read-only `crypto.md5.hexhash()` function borrows its source string as well.
The read-only `crypto.sha256.hexhash()` function borrows its source string as well.
The `encoding.html.escape()` and `encoding.html.unescape()` functions borrow their input strings.
`strconv.atof64()` and `strconv.atof_quick()` borrow their input strings.
The `time.parse()`, `time.parse_duration()` and `time.parse_format()` functions borrow strings.
The `math.decimal.from_string()` parser borrows its input string.
The `math.big.integer_from_string()` parser borrows its input string.
The file path passed to `csv.new_reader_from_file()` is also borrowed; the reader owns
the file contents rather than the path.
Environment variable lookup, setting and removal also borrow their key and value strings.
IPv4 address and CIDR parsers (`net.parse_ip` and `net.parse_cidr`) also borrow their input.
The integer and floating-point endian readers in `encoding.binary` borrow their byte arrays.
Hex encoding and decoding borrow their input byte array or string.
Base64 encoding and decoding borrow their input byte array or string.
CSV writers borrow the record array when serializing its fields.
`os.exec()` borrows its command argument array, allowing callers to reuse it.
The `net.html.parse()` and `net.html.parse_checked()` functions borrow their input markup.
The `x.markdown` conversion and parser APIs borrow their source text, including `to_html`,
`to_plaintext`, `Markdown.convert`, `Markdown.convert_plaintext`, and `Markdown.parse`.
The `json2.decode`, `json2.decode_standard`, and `json2.decode_reuse` functions borrow their
source text while producing independent decoded values.
The standard `json2.encode` function borrows its input, so you can encode the same value twice.
The standard `toml.encode` function borrows its input, so you can encode the same value twice.
The `toml.parse_text()` and `toml.decode()` parsers borrow their source text.
The `yaml.decode()` parser borrows its source text, and `yaml.encode()` borrows the value it
serializes.
The XML parser and entity helpers (`XMLDocument.from_string()`, `xml.escape_text()`,
`xml.unescape_text()`) borrow their source text.
The `regex_opt()` compiler and `RE.matches_string()` matcher borrow their input strings.
`net.urllib.parse()` borrows the URL it parses.
The paths passed to `os.dir()`, `os.write_file()`, `os.rm()`, `os.mv()` and `os.cp()` are borrowed.
`http.get()` borrows its URL.
The `term` styling helpers (`bold`, `format`, colors) borrow the strings they style.
Compression backends borrow the byte array they compress or decompress.
The pure `arrays` helpers (`uniq`, `flatten`, `merge`, `binary_search`) borrow their source
collections and search targets.
The pure `strings` helpers (`repeat_string`, `indent`, similarity and find-between functions)
borrow their input strings; `cut` and the padding functions borrow their separator or padding
argument, while a source string they may return is still transferred.
Arguments that may be returned, such as the fallback of `string.substr_or()`, transfer ownership
instead. Use `.clone()` when the caller also needs to keep an owned fallback. User functions with
by-value string parameters still consume owned strings. When a parameter takes ownership, a regular
string or borrowed view passed to it is copied for the callee, leaving the caller's value available.
Returned copies remain owned; use `.clone()` when retaining another copy.

Passing `array.pop()` or `array.pop_left()` to an owning string parameter removes that element
from the array's tracked storage. An owned element transfers to the callee; a non-owning element,
such as a string literal, is copied for the callee. Remaining elements keep their ownership. For
arrays with known lengths, later appends use the updated length.

Standard library modules other than `builtin` keep V's value semantics in their own function
bodies. Their parameters, locals and loop variables never become owners, so library code does not
move them or drop them at scope exit, and no ownership errors are reported inside it. Assignments
and array or map updates in library code (`delete`, `clear`, overwriting an element or a map entry)
do not destroy the value they replace or remove either. The values library code shares are left to
the garbage collector, so with `-gc none` they are not freed. Call sites in your code are
unchanged: an owned value passed to a library function that does not borrow it is still moved, and
the library does not free it. When library code passes a value to a `builtin` or program function
whose parameter has taken ownership, that function receives an independent copy.

A module outside `vlib` can opt into the same treatment by declaring `value_semantics: true` in
its `v.mod`. Use it for libraries written for V's value semantics, such as UI toolkits, so that
ownership programs can import them unchanged. The field applies to every file under that `v.mod`
when another project imports it. The project being compiled is always checked, even when its own
`v.mod` declares the field.

```
Module {
	name: 'ui2'
	value_semantics: true
}
```

When storing a sum literal, ownership acquisition considers its active payload. Array views in that
payload acquire independent storage; unrelated variants do not need storage checks. Runtime sum
cleanup is shared across storage acquisition sites, keeping generated C compact for sums with many
array variants, such as `orm.Primitive`. Discarded spawn results use separate cleanup helpers
that also destroy the active payload of a sum.
Sum cleanup also supports direct packed fields: it uses aligned temporary storage and copies
cleanup updates back to the original field, evaluating its storage address once.

## Move semantics

Assigning an owned value to another variable **moves** it. The original variable
becomes unusable:

```v okfmt
s1 := 'hello'.to_owned()
s2 := s1 // move
println(s1) // error: use of moved value: `s1`
```

Passing an owned value to a function also moves it:

```v okfmt
fn takes_ownership(s string) {
	println(s)
}

fn main() {
	s := 'hello'.to_owned()
	takes_ownership(s)
	println(s) // error: use of moved value: `s`
}
```

### Preventing moves with `.clone()`

Use `.clone()` to make an independent copy instead of moving:

```v okfmt
s1 := 'hello'.to_owned()
s2 := s1.clone() // s1 is NOT moved
println(s1) // ok
println(s2) // ok
```

```v okfmt
takes_ownership(s.clone()) // s is NOT moved
println(s) // ok
```

## Borrowing

Replacing an owned value evaluates its replacement before destroying the previous value.
This also applies when the local value has been moved to heap storage.

An optional-field guard reached through a pointer or a `mut` parameter copies an owning
payload. The caller keeps its option, so repeated calls can read the same field. The guard's
binding owns the copy and releases it on scope exit, or transfers it when returned.
A payload with custom destruction needs a compatible `clone()` method for this copy;
otherwise the compiler reports the borrowed copy. Guards on directly owned local storage
keep their move semantics.

Pass `&variable` to borrow without moving. The original stays usable:

```v okfmt
fn calculate_length(s &string) int {
	return s.len
}

fn main() {
	s := 'hello'.to_owned()
	len := calculate_length(&s)
	println(s) // ok — s was borrowed, not moved
}
```

In builtin array expressions, `sort(a < b)` and `sorted(a > b)` bind `a` and `b` locally.
Likewise, `filter(it > 1)` binds `it`. A moved outer variable with the same name stays
moved after the call.

Builtin array methods `contains()`, `index()`, and `last_index()` borrow the array and
the search value. The builtin `[]string.join()` borrows the array and the separator.
You can reuse both inputs after each call.

Struct fields can borrow arrays using `&[]T` in ownership mode. Initializing such a
field with `&values` borrows the existing array instead of creating an owned copy.
Array-slice references such as `&values[1..]` keep the original elements and a stable slice
header. The backing value must remain alive while the reference is used. Copy the slice by
value or use `.clone()` when independent storage is needed.

Passing a fixed-array value to an `&[]T` parameter creates a separate dynamic array with
durable element ownership. The original fixed-array storage does not escape. References
inside the copied elements still borrow their original owners and cannot outlive them.

An immutable receiver can return a value from an optional interface field with
`return ctx.signer or { error('missing signer') }`. On success the accessor copies the
concrete value into a new interface box. The original field stays present. The interface
does not need a `clone()` method, but each possible implementation must support an
independent copy. For example, a custom resource with an explicit `drop()` method
needs a compatible clone.

Mutable receiver methods can return a reference to their receiver in ownership mode.
The returned reference borrows the caller's value; the value must remain alive while it is used.

A reference returned through a receiver call or an addressed range remains tied to its source
storage and cannot escape the ownership scope of a local value. Caller-backed mutable parameters
and explicit heap-pointer receivers can return such references. The check follows nested return
aliases to their source regardless of call depth; unresolved alias cycles are rejected.
When a method returns the address of an owned field, the caller's view keeps that field borrowed.
The same rule applies to references returned inside options, results, arrays, struct fields,
interfaces, or sum-type payloads.

A `drop()` method can release storage that its value reaches through pointer fields. When the
receiver's type has a `drop()` method, every reference that a method call returns borrows the
receiver, even when it points to separate heap storage. When only a field or element of it has
one, so does a reference to that value, or to a type that it holds or points to. For a function
call, this applies to its only reference or `mut` parameter. Returning such a reference from the
scope that owns the receiver is rejected:

```v okfmt
@[heap]
struct Inner {
	text string
}

struct Handle implements Drop {
	inner &Inner
}

fn (mut handle Handle) drop() {
	unsafe { free(handle.inner) }
}

fn (handle &Handle) text() &string {
	return &handle.inner.text
}

fn leak() &string {
	handle := Handle{
		inner: &Inner{'text'.to_owned()}
	}
	return handle.text() // error: cannot return a reference to local storage `handle`
}
```

Addressed string ranges such as `&text[1..]` borrow their source's bytes. String literals
and existing storage can supply those bytes, but a temporary string such as
`&'abc'.repeat(n)[1..]` has no retained owner and is rejected. Assign the string to a variable
before taking the range's address, and keep that variable alive while the reference is used.

### Inferred ownership of aggregates

`.to_owned()` explicitly creates an owned string value; it is not a prerequisite for an
aggregate to be owning. Ownership mode also infers ownership recursively from a type's fields.
Strings, dynamic arrays, maps, interfaces, results (`!T`), and sum types require destruction.
An option (`?T`) or fixed array requires destruction when its payload or element does.
A struct containing one of these types, directly or through another struct, is therefore
inferred as owning even without `.to_owned()` or `implements Owned`.

In particular, a string field makes its containing struct owning even if initialized with a
string literal. The literal's static storage and the aggregate's move tracking are separate
properties. An integer-only struct remains copyable unless explicitly marked owning:

```v okfmt
struct Plain {
	value int
}

struct Request {
	name string
}

struct Resource implements Owned {
	id int
}

fn read_plain(value Plain) {}

fn read_request(request Request) {}

fn read_resource(resource Resource) {}

fn main() {
	plain := Plain{ value: 1 }
	read_plain(plain)
	read_plain(plain) // ok: copyable scalar fields

	request := Request{ name: 'example' }
	read_request(request)
	// read_request(request) // error: request was moved; ownership is inferred

	resource := Resource{ id: 1 }
	read_resource(resource)
	// read_resource(resource) // error: resource was moved; explicitly Owned
}
```

Passing an owning struct by value consumes it. A by-value method receiver follows the same
rule unless the method borrows it. Use an `&Request` parameter or an `&Request` receiver to
borrow a request when it must remain available for another call. An independent owned copy
requires clone support: declare `Request implements IClone` for compiler-default cloning, or
define a custom `clone()` method. The plain `Request` above has no `.clone()` method.

An owning struct or array local is destroyed when it leaves scope, like an owned string,
including on early returns, `break`, and `continue`. Scope cleanup skips every field that the
function uses as a value anywhere in its body: a field passed to a function, returned,
assigned, stored in a struct or array, pushed, or whose address is stored, belongs to its new
owner, for example `read_name(request.name)` or `name := request.name`. The other fields are
still released. Fields read in place, such as `request.name.len`, comparisons, interpolations
with literal text or several parts, and `string` method calls, do not prevent their release.
An interpolation of a single field, such as `'${request.name}'`, is that field itself. An
array local whose element is used as a value is not released at scope exit. Parameters keep
their previous cleanup.

### Struct ownership markers

The `Owned`, `Copy`, and `Drop` markers can appear in a struct's `implements` list in
ownership mode without declaring interfaces for them. These markers supplement field-based
inference: `Owned` forces move tracking even for an otherwise copyable struct. `Copy` permits
copying structs whose fields are otherwise copyable; it does not remove destruction requirements
from owning fields. For example, `struct Message implements Copy { text string }` initialized
from a struct literal is still tracked as an owner and moves when passed by value.
`Drop` enables destruction with a custom `drop()` method.
Declared types with these names still follow the usual interface checks.

### MustConsume

`MustConsume` is another marker for a struct's `implements` list in ownership mode, like
`Owned`: it makes the type owning even when its fields are copyable. A still-owned value of
such a type must not be dropped implicitly when it leaves scope or is overwritten. Consume it
first by moving it into another owner, returning it, or passing it to a function or by-value
method, such as its `drop()` method. A struct cannot use both `Copy` and `MustConsume`.

```v okfmt
struct Handle implements MustConsume {
	value string
}

fn (handle Handle) consume() {
	println(handle.value)
}

fn main() {
	handle := Handle{ value: 'example' }
	handle.consume()
}
```

A value that is only conditionally consumed is still owned on the path where it was not,
so it is reported as well. The check applies to declared locals and to by-value
parameters, including value receivers, that the callee owns: a parameter whose type has
destructor work at function exit, such as an explicit `drop()` method or a field that
requires one. `mut`, `&` and `shared` parameters alias storage that belongs to the caller
or to the enclosing function, so they are not checked, and neither is a parameter of a
type that the callee would not destroy. A `drop()` method's own receiver is not checked
either, since that method consumes the value by destroying it.

### Explicit lifetimes

Ownership mode also supports explicit named lifetimes with `'name`. The compiler recognizes
these annotations only when ownership mode is enabled. `v fmt` also recognizes them so it can
preserve annotations when formatting ownership source files.

Use `&'a T` for a borrowed reference with an explicit lifetime and `['a]`
in generic parameter and argument lists:

```v ignore
struct Ignore {}

struct IgnoreMatch['a] {}

fn matched_dir_entry['a](self &'a Ignore) IgnoreMatch['a] {
	return IgnoreMatch['a]{}
}
```

Methods list their lifetime parameters after the method name. The receiver and return types can
use them, so a reference returned by a method borrows the receiver's storage:

```v okfmt
struct Buffer {
	data []u8
}

struct Slot['a] {
	data &'a []u8
}

fn (buffer &'a Buffer) slot['a]() Slot['a] {
	return Slot['a]{
		data: &buffer.data
	}
}

fn (slot &Slot['a]) bytes['a]() &'a []u8 {
	return slot.data
}

fn main() {
	buffer := Buffer{
		data: [u8(1), 2, 3]
	}
	slot := buffer.slot()
	println(slot.bytes().len) // 3
}
```

A lifetime is an apostrophe followed by a name, with no closing apostrophe.
In a parameter or field declaration, `p &&'a int` gives a double reference a lifetime.
In an expression such as `enabled && 'a b' in names`, the quoted text is a string.

Single-quoted string literals (such as `'a'` and `'hello'`) and bitwise XOR (`^`)
keep their existing spelling. The previous `^name` lifetime spelling is replaced.

When an abstract interface method returns an interface or struct that names a lifetime declared
by the interface, its result keeps the loans carried by the receiver. For example, a
`Factory['a]` with a `create() Visitor['a]` method can return a visitor that borrows caller
data carried by the factory. A forwarding function carries the same loans to its caller.
A method result can also carry a loan from an argument that names the same lifetime.

An interface box retains references held by its concrete value. Those loans follow the
box through local bindings, field assignments, and forwarding calls, whether it was
created by an explicit cast or an implicit interface conversion. The referenced storage
must outlive the box, and its owner cannot replace the storage while the box uses it.

Multiple immutable borrows are allowed:

```v okfmt
s := 'hello'.to_owned()
r1 := &s
r2 := &s // ok
```

Mutable borrows via `mut` parameters work too — the variable is usable after the
call returns:

```v ignore
fn append_world(mut s string) {
	s = s + ' world'
}

fn main() {
	mut s := 'hello'.to_owned()
	append_world(mut s)
	println(s) // ok — prints "hello world"
}
```

### Borrow restrictions

A scalar field read through a borrow copies the scalar. A local pointer
read through a borrow retains a loan on the backing storage.

A borrowed variable cannot be moved or reassigned while the borrow is active:

```v okfmt
s := 'hello'.to_owned()
r := &s
s2 := s // error: cannot move `s` because it is borrowed
println(*r)
```

```v okfmt
mut s := 'hello'.to_owned()
r := &s
s = 'world'.to_owned() // error: cannot assign to `s` because it is borrowed
println(*r)
```

A local reference can stop borrowing after its last read. This also applies to a reference
stored in a local struct with no cleanup. When a local pointer is copied directly with
`t := s`, the owner can move or be reassigned after the last read of both references.
The checker considers the current branch and the code after the branches join. It keeps
the borrow active when it cannot rule out a later read, for example through an alias,
a deferred statement or a loop back edge.

```v
fn main() {
	text := 'hello'.clone()
	r := &text
	println(*r)
	moved := text
	println(moved)
}
```

## Return value ownership

Functions that create and return owned values transfer ownership to the caller:

```v okfmt
fn gives_ownership() string {
	return 'hello'.to_owned()
}

fn main() {
	s1 := gives_ownership() // s1 is owned
	s2 := s1 // move
	println(s1) // error: use of moved value
}
```

Functions that return a parameter pass ownership through:

```v okfmt
fn takes_and_gives_back(s string) string {
	return s
}

fn main() {
	s1 := 'hello'.to_owned()
	s2 := takes_and_gives_back(s1) // s1 moved in, ownership comes back as s2
	println(s1) // error: s1 was moved
	println(s2) // ok
}
```

## Full example

From the Rust book, translated to V:

```v okfmt
fn gives_ownership() string {
	s := 'hello'.to_owned()
	return s
}

fn takes_and_gives_back(a_string string) string {
	return a_string
}

fn main() {
	s1 := gives_ownership()
	s2 := 'hello'.to_owned()
	s3 := takes_and_gives_back(s2)
	println(s1) // ok
	println(s3) // ok
}
```

## Ownership-mode library types

Some standard library types exist only in ownership mode, because they rely on owners being
dropped at scope exit. Without `-ownership`, `import sync.arc` fails to compile, and
`encoding.utf8` has no `View`.

### Sending and sharing values across threads

With `-ownership`, `Send` means that a value may cross a thread boundary. `Sync` means that
multiple threads may access the same value through shared references. These are compiler checks.
They do not create locks or extend the lifetime of a borrow.

The compiler checks the arguments, method receiver, closure captures and return value of a
`spawn` call. It also checks channel sends, including `try_push`. These checks apply to concrete
types even when one generic function forwards an argument to another. A channel requires Send
for its element type and for any error passed to `close`. A result `!T` can carry an
arbitrary implementation of `IError`, so the checker rejects its transfer even when `T`
is Send. A worker can return `?T` when its payload is Send. For detailed errors, return
a concrete value whose fields are all Send.

A plain mutable argument cannot be shared with a worker. Passing `shared` storage to a worker
requires Send for its contents. An exclusive `lock` permits a single thread to access them.
An `rlock` allows concurrent readers, so its contents must also be Sync. This includes automatic
read locks on shared maps. Use an explicit `lock` to read a Send-only value.

The shared payload of `sync.arc.Arc[T]` and `sync.arc.Weak[T]` must be both Send and Sync.
Atomic reference counting alone cannot protect the contents.

V checks struct fields, sum variants, aliases, arrays, map keys and values, options
and multiple return values recursively. Ordinary pointers, including those inside a struct,
cannot establish safe cross-thread access. When sending an explicit `unsafe { &value }` or
passing it to a worker, the author must ensure its lifetime and prevent conflicting accesses.
This also applies through an immutable local bound to that expression. The pointed-to value
must still be Send and Sync. A closure literal is checked through its captures.
Opaque function values and interfaces lack enough information to verify their contents.

A spawned thread handle that received a borrowed local must be joined before that local
leaves scope. For `t := spawn work(unsafe { &value })`, calling `t.wait()` releases the
requirement; a scope exit that drops `value`, or the function that declares it, while `t`
has not been waited is rejected. This is tracked for handles bound to a local by
declaration. Passing the handle on, as a call argument, by assigning it to another name,
by appending it to an array, by storing it in a field, or by capturing it in a closure,
ends the requirement: the receiver is then responsible for joining it, and is not checked.

A handle bound to a local must also be joined, or passed on, before the local leaves
scope. Dropping it without `wait()` would leak the thread and the heap storage of its
result, including any owned values in that result. `_ = t` does not join the thread, so it
does not release the requirement either; use a discarded spawn expression
(`spawn work()`) for a thread whose result is not needed.

Struct authors can override inference independently for each property.

| Attribute | Effect |
| --- | --- |
| `@[no_send]` | Keep instances on their originating thread. |
| `@[no_sync]` | Prevent concurrent shared access, even if moving the value is safe. |
| `@[send]` | Guarantee that moving the value to another thread is safe. |
| `@[sync]` | Guarantee that sharing the value across threads is safe. |

Positive annotations are trusted promises for every instance, including every generic
specialization. Use them only after checking the lifetime, synchronization and destruction
rules of all fields. They can hide data races when used incorrectly.

```v
@[no_sync]
struct WorkItem {
	id int
}

fn process(item WorkItem) int {
	return item.id
}

fn main() {
	worker := spawn process(WorkItem{ id: 42 })
	assert worker.wait() == 42
}
```

### Scoped workers

A `sync.arc.Mutex[T]` grants exclusive ownership of the value during an update.
Its clones can cross a thread boundary when `T` is Send. Pass an
update function that receives `T` and returns a `MutexUpdate[T, R]` with the
replacement value and result.
`update_with` also moves a caller-provided value into the callback. Use
`update_pair` to update two distinct mutexes while holding both locks.

A worker can borrow a local immutable scalar when its handle is bound directly
and the following statement is a lexical `defer` containing only that
handle's `.wait()`. The defer joins on normal exit and on early return. Use
the handle only in the defer. Access the borrowed scalar again after the scope
has ended. The worker must read the scalar as a value. To pass it to a helper,
bind the dereferenced scalar to a local variable and pass that copy.

```v okfmt
fn read_number(number &int) {
	assert *number == 42
}

fn main() {
	number := 42
	{
		worker := spawn read_number(&number)
		defer { worker.wait() }
	}
	assert number == 42
}
```

A worker can also take a struct literal by value with scalar references in named
fields. Use a struct with default field destruction and initialize each
reference with the address of a local immutable scalar. The worker can use
its other transferable fields and read the borrowed fields as scalar values.
Keep the literal at the spawn site so the checker can find each borrow's source.

```v okfmt
struct Job {
	weight &int
	count  int
}

fn run_job(job Job) int {
	return *job.weight * job.count
}

fn main() {
	weight := 3
	worker := spawn run_job(Job{ weight: &weight, count: 7 })
	defer { worker.wait() }
}
```

Several scoped workers can borrow the same immutable scalar. Each worker has
its own deferred wait. The caller regains access when all of those scopes end.

For a dynamic number of scoped workers, bind an empty local thread array and
immediately defer its `.wait()`. Append each `spawn` directly to that array.
The workers can return void or a scalar. Declare borrowed scalars in the
array's scope or an enclosing scope so the deferred join can still reach them.
The array stays local to the scope, with appends and the deferred wait as its
only uses. Ownership cleanup releases the handle array and any discarded
results after the join.

A scoped worker can also borrow a local `sync.arc.Atomic[T]` handle whose payload
is scalar. It can call the atomic operations directly on that reference, including
through a field of the inline worker struct. The handle's binding must outlive the
join, and the worker cannot pass the reference to another function or store it.

Scoped workers can borrow `sync.arc.Mutex[T]` when `T` is Send. Use `update` or `update_with`
directly on the reference. For example, several workers can update a mutex protecting a
statistics record, and the caller can read the record after the deferred join.

Several scoped workers can also take `&state` when `state` is an immutable local
struct containing scalar values and supported atomic or mutex handles. In the
worker, copy scalar fields into locals and call the supported operations directly
on the handle fields. The worker's join must run before the record goes out of
scope. The checker keeps the record borrowed until the join.

### Generic thread bounds and callbacks

Import `sync.thread` to constrain generic parameters. A `thread.Transferable` value
must be Send. A `thread.Shareable` value must also be Sync. The checker verifies each
concrete type at the call site.

Use `thread.new_mut_callback` to move state into a callback with a mutable `call`
method. Use `thread.new_shared_callback` when the method takes a read-only
borrow of the state. The shared callback can be cloned for multiple workers.

Use `thread.new_scoped_mut_callback` to box a callback whose state contains those scoped borrows.
Spawn `thread.invoke_scoped_mut_callback` to call and release the box in one operation.
A custom worker can take the box by value, move it to a mutable local, and use
`callback.call(arg)` repeatedly. It can also pass a mutable borrow to a checked helper.
The checker follows source functions and methods on concrete parameters to verify these
uses. The deferred wait keeps the borrowed data alive through the calls and cleanup.

Pass the constructor inline or bind its result in the same block as the spawn. The caller
can invoke or lend the callback to a checked helper before moving it into the worker.

An immutable callback declaration immediately before a checked spawn lets multiple
joined workers borrow the same atomic through named callbacks.
The checker verifies every use of a borrowed field in the callback's `call` method and destructor.
The constructor rejects `-autofree` because that mode preserves caller aliases when values move.

Callback state may borrow a synchronized record through a reference field. In `call` and
the destructor, copy scalar fields into locals and use the supported atomic and mutex
operations directly on the record's handle fields. The record stays borrowed until the join.

A concrete factory method may also return the callback. The method must directly return a
fresh box built from an inline state initializer. Borrowed fields must come from reference
fields of its receiver. The worker's join keeps that receiver alive and prevents its use
while the callback runs.

An interface method can promise this factory behavior by
returning a `ScopedMutCallback` for a named lifetime of its receiver. The compiler checks
every concrete implementation when it is used as that interface. Within a checked
thread group, the method can create fresh callbacks from the same factory while
earlier callbacks are still running. Other access to the factory waits for the join.

Storing a factory as an interface field retains its borrows. The borrowed state
must outlive the struct that holds the field, including when the field is reassigned.

The method may take one transferable value by value and move it directly into one
field of the callback. This lets the caller take a job from a separate pool before
creating the visitor. The job moves with the callback and the borrow stays tied to
the factory receiver.

A factory interface may name a type parameter for that value. A generic walker can
declare the parameter as `thread.Transferable` and use the same factory interface for
different job types. Each concrete implementation still has to satisfy the factory contract.

A mutable factory method can initialize owned visitor state with the builtin `pop()` on
a mutable array field. The callback may borrow atomics, mutexes, or records containing
those handles. The checker examines nested pool storage and rejects opaque fields and
reachable atomics. For a callback that can access a borrowed mutex, the pool must
also exclude reachable mutexes. Each call moves the popped element into the visitor.

### Once cells

`arc.new_once[T]()` creates an empty cell. `arc.new_once_with(value)` creates one that
already owns a value. Clones share the same cell. `get()` returns `none` until initialization.
`get_or_init(initialize)` runs the initializer once while holding the cell's mutex. Avoid
calling the same cell from the initializer. A reference to the stored value borrows its owner.

### Shared ownership with `sync.arc`

`arc.new(value)` moves a value into an atomically reference-counted `arc.Arc[T]`. Cloning an
`Arc` adds another owner of the same allocation instead of cloning the value. `get()` returns
a shared borrow of the value that cannot outlive that `Arc`: returning it from the scope that owns
the `Arc` is rejected, as for other types with a `drop()` method. When the last owner is dropped,
the value is destroyed, including through its `drop()` method. `strong_count()`
reports the current number of owners, and `arc.ptr_eq(&a, &b)` reports whether two `Arc` values
share an allocation.

`downgrade()` creates an `arc.Weak[T]`, which refers to the allocation without keeping the value
alive. `upgrade()` returns a new `Arc` while some strong owner remains, and `none` afterwards;
it never revives a value whose last strong owner is dropping it on another thread. The allocation
is freed after the value has been destroyed and the last `Weak` is dropped.

```v okfmt
import sync.arc

struct Config {
	name string
}

fn main() {
	config := arc.new[Config](name: 'prod')
	other := config.clone() // another owner, Config is not cloned
	println(config.strong_count()) // 2
	println(arc.ptr_eq(&config, &other)) // true
	weak := config.downgrade()
	if strong := weak.upgrade() {
		println(strong.get().name) // prod
	}
}
```

```v okfmt
import sync.arc

struct Config {
	name string
}

fn make_weak() arc.Weak[Config] {
	config := arc.new[Config](name: 'prod')
	// `config`, the last strong owner, drops the value when it leaves scope.
	return config.downgrade()
}

fn main() {
	weak := make_weak()
	println(weak.upgrade() == none) // true
}
```

`arc.new_atomic(value)` creates an `arc.Atomic[T]`, whose clones share one atomic value. Move a
clone to each thread; the storage is released when the last clone is dropped. It supports the
operations of `stdatomic.AtomicVal[T]`: `load`, `store`, `add`, `sub`, `swap`, and
`compare_and_swap`, for integer, `bool`, and `voidptr` values.

```v okfmt
import sync.arc

fn increment(counter arc.Atomic[int]) {
	for _ in 0 .. 100 {
		counter.add(1)
	}
}

fn main() {
	counter := arc.new_atomic(0)
	first := spawn increment(counter.clone())
	second := spawn increment(counter.clone())
	first.wait()
	second.wait()
	println(counter.load()) // 200
}
```

### Borrowed UTF-8 views

`utf8.view(&bytes)` validates a byte array and returns an `utf8.View['a]` that borrows it, or
`none` for malformed UTF-8. The bytes are not copied; they may contain zero bytes and need no
trailing zero. `as_bytes()` returns the borrowed bytes, and `str()` copies them into an owned
string. Keep the source bytes alive and unchanged while the view is in use.

```v okfmt
import encoding.utf8

fn main() {
	bytes := 'café'.bytes()
	text := utf8.view(&bytes) or { panic('invalid UTF-8') }
	println(text.as_bytes().len) // 5
	println(text.str()) // café
	invalid := [u8(0xff)]
	println(utf8.view(&invalid) == none) // true
}
```

## Enabling ownership checking

Ownership checking is compiled into a separate `v_ownership` binary using V's
compile-time defines so there is no ownership-checking overhead in the normal compiler.

```
v -ownership file.v        # check and compile
```

The main V driver forwards `-d ownership` to the ownership-enabled compiler. This both
enables the target compile-time checks described above and selects ownership-specific files.

To build the ownership-enabled compiler manually:

```
v -d ownership -o v_ownership vlib/v/v.v
```

A `_test.v` file runs in ownership mode with a `// vtest vflags: -ownership` line. When several
selected tests build the `-d ownership` compiler themselves, `v test` builds it once and shares
it between them. Set `VTEST_SKIP_OWNERSHIP=1` to leave ownership tests out. See
[TESTS.md](../TESTS.md) for the `// vtest ownership` marker and the other test options.

When compiling `cmd/v` with `-autofree`, the launcher first selects the ownership-enabled compiler.
The regular compiler handles the initial `-d ownership cmd/v` support build directly.
With `-prealloc`, automatic cleanup runs destructors and leaves boxed storage to its arena.
Under `-autofree`, an owned array or aggregate also releases its builtin storage and nested
fields at scope exit, even when its type has no explicit `free()` method. Borrowed aliases
leave cleanup with the binding that owns the storage.
For an owned `shared` local, cleanup releases the wrapped value before freeing the lock wrapper.
This includes array elements and embedded struct fields that need destruction.
A string local that is copied into a local declared in a nested scope, including that local's
array elements and struct fields, is cloned. The nested copy is released with its scope, and the
source stays valid after the scope ends.
Multi-value declarations retain cleanup for each returned slot, including successful
option/result payloads. Discarded owned slots (`_`) are released after the call; borrowed
slots are copied before becoming independent owners.
If return analysis cannot distinguish the ownership sources of temporary aliases, bind those
arguments to named locals first. Their retained owners then make independent output copies safe.
Parameter aliases require a proof that every successful path forwards a whole, unchanged
parameter. When that proof is unavailable, including mixed fresh and borrowed returns, the
multi-value declaration is rejected under `-autofree`. Return independent copies on every path.
Function-valued calls without a resolved ownership contract are rejected for outputs that need
destruction; use a resolved function for those declarations.
Under `-autofree`, the builtin array `.filter()` creates an owned result, including copies of
selected elements that need cleanup. A local filter result is released at scope exit; returning
it transfers its cleanup to the caller. Filtering keeps the source array alive.
The builtin array `.map()` result is owned the same way. A fresh mapped value, such as
`it.str()` for an integer, goes directly into the result. A borrowed string, including a
single string interpolation such as `'${word}'`, needs a separate copy for each element.
Because an owned local array releases all of its elements, an element read from it that is
returned or stored in another variable is copied, and `dst << src` with such a local appends
copies of its elements.
A `break` or `continue` at the end of an `or`, `if`, or `match` value branch runs cleanup
before the jump. Only locals whose declarations have been reached are cleaned up.

A statement `if` branch that ends in `return`, `break`, or `continue` emits its deferred
actions and ownership cleanup before the transfer, without an unreachable cleanup epilogue.
