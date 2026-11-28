# Ownership

V has an optional ownership system inspired by Rust that tracks owned values and prevents
use-after-move bugs at compile time. It tracks strings and other owning values, including
aggregates, and is enabled with the `-ownership` flag.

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

Struct fields can borrow arrays using `&[]T` in ownership mode. Initializing such a
field with `&values` borrows the existing array instead of creating an owned copy.
Array-slice references such as `&values[1..]` keep the original elements and a stable slice
header. The backing value must remain alive while the reference is used. Copy the slice by
value or use `.clone()` when independent storage is needed.

Passing a fixed-array value to an `&[]T` parameter creates a separate dynamic array with
durable element ownership. The original fixed-array storage does not escape. References
inside the copied elements still borrow their original owners and cannot outlive them.

Mutable receiver methods can return a reference to their receiver in ownership mode.
The returned reference borrows the caller's value; the value must remain alive while it is used.
A method that returns the reference stored in a pointer field, such as `return p.root`, does
not borrow the receiver itself. The result keeps the loans of that field, so it can outlive
the receiver when the field points to heap data, but not when it points to a local value.

A reference returned through a receiver call or an addressed range remains tied to its source
storage and cannot escape the ownership scope of a local value. Caller-backed mutable parameters
and explicit heap-pointer receivers can return such references. The check follows nested return
aliases to their source regardless of call depth; unresolved alias cycles are rejected.
The same rule applies to references returned inside options, results, arrays, struct fields,
interfaces, or sum-type payloads.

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

### Struct ownership markers

The `Owned`, `Copy`, and `Drop` markers can appear in a struct's `implements` list in
ownership mode without declaring interfaces for them. These markers supplement field-based
inference: `Owned` forces move tracking even for an otherwise copyable struct. `Copy` permits
copying structs whose fields are otherwise copyable; it does not remove destruction requirements
from owning fields. For example, `struct Message implements Copy { text string }` initialized
from a struct literal is still tracked as an owner and moves when passed by value.
`Drop` enables destruction with a custom `drop()` method.
Declared types with these names still follow the usual interface checks.

### Explicit lifetimes

Ownership mode uses `^name` for named lifetime annotations.

Use `&^a T` for a borrowed reference with an explicit lifetime and `[^a]`
in generic parameter and argument lists:

```v ignore
struct Ignore {}

struct IgnoreMatch[^a] {}

fn matched_dir_entry[^a](self &^a Ignore) IgnoreMatch[^a] {
	return IgnoreMatch[^a]{}
}
```

`^` is used instead of Rust's `'` because `'` is already used for string and
character literals in V.

When an abstract interface method returns an interface or struct that names a lifetime declared
by the interface, its result keeps the loans carried by the receiver. For example, a
`Factory[^a]` with a `create() Visitor[^a]` method can return a visitor that borrows caller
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
```

```v okfmt
mut s := 'hello'.to_owned()
r := &s
s = 'world'.to_owned() // error: cannot assign to `s` because it is borrowed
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

References returned by a method can keep a field of the receiver borrowed.

An abstract interface method can return a reference borrowed from any of its
reference arguments. The same rule covers references inside a returned
interface box and through functions that directly forward either result.
Keep the arguments alive and unchanged while the result is live.
A move of the returned box to a local binding carries its payload loans with it.
The borrowed storage must outlive the destination binding.
A generic constructor that boxes its value argument carries that argument's
payload loans into its result, including when the interface is a struct field.
An outstanding field reference prevents moving the receiver. Disjoint fields
remain available for mutation.

## Thread transfers

An ownership build checks the arguments and result of a `spawn` or `go` call,
including with `-autofree`. The check follows fields, sum variants and container
elements. A value containing a raw reference needs a scoped join. Values sent
through channels with `<-` or `.try_push()` and errors passed to `.close()` must be
transferable. A channel can carry a concrete error with transferable fields or
a message error from builtin `error()` or `error_with_code()`.

Pass independent owned values to a worker, or use a typed channel or a `shared`
binding for synchronized access. The standard library's `arc.Arc[T]` can cross
a thread boundary when its payload can be transferred and shared safely.
An `arc.Mutex[T]` instead grants exclusive ownership of the value during an update.
Its clones can cross a thread boundary when `T` can be transferred. Pass an
update function that receives `T` and returns a `MutexUpdate[T, R]` with the
replacement value and result.
`update_with` also moves a caller-provided value into the callback. Use
`update_pair` to update two distinct mutexes while holding both locks.
For example, a worker can take ownership of a `cell.RefCell[int]`. Its
unsynchronized borrow state prevents sharing it through an `Arc`.

Import `sync.thread` to use these checks as generic bounds. `thread.Transferable`
requires that a value can move to another thread. `thread.Shareable` also requires
that the value can be shared safely. A shareable parameter satisfies a transferable
bound. These bounds check the concrete type before a generic function runs.

```v okfmt
import sync.thread

fn receive_owned[T thread.Transferable](value T) T {
	return value
}
```

An interface value or function value with an unknown implementation or capture
list needs an explicit
`unsafe` boundary. Use `unsafe` only when you can guarantee the lifetime and
synchronization of the data passed across the boundary. A result type
also needs this boundary because its error payload can hold an arbitrary
`IError` implementation.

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

Scoped workers can borrow `sync.arc.Mutex[T]` when `T` satisfies
`sync.thread.Transferable`. Use `update` or `update_with` directly on the
reference. For example, several workers can update a mutex protecting a
statistics record, and the caller can read the record after the deferred join.

Several scoped workers can also take `&state` when `state` is an immutable local
struct containing scalar values and supported atomic or mutex handles. In the
worker, copy scalar fields into locals and call the supported operations directly
on the handle fields. The worker's join must run before the record goes out of
scope. The checker keeps the record borrowed until the join.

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

When compiling `cmd/v` with `-autofree`, the launcher first selects the ownership-enabled compiler.
The regular compiler handles the initial `-d ownership cmd/v` support build directly.
With `-prealloc`, automatic cleanup runs destructors and leaves boxed storage to its arena.
A `break` or `continue` at the end of an `or`, `if`, or `match` value branch runs cleanup
before the jump. Only locals whose declarations have been reached are cleaned up.

A statement `if` branch that ends in `return`, `break`, or `continue` emits its deferred
actions and ownership cleanup before the transfer, without an unreachable cleanup epilogue.
