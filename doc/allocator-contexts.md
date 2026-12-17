# Mandatory allocator contexts

Use `@[allocator]` to declare that a function requires an allocator. The caller chooses an
`arena.Allocator`, and the compiler passes it as an ordinary argument. Calls inside another
allocator function can forward that function's allocator implicitly.

```v
import arena

@[allocator]
fn make_values(n int) []int {
	return []int{len: n, init: index}
}

@[allocator]
fn run() {
	values := make_values(4)
	assert values == [0, 1, 2, 3]
}

fn main() {
	run(arena.heap_allocator())
}
```

Build with `v -explicit-alloc main.v` to require an allocator context for allocating
application functions. The check also runs with `-check`. The flag is opt-in so existing
programs can migrate incrementally. A function marked `@[allocator]` always requires an
allocator at its call sites, including when the flag is absent.

## Choosing and forwarding an allocator

The annotation adds an ordinary first parameter named `allocator` of type `arena.Allocator`.
For a method, this parameter follows the receiver. Import `arena` in each source file that
declares an allocator function. The parameter is visible inside the body, so
`allocator.is_current()` can inspect the selected allocator.

An explicit argument takes precedence over implicit forwarding:

```v
import arena

@[allocator]
fn make_text(value int) string {
	return 'value: ${value}'
}

@[allocator]
fn run() {
	mut storage := arena.new()
	defer { storage.free() }
	text := make_text(storage.allocator(), 42)
	assert storage.owns(text.str)
	assert text == 'value: 42'
	// The caller's allocator is restored when make_text returns.
	assert allocator.is_current()
	other := make_text(43)
	assert !storage.owns(other.str)
}

fn main() {
	run(arena.heap_allocator())
}
```

The available handles are `arena.heap_allocator()`, `storage.allocator()`, and
`arena.current_allocator()`. The heap handle uses the program's configured manual or Boehm
allocator. An arena handle selects a particular arena without requiring the caller to push it.

There is no automatic heap fallback when a call lacks an allocator:

```v failcompile
import arena

@[allocator]
fn make_values() []int {
	return [1, 2, 3]
}

fn main() {
	_ = make_values()
}
```

A normal helper does not acquire a compiler context just because an allocator function calls
it. Add `@[allocator]` to helpers that allocate, or pass an allocator explicitly to an allocator
function. An entry point such as `main` chooses a handle explicitly and calls an annotated
worker; the compiler does not invent an entry-point allocator.

The generated function signature contains the allocator parameter. When calling a function
value, include the allocator explicitly in its function type and arguments. Direct calls,
including methods and specialized generic functions, support implicit forwarding.
Functions with directly `?T`-typed parameters cannot use the annotation because omission
would make allocator argument selection ambiguous. Variadic `...T` parameters are
supported: the allocator is inserted before the variadic tail, so `f()` and `f(1, 2)`
forward the enclosing allocator, `f(...values)` forwards it before the spread, and a first
argument whose type is `arena.Allocator` is kept as an explicit handle. Named fields
of a trailing `@[params]` struct remain supported. Startup and test functions, functions marked
`@[export]`, and implicit `veb` handlers cannot use it; call an annotated worker with an explicit
allocator.
Operator overloads cannot use the annotation. Reflected calls include the allocator in the
ordinary parameter list and must supply it explicitly.
Calls through an unconstrained generic receiver also require an explicit allocator, such as
`item.leaf(allocator)`. Standalone generic functions and concrete method receivers support
implicit forwarding.
Closures can forward a captured allocator with `fn [allocator] (...)`; nesting a closure inside
an allocator function does not capture the context automatically.

`spawn` requires an explicit allocator argument even inside an annotated function. A new thread
must make its own allocation choice. Heap handles can be used across threads; selecting an arena
that is still active on another thread is rejected by the arena runtime. Wait for workers before
resetting or freeing any arena whose memory they use.

## What the strict check covers

`-explicit-alloc` checks application functions without an allocator context using the
same source and lowered-operation analysis as the strict [allocation contract](noalloc.md).
This includes dynamic arrays and maps, string construction, heap objects, boxing, closures,
escaping local storage, and allocation inside called functions. Growing an existing buffer
also requires a context. Recursion, instantiated generic functions, and application constant
and global initializers are checked. Standard-library and runtime startup remain outside the
application contract.

Standard-library declarations do not need to be annotated. Their implicit V allocations use
the context selected by the calling function. A call from application code without a context
must still be provably nonallocating, including its standard-library callees.

Arguments are evaluated before the callee selects its context. Supplying an allocator to a
callee does not authorize allocation while computing that call's other arguments. Move such
construction into an annotated function:

```v
import arena

@[allocator]
fn sum(values []int) int {
	mut result := 0
	for value in values {
		result += value
	}
	return result
}

@[allocator]
fn run() {
	assert sum([1, 2, 3]) == 6
}

fn main() {
	run(arena.heap_allocator())
}
```

The check is conservative. Indirect calls, interface dispatch, and other operations whose
allocation behavior cannot be established require a context. It does not treat an `unsafe`
block as permission to allocate without one. Existing `@[noalloc]` contracts continue to
forbid allocation, including on allocator functions.

The strict check retains the allocation contract's exception for known terminating `panic`,
`exit`, `C.exit`, and `C.abort` calls, including their arguments. Allocations in preceding
statements or branches that return successfully remain checked.

## Runtime behavior and lifetimes

An annotated function selects its supplied allocator for its body and restores the caller's
allocator on exit, including early return and panic unwinding. Strings, arrays, maps, builders,
heap objects, and allocations inside called V library code use that selection. Nested explicit
overrides restore the enclosing selection. The transport uses the existing per-thread arena
runtime; it does not change the process-wide allocator.

An allocator handle does not retain its arena. Keep every arena alive while its handle or
allocated values are used, and synchronize reset/free with other threads. Leaving a function
does not free its arena. `reset()` and `free()` invalidate all values in that arena. Copy a
value into a longer-lived allocator before releasing its storage.

Allocation choice applies to each operation, including growth. Containers do not gain a stored
allocator. Growing an array under a different context can move its backing storage to that
allocator. A map can own several buffers and keys from earlier allocations; growing it does not
necessarily copy all of them. Keep the original arena alive until every value that references
it has been discarded or copied. See the [arena rules](../vlib/arena/README.md#rules).

This feature supplies allocator handles and context propagation. It does not introduce a
custom allocator interface, automatic arena lifetime checking, or recoverable allocation
failure for every container operation. The existing explicit `try_calloc` API remains available
for fallible raw allocation.

## Supported builds

Allocator contexts use the C backend with manual allocation (`-gc none`) or Boehm GC.
Unsupported backends and modes are rejected rather than silently allocating elsewhere.
`-prealloc`, `-gc vgc`, disabled builtin arenas, and instrumentation or ownership modes that
cannot establish the allocation contract are unsupported.

Foreign functions are outside V's allocator hooks. Allocator context annotations belong on
V function definitions; foreign declarations, function aliases, and interface declarations
cannot acquire a context through the annotation. Foreign callbacks must expose an explicit,
compatible function signature and choose a valid allocator when re-entering V.
