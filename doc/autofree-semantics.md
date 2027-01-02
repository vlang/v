# Autofree semantics (working specification)

This document records the intended semantics of V's `-autofree` mode. It is a
specification for compiler work, not a promise that every rule is enforced yet.
`-autofree` is still WIP; the default memory manager remains the tracing GC.

## Model

`-autofree` is a compatibility lowering built on the ownership checker. It keeps
V's value-copy aliasing: copying a struct copies its pointer/length fields but
shares the underlying string, array or map buffers. Therefore a copy that shares
buffers with retained storage is a **borrow**, not a second owner. Exactly one
value is responsible for freeing a given allocation.

Both `-ownership` and `-autofree` use the ownership checker. The strict policy rejects
a read after a move. The compatibility policy infers when a copy may borrow storage
or needs its own copy. For example, after `a := 'hello'.to_owned()` and `b := a`,
`-autofree` permits reading both strings. With both flags, the compatibility policy applies.
A raw `-d autofree` alone selects conditional code without enabling reclamation.

The ownership checker tracks three states per storage key:

* owned -- this value frees its storage at scope exit.
* moved -- ownership was transferred to another value.
* borrowed -- this value is a view; its root owner frees the storage.

`free()` (or `Drop` for custom types) is the destructor. The compiler inserts it
at the end of the owning value's lexical scope, on every exit path.

## Ownership and moves

* A fresh owning expression (literal, aggregate, call producing an owned value,
  explicit `.clone()`) creates a new owner.
* Passing or returning an owned value to a consumer transfers ownership. The
  source becomes moved and is no longer destroyed.
* When a struct update consumes its base, the result owns the inherited fields.
  The update releases replaced fields after evaluating all replacements. If a
  later read needs a replaced field, cleanup waits until the last use is over.
  A field returned to the caller stays alive for the caller.
* A field or index read from storage that remains live borrows its source.
  A local that copies a cloneable struct field from a by-value parameter owns
  an independent copy. Destroying the local leaves the caller's value intact.
* A cloneable local that is owned before a branch or loop and consumed inside it would be moved
  on only some paths, or more than once. Its consumer receives an independent clone
  instead, and the local is still destroyed at the end of its own scope on every path.
  In an `@[manualfree]` function, the transfer stays a move because the function
  handles cleanup explicitly.
* A copy through a pointer, such as `c := unsafe { *p }` for a `&map`, shares
  the pointee's buffers, so it is a borrow too. To release a map handed over by
  pointer, call `unsafe { p.free() }`; it leaves an empty map for the owner.
* A local initialized by an unsafe lookup through a map pointer borrows an existing
  entry. On a miss, the local owns the default value created for that lookup.
  Reassigning an existing local copies a hit into independent storage.
* Scalars (`Copy` types) are trivially copied and never destroyed.

When an array or map read would move a value out and clear its slot, `-autofree`
can reject the read if the element or a nested struct defines `free()` without
`clone()`. Implement `clone()` on the named type to allow independent copies.
Structs with an integer, pointer or function field may hold a resource handle
and retain their move semantics. A borrowed read leaves the slot intact.

A closure that captures a cloneable owning value by value receives its own copy.
Reclaiming the closure leaves the original value usable. A capture from a
`@[manualfree]` function keeps its explicit transfer, as does a resource with a
custom destructor and no compatible `clone()` method.

## Borrows and last use

A borrow ends at its **last use**, not necessarily at scope end. When a borrower
is no longer read before a conflicting write or move, its loan is dead and the
write/move is accepted. Ambiguous control flow (branches, loops, escaping
closures, deferred or spawned code, raw pointer aliases) keeps the loan alive
and the conservative diagnostic.

Borrows to array elements, map values and string slices keep their root owner.
`lent`-style accessors do not create owners. A `cursor` mark makes an edge
non-owning for graph structures.

When a local struct is destroyed as a whole, storing one of its cloneable
fields gives the destination its own copy. This also applies to a loop variable
destroyed at the end of each iteration. A field that owns a custom resource
needs a compatible `clone()` method to be copied this way.

A string local or parameter that a call stores is copied, so its owner can still free it. This
applies to the value of `insert`, `prepend`, `try_insert`, `try_push` and `push_many`, to a
parameter sent to a channel, to the arguments of a spawned call, and to an argument of a generic
or variadic parameter or a named argument (`f(name: s)`), unless the callee is proven to only
read it. These copies share string literals, which are never freed.

## Temporary call results

Before lowering, the ownership checker records which parameters only borrow their
arguments and which functions return independent storage. It distinguishes a fresh
array buffer from independent elements. Lowering uses these facts for temporary
arguments, projections, and bulk appends. A discarded call that returns a borrowed
argument leaves cleanup with its owner. A comparison with `none` uses the same
rule for the option payload. It releases a fresh payload after testing the flag
and leaves a borrowed payload alive.

A call result that is proven to own independent storage is materialized before
a field read or a method call that only borrows its receiver. The temporary is
destroyed after the read or call. For a generic factory, the checker evaluates
the fields of each concrete result type separately. A chain such as
`make_row().name.len` reads the final scalar before destroying the row, without
copying the intermediate string. Builtin string and scalar comparisons can borrow
a selected field until the comparison finishes. Overloaded and aggregate
comparisons keep their existing lifetimes unless their operands acquire
independent storage.

A retained field, such as `name := make_row().name`, receives an independent
clone before the temporary row is destroyed. The retained value then follows
the ordinary cleanup rules for its destination. Successful `!` and `?` payloads
follow the same rules. A receiver already evaluated before a later argument
propagates an error or `none` is destroyed on that exit too.

These temporary cleanups are conservative. They require proof that the result
does not share owned storage with a parameter or global, and that a method
does not retain or return its receiver's storage. Pointer results, potentially
address-bearing scalar fields, unresolved function values, and unproven return
paths keep their existing lifetimes. `@[manualfree]` disables this cleanup.

When an interface declares `str() string`, a synchronous call to that method
on an interface value needs the interface header only for dispatch. The call
can use a temporary stack copy without changing ownership of the payload.

A new string passed straight to a call, as in `f(g(x))` or `f(a + b)`, is
released after the call when the callee only reads that parameter or stores a
copy of it. A new string is a concatenation, an interpolation of more than one
part or of a single number, `bool`, `rune` or pointer (also through a type alias
without its own `str()`), or the result of a function that returns a new string
(below). The callee
may read the parameter's length, concatenate or interpolate it, call `clone`,
`repeat`, `to_upper` or `to_lower` on it, or forward it to a function with the
same property. A parameter that is returned, captured by a closure, kept in an
error, or passed as `mut`, by reference, to a variadic or interface parameter,
or to a `spawn` call keeps its existing lifetime. An interpolation of a single
string lowers to that string, and a single value of another type, including an
alias with its own `str()`, lowers to its `str()` result, which may be borrowed,
so neither is a new string. A failed
`assert` still reports an operand call with such arguments: its result is kept
in a temporary that outlives the released arguments.

A string function counts as returning a new string when each of its returns is a
literal, a concatenation, a new-string interpolation as above, `clone`,
`repeat`, `to_upper` or `to_lower` of a string, a call to such a function, or
`vstring`, `vstring_with_len` or `tos` over a local buffer that the function
allocates itself with `malloc`, `malloc_noscan`, `malloc_string_buffer` or
`vcalloc`. Apart from that return, the function may only index the buffer,
reallocate it, and pass it or an offset of it to `vmemcpy`, `vmemmove`,
`vmemset` (as statements whose result is discarded) or `vmemcmp`; any other use,
including a closure capture or a second string over it, keeps the result
borrowed. A new string is released after use, for example after it is cloned
into a map as a key. A string made over any other pointer, such as a parameter,
a field or a C string, stays borrowed.

## Nested array initializers

With `-autofree`, an inner array constructor in `init:` allocates a separate buffer for
each row. The row keeps that buffer directly. An existing array used as the initializer
is still copied so that changing one row leaves the others unchanged.

## Cleanup at scope exit

Destructors run in reverse declaration order, at the end of the declaring
lexical scope. They run on normal exit, `return`, `break`, `continue`, and on
failed `?`/`!` propagation. A failed propagation destroys only locals that were
already initialized inside the scope where the failure occurred.
If a field initializer propagates an error or `none`, V also releases independent
copies of local strings made for earlier fields of that struct literal.
If an array element propagates an error or `none`, V releases the partially built
array buffer. Earlier local variables retain their usual cleanup rules.

An `or` block can release an error on exit when the compiler proves that a function
in the same file created a fresh error. An empty block, a type or code check, or
printing the error permits cleanup. Returning or storing `err` keeps it alive.

Nested blocks in deferred code keep their own cleanup scopes. When a `match`
arm handles several sum type variants, each variant releases its own locals.
Cleanup in nested blocks and on a failed propagation stays in that variant.

## Stored errors

Returning a borrowed `IError` field and cloning an `[]IError` array give the
destination independent error objects. A copy keeps the concrete error type.
Without a `clone()` method, the compiler copies an error struct field by
field. Strings, arrays, fixed arrays, options, and nested plain structs of
these values are duplicated. Shared fields keep their handle. A borrowed error
constant, a map, interface, sum type, union, or a custom `free()` needs a
compatible `clone()` method. The checker considers all possible implementations when the concrete
error type is unknown.

An assignment to a field that holds an error, such as a field of type `?IError`,
frees the previous error. This needs proof that every value of the struct is the
only owner of its error: each store and read of the field in the program copies the
error, moves it, or only looks at it. A cast, a channel, `unsafe`, or a generic or
`@[manualfree]` function can share the error. The assignment then leaks the previous
one instead.

The same applies to an option field of any type that needs cleanup, such as `?string`,
`?[]string` or `?Profile`. An `if` guard over such a field, `if value := x.field`,
copies the value when its body replaces the field, so the assignment then frees the
previous value too. A guard over an interface always copies the value in that case.
A guard over another type copies it only if the body assigns a value that must be freed
or calls a function that could do so. A body that only returns the value makes no copy.

## Temporary method receivers

A fresh owned value used as a method receiver is released after the call when
the compiler can prove that the method does not retain or return its storage.
The receiver is evaluated once, before the explicit arguments, and the result
is saved before releasing the receiver. This includes numeric array reads in
methods such as `new_num(10).twice()` and an allocating string slice followed
by the builtin `.split()`.

Named receivers keep their normal scope lifetime. When a method returns an
independent clone of the receiver or its array field, the temporary can be
released after the call. The clone stays live until its own scope ends.
Borrowed views and references into receiver storage keep the receiver alive,
including references wrapped in options or stored in other values. Unproven
cases remain conservative.

A struct without a custom V `free()` method is cleaned up through its owning fields.
The same applies to struct elements in an array, including an alias of that array.
A native declaration such as `C.free` is not a destructor for a V struct named `C`.

## Interop and opt-outs

* `@[manualfree]` on a function, or `manualfree` as a global flag, disables all
  inserted cleanup for that body. Explicit map freeing releases the backing
  storage. The caller manages the lifetimes of the entries.
* C pointers are non-owning unless explicitly wrapped in an owning type.
* Custom `free()` methods are destructor hooks; `unsafe` must not turn a
  borrowed value into an owner.
* `defer` and `-gc none` retain their usual LIFO semantics and combine with
  autofree cleanup in declaration order.

## Known gaps

Full CFG-based liveness is not implemented; the current analysis is block-local
plus a conservative global check. Sum-type and interface payloads, closures,
and cycles need explicit `trace`-style handling.
