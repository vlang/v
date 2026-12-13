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
* A field or index projection read from storage that remains live is a borrow,
  not a move. It must not be destroyed.
* A copy through a pointer, such as `c := unsafe { *p }` for a `&map`, shares
  the pointee's buffers, so it is a borrow too. To release a map handed over by
  pointer, call `unsafe { p.free() }`; it leaves an empty map for the owner.
* Scalars (`Copy` types) are trivially copied and never destroyed.

## Borrows and last use

A borrow ends at its **last use**, not necessarily at scope end. When a borrower
is no longer read before a conflicting write or move, its loan is dead and the
write/move is accepted. Ambiguous control flow (branches, loops, escaping
closures, deferred or spawned code, raw pointer aliases) keeps the loan alive
and the conservative diagnostic.

Borrows to array elements, map values and string slices keep their root owner.
`lent`-style accessors do not create owners. A `cursor` mark makes an edge
non-owning for graph structures.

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
allocates itself with `malloc`, `malloc_noscan` or `vcalloc`. Apart from that
return, the function may only index the buffer, reallocate it, and pass it or
an offset of it to `vmemcpy`, `vmemmove`, `vmemset` (as statements whose result
is discarded) or `vmemcmp`; any other use,
including a closure capture or a second string over it, keeps the result
borrowed. A new string is released after use, for example after it is cloned
into a map as a key. A string made over any other pointer, such as a parameter,
a field or a C string, stays borrowed.

## Cleanup at scope exit

Destructors run in reverse declaration order, at the end of the declaring
lexical scope. They run on normal exit, `return`, `break`, `continue`, and on
failed `?`/`!` propagation. A failed propagation destroys only locals that were
already initialized inside the scope where the failure occurred.

Nested blocks in deferred code keep their own cleanup scopes. A duplicated
lowerings of one source arm (a multi-type `match` branch) share the source
cleanup entries: each lowered variant frees the same locals, without adding new
cleanup sites.

## Interop and opt-outs

* `@[manualfree]` on a function, or `manualfree` as a global flag, disables all
  inserted cleanup for that body.
* C pointers are non-owning unless explicitly wrapped in an owning type.
* Custom `free()` methods are destructor hooks; `unsafe` must not turn a
  borrowed value into an owner.
* `defer` and `-gc none` retain their usual LIFO semantics and combine with
  autofree cleanup in declaration order.

## Known gaps

Full CFG-based liveness is not implemented; the current analysis is block-local
plus a conservative global check. Sum-type and interface payloads, closures,
and cycles need explicit `trace`-style handling. The strict per-implementer
`clone()` requirement for `IError` does not apply in autofree mode because error
values are shared.
