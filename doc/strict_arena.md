# Strict arena escape checking (`-strict-arena`)

`-strict-arena` is an opt-in compiler check inspired by H's `with_arena` region
discipline. It is off by default and never changes generated code. When enabled,
it reports compile errors for arena-derived pointers, slices, strings, and
aggregates that outlive the scope that created them.

The pass lives in `vlib/v/types/checker_arena_escape.v` and is invoked from
`vlib/v/driver/driver.v` next to `check_noalloc_contracts`: once before lowering,
once at the end of `-check`, and once after monomorphization for builds. It walks
the flat AST and uses `TypeChecker.record_transform_error`, matching the style of
the `@[noalloc]` checks.

## Tracked sources

An expression is arena-bound when it is derived from:

- calls to `arena.new`, `arena.try_new`, `arena.temp`, `arena.temp_begin`,
  `arena.lifetime_token`, `arena.current_allocator`, `prealloc_scope_begin`, and
  `prealloc_scope_begin_for_v3` (or similarly named `*arena` module roots);
- `Arena.alloc`, `Arena.alloc_slice`, `Allocator.calloc`,
  `Allocator.try_calloc`, `Allocator.enter`, and `Allocator.run`, including
  allocation methods called on an arena-bound receiver;
- any value copied or propagated from a bound expression through local
  assignments, field and index access, parenthesized/`unsafe` blocks, casts,
  address-of/dereference, pointer arithmetic, aggregate literals, if/match
  expressions, or calls that return a bound result.

Arena, allocator, scope, and selection values are tracked as *handles*: creating
or returning a handle is allowed (an arena factory is fine). Only *values*
derived from those handles are subject to the escape rules.

## Rejected escapes

For each function body, the scan reports an error when an arena-derived value is:

1. returned from the function that created the arena;
2. assigned to a module-level or global variable;
3. stored into a field of a receiver that is not itself arena-bound (or into an
   element of a non-arena container);
4. captured by a closure that escapes the scope (returned, stored in a global or
   non-arena field, or passed to `spawn`), or passed directly to `spawn`.

Diagnostics all start with `strict-arena: ` and include the function name,
escape kind, and source position. They suggest cloning/copying the value or
allocating the destination in the same arena.

Example (rejected, assuming `arena.new` and `Arena.alloc` are in scope):

```v ignore
fn leaked() &u8 {
    a := arena.new(arena.Config{})
    p := unsafe { a.alloc(16) }
    return p
}
```

Scalar values copied out of arena memory (integers, floats, booleans, chars,
enums) are not arena-bound, and `clone()`, `to_string()`, `str()`, `bytes()`,
`string()`, and `copy()` methods break the taint: their results may be returned
or stored freely.

## Coverage limits

The checker is deliberately conservative and intraprocedural. It does not
perform whole-program region inference, alias analysis, or path-sensitive
lifetime proofs. Specifically, it does not cover:

- values smuggled through untyped `voidptr` casts that erase the source type and
  are not otherwise derived from a bound expression in the same function;
- arena values returned by a helper function whose body is in another module
  (no interprocedural summary: the return value of a call is bound only when its
  receiver or arguments are bound);
- values reached only through a field whose assignment happened in another
  function or through a chain of indirect function calls;
- release ordering (`pop`/`reset`/`free`) and use-after-free of dead epochs; the
  existing prealloc scope warnings cover those cases;
- generic template bodies before specialization; the post-monomorphization pass
  checks specialized instances.

The pass avoids false positives on ordinary scalar reads and explicit copies,
but it may miss an escape hidden behind opaque conversions or separate
functions. Use `-strict-arena` as an additional guard, not as a complete
soundness proof.
