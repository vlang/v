# Read barriers for the V-native race detector

Follow-up to #33388 and part of #33387. The runtime and the write hooks are in
#33388; this document tracks the remaining read instrumentation.

## Current state

- Writes: the C backend emits `vrace_write` for assignments with an
  addressable target, and `_ = expr` blank reads emit `vrace_readrange`.
- String and `Array` header reads (slicing, passing by value, indexing) now go
  through `vrace_readrange` via the existing `gen_race_header_read` path. A
  standalone probe with a global `string`, an unsynchronised writer and a
  `take(s)` call reports the race on GCC, and the vrace test suite passes on
  GCC, Clang and MSVC.
- Remaining reads (scalar loads, struct fields, map values) are not
  instrumented yet, so a read/write race is only reported if some other
  access to the same address happens to be hooked.
- `x++`/`x--` are postfix expressions, not assignments, so they are not
  instrumented; `x += 1` is. Instrumenting them needs an expression wrapper
  (`(hook, x++)`) so they stay valid inside larger expressions.

## Design

1. Emit `vrace_readrange(&(expr), sizeof(expr))` for addressable read
   expressions. Reuse the conservative lvalue check
   (`vrace_read_is_lvalue` in `vlib/v/gen/c/line_directives.v`).
2. Skip generated temporaries and non-lvalue expressions. A missed read is a
   false negative; taking the address of a temporary does not compile.
3. Avoid double evaluation: take the address once, as the blank-read hook
   does, and never re-emit an expression with side effects.
4. Keep the hooks out of the detector's own functions (`vrace_*`), or the
   detector instruments itself.

## Known blockers

- The shadow table is 2-way set-associative with 16384 entries, but live
  addresses can still evict each other and a test can miss a race that is
  really there. `vrace_reset()` clears the tables for tests.
- Thread starters call `vrace_thread_exit()` when a spawned thread finishes
  (detached on Windows, and both detached and joinable via a trampoline on
  pthread targets), so a reused OS thread ID starts with a fresh clock.
- Fixed-array globals must not have an initializer: V emits the literal as one
  compound literal copied on the stack, which overflows for large tables. C
  zero-initialises them anyway.
- Only 64 thread slots exist, with no reclamation. A larger fixed clock array
  makes V emit a multi-megabyte stack temporary during global initialisation,
  which overflows the stack; that codegen problem must be fixed first.
- Each hook takes one global spinlock and runs O(threads) clock loops. Ranges
  should be coalesced before this is enabled for whole programs.

### Evidence so far

- Generated C for `take(box.text)` contains
  `take(({ const string* _t2 = &(box->text); vrace_readrange((void*)_t2, ...); *_t2; }))`,
  so heap-field header reads are hooked.
- The unit test initially failed because the hook was skipped in every function
  whose name started with `vrace_`, including test helpers. The skip now checks
  the detector's own source file instead, and the test passes on GCC, Clang and
  MSVC.

## Test oracle

- Deterministic ordering without happens-before: spin on a plain read of the
  value (plain reads are not instrumented) with a bounded timeout.
- Assert the report count increases exactly across the access under test, and
  that the reported address is the one under test.
- Assert silence after a modelled handoff (`vrace_release`/`vrace_acquire`).

## Remaining phases

- Read hooks for the C backend.
- Equivalent hooks for the native and WASM backends.
- Reclaimable thread slots and a better shadow table.
- Then the #33387 phase 4 switch of `-race` to this runtime.
