# GNU extensions in V's generated C and runtime

`-std=cNN` selects strict ISO C; `-std=gnuNN` or `-c-extensions=gnu` also
enables GNU extensions. This document inventories the GNU-only constructs V
currently emits or depends on, and states the fallback plan for each. It is the
audit trail for removing the old silent "C89 codegen + GNU runtime" hybrid.

## Inventory

Counts are occurrences in `vlib/builtin`, `vlib/v/gen/c` and `thirdparty`.

| Construct | Hits | Where | Fallback plan |
|-----------|------|-------|---------------|
| `__asm__` | 302 | runtime/atomics/GC | No ISO equivalent. Isolate in the GNU compat layer, guard with `__GNUC__`/`__clang__`; strict ISO must either provide a builtin-free path or fail with a diagnostic. |
| `__attribute__` | 237 | generated C, runtime headers | Map to `_Noreturn`, `_Alignas`, `restrict` where C11/C99 equivalents exist; otherwise no-op under ISO via compat macros. |
| `__builtin_*` | 201 | GC, atomics, math, TLS | Prefer libc or portable helpers; GC/atomic intrinsics have no ISO equivalent and require `-c-extensions=gnu`. |
| statement expressions `({` | 120 | generated C helpers | Rewrite as `static inline` functions or comma expressions where types allow; remainder is GNU-only. |
| `typeof(` / `__typeof__` | 53 / 19 | generic helpers | Use C11 `_Generic` or explicit types; `__typeof__` kept only under GNU guard. |
| `__thread` | 17 | TLS state | C11 `_Thread_local` fallback. |
| `__restrict` | 10 | allocation helpers | C99 `restrict`. |
| `__alignof__` | 7 | alignment helpers | Already emitted as `V_ALIGNOF`, which is `_Alignof` in C11+ and `__alignof__` otherwise. |
| `__extension__` | 6 | pedantic suppression | Drop under ISO; only needed to silence GCC warnings. |
| `__func__` | 5 | diagnostics | C99 `__func__`; keep a literal fallback before C99. |

## Compatibility macros emitted by the generator

The preamble emits one definition per feature, with the body chosen by the
preprocessor, so the same C source compiles under every standard:

- `V_NULL` — `nullptr` in C23, `((void*)0)` otherwise.
- `V_ALIGNOF(x)` — `_Alignof(x)` in C11+, `__alignof__(x)` otherwise.
- `VNORETURN` — `_Noreturn` in C11+, `__attribute__((noreturn))` on GNU compilers.
- `inline` — degrades to empty before C99.

## Strict-ISO diagnostics

When `-std=c89`/`c90` is combined with strict extensions, the driver:

1. Applies the C89 for-loop hoisting pass to the generated unit exactly once.
2. Scans that unit for `__attribute__`, `__asm__`, `typeof(` and statement
   expressions. If any remain, it fails with a diagnostic naming the file and
   construct and pointing at `-c-extensions=gnu`.

This replaces the previous behavior, which silently compiled generated C as
C89 while compiling the runtime and third-party sources as gnu11.

## Per-compiler downgrades

Some compilers cannot spell every selected standard. V downgrades to the
highest standard that compiler supports and always prints a single-line
warning with this document's URL:

- MSVC: C89/C90/C99 need no flag; C11 -> `/std:c11`; C17 -> `/std:c17`;
  C23 -> `/std:c17` with a warning.
- TinyCC: C89/C90/C99 need no flag; C11/C17/C23 -> C99 with a warning.
- gcc/clang: all standards are passed through as `-std=cNN`/`-std=gnuNN`.

`-error-c-std-downgrade` promotes each downgrade warning to a hard error, so
CI can enforce that no downgrade happens silently or accidentally.

## Compile-time query

V library authors can branch on the effective standard with a `$if` string
comparison:

```v ignore
$if c_std == 'c11' {
	// Strict ISO C11.
} $else $if c_std == 'gnu11' {
	// GNU C11, also the default when -std is not given.
}
```

`c_std` reflects the combination of `-std` and `-c-extensions`. The combination
`-std=gnu11 -c-extensions=iso` reports `c11`, while `-std=c11 -c-extensions=gnu`
reports `gnu11`. The effective spelling is the one passed to the C compiler.

## Status

Per-file ISO fallbacks are being added incrementally:

- `__attribute__((weak))` and `__attribute__((noinline))` are now emitted as
  `V_WEAK` / `V_NOINLINE`, which are compiler hints guarded by
  `__GNUC__`/`__clang__` and empty elsewhere.
- `cpu_relax`'s inline asm is guarded the same way and degrades to a no-op.
- Guarded shifts and safe division/modulo now use `static inline` ISO helpers
  instead of statement expressions.
- Strict C89/C90 builds lower GNU statement expressions with the existing MSVC
  compatibility pass and convert line comments to block comments. A strict
  `-std=c89` hello-world now compiles and runs with gcc/clang.
- `-pedantic-errors` is not yet clean: mixed declarations, `bool`, `__int128`
  and duplicate typedefs still need ISO fallbacks.

Until a construct has a fallback, a strict-ISO build that needs it fails loudly
rather than silently switching dialect.
