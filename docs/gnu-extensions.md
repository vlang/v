# GNU extensions and C dialect selection

The requested C language version and extension mode are independent.
`-std=c99 -c-extensions=gnu` selects `gnu99` for the program and its C helper objects.
Neither GNU mode nor an ISO request silently promotes the runtime to `gnu11`.
With no selection, the historical default is `gnu11`; an ISO-only override selects `c11`.

## Migrating compiler integrations

The deprecated `Preferences.c99` field has been removed. Code that read it to check
for ISO mode can call `pref.c_std_is_strict(prefs.c_std, prefs.c_extensions)`.
Use `pref.c_effective_standard(prefs.c_std, prefs.c_extensions)` for the dialect name.
The legacy CLI flag `-c99` still warns and selects `gnu99`.

## Compatibility macros

Generated C chooses compatibility spellings with preprocessor feature checks.

| Macro | Selected spellings |
| --- | --- |
| `V_NULL` | C23/C++11 `nullptr`; older C++ `0`; older C `((void*)0)` |
| `V_ALIGNOF(T)` | GNU preferred `__alignof__`; C++11 `alignof`, MSVC `__alignof` or C11 `_Alignof` as fallbacks |
| `V_WEAK`, `V_NOINLINE` | GNU compiler attributes where supported; empty otherwise |
| `V_THREAD_LOCAL` | C++11, MSVC or C11 TLS; GNU TLS on older GNU compilers |
| `inline` before C99 | compiler-specific inline spelling, or an empty compatibility definition |

The profiler retains its existing shared-state fallback on TinyCC and on compilers without TLS.
These compatibility macros do not establish complete ISO compliance.

## C89 and C90 output

Generated for-loop declarations are moved into an enclosing block. The complete initializer remains
a declaration, preserving multi-variable initialization and the loop's scope. The pass uses the
existing C token scanner and statement boundaries, so braces, semicolons and parentheses in strings
or comments do not end a loop. Unknown declaration spellings are left to the C compiler.

ISO C89/C90 use the existing statement-expression lowering pass before declaration hoisting.
Line comments become block comments. A token check diagnoses remaining `typeof` and statement
expressions in ordinary source, without mistaking text in strings or comments for code.
It does not inspect macro definitions or establish arbitrary-C lexical conformance.
I/O errors abort the build.

C89/C90 use a complete translation unit; split-module C caching remains disabled for those versions
until every split source has equivalent lowering. Other standards retain normal cache behavior.

## Per-compiler downgrades

Compiler versions differ. GCC and Clang receive the requested `-std=` spelling and report an
unsupported spelling themselves. MSVC maps C11/C17 to its corresponding switches and C23 to C17.
V conservatively maps TinyCC C11/C17/C23 requests to C99. This is V's compatibility policy,
not a claim that every TinyCC version rejects C11: newer TinyCC accepts C11 flags.
These mappings warn; `-error-c-std-downgrade` rejects them.

MSVC cannot explicitly select C89/C90/C99, and TinyCC cannot enforce C89/C90. V warns when those
requests fall back to the compiler's default language mode; the error-on-downgrade flag rejects
that fallback as well. `-strict-c` selects ISO mode and enables those errors.

FastC retains its existing dialect defaults and rejects these standard-selection flags.

MSVC's default C++ mode is preserved when no C++ standard is selected. Explicit C++14/C++17/C++20
selections become native `/std:` switches; C++11/C++23 requests produce an explicit diagnostic.

Raw `-cflags` remain an escape hatch and can override a dialect switch.
`-no-std` suppresses V's switch. Neither option establishes an ISO conformance guarantee.

## Remaining work

The tracking project [#33342](https://github.com/vlang/v/issues/33342) remains open.

- Full `-pedantic-errors` support is not complete. C89/C90 have no standard 64-bit integer type;
  V's `i64`/`u64` representation requires a later standard or an extension.
- Runtime and platform code still use compiler atomics, assembly, builtins, `typeof`, designated
  initializers, compound literals, mixed declarations and other constructs without universal
  ISO fallbacks. Selecting an ISO dialect does not prove those dependencies portable.
- Arithmetic generation retains its existing evaluation order and overflow checks. This change
  does not replace checked expressions with helper calls whose argument evaluation order differs.
- The compile-time `c_std` query reports the requested effective dialect. Compiler-specific
  fallback is a separate, visible build decision.
- Platform integration, native helper combinations and performance must be validated with the
  repository's compiler and test toolchains before claiming cross-platform support.

The RFC remains a design proposal; selecting a pedantic baseline and resolving all GNU dependencies
require follow-up work.
