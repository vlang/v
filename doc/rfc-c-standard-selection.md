# RFC: C dialect selection

Status: implementation foundation; full ISO conformance remains under discussion.
Tracking: [vlang/v#33342](https://github.com/vlang/v/issues/33342).
Original RFC: [vlang/rfcs#40](https://github.com/vlang/rfcs/pull/40).

The language version and extension mode are separate preferences. `-std` selects a C or GNU
spelling; `-c-extensions` overrides only the extension mode. Generated C and native C helper
objects use the same effective spelling. C++ helper objects use the independent `-cxx-std`.

Defaults remain `gnu11` for C and `gnu++17` for C++ on GNU-style toolchains. MSVC retains
its existing default modes when no selection is supplied. Every selected value is validated.
FastC retains its existing fixed dialects and rejects the new selection flags.
`-c99` is deprecated and maps to `gnu99`; its internal macOS compatibility variant retains C99.
`Preferences.c99` remains a deprecated compatibility mirror while callers migrate to the two axes.

Cache configuration includes the requested version, extension mode and C++ standard. Compiler
fallbacks are visible and can be rejected with `-error-c-std-downgrade`. `-strict-c` selects ISO
mode and enables that rejection; it does not imply `-pedantic-errors`.

Compatibility definitions use the C preprocessor's actual language and compiler macros.
C89/C90 generation uses token-aware declaration hoisting and the existing expression lowering.
They use a complete translation unit until split-module output has equivalent lowering.

## Open decisions

C89/C90 cannot provide a portable 64-bit integer type. A complete pedantic target therefore needs
C99 or newer, or an explicit restriction of V's integer model. Runtime atomics, assembly and other
GNU dependencies still require portable fallbacks or deliberate feature restrictions.

See [GNU extension limits](gnu-extensions.md) for the implemented behavior and remaining scope.
