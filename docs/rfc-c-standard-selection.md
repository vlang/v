# RFC: C standard selection and GNU extension modes

**Status:** draft — to be submitted to `vlang/rfcs` before the GNU/ISO split
(PR-D) is finalized.
**Issue:** vlang/v#33326 · **PR series:** vlang/v#33327 and its successors.

## Summary

Replace the hard-coded `c99` boolean with two independent preferences:

- `Preferences.c_std`: the language standard (`c89`, `c90`, `c99`, `c11`,
  `c17`, `c23`, or the `gnuNN` equivalents).
- `Preferences.c_extensions`: `iso` or `gnu`, overriding the standard's
  implicit extension mode.

User-facing flags are a single `-std` plus `-c-extensions`. `-c99` is
deprecated.

## Motivation

V previously hard-coded `gnu11` with a `c99` boolean. Adding a single `-std`
flag exposed a semantic lie: `-std=c89` made generated C look like C89 while
the runtime and third-party sources were quietly compiled as gnu11. That is
two decisions hidden behind one flag.

## Design

### Axes

The standard selects language features. The extension mode selects whether
GNU extensions are allowed. Combining them explicitly means:

| Invocation | Generated C shape | Compiler standard |
|---|---|---|
| `-std=c89` | C89 | C89, strict; fails on GNU-only constructs |
| `-std=c89 -c-extensions=gnu` | C89 | gnu11 for unit and runtime |
| `-std=gnu89` | C89 | gnu89, GNU extensions allowed |
| no flags | default | gnu11 (unchanged) |

### Validation

Every `-std` value is validated; unknown values fail with a diagnostic
listing all valid values. `-c-extensions` is validated likewise.

### Compatibility macros

`V_NULL`, `V_ALIGNOF`, `V_WEAK`, `V_NOINLINE` and `VNORETURN` are emitted
once with bodies chosen by `__STDC_VERSION__` and `__GNUC__`. Generated C
is therefore one source that compiles under any standard, instead of being
specialized by the `-std` string.

### Strict ISO diagnostics

When strict ISO C89/C90 is selected, the driver applies the C89 for-loop
hoisting pass, lowers GNU statement expressions using the existing MSVC
compatibility pass, converts line comments, and checks the result for
remaining language-level GNU extensions (`typeof`, statement expressions).
If any remain, it fails with a diagnostic naming the file, construct and
`-c-extensions=gnu` escape hatch. Guarded compiler hints are not flagged:
gcc defines `__GNUC__` even under `-std=c89`, so they are valid.

### Downgrades

MSVC maps C23 to C17; TinyCC maps C11+ to C99. Every downgrade prints a
one-line warning with a documentation URL. `-error-c-std-downgrade`
promotes warnings to errors.

### Cache keys

Both `c_std` and `c_extensions` participate in the type-checker cache key;
the object link-plan key tracks the effective standard spelling, which
encodes the extension mode.

## Migration

- No flags: unchanged.
- `-c99`: still works, warns, maps to `-std=c99 -c-extensions=gnu`.
  `Preferences.c99` removed.
- `-std=c89` without GNU extensions previously failed until the ISO
  lowering work landed; it now builds with gcc/clang.

## Open work

- Full `-pedantic-errors` compliance: mixed declarations, `bool`,
  `__int128` and duplicate typedefs still need ISO fallbacks.
- The `$if c_std == 'c11'` query reports the effective standard, including
  the `-c-extensions` override.
- `-strict-c` and `-cxx-std` are follow-ups, not part of this contract.

## Alternatives considered

- **Keep one flag and silently pick gnu11 for runtime:** rejected, because
  it is the semantic lie this RFC removes.
- **Choose macro bodies from the `-std` string at codegen time:** rejected,
  because it duplicates the standard decision and makes generated C
  non-portable.
- **Drop strict ISO entirely:** rejected, because users need a way to know
  when their code cannot be compiled strictly.
