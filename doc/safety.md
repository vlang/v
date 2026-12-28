# Safety model

V's README summarises the safety claims as: no null, no globals, immutability by
default, and defined integer overflow behavior. This page records what the
compiler actually enforces, what is opt-in, and what is still work in progress.

The guarantees below apply to ordinary V code. Code inside an `unsafe` block,
C interop (`.c.v` files and `C.` declarations), and translated C code is outside
them by design.

## Summary

| Area | Status |
| --- | --- |
| Null references | Enforced in safe code, with the exceptions below |
| Globals | Opt-in (`-enable-globals`) |
| Undefined behavior | Work in progress |
| Immutability | Enforced by default |
| Memory safety | Enforced around `unsafe`; bounds checked by default |
| Data races | Checked for `shared`; `-race` detects the rest at runtime |
| Memory management | Several modes; GC by default |
| Ownership | Opt-in (`-ownership`) |
| Data flow lint | Opt-in (`-fastdfa`) |

## Null references

Outside `unsafe` and C interop:

- A reference struct field must be initialized, unless the field declares a default.
- `nil`, `0` and `voidptr(0)` cannot be used where a non-option reference is expected.
  The explicit form for a null reference is `unsafe { nil }`.
- Comparisons with null values and optional references are allowed.
- Dynamic arrays of references, interfaces, sum types or function values cannot use
  `len:` without `init:`; fixed arrays of those element types must be initialized as well.
- Reading a map value whose type is a pointer, contains pointers, is a function
  value, or is a sum type requires an `or {}` block (or `if value := map[key] {}`).

Known exceptions:

- `__global name &T` without an initializer is zero (nil). Globals are only
  available with `-enable-globals`.
- Plain `fn` struct fields default to nil. The compiler warns about them, and a
  call on an uninitialized field crashes. Use `?fn`, `@[required]`, or a default value.
  The same applies when a struct containing a `fn` field is zero-filled inside an
  array or map: calling the field crashes.
- Function values can still be nil at the call site, for example a map key that
  exists with a nil value or a nil value stored in a struct field. V does not
  insert a nil check before calling a function value.
- The `byteptr`/`charptr` and `&u8`/`&char` spellings share one internal type, so
  dereferencing a raw pointer cannot be reliably distinguished from dereferencing
  a reference. Pointer indexing and arithmetic are checked; dereference is not.

## Globals

V has no implicit mutable global state. A `__global` declaration is explicit and
requires `-enable-globals` (module test and translated files have their own rules).
Global access follows the same mutability and `shared` rules as locals.

## Undefined behavior

Integer behavior is defined: arithmetic wraps on overflow, a shift by the bit
width or more gives `0`, casts to smaller integer types keep the low bits, and
division or remainder by zero panics (see "Checked integer arithmetic" in
`docs.md`). `-check-overflow` and `-check-casts` turn selected wraps and lossy
casts into panics.

Residual undefined behavior remains outside those rules, for example
float-to-integer conversions outside the target range, and anything reached
through `unsafe` or C interop. Treat "no undefined behavior" as a goal, not a
current guarantee.

## Immutability

Function parameters, struct fields and variables are immutable by default; `mut`
is required to change them. This applies to references as well: a `&T` parameter
cannot mutate `T`'s fields unless the receiver is declared `mut`. `shared` values
must be accessed inside `lock`/`rlock` blocks. `unsafe` blocks are the explicit
escape hatch.

## Memory safety and bounds checking

Potentially memory-unsafe operations must be marked with `unsafe`: pointer
indexing, pointer arithmetic, casts that reinterpret memory, and calls to
`@[unsafe]` functions. Bounds checks are enabled by default.

Deliberate opt-outs:

- `-no-bounds-checking` (or `-d no_bounds_checking`)
- the `@[direct_array_access]` attribute
- `unsafe` blocks

Calls to `@[unsafe]` functions must also be inside an `unsafe` block.

## Concurrency and data races

`shared` variables are structs, arrays or maps with a hidden mutex. Access must be
inside a `lock` (write) or `rlock` (read) block, and `spawn` rejects mutable
non-reference arguments. Single operations on a `shared` map lock the map themselves.

V does not statically prevent data races on plain references or pointers shared
between threads. The `-race` flag builds with ThreadSanitizer to detect them at
runtime. It is available on Linux, macOS and some BSD targets with a compatible
C compiler, but not on Windows.

## Memory management

The default is a tracing GC. The alternatives are:

- `-autofree` for compiler-inserted frees (still WIP)
- `-gc none` for manual management
- `-prealloc` for arena allocation in short-lived single-threaded programs
- the `arena` module for scoped arenas

## Ownership

`-ownership` enables an optional Rust-inspired checker for moves and borrows. It
rejects use-after-move at compile time. It is not enabled by default.

## Data flow lint

`-fastdfa` enables a cheap, opt-in lint for definite uninitialized local reads and
definite `none`/null dereferences, such as unwrapping `?int(none)` or dereferencing
`&int(unsafe { nil })`. It warns (an error under `-W`) and is off by default. To avoid
false positives it deliberately gives up on loops, `match`, `goto`, closures, calls
that may mutate locals, address-taken locals, and optionals whose state is not obvious.
See [contracts and formal verification](formal_verification.md) for the full contract.
