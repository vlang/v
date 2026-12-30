# FFI lifetime contracts

Five declarative attributes describe foreign (and V) function memory and lifetime
expectations: `@[nonnull]`, `@[noescape]`, `@[len_of]`, `@[returns_owned]`, and
`@[returns_borrowed]`. The compiler validates the contract schemas and checks call
sites where the argument is statically known.

```v
@[nonnull: 'buf']
@[len_of: 'buf=n']
fn C.copy_data(buf &u8, n int) int

@[returns_owned: 'free_value']
fn C.make_value(n int) voidptr

fn free_value(p voidptr) {
	unsafe { C.free(p) }
}
```

Attributes support both `name: value` and call-style `name(value)` syntax, with
comma-separated parameter lists such as `@[nonnull: 'a, b']`. A `len_of` entry
pairs a buffer with its length as `buf=len`. `returns_owned` names the single V
or C function that releases the returned value. Each named parameter must exist
on the annotated declaration, and a releaser must resolve to a declared V or C
function. Anything else is an error. The contracts sit only on V and C function
declarations.

`@[nonnull: 'p']` rejects `nil` and `none` arguments, including `unsafe { nil }`,
and rejects passing an unchecked optional where the call has no `or` block. An
argument handled with `or` is accepted. `@[noescape: 'p']` describes whether the
callee retains the argument; it does not forbid `nil`, `none`, or optional values.
Combine it with `@[nonnull: 'p']` when both requirements apply. For example:

```v
@[noescape: 'p']
fn C.clear_value(p &i32)
```

The C implementation may read or write through `p` during the call. It must not
retain or return the pointer or any aliases reachable through it, including via
output parameters or callbacks. A false promise can leave a dangling pointer.

For direct calls to a uniquely declared, non-variadic C function, the compiler can
use this promise to keep local storage on the stack, including when a V method
passes a field address to C. Other arguments and uses are analyzed separately.
A parameter also listed in `returns_borrowed` receives no such optimization.
On V functions, `noescape` names are validated but the body still determines
whether arguments escape.

A `noescape` annotation on a C declaration alone allows module cache reuse.
The compiler still validates the named parameters when using cached modules.

Call-site checks use the function declaration resolved by the checker. A local
closure or function parameter does not inherit contracts from a declaration it
shadows. Unannotated C declarations keep their current behavior, and calls without
a resolved declaration are skipped.

Annotations on C declarations are trusted claims: the C implementation, not the
compiler, upholds them. The declaration author must verify them. The standalone
FastC backend rejects V functions carrying these contracts; use the C backend.
Lifetime contracts other than C `noescape` still cause the compiler to re-read
cached dependencies from source.

Buffer-length checking beyond schema validation, ownership-transfer enforcement
for `returns_owned`, and borrow tracking for `returns_borrowed` are deferred to later phases.
