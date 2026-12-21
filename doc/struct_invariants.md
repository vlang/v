# Struct invariants

Write a Boolean field predicate immediately after a struct declaration.

```v
struct Span {
mut:
	lo int
	hi int
} invariant lo <= hi

fn (mut s Span) set(n int) {
	s.lo = n
}

fn main() {
	mut s := Span{ lo: 1, hi: 3 }
	s.set(2)
}
```

Use `static_predicate` in place of `invariant` for a field condition that can be
checked from literal values. Both spellings reject a direct comparison that fails
for explicit decimal integer literals and check dynamic inputs at runtime.
Use `dynamic_predicate` to defer the check to runtime even for literals.

The compiler checks explicit construction, entry to public functions with record
parameters and return from functions with mutable record parameters or receivers.
A failed runtime check panics. These checks also apply to qualified constructors
such as `units.Span{ lo: 1, hi: 3 }` for public types in imported modules.

Use scalar fields and builtin operators. Implicit zero values, direct field writes
between checks and writes through aliases can bypass checks. The verifier assumes
the predicate on record parameters and generates obligations for modeled literals
and direct calls.
