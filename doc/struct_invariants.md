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

A direct comparison of explicit decimal integer literals can fail at compile time.
For dynamic values, the compiler checks the predicate on explicit construction and on
return from a mutable receiver method. A failed check panics.

Constructors and methods can be in other files of the same module.
Direct field writes outside methods, implicit zero values,
pointer aliases and uses in other modules can bypass checks. Limit predicates to plain
scalar fields and builtin operators. The verifier assumes the predicate on record
parameters and generates obligations for modeled literals and direct calls.
