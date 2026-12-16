## Description

`sync.arc` implements `Arc[T]`, an atomically reference-counted shared
pointer.

`arc.new(value)` creates an `Arc` with a strong count of 1. `clone()` returns
another handle and increments the count, `drop()` decrements it and frees the
value when it reaches zero, `strong_count()` reports the current count,
`get()` returns a pointer to the shared value, and `ptr_eq(a, b)` checks
whether two handles share the same allocation.

Handles are released at scope exit, so the module requires V's ownership mode:
compile with `-d ownership`.
