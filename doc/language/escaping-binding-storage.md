# Escaping binding storage

Taking a local value's address and retaining it extends that value's storage lifetime.
Bindings introduced by guards, multiple declarations, loops, and channel receives follow
the same rule as ordinary local declarations. Each loop iteration has its own retained
value and index bindings.

A by-value `for` loop variable is a copy of the iteration's element, so the checker
rejects returning its address (`return &x`, `return unsafe { &x }`, `return &x.field`),
even from an `unsafe` block: the pointer names the iteration copy rather than the
element, which is overwritten on the next iteration. Iterate by reference
(`for x in &items { return x }`) or return `&items[i]` from an index loop instead.

Shadowing introduces a separate binding. Initializers read the incoming bindings before
the new declarations become visible, and leaving a scope restores the outer bindings.

Scalar and struct value captures keep a snapshot of the value at capture time, including
values whose local storage has moved to the heap. Mutable captures of these values update
that closure's snapshot. Mutable fixed-array captures share the original array's storage,
so writes on either side remain visible. Explicit pointer captures retain their pointer
identity.
