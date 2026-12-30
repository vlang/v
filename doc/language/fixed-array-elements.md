# Fixed-array element evaluation

Fixed-array elements that require runtime temporary statements retain source order.
Ordinary calls emitted directly in a C initializer follow C's evaluation order.
An `unsafe` block inside an element keeps its own statements local without hiding
temporary values needed by the rest of the array. This applies to declarations
and assignments.

When you assign a literal to a fixed array of sum types, each element takes
the corresponding variant of the destination's sum type. For example, given
`type Item = []int | bool` and `mut items := [Item(false)]!`, the assignment
`items = [[1, 2]]!` stores one `Item` holding the array `[1, 2]`.
