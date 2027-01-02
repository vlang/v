# verify

`v.verify` generates and solves verification conditions for contracts, assertions,
arithmetic safety, recursive descent, indexed reads and writes, local maps, scalar Option and
Result calls, private channel operations and worker waits in the experimental subset used by
`v verify`.

Map lookups track presence separately from the value. The verifier expands fallible callees
with the actual arguments and checks handlers under the corresponding success or failure
condition. Local references track updates to the same scalar or struct object. The model
assumes live read-only reference inputs, successful allocation and isolated workers. It does
not verify general heap lifetimes or thread scheduling. Fallible calls, read-only reference
functions and workers without contracts share a 64-call expansion limit with value-returning
methods.

Explicit scalar generic specializations are checked over all inputs, with a shared dependency
for each declaration. Field-only interface parameters use symbolic fields. Calls through
interface methods require a concrete immutable receiver. Floating-point queries use IEEE 754
operators and report counterexamples with the original input bits. In arithmetic and
comparisons with an `f32`, an untyped decimal expression rounds to `f32` while an `f64`
variable widens the operation. The verifier follows named decimal constants and plain
aliases, including imported constants, and distinguishes explicit `f64` initializers.
Comparisons and divisor checks also account for computed constants such as
`const derived = tenth + 0.0` that keep their `f64` precision on the C backend.
For arithmetic with these constants, a direct assignment, return or cast to `f32`
rounds the result after the operation. Unary `+` and `-` preserve the rounding
rules for storage, assertion temporaries and comparisons. For example,
`f64(-(x + derived))` keeps the full negated sum for an `f32` local `x`
and `const tenth = 0.1`. When checking a call, the verifier tracks the
parameter precision and any earlier rounding when V saves an argument
before evaluating a later branch or a call with a mutable argument.
For imported constants, the verifier
resolves values in the declaring module and tracks the inferred type of the local
separately from the precision of the arithmetic. For direct comparisons such as
`x + tenth > 0.2` with an `f32` local and a named decimal constant, it also tracks
whether the C backend widens the rounded sum before the comparison. A constant
with the same name in a dependency can keep the comparison in `f32` without
changing the value of `tenth`. The verifier follows both direct and transitive
imports from `main` when each import along the path is unconditional.
For an imported alias such as `pub const copied = unit`, the verifier reads
the value in the declaring module and looks up `unit` in the module containing
the comparison to determine its precision. If the lookup reaches a builtin
constant, the verifier classifies literal arithmetic, casts and shifts from
signature-only files without evaluating the builtin value. An integer literal
can combine with a decimal to keep the inferred local in `f32`. Casts and shifts
break that rule. When `main` shadows a builtin, another module's alias can
inherit the builtin type. The verifier keeps the module's value when both
initializers have the same known numeric type, including matching integer
casts. It leaves ambiguous initializers opaque. In ordinary assertions, the
verifier tracks how the C backend rounds arithmetic with an imported constant
or a computed constant from the same module. The temporary that holds the
result before comparison can have a different precision from an inferred local.
In a condition or Boolean assignment, arithmetic with a computed constant can
keep its full `f64` result while a decimal on the other side rounds to `f32`.
The verifier tracks those two precisions separately.

In explicit casts such as `f64(0xffffffffffffffff)`, the verifier converts the
positive integer literal at its full magnitude up to the maximum `u64` value.
For a negated literal, the integer type determines whether negation wraps
before the float conversion. For example, `f64(-(0xffffffff))` is
`-4294967295.0`, while `f64(-(+0xffffffff))` and `f64(-0xffffffffffffffff)`
both give `1.0`. The verifier leaves the sign of `f64(-9223372036854775808)`
unknown because the C compiler determines the type of that decimal literal.

An integer can land just above or below the midpoint between two `f32` values.
Rounding to `f64` first can turn that into a tie, so the verifier considers
both paths for large integer literals and typed integer constant expressions
converted to `f32`. For example, `f32(i64(2305843146652647425))` can round
to either neighboring value. An integer read from a local variable rounds
directly. An explicit intermediate `f64` cast selects the two-step conversion.

For bare hexadecimal, octal or binary literals above `2147483647`, the verifier
models C conversions in direct comparisons with integer variables and
built-in `pop()` results. For example, a stored `i32(-1)` compares equal to
`0xffffffff`, while a stored `i64(-1)` compares less than it. A stored `f64` or
an `f64` from `pop()` compares exactly with literals from `0x80000000` through
`0xffffffff`. Both ordinary comparisons and assertions evaluate the pop once.

In `assert a.len == [a.pop()][0]`, the C backend builds the dynamic literal
before reading the local array's length. The verifier uses the shortened
length for comparisons with a simple index, `first()`, `last()` or `.len`
on such a literal. A direct `assert a.len == a.pop()` uses the original length.
So do `assert a.len == [1]int[a.pop()][0]` and `assert a.len == [1][a.pop()]`.
In `assert a.len == [a.pop()][a.pop()]`, the verifier saves the length between
the two pops, then checks the index against the one-element literal.

Use `v verify file.v` or `v verify path/to/module` for end-to-end verification. See
[formal verification](../../../doc/formal_verification.md) for syntax, examples, semantics,
limitations, and solver configuration.

`generate(file, source, word_bits)` returns independent SMT-LIB obligations with source positions
and symbolic input mappings. It rejects unsupported syntax and validates the subset's scalar
types. It does **not** replace the V compiler's full type checker: callers must also validate
the same source bytes with the compiler before claiming verification of a valid V program.
`word_bits` must be 32 or 64 and must match the target's V `int` width.

`generate_partial(file, source, word_bits)` checks supported functions and returns explicit
`SkippedFunction` records for unsupported bodies and their callers. `generate_sources(sources,
word_bits)` accepts multiple `SourceFile` snapshots with resolved module/import identities.
It checks cross-file calls and public imported contracts. Dependency files supply only reachable
functions. `Program.functions` includes checked dependencies; `Program.selected_functions`
counts only checked functions from the selection. Callers must report incomplete coverage;
an empty or entirely skipped selection is not a successful verification result, even if a
dependency was checked. The CLI uses exit status `3` for incomplete coverage.

The model supports scalar `sizeof` at comparison, cast and local declaration boundaries.
A unique declaration of `fn C.abs(x i32) i32` in a `.c.v` file enables the standard C
absolute value model. The caller must ensure the linked symbol implements that model.
Each call emits a safety check excluding the most negative 32-bit integer. Unique exact
declarations of the GCC/Clang `__builtin_clz`, `__builtin_ctz` and `__builtin_popcount`
builtins (and their `ll` variants) are modeled too; `clz` and `ctz` calls require a nonzero
argument. Other C prototypes are not counted as functions; calls to them are abstract calls.

Statement `$if` chains are evaluated for the host C target. Flags the target does not decide,
such as the C compiler or `-d` defines, become free Boolean atoms, so every allowed branch is
checked. Declarations of one function in a file family such as `bits.v`, `bits.c.v` and
`bits.arm64.v` are each checked and reported as `name@file`; calls depend on all of them.
Functions declared in the branches of a top-level `$if` chain are checked the same way, and
a repeated name is reported as `name@file:line`.

Struct fields can be scalars, strings, fixed scalar arrays and nested structs, with literal
scalar defaults. Plain struct aliases share the underlying fields, defaults and invariants.
Built-in `==` and `!=` compare all modeled fields, including nested structs,
strings and fixed scalar arrays of up to 64 elements. Comparisons stop at the
first mismatch in declaration order. For a nested struct the verifier can expand
the underlying struct's checked `==` on the two field values. Opaque fields and
overloads with unknown effects keep the comparison conservative.
For struct values, `x in [a, b]` and `x !in [a, b]` use the underlying struct's
equality with `x` on the left. Comparisons stop at the first match. The verifier
checks all struct initializers for safety because V can evaluate them first.
For immutable local arrays initialized with up to 16 struct values, the verifier
uses the saved elements for checked indexing, `first()` and `last()`, as well as
`in`, `!in`, `contains`, `index` and `last_index`. A symbolic index selects the same
element for every field. Loops over these arrays, inline literals and checked
slices also track the struct fields. A loop that can write through an alias
of a dynamic slice gets unknown elements.
Saving a checked slice of a fixed struct array in an immutable local preserves
the copied fields, even with symbolic bounds. Searches visit only elements of
the slice and return indices relative to its start.
The built-in `clone()` preserves saved fields in a separate buffer for
immutable locals and loop temporaries. This includes a checked dynamic
slice cloned immediately, as in `part := items[lo..hi].clone()`.
The built-in `reverse()` copies the same fields in reverse order. On a
nonempty slice, the last selected element becomes the first in the copy.
For a named array of structs with a known element type, a custom `clone()`
or `reverse()` uses the declared result type. Guard reads with the result's
own length. An override on an array of a struct alias applies to that exact
element type. For inferred struct arrays, the first element or leading spread
determines the type, even when the spread is empty. This also applies to
`clone()` and `reverse()` called directly on literals and their slices.
For example, `[...[]Draft{}, Entry{1}].clone()` uses the method on `[]Draft`.
A slice of a fixed struct array uses the dynamic array's copy methods.
For example, `items[..].reverse()` on a `[2]Draft` uses the method on
`[]Draft`, including when the slice is followed by another slice.
Chained copies use the result type of each call. For example, if a custom
`reverse()` returns `[]Entry`, then `items.reverse().clone()` calls
`clone()` on `[]Entry`.
A call such as `source.items().reverse()` uses the declared array element
type of `items()` to select the copy method.
A local struct literal can preserve an array initializer's length for
each field path, including nested literals. Immutable locals can keep
those lengths across calls that receive the struct by value. A write or
an escaped address can invalidate them. Shared elements remain opaque.
A direct initializer such as `Page{ids: book.page.ids}` copies the length
of the source field at that point. The two arrays can share elements.
A new local or a struct field initialized from a local record keeps its
known array lengths. Selecting a nested record, as in `page := book.left`,
keeps only the lengths under that field.
For a struct parameter, a copy uses the same array lengths as a direct
read of the source fields at the time of the copy. This also applies to
copies of nested records such as `saved := src.left`.
A short-circuit guard and a simple scalar store such as `dst.ids[i] = 9`
can preserve tracked lengths. The store invalidates previous element
values, including reads through other structs that share the array.
The assigned value can also be a length, an indexed scalar or the result
of a built-in `first()` or `last()` on an array field. For example,
`page.ids[0] = page.ids.last()` checks both accesses and keeps the length.
In `dst.ids[i] = f(mut src)`, a direct call that cannot reach the local
destination's array header can preserve its length for the bounds check
and later reads. For a scalar field store, the C backend saves `i`
before evaluating the right side. The verifier can use this saved
index even when `f` changes an array length used to compute it.
For a scalar field access such as `page.ids[f(mut other)]`, the verifier
checks the index against the saved length if the call cannot reach the
array header. It reads the element from the snapshot after the call
because the two records can share storage.
A direct call in the index of a scalar store, as in
`page.ids[f(mut other)] = 9`, can preserve the length for later reads.
When the call is in the source index, as in `dst.ids[i] = page.ids[f(mut other)]`,
the verifier also checks the saved index against the destination length
after the call.
A mutable local can keep those lengths across a direct function call
when its address has stayed local and the call omits the struct or takes
it by value. Arguments can include variables, scalar literals and array
field lengths passed by value, as in `println(page.ids.len)`. The same holds
for scalar elements passed by value, such as `page.ids[page.ids.len - 1]`.
The index can use built-in arithmetic on integer literals, local integers
and array lengths. A `mut` parameter can replace the array. Shared elements
can change even with a value parameter.
The verifier follows defaults through omitted nested structs, so `Book{}`
and `Book{ page: Page{} }` use the same array lengths for a field declared
as `page Page`. For omitted dynamic array fields, it tracks the empty default,
literal lists with known spread lengths and array initializers with a constant length.
Reserving capacity alone leaves the length at zero.
A default list of plain struct literals preserves the known length of a
sibling array initializer. Calls inside the literals or their field defaults
can still change shared data. Built-in `first()` and
`last()` on an array field check that its current length is positive.
Passing a scalar result by value, as in `println(page.ids.first())`,
preserves the known length for later reads, including on nested fields.
The nonempty check also covers temporary records such as `page().ids.last()`.
A single return of a struct literal can supply the length from a list or a
field default. The list can spread nested lists, fixed array literals and
array initializers with literal lengths such as `[]int{len: 6}`.
If a spread has unknown length, the other elements still give a lower bound.
For example, a field initialized with `[1, ...ids, 2]` has at least two
elements. This also applies to local struct literals and field defaults.
In local struct literals, spreads of local arrays, parameters and dynamic
array fields preserve their lengths at the time of the copy. For example,
`[...source.ids]` uses the same length as a guard on `source.ids.len`.
Struct literals such as `Entry{7}` can appear alongside spreads or in
`[]Entry{len: n, init: Entry{7}}`. The verifier checks the fields and
defaults for possible side effects before using the spread lengths.
Counterexamples report the nonnegative field length used in the proof.
A checked slice contributes its length, including when the bounds are
variables. Spreading `[]int{len: n}` adds `n` elements, while spreading
`[]int{cap: n}` adds none. The verifier checks both sizes and any element
initializer. It can add the lengths of several spreads when the operands
are stable and the sum fits in an `int`. Parentheses around a
spread operand do not count toward the nesting limit. If a nested list
exceeds the limit, only the lower bound is retained.
The verifier tracks lengths across fields of the same literal, including
nested struct literals, when their initializers cannot change each other's
inputs. It checks slice bounds and allocation sizes independently.
An immutable record whose address stays local keeps the same array lengths after an
`if` when both branches preserve them.
Separate calls have independent snapshots.
An override on another array element type or on an alias of the array
leaves these checks in place.
For dynamic array fields, including nested fields, built-in copies use
the field's current length. A custom copy has its own result length.
Checked and clipped slices of a dynamic array field preserve the original
field's known length on immutable locals. Shared elements can still change.
For immutable locals, a known struct element type still selects the copy
method when an initializer writes to a local or the literal exceeds 16
elements. Built-in copies preserve the length even when fields are unknown.
Array literals such as `[a, ...items, ...tail]` preserve the copied struct
fields when the combined upper bound is at most 16. A spread of a checked
slice uses its actual length to locate the following elements. A known
empty spread, including a checked `items[i..i]`, preserves the other
elements' fields even if the source fields are unknown.
Spreads and built-in copies can use slices of literals, copies and other
slices. Each range is checked against its immediate source, so
`items[1..][..2].clone()` requires at least three elements.
Spreads of struct array parameters and larger literals can retain the
element type and total length in immutable locals. The verifier checks
that adding the lengths stays within the range of `int`.
Named arrays compare the element on the left. Membership checks every element,
while index searches stop comparing at the first match in the search direction.
Method lookup starts at the declared alias and follows the chain to the struct.
For operands of the same declared struct or alias type, the verifier can expand
direct operator overloads with value parameters. It checks the overload on its own
and uses the evaluated operands at the call site. Reference operands, unresolved
dispatch and effects on shared memory keep the result conservative.
Floating-point fields retain their declared `f32` or `f64` precision across
initialization, copies and writes. The verifier evaluates floating-point defaults built from
numeric literals, float casts and basic floating-point arithmetic when the field is omitted.
For computed constants, a later branch in a struct literal can cause an earlier sum to
round to `f32` before storage in an `f64` field. The verifier models this temporary and
uses the declared field precision for direct assignments and struct updates.
An untyped decimal operand rounds to the precision of its `f32` peer, while an explicit
`f64` operand widens the operation. Defaults that call functions leave the field opaque.
Parameters, struct fields, results, option and result payloads, and array
elements of other types are opaque: a function that only produces, stores or forwards them is
still checked. Their `.len`, `nil` comparisons, map and array membership and scalar struct
fields are fresh values of the declared type, opaque arrays read as arrays whose elements
keep their type, and opaque maps give fresh lookups; reads of one path agree until the next
call or write. Other reads skip the function.
Values cast to pointers or stored in opaque fields escape. Arrays of opaque elements keep
their length.
`mut` struct and scalar array parameters are mutable locals of the callee's proof; the
caller's variable gets a fresh value after the call. Strings and scalar arrays can be
returned; callers receive a fresh sequence. `for c in s` visits a string's bytes. String
slices are checked and read the same bytes. Checked slices of fixed scalar arrays
copy the selected elements. For a named dynamic scalar array with side-effect-free
bounds, `part := a[lo..hi]` relates `part[i]` to `a[lo + i]` at declaration.
Outside `unsafe`, a direct slice declaration makes an independent copy when
either binding is mutable. The verifier tracks built-in `a[lo..hi].clone()`
and `part.clone()`. Nested slices retain intervening stores. With side-effect-free
operands, indexed writes and appends to a separate local scalar array preserve
saved elements when the verifier can identify both buffers. This includes
built-in integer arithmetic in the index or value, as in `a[i + 1] = part[0] + 6`.
Two immutable arrays can share storage. With `part := (a[1..])` or
`part := unsafe { a[1..] }`, a direct write such as `a[1] = 9` also sets
`part[0]` to `9`. The verifier follows indexed writes with side-effect-free
operands through nested views while it can identify the source and offset.
This includes a slice declared inside an `unsafe` block. With a mutable view
such as `mut part := unsafe { a[1..] }`, writing `part[0] = 7` also updates
`a[1]` when the verifier can still identify the same local buffer and source.
The index must be in bounds for the view itself.
For a local scalar array, a plain literal starts full and an initializer with
literal sizes reserves the larger of `len` and `cap`. When an append fits,
later writes still reach shared views. When it exceeds the available slots,
the views keep the old buffer. The verifier tracks single elements and small
known batches with side-effect-free operands. Growth, a built-in `pop()` or
a write to `cap` discards the spare capacity information.
If an append or a write might change a saved slice's elements, the verifier
keeps the slice's length but treats those elements as unknown.

A direct assignment to `offset`, `flags` or `cap` on a local scalar array with
a private header preserves known elements across views when the right-hand
side has no side effects. Assigning to `offset` or `flags` still invalidates
the buffer information used to follow later writes through a view.
If the address of the local header has been taken, the verifier still keeps
the target's length across these assignments. It treats exposed elements
as unknown and checks the next index or pop against the retained length.
After a direct write to `len`, including `a.len -= 1` and `a.len--`, the
verifier uses the updated length under the same conditions. Both built-in
pops shorten the exposed local array by one. The verifier checks for negative
lengths but does not establish that the allocation is large enough.

An append with a side-effect-free operand updates the known length of a local
scalar array even with a writable view and a pointer to its header. The view
keeps its own length. Element values and reads through the pointer can remain
unknown. An unsafe write to `src.data` or an increase in an empty array's
`src.len` can leave a positive length with a `nil` pointer. The runtime skips
a bulk append from a `nil` pointer, so the verifier allows `a << src` to add
zero or `src.len` elements in these cases.

For `type Scores = []int`, a direct `mut a := Scores([1, 2])` uses the underlying
array for `a[i]`, `a[i] = x` and `a[i] += x` on the C backend. A named initializer such as
`mut a := Scores{len: 2, init: 7}` can dispatch to `Scores.[]` and `Scores.[]=`.
For a known getter on such a local or a `Scores` parameter, the verifier
evaluates the `int` key once and omits the built-in bounds check. It can use
a single return of the key, the receiver's `len` or an `int` or `bool` literal.
For other getters or uncertain dispatch, the verifier leaves the result unknown
or skips unsupported calls, including getters with non-scalar results.
The built-in `first()`, `last()` and `pop()` still read the stored elements.

For a plain assignment to a known setter on a named initializer or a `mut`
alias parameter, the verifier checks both arguments without requiring the
key to be in bounds. If dispatch is uncertain, it checks the possible
built-in store without assuming its bounds hold.

When `Scores` defines both operators with an `int` key and value, the verifier
can also check compound assignments such as `a[i] += x`. The getter must simply
return the key, the receiver's `len` or an `int` literal. The verifier evaluates
`i` and `x` once each and checks the addition even if the setter ignores the sum.
For `a[a.pop()] += a.last()`, the key is saved first, so `last()` requires
at least one element to remain after the pop. A right operand such as an
`if` expression can run earlier and still requires an order check.
For both forms of assignment, an empty setter preserves the array and shared
views after argument evaluation. Other custom setters have the effects of
an abstract call.

The built-in `a.pop()` preserves a saved slice. When the verifier can identify
the managed local buffer, it also preserves the slice across subsequent writes
to the shortened array. A local reassignment to a fresh array literal,
initializer or built-in clone with side-effect-free operands leaves existing
views on the old buffer. If one branch replaces the array or calls `pop()`,
the verifier keeps writes made before the separation and follows subsequent
indexed writes on the path that kept the original buffer. A view saved after
the branches rejoin follows writes on either path. A further built-in `pop()`
separates the array from both sets of views when the verifier can identify
both managed buffers and the header is intact.

For a direct local declaration or reassignment, `[...part, 6]` copies the
current elements of a named dynamic integer array and stores `6` at index
`part.len`. A saved slice can supply the spread. Even `[...part]` gets its
own buffer. The verifier tracks one leading spread of an integer or Boolean
array followed by plain literals or same-typed locals. It checks length
growth and requires matching source and destination element types.
When an inferred element type could hide an array method on a scalar
alias, the spread stays abstract.

In `[N]T[...]`, the verifier stores scalar elements at the declared width of `T`.
For example, `[1]f32[16777217]` rounds the integer to `16777216.0` on storage.
In an ordinary `[...]` or `[...]!` literal, it infers the floating-point precision
from the elements. A list of integer or decimal literals appended directly to a
plain `[]f32` or `[]f64` takes the destination precision, even when individual
literals have signs or parentheses. For example, `a << [(-16777217.0), 2]`
stores `-16777216.0` in an `[]f32` and `-16777217.0` in an `[]f64`.
For a local dynamic array of scalars, `a[p.x] = f(mut p)` saves the index before
the direct call. Compound integer and floating-point updates also use the saved index
to identify which elements remain unchanged. The verifier still checks shift counts
and divisors, including floating-point divisors.
For an unshared local `[]int`, the verifier evaluates the index once in
`a[a.pop()] = a.pop()` and checks it against the length after both calls.
With `+=`, `-=` or `*=`, it also checks the index before reading the old
element, then checks the write again if the right operand changes the length.
For a local `[]string`, assignment and concatenation use the saved index for bounds
checks. The verifier tracks the array length but leaves the strings unknown.
Plain assignment to a local dynamic array of structs also uses the saved index,
including when the element type is a struct alias.
The verifier tracks the array length and leaves the stored fields unknown.
For `rows[p.x] = f(mut p)`, a dynamic outer array saves the index for both dynamic
and fixed rows, including aliases such as `type Row = []int` and `type Pair = [2]int`.
The verifier tracks the outer length and leaves row contents unknown.
Appending a dynamic array of scalars to an inferred matrix adds one row, even
when the row is empty. For example, after `mut rows := [[1]]` and `rows << [2, 3]`,
`rows.len` is two.
For sums of builtins and their dynamic arrays, an array literal can be a single
variant. Appending `[true, false]` adds one item to `[]Flag` for `type Flag = []bool | bool`
and two to `[]Item` for `type Item = []int | bool`. The verifier keeps the declared
sum type when slicing a fixed array, including one filled with `init`, and leaves
its payloads unknown. Qualified and selectively imported type names use the imports of
the declaring file. When a conditional declaration or import leaves the variants unknown,
the verifier considers both possible append lengths.
Appending an explicitly typed array of the same sum contributes its full length.
For `interface Entry {}` and `mut a := []Entry{}`, the verifier counts two entries
for `a << [true, false]`. With `flags := [true, false]`, it counts one entry for
`a << flags`, two for `a << ...flags` and three for `a << [...flags, false]`.
These counts also apply when the element type aliases `Entry` or `flags` has
an alias of `[]bool`. A named matrix appended without a spread adds one entry.
Both `a = flags` and `a = [true, false]` set the length to two. Assigning a
literal to an array of sums or interfaces preserves its declared element type,
including in parallel assignments. The same rules apply to a cloned slice of
`[1]Entry[false]`. The verifier checks the payload expressions and tracks the
length while leaving the interface values unknown.

With `type Items = []Entry`, a direct `Items{}` starts empty. Appending a named
`Items` array adds its length to either `[]Entry` or `Items`. Appending `[]bool{}`
to `Items` adds one entry. For a local created with `Items{}` or a mutable
`Items` parameter, `a << [true, false]` adds one entry holding a `[]bool`.
The same rule applies to nonempty lists of integer, float or ordinary string
literals of one kind. With `a << [Entry(true), Entry(false)]`, each cast
supplies an `Entry`, so the length grows by two. The count can remain unknown
in generic functions or when another module declares an alias named `Entry`.

The built-in functions `print`, `println`, `eprint` and `eprintln` receive a copy
of `a.len` for a named array `a`. This preserves the known length and elements
even for a mutable parameter. Other arguments can run user-defined `str` methods.

When an `if` or `match` selects between dynamic arrays of rows, the bounds check
uses the selected length even if only one branch names its row type explicitly.
A call that can resize the destination still requires a bounds check after the call.
For fixed arrays, including explicitly typed literals such as `[2]int[1, 2]`, the call
can run before the index is read. A slice of a fixed array of rows is dynamic,
so row assignments use the saved index and the slice's length.
On modeled arrays, `a.first()` and `a.last()` check that the array is nonempty
and read tracked scalar elements at index zero and `a.len - 1`, respectively.
The built-in `a.pop()` checks the same condition even when its result is discarded.
For a mutable local array of tracked scalars, it returns the last element and
shortens the array by one. Earlier elements keep their values. In a literal such
as `[...nums, nums.pop()]` appended to `[]Entry`, the spread uses the original length.

The built-in `a.pop_left()` also requires a nonempty array. For a mutable local
array of tracked scalars, it returns the first element and leaves the tail.
A read of `a[i]` then uses the old element at `i + 1`. If `saved := (a[..])`
shares the buffer before the call, a later write to `a[i]` updates `saved[i + 1]`.
With a writable view such as `mut part := unsafe { a[..] }`, the verifier
also follows direct indexed writes from the view to the shortened array.
Calling `pop_left()` on either local advances only its own start and shortens
only its own length. Tracking writes between arrays requires a known buffer
and known offsets.

With a live writable slice of a managed local buffer, calling `pop()` on
either array separates the shortened array from the others. Subsequent
indexed writes stay on their respective buffers. This also holds after
`pop_left()`. A plain header copy alone does not establish separation.

When buffer sharing is uncertain, both built-in pops still shorten an
independent local array header and preserve known values in the remaining
elements. Later writes through possible aliases can invalidate those values
without changing the lengths. If two mutable parameters might refer to the
same header, the verifier keeps the effects of the call abstract.

For `type Values = []int`, `Values([])`, `Values([1, 2])` and `Values{len: 2, init: 1}`
create fresh arrays. A bare `[]` gets the element type even through a qualified
or chained alias. A direct alias such as `type Bytes = []u8` also determines
the width of numeric literals in `main.Bytes([1, 255])` or an imported
`pkg.Bytes([1, 255])`. A chain, parentheses around the list or an alias with
`callconv` can leave the storage width uncertain. An empty `Bytes{}` initializer
on an alias with `callconv` can also lack an element size.
Even with uncertain storage width, built-in `pop()` and `pop_left()` shorten
a fresh local numeric array alias by one. The verifier checks later reads
against the new length. On little-endian hosts it can also recover the removed
byte from a fresh `[]u8` alias initialized with bare integer literals from 0 to 255.
For lists of up to 16 elements it tracks successive pops from either end.
It uses the original list only before a possible write or escape. Direct indexing
can use a different element size, so indexed values remain unknown in this case.
The verifier retains the alias to resolve user methods,
including inherited overrides of `pop()`. A cast of an existing array can share its buffer.
On an array alias parameter or a local created with a fresh alias constructor,
a method with no other arguments can return an `int` or `bool` literal or the
receiver's `len` as an `int`. When that return is the entire method body, the
verifier uses the returned value and preserves the array even for a `mut` receiver.
For example, a custom `pop()` that only returns `9` works on an empty array.

For integer, Boolean and floating-point arrays, the verifier checks `in`, `!in`,
`contains`, `index` and `last_index` using built-in equality. Floating-point searches
treat both signs of zero as equal and never match a NaN. Integer values and decimal
literals convert to the element precision. A plain `f64` variable keeps its precision
when searching a named `f32` array. V rounds a parenthesized or negated variable
and the result of basic arithmetic to `f32` before searching that array.
For a named `f64` array `b` and a local integer `i`, a search for `b[i]` keeps full
precision, while a search for `b[i + 1]` rounds the element to `f32` first.
It compares every element for arrays bounded by 16 elements. Otherwise it models a match
with a symbolic index and uses observed reads and writes to constrain the search.
C headers, inserted C, link flags, raw C conditionals and macros that cannot
rename V-emitted identifiers are trusted toolchain inputs; other macros, `#pragma` and
unknown directives block the module.

Calls to skipped functions, `fn C.name` prototypes and builtin methods are abstract calls when
the callee has one unambiguous signature: arguments are checked, the result is a fresh value
of the declared type, and `mut` arguments and receivers get fresh values. Named `@[params]`
fields, omitted trailing arguments, variadic tails and explicit non-scalar generic calls such as
`decode[Config](s)` are matched to the declared signature. `SourceFile` inputs
with `signatures_only: true`, such as the builtin module, only supply these signatures.

`prepare_c_translation(file, source)` models one unsigned expression using bitwise
operators, addition, subtraction and multiplication. Type-check
the same snapshot and pass the complete function printed by the standard C backend
to `translation.obligation(emitted)`. Solve the resulting obligation to check expression
equivalence. The CLI handles these steps with `v verify --check-c-backend mix.v`.
This check excludes the C toolchain and any other generated functions.

Exclusive literal ranges and fixed immutable arrays are unrolled exactly. Ranges with stable
immutable `int` bounds or immutable array lengths, and iteration over immutable dynamic
arrays, use guarded expansion up to the remaining per-function budget. An explicit proof
obligation checks that no running path needs another iteration; failure is not a proof of
coverage. Unlabelled `break` and `continue` in expanded loops preserve their path-local updates.
Project verification still skips inclusive `...` loops, live mutable bounds, mutable collection
iteration and other unsupported forms. V rejects inclusive range syntax during ordinary compilation.

Functions are checked under their `requires` clauses; `ensures` conditions bind `result`
or the named scalar return slots at each return. Calls prove preconditions and use the callee's
postconditions.
Direct recursive calls must decrease the first integer parameter and keep it nonnegative.
They use the same function's postconditions by induction. A self-call does not add a circular
dependency. The decrease and body obligations must all succeed.
Obligations are emitted in callee-first order. An obligation's `dependencies` identify
functions whose checks must all succeed before a caller's proof can be accepted. An isolated
caller query is conditional on those dependencies, not an unconditional verification result.
Functions with requirements also emit a `.precondition_satisfiable` obligation. It requires
`sat`, whereas ordinary `.proof` obligations require `unsat`. Impossible preconditions must
fail verification and block the function's body proofs. Do not treat every query as UNSAT work.

`check(obligation, SolverConfig{})` runs Z3 with a deterministic resource budget and an emergency
wall-clock watchdog. Select
`SolverConfig{kind: .cvc5, executable: 'cvc5'}` to use cvc5. Its result distinguishes
`.proved`, `.disproved`, and `.unknown`; operational and protocol errors return an error.
The default result status is `.unknown`, so an uninitialized result cannot count as a proof.
The solver executable is a trusted part of the verification process.

For multiple queries, use `mut solver := new_solver(config)!` and `solver.check(obligation)!`.
This reuses solver identity work for an optional `cache_dir`. Keep the solver installation
stable throughout the session; a new session hashes executable bytes and its reported version.
By default only exact successful UNSAT proof queries are cached. With `incremental: true`
the cache also stores successful SAT feasibility answers separately. Counterexamples,
unknown answers and failures are never cached. Cache contents are trusted local artifacts,
not independently checked certificates. `CheckResult.cached` reports a cache hit.

Pass `requirements` to `generate_selected` to check effects across the dependency closure.
Use `replay: true` to collect metadata for `CheckResult.replay_statement`. Enable `suggest`
in the solver configuration to probe open holes. `finite_certificate` checks small finite
queries independently. See [formal verification](../../../doc/formal_verification.md)
for scope, trust assumptions and CLI examples.

Use `Selection.against` with `only` for positional comparison of two scalar functions.
The caller must type-check both snapshots. `Selection.infer_contracts` produces candidate
edits for one function. `apply_edits` checks ranges and original bytes. Recheck the edited
source before using it. The CLI performs both checks with `--infer-contracts` and `--repair`.

Run the tests from the repository root:

```sh
v test vlib/v/verify
Z3_EXE=/path/to/z3 v test vlib/v/verify
VVERIFY_TEST_SOLVER=cvc5 CVC5_EXE=/path/to/cvc5 v test vlib/v/verify
```

Generator and fake-solver tests require no solver installation. Real-solver tests print an
explicit skip message when their selected executable is unavailable.
