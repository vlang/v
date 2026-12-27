## Description

`arrays.diff` computes the difference between two arrays and renders it as a
patch. `diff(a, b)` returns a `&DiffContext[T]` whose `changes` list holds the
edit script: for each `DiffChange`, `a` and `b` are the positions in the two
inputs, `del` how many elements to delete and `ins` how many to insert.

`generate_patch(DiffGenStrParam{colorful, unified, block_header, ...})` renders
the changes as a unified diff string; `unified` is the number of context lines
(3 by default) and `block_header` controls `@@ -3,4 +3,5 @@` style headers.
Changes with overlapping or touching context share a hunk. Unchanged lines
start with a space, including those between edits. Header counts include only
available lines. Rendering leaves `changes` intact, so you can render the same
diff again with a different context size.

```v
import arrays.diff

fn main() {
	a := ['one', 'two', 'three']
	b := ['one', 'TWO', 'three', 'four']
	mut ctx := diff.diff(a, b)
	assert ctx.changes.len > 0
	patch := ctx.generate_patch(unified: 1, block_header: true)
	println(patch)
}
```
