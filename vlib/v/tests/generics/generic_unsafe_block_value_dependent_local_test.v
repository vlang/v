// A local initialized from an `unsafe { ... }` value depends on `T` as much as
// the same value without the block.
struct Item {
	tags []string
}

struct Cell[T] {
	val T
}

fn long_tags_of_pointer[T](p voidptr) int {
	c := unsafe { &Cell[T](p) }
	return c.val.tags.filter(it.len > 1).len
}

fn long_tags_of_value[T](v Cell[T]) int {
	c := unsafe { v }
	x := c.val
	return x.tags.filter(it.len > 1).len
}

fn test_local_from_unsafe_block_in_generic_fn() {
	cell := &Cell[Item]{Item{
		tags: ['a', 'bc']
	}}
	assert long_tags_of_pointer[Item](voidptr(cell)) == 1
	assert long_tags_of_value(*cell) == 1
}
