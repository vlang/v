module datatypes

fn test_btree_page_capacity_depends_on_entry_size() {
	mut small := new_btree[int, int]()
	mut large := new_btree[int, string]()
	assert small.root.entries.cap > large.root.entries.cap
	for i in 0 .. large.root.entries.cap + 1 {
		small.set(i, i)
		large.set(i, i.str())
	}
	assert small.root.leaf
	assert small.root.children.cap == 0
	assert !large.root.leaf
	assert large.root.entries.cap < large.root.children[0].entries.cap
	assert large.root.children.cap == large.root.entries.cap + 1
	for i in 0 .. large.len() {
		assert large.get(i) or { panic('missing entry') } == i.str()
	}
}

fn test_btree_small_pages_split_merge_and_reuse() {
	size := 3 * int(sizeof(BTreeEntry[int, int])) + 4 * int(sizeof(voidptr))
	if _ := new_btree_with_page_size[int, int](size - 1) {
		assert false
	}
	mut tree := new_btree_with_page_size[int, int](size)!
	for i in 0 .. 503 {
		k := i * 73 % 503
		tree.set(k, k * 2)
	}
	assert tree.root.entries.cap == 3
	assert uint(tree.root.children.data) - uint(tree.root.entries.data) == 3 * sizeof(BTreeEntry[int, int])
	assert !tree.root.children[0].leaf
	for i in 0 .. 503 {
		k := i * 31 % 503
		assert tree.get(k) or { panic('missing entry') } == k * 2
		assert tree.delete(k)
	}
	assert tree.root.leaf
	assert tree.is_empty()
	tree.set(1, 42)
	assert tree.get(1) or { panic('missing entry') } == 42
}

fn test_btree_page_holds_large_inline_values() {
	mut tree := new_btree[int, [600]u8]()
	for i in 0 .. 50 {
		tree.set(i, [600]u8{init: u8(i)})
	}
	for i in 0 .. 50 {
		value := tree.get(i) or { panic('missing entry') }
		assert value[599] == u8(i)
	}
}

fn test_btree_unaligned_page_reserves_pointer_padding() {
	// Five two-byte entries and six pointers fit only without padding.
	size := 5 * int(sizeof(BTreeEntry[u8, u8])) + 6 * int(sizeof(voidptr))
	mut tree := new_btree_with_page_size[u8, u8](size)!
	for i in 0 .. 200 {
		tree.set(u8(i), u8(200 - i))
	}
	assert tree.root.entries.cap == 3
	for i in 0 .. 200 {
		assert tree.get(u8(i)) or { panic('missing entry') } == u8(200 - i)
	}
}
