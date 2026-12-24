const noalloc_lookup_table = ['a', 'b', 'c']!

@[noalloc]
fn noalloc_const_lookup(i int) string {
	return noalloc_lookup_table[i]
}

@[noalloc: strict]
fn noalloc_const_lookup_strict(i int) string {
	return noalloc_lookup_table[i]
}

fn test_noalloc_const_fixed_array_index() {
	assert noalloc_const_lookup(1) == 'b'
	assert noalloc_const_lookup_strict(2) == 'c'
}
