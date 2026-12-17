@[noinline]
fn make_indexable_pair(start int) [2]int {
	return [start, start + 1]!
}

fn test_index_fixed_array_return() {
	assert make_indexable_pair(40)[0] == 40
	assert (make_indexable_pair(40))[1] == 41
}
