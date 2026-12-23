module canvas

fn sort_keys(values []u64) []SortKey {
	mut keys := []SortKey{cap: values.len}
	for v in values {
		// The uniform key makes equal pipeline keys compare unequal, so the
		// order is total except for identical entries.
		keys << SortKey{
			pipeline_key: v
			uniform_key:  v * 2
			draw:         int(v)
		}
	}
	return keys
}

fn test_heap_sort_orders_the_whole_slice() {
	mut keys := sort_keys([u64(5), 1, 9, 3, 3, 7, 0, 2, 8, 6, 4])
	heap_sort(mut keys, 0, keys.len)
	for i in 1 .. keys.len {
		assert !key_less(keys[i], keys[i - 1]), 'not ordered at ${i}'
	}
	// The same multiset of draws is still there.
	mut draws := keys.map(it.draw)
	draws.sort()
	assert draws == [0, 1, 2, 3, 3, 4, 5, 6, 7, 8, 9]
	// Zero and one element slices are left alone.
	mut empty := []SortKey{}
	heap_sort(mut empty, 0, 0)
	assert empty.len == 0
	mut single := sort_keys([u64(4)])
	heap_sort(mut single, 0, 1)
	assert single[0].pipeline_key == 4
}

fn test_heap_sort_only_sorts_the_requested_range() {
	mut keys := sort_keys([u64(9), 8, 4, 1])
	heap_sort(mut keys, 1, 3)
	assert keys[0].pipeline_key == 9
	assert keys[3].pipeline_key == 1
	assert keys[1].pipeline_key == 4
	assert keys[2].pipeline_key == 8
}
