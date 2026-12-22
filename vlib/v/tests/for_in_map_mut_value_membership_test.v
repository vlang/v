// https://github.com/vlang/v/issues/35321
// The `mut` value of a map for-in is stored as a pointer. Reading it as a value
// already dereferences that storage, so `in` must not dereference it again.
fn test_in_on_mut_map_loop_value_array() {
	mut m := map[int][]string{}
	m[0] = ['a']
	for _, mut codes in m {
		if 'b' !in codes {
			codes << 'b'
		}
	}
	assert m[0] == ['a', 'b']
}

fn test_in_on_pointer_to_array_still_reads_the_pointee() {
	a := [1, 2, 3]
	p := &a
	assert 2 in p
	assert 4 !in p
}
