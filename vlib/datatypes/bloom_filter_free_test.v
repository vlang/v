import datatypes

fn hash_number(n int) u32 {
	return u32(n)
}

fn test_free_each_bloom_filter_independently() {
	mut a := datatypes.new_bloom_filter_fast[int](hash_number)
	mut b := datatypes.new_bloom_filter[int](hash_number, 16384, 4)!
	a.add(7)
	b.add(7)
	b.add(8)
	combined := a.@union(b)!
	common := a.intersection(b)!
	// The results own separate tables and outlive both inputs.
	unsafe {
		a.free()
		b.free()
	}
	assert combined.exists(8)
	unsafe { combined.free() }
	assert common.exists(7)
	unsafe { common.free() }
}
