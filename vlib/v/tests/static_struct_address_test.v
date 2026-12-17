struct StaticCache {
mut:
	count int
}

fn count_static_cache() &StaticCache {
	// The reference points to storage that lasts for the whole program.
	unsafe {
		mut static cache := StaticCache{}
		cache.count++
		return &cache
	}
}

fn test_static_struct_keeps_its_address_when_returned() {
	first := count_static_cache()
	second := count_static_cache()
	assert voidptr(first) == voidptr(second)
	assert first.count == 2
}

fn static_cache_field() &int {
	// The field belongs to the static struct, which outlives this call.
	unsafe {
		mut static cache := StaticCache{ count: 3 }
		cache.count++
		return &cache.count
	}
}

fn test_static_struct_field_keeps_its_address_when_returned() {
	first := static_cache_field()
	second := static_cache_field()
	assert voidptr(first) == voidptr(second)
	assert *first == 5
}
