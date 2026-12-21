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

fn static_cache_alias() &StaticCache {
	// Returning the static through a pointer alias must not copy it to the heap.
	unsafe {
		mut static cache := StaticCache{}
		cache.count++
		p := &cache
		return p
	}
}

fn test_static_struct_keeps_its_address_when_returned_through_an_alias() {
	first := static_cache_alias()
	second := static_cache_alias()
	assert voidptr(first) == voidptr(second)
	assert first.count == 2
}

fn static_counter_alias_copy() &int {
	unsafe {
		mut static counter := 10
		counter++
		p := &counter
		q := p
		return q
	}
}

fn test_static_int_keeps_its_address_when_returned_through_an_alias_copy() {
	first := static_counter_alias_copy()
	second := static_counter_alias_copy()
	assert voidptr(first) == voidptr(second)
	assert *first == 12
}

fn local_cache_alias() &StaticCache {
	mut cache := StaticCache{}
	p := &cache
	cache.count = 7
	return p
}

fn test_local_struct_returned_through_an_alias_is_still_heap_copied() {
	first := local_cache_alias()
	second := local_cache_alias()
	assert voidptr(first) != voidptr(second)
	assert first.count == 7
}
