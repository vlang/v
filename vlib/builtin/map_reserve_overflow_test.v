module builtin

// test_reserve_growth_stops_before_the_metadata_table_overflows checks the
// growth bound that keeps map.reserve from wrapping its u32 even index and
// looping forever on an oversized request.
fn test_reserve_growth_stops_before_the_metadata_table_overflows() {
	// The metadata byte size must fit the u32 intermediate and the signed int
	// accepted by the allocator, whichever is smaller.
	max_meta_bytes := if u64(max_int) < u64(max_u32) { u64(max_int) } else { u64(max_u32) }
	max_slots := max_meta_bytes / u64(sizeof(u32))
	$if v3_backend ? {
		m := map[string]int{}
		data := m.data
		assert data.reserve_growth_fits(init_even_index)
		assert data.reserve_growth_fits(u32(0x1000))
		assert data.reserve_growth_fits(u32(max_slots / 4))
		assert !data.reserve_growth_fits(u32(max_slots / 2))
		// Near the top of the u32 index space the next doubling can no longer be
		// represented by the metadata table's byte size.
		assert !data.reserve_growth_fits(u32(0x1ffffffe))
		assert !data.reserve_growth_fits(u32(0xfffffffe))
	}
}

// test_reserve_growth_on_the_public_api exercises the reserve entry point
// without reaching into the layout of the backend the test is built with.
fn test_reserve_growth_on_the_public_api() {
	mut m := map[string]int{}
	m.reserve(1000)
	assert m.len == 0
	m['key'] = 1
	m.reserve(2000)
	assert m.len == 1
}
