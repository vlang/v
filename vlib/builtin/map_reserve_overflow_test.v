module builtin

// test_reserve_growth_stops_before_the_metadata_table_overflows checks the
// growth bound that keeps map.reserve from wrapping its u32 even index and
// looping forever on an oversized request.
fn test_reserve_growth_stops_before_the_metadata_table_overflows() {
	m := map[string]int{}
	data := m.data
	assert data.reserve_growth_fits(init_even_index)
	assert data.reserve_growth_fits(u32(0x1000))
	// Near the top of the u32 index space the next doubling can no longer be
	// represented by the metadata table's u32 byte size.
	assert !data.reserve_growth_fits(u32(0x1ffffffe))
	assert !data.reserve_growth_fits(u32(0xfffffffe))
}
