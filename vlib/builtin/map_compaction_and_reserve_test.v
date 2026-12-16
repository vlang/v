module builtin

fn dense_for_compaction_test(m &map) &DenseArray {
	$for field in map.fields {
		$if field.name == 'data' {
			return &m.data.key_values
		}
		$if field.name == 'key_values' {
			return &m.key_values
		}
	}
	panic('map has no dense storage')
}

fn check_compacted_keys(d &DenseArray, expected []u16) {
	mut next := 0
	for i in 0 .. d.len {
		key := unsafe { *(&u16(d.key(i))) }
		if d.has_index(i) {
			assert key == expected[next]
			next++
		} else {
			assert key == 0
		}
	}
	assert next == expected.len
}

fn test_grown_map_reclaims_dense_storage_across_partial_deletion_and_repopulation() {
	// Specify a zero-byte value explicitly; C backends can give an empty V
	// struct a one-byte representation. The one-byte value sentinel must survive.
	count := 4097
	mut m := new_map(2, 0, map_hash_int_2, map_eq_int_2, map_clone_int_2, map_free_nop)
	defer { unsafe { m.free() } }
	mut order := []u16{cap: count}
	value := u8(0)
	for i in 0 .. count {
		key := u16(i)
		m.set(&key, &value)
		order << key
	}
	d := dense_for_compaction_test(&m)
	initial_cap := d.cap
	for cycle in 0 .. 8 {
		start_cap := d.cap
		mut kept := []u16{cap: count}
		mut removed := []u16{cap: count}
		for key in order {
			if (int(key) + cycle) % 4 == 0 {
				kept << key
			} else {
				unsafe { m.delete(&key) }
				removed << key
			}
		}
		assert d.cap < start_cap
		assert d.cap >= kept.len
		check_compacted_keys(d, kept)
		for i in d.len .. d.cap {
			assert unsafe { *(&u16(d.key(i))) } == 0
		}
		for i in 0 .. count {
			key := u16(i)
			assert m.exists(&key) == ((i + cycle) % 4 == 0)
		}
		for i := removed.len - 1; i >= 0; i-- {
			key := removed[i]
			m.set(&key, &value)
			kept << key
		}
		check_compacted_keys(d, kept)
		assert d.cap <= 2 * initial_cap
		order = kept.clone()
	}
}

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
