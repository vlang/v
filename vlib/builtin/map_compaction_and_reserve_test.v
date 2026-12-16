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

struct EmptyMapValue {}

fn test_empty_map_values_survive_growth_reserve_and_deletion() {
	mut values := map[string]EmptyMapValue{}
	for i in 0 .. 100 {
		values['key${i}'] = EmptyMapValue{}
	}
	values.reserve(512)
	for i in 100 .. 512 {
		values['key${i}'] = EmptyMapValue{}
	}
	assert values.len == 512
	mut copy := values.clone()
	for i in 0 .. 512 {
		assert 'key${i}' in values
		assert 'key${i}' in copy
		if i % 2 == 0 {
			values.delete('key${i}')
		}
	}
	assert values.len == 256
	assert copy.len == 512
	copy.reserve(1024)
	copy['only in clone'] = EmptyMapValue{}
	assert copy.len == 513
	assert 'only in clone' !in values
	for i in 0 .. 512 {
		assert ('key${i}' in values) == (i % 2 != 0)
	}
	values.clear()
	values.reserve(1024)
	values['reused'] = EmptyMapValue{}
	assert values.len == 1
	assert 'reused' in values
}

fn test_dense_array_zero_value_size_with_every_c_compiler() {
	// TinyCC assigns empty structs one byte, so exercise zero-sized storage explicitly too.
	// Use the fields common to both map backends; their private constructors differ.
	// The buffers cover all initial keys and one byte for the zero-sized values.
	mut dense := DenseArray{
		key_bytes:   int(sizeof(int))
		value_bytes: 0
		cap:         8
		keys:        unsafe { malloc(8 * int(sizeof(int))) }
		values:      unsafe { malloc(1) }
	}
	// DenseArray stores raw key bytes; fill and inspect its integer slots directly.
	for i in 0 .. 100 {
		index := dense.expand()
		unsafe {
			*(&int(dense.key(index))) = i
		}
	}
	dense.reserve(512)
	for i in 100 .. 512 {
		index := dense.expand()
		unsafe {
			*(&int(dense.key(index))) = i
		}
	}
	assert dense.len == 512
	for i in 0 .. 512 {
		assert unsafe { *(&int(dense.key(i))) } == i
		assert !isnil(dense.value(i))
	}
}

fn test_integer_hash_mixes_high_bits_with_every_c_compiler() {
	keys := [u64(0), 1, u64(1) << 32, u64(1) << 44, u64(1) << 63, u64(0xffffffffffffffff)]
	hashes := [u64(0xbc956e8ecb2e6e19), 0x030f406543ebc24d, 0x25d2c2d96b9881fd, 0x8a487489aaf8d7a5,
		0x4c52593c8f813c32, 0xbbadee89d92e665d]
	for i, key in keys {
		assert map_hash_int_8(&key) == hashes[i]
	}
	mut buckets := []int{len: 256}
	for i in u64(0) .. 65536 {
		key := i << 44
		buckets[int(map_hash_int_8(&key) & 255)]++
	}
	for count in buckets {
		assert count > 128 && count < 512
	}
}

fn test_map_u64_keys_that_differ_only_in_high_bits() {
	mut values := map[u64]int{}
	for i in u64(0) .. 200000 {
		values[i << 44] = int(i)
	}
	assert values.len == 200000
	for i in u64(0) .. 200000 {
		assert values[i << 44] == int(i)
		assert i << 44 in values
	}
	for i in u64(0) .. 200000 {
		if i % 2 == 0 {
			values.delete(i << 44)
		}
	}
	assert values.len == 100000
	for i in u64(0) .. 200000 {
		assert (i << 44 in values) == (i % 2 != 0)
	}
}

fn test_map_f64_keys_with_many_zero_low_bits() {
	mut values := map[f64]int{}
	for i in 0 .. 200000 {
		values[f64(i)] = i
	}
	assert values.len == 200000
	for i in 0 .. 200000 {
		assert values[f64(i)] == i
		assert f64(i) in values
	}
}

fn test_integer_hash_keeps_both_halves_when_one_half_matches_the_seed() {
	for fixed_low in [false, true] {
		mut buckets := []int{len: 256}
		for i in u64(0) .. 65536 {
			key := if fixed_low {
				[u64(0x2d358dccaa6c78a5), i]!
			} else {
				[i, u64(0x8bb84b93962eacc9)]!
			}
			buckets[int(map_hash_int_16(&key) & 255)]++
		}
		for count in buckets {
			assert count > 128 && count < 512
		}
	}
}

fn test_map_u128_keys_with_one_half_matching_the_hash_seed() {
	for fixed_low in [false, true] {
		mut values := map[u128]int{}
		for i in 0 .. 2048 {
			key := hash_seed_map_key(fixed_low, i)
			values[key] = i
		}
		assert values.len == 2048
		for i in 0 .. 2048 {
			key := hash_seed_map_key(fixed_low, i)
			assert key in values
			assert values[key] == i
			if i % 2 == 0 {
				values.delete(key)
			}
		}
		assert values.len == 1024
		for i in 0 .. 2048 {
			key := hash_seed_map_key(fixed_low, i)
			assert (key in values) == (i % 2 != 0)
		}
	}
}

fn hash_seed_map_key(fixed_low bool, i int) u128 {
	return if fixed_low {
		(u128(i) << 64) | u128(0x2d358dccaa6c78a5)
	} else {
		(u128(0x8bb84b93962eacc9) << 64) | u128(i)
	}
}

fn map_shift_test_hash(key voidptr) u64 {
	return unsafe { *&u64(key) }
}

fn test_map_hash_shift_mask_preserves_all_in_range_shifts() {
	$if v3_backend ? {
		mut state := VMapData{
			even_index: 0x7ffffffe
			hash_fn:    map_shift_test_hash
			metas:      unsafe { nil }
		}
		for shift in 0 .. 64 {
			state.shift = u8(shift)
			for key in [u64(0), 1, 0x8000000000000000, 0xffffffffffffffff, 0x123456789abcdef0] {
				index, meta := state.key_to_index(&key)
				assert index == u32(key & 0x7ffffffe)
				assert meta == u32(((key >> shift) & hash_mask) | probe_inc)
			}
			mut key := u64(0x9e3779b97f4a7c15)
			for _ in 0 .. 1024 {
				// Xorshift visits mixed high and low bits without overflowing arithmetic.
				key ^= key << 13
				key ^= key >> 7
				key ^= key << 17
				index, meta := state.key_to_index(&key)
				assert index == u32(key & 0x7ffffffe)
				assert meta == u32(((key >> shift) & hash_mask) | probe_inc)
			}
		}
	}
}

fn test_map_hash_shift_stays_within_hash_until_index_exhausted() {
	// Model the growth recurrence without allocating exponentially large tables.
	mut even_index := u64(init_even_index)
	mut cached := max_cached_hashbits
	mut shift := init_log_capicity
	mut expansions := 0
	for {
		assert even_index <= 0xfffffffe
		assert shift == init_log_capicity || shift == init_log_capicity + max_cached_hashbits
		assert shift < 64
		next := ((even_index + 2) << 1) - 2
		if next > 0xfffffffe {
			break
		}
		even_index = next
		if cached == 0 {
			shift += max_cached_hashbits
			cached = max_cached_hashbits
		} else {
			cached--
		}
		expansions++
	}
	assert expansions == 27
	assert shift == 21
}
