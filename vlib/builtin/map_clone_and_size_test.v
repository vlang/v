fn test_empty_map_clones_remain_independently_writable_after_clear_and_delete() {
	for clear_all in [false, true] {
		mut original := map[string]int{}
		for i in 0 .. 2048 {
			original['key${i}'] = i
		}
		if clear_all {
			original.clear()
		} else {
			for i in 0 .. 2048 {
				original.delete('key${i}')
			}
		}
		mut copy := original.clone()
		assert original.len == 0 && copy.len == 0
		copy['copy'] = 17
		original['original'] = 23
		assert copy == {
			'copy': 17
		}
		assert original == {
			'original': 23
		}
		copy.delete('copy')
		assert copy.len == 0
		assert original['original'] == 23
	}
}

fn test_empty_integer_map_clone_retains_key_and_value_operations() {
	mut original := map[u64]string{}
	for i in 0 .. 1024 {
		original[u64(i)] = 'value${i}'
	}
	original.clear()
	mut copy := original.clone()
	copy[u64(1) << 40] = 'large key'
	assert copy[u64(1) << 40] == 'large key'
	assert original.len == 0
	copy.clear()
	copy[7] = 'reused'
	assert copy == {
		u64(7): 'reused'
	}
}

fn test_sparse_map_clone_keeps_live_entry_order_and_independent_writes() {
	mut original := map[string]int{}
	for i in 0 .. 2048 {
		original['key${i}'] = i
	}
	retained := [31, 777, 1023, 1987]
	for i in 0 .. 2048 {
		if i !in retained {
			original.delete('key${i}')
		}
	}
	mut copy := original.clone()
	assert copy.keys() == retained.map('key${it}')
	assert copy == original
	copy.delete('key777')
	copy['new'] = 9000
	original['key777'] = 42
	assert copy.keys() == ['key31', 'key1023', 'key1987', 'new']
	assert original.keys() == retained.map('key${it}')
	assert 'new' !in original
	assert copy['key1023'] == 1023
	assert original['key777'] == 42
}

fn test_reserved_sparse_map_clone_keeps_wide_integer_keys_and_reuses_storage() {
	mut original := map[u128]string{}
	original.reserve(32768)
	keys := [u128(1), u128(1) << 80, (u128(1) << 100) | 7]
	for i, key in keys {
		original[key] = 'value${i}'
	}
	mut copy := original.clone()
	assert copy == original
	assert copy.keys() == keys
	original.clear()
	for i, key in keys {
		assert copy[key] == 'value${i}'
	}
	copy.delete(keys[1])
	copy[keys[1] + 1] = 'appended'
	assert copy.keys() == [keys[0], keys[2], keys[1] + 1]
	assert original.len == 0
}

struct SharedKeyValue {
	n    int
	text string
}

fn test_map_clone_sharing_keys_copies_entries_and_keeps_writes_separate() {
	mut original := map[string]SharedKeyValue{}
	for i in 0 .. 1000 {
		original['key${i}'] = SharedKeyValue{i, 'v${i}'}
	}
	mut copy := map[string]SharedKeyValue{}
	unsafe { map_clone_sharing_keys(&copy, &original) }
	assert copy == original
	assert copy.keys() == original.keys()
	copy['new'] = SharedKeyValue{1, 'x'}
	copy.delete('key3')
	original['other'] = SharedKeyValue{2, 'y'}
	assert copy.len == 1000
	assert original.len == 1001
	assert 'key3' in original
	assert original['key3'].text == 'v3'
	assert 'new' !in original
	assert 'other' !in copy
	assert copy['key999'].text == 'v999'
	// Deleting from the copy must not free a key that the original still uses.
	for i in 0 .. 1000 {
		copy.delete('key${i}')
	}
	for i in 0 .. 1000 {
		assert original['key${i}'].n == i
	}
}

fn test_map_clone_sharing_keys_in_place_and_small_maps() {
	mut values := map[string]int{}
	values['a'] = 1
	values['b'] = 2
	unsafe { map_clone_sharing_keys(&values, &values) }
	values['c'] = 3
	values.delete('a')
	assert values.len == 2
	assert values['b'] == 2
	assert values.keys() == ['b', 'c']
	mut ints := map[int]string{}
	ints[7] = 'seven'
	mut ints_copy := map[int]string{}
	unsafe { map_clone_sharing_keys(&ints_copy, &ints) }
	ints_copy[8] = 'eight'
	assert ints.len == 1
	assert ints_copy[7] == 'seven'
	mut empty := map[string]int{}
	mut empty_copy := map[string]int{}
	unsafe { map_clone_sharing_keys(&empty_copy, &empty) }
	empty_copy['x'] = 1
	assert empty.len == 0
}

interface MapLength {
	len int
}

fn test_map_header_is_pointer_sized() {
	assert sizeof(map[int]int) == sizeof(voidptr)
}

fn test_map_len_interface_uses_map_data() {
	m := {
		'one': 1
		'two': 2
	}
	length := MapLength(m)
	assert length.len == 2
}

struct DenseArrayLayoutForTest {
	key_bytes   int
	value_bytes int
mut:
	cap         int
	len         int
	deletes     u32
	all_deleted &u8 = unsafe { nil }
	keys        &u8 = unsafe { nil }
	values      &u8 = unsafe { nil }
}

struct MapDataLayoutForTest {
	key_bytes   int
	value_bytes int
mut:
	even_index      u32
	cached_hashbits u8
	shift           u8
	key_values      DenseArrayLayoutForTest
	metas           &u32 = unsafe { nil }
	extra_metas     u32
	has_string_keys bool
	hash_fn         voidptr
	key_eq_fn       voidptr
	clone_fn        voidptr
	free_fn         voidptr
pub mut:
	count int
}

struct MapLayoutForTest {
mut:
	data &MapDataLayoutForTest = unsafe { nil }
}

@[unsafe]
fn test_map_delete_reclaims_dense_array_tail() {
	mut m := map[string]string{}
	raw := unsafe { (&MapLayoutForTest(&m)).data }
	// Establish backing storage before checking repeated insertion/deletion.
	m['first'] = 'first'
	m.delete('first')
	initial_cap := raw.key_values.cap
	for i in 0 .. 100 {
		key := i.str()
		m[key] = key
		m.delete(key)
		assert m.len == 0
		assert raw.key_values.len == 0
		assert raw.key_values.deletes == 0
		assert raw.key_values.cap == initial_cap
		assert raw.key_values.all_deleted == unsafe { nil }
	}
}

fn test_map_delete_clears_value_storage_without_freeing_shared_values() {
	value := 'retained by the caller'.clone()
	mut m := {
		'first':  value
		'middle': value
		'last':   value
	}
	// Inspect the backing bytes so the test does not depend on conservative GC timing.
	raw := unsafe { (&MapLayoutForTest(&m)).data }
	for index in [1, 2, 0] {
		key := ['first', 'middle', 'last'][index]
		m.delete(key)
		for byte in 0 .. raw.value_bytes {
			assert unsafe { raw.key_values.values[index * raw.value_bytes + byte] } == 0
		}
		assert value == 'retained by the caller'
		for other_key, other_value in m {
			assert other_key != key
			assert other_value == value
		}
	}
	assert m.len == 0
	m['reused'] = value
	assert m['reused'] == value
}

@[unsafe]
fn test_empty_map_defers_storage_until_first_write() {
	// Use pointer-containing keys and values so this exercises the regular map
	// initializer. Under gcboehm_opt, pointer-free storage uses eager no-scan
	// allocations by design.
	mut m := map[string]string{}
	raw := unsafe { (&MapLayoutForTest(&m)).data }
	assert raw.metas == unsafe { nil }
	assert raw.key_values.keys == unsafe { nil }
	assert raw.key_values.values == unsafe { nil }
	assert m['absent'] == ''
	assert 'absent' !in m
	assert m.keys().len == 0
	assert m.values().len == 0
	m.delete('absent')
	m.clear()
	m.reserve(0)
	mut copy := m.clone()
	assert raw.metas == unsafe { nil }
	copy['copy'] += '2'
	assert copy == {
		'copy': '2'
	}
	assert m.len == 0
	m['original'] += '1'
	assert m == {
		'original': '1'
	}
	assert copy == {
		'copy': '2'
	}
	assert raw.metas != unsafe { nil }
	unsafe { copy.free() }
	m.clear()
	m['reused'] = '3'
	assert m == {
		'reused': '3'
	}
	unsafe { m.free() }
	mut empty := map[string]string{}
	unsafe { empty.free() }
}

fn test_lazy_map_small_reservations_and_nested_first_writes() {
	for n in [0, 1, 2, 7, 8, 9, 100] {
		mut m := map[int]int{}
		m.reserve(u32(n))
		for i in 0 .. 100 {
			m[i] += i + 1
		}
		for i in 0 .. 100 {
			assert m[i] == i + 1
		}
		mut copy := m.clone()
		m.clear()
		assert copy.len == 100
		copy[0]++
		assert copy[0] == 2
		assert m.len == 0
	}
	mut arrays := map[string][]int{}
	arrays['new'] << 1
	arrays['new'] << 2
	assert arrays['new'] == [1, 2]
	mut nested := map[string]map[string]int{}
	nested['outer']['inner'] = 1
	assert nested['outer']['inner'] == 1
}

fn test_map_reserve_preallocates_dense_array() {
	mut m := map[string]int{}
	raw := unsafe { (&MapLayoutForTest(&m)).data }
	m.reserve(1000)
	assert raw.key_values.cap >= 1000
	keys := raw.key_values.keys
	values := raw.key_values.values
	for i in 0 .. 1000 {
		m[i.str()] = i
	}
	assert raw.key_values.keys == keys
	assert raw.key_values.values == values
}

fn test_empty_map_reserve_matches_populated_map_hash_state() {
	// The largest reservation crosses the cached-hash-bit rollover.
	for n in [32, 1024, 1_000_000] {
		mut empty := map[int]int{}
		mut populated := {
			-1: 42
		}
		empty.reserve(u32(n))
		populated.reserve(u32(n))
		e := unsafe { (&MapLayoutForTest(&empty)).data }
		p := unsafe { (&MapLayoutForTest(&populated)).data }
		assert e.even_index == p.even_index
		assert e.cached_hashbits == p.cached_hashbits
		assert e.shift == p.shift
		reserved_index := e.even_index
		for i in 0 .. n {
			empty[i] = i * 3
		}
		// Collision tails may grow without rehashing the reserved buckets.
		assert e.even_index == reserved_index
		for i in 0 .. n {
			assert empty[i] == i * 3
		}
		if n < 1_000_000 {
			for i in n .. n * 2 {
				empty[i] = i * 3
			}
			for i in 0 .. n * 2 {
				assert empty[i] == i * 3
			}
		}
		unsafe {
			empty.free()
			populated.free()
		}
	}
}

fn test_empty_map_reserve_after_deletion_and_clear() {
	mut m := {
		'old': 1
	}
	m.delete('old')
	m.reserve(1024)
	m['new'] = 2
	assert m == {
		'new': 2
	}
	m.clear()
	m.reserve(2048)
	m['cleared'] = 3
	assert m == {
		'cleared': 3
	}
	m.reserve(0)
	m['next'] = 4
	assert m.keys() == ['cleared', 'next']
}

fn test_small_map_reservations_survive_growth_and_deleted_slots() {
	for capacity in [1, 2, 3, 5, 7, 8, 9] {
		mut values := map[int]int{}
		values.reserve(u32(capacity))
		for key in 0 .. 32 {
			values[key] = key * 3
		}
		for key in 0 .. 16 {
			values.delete(key)
		}
		values.reserve(64)
		for key in 32 .. 80 {
			values[key] = key * 3
		}
		assert values.len == 64
		for key in 16 .. 80 {
			assert values[key] == key * 3
		}
	}
}
