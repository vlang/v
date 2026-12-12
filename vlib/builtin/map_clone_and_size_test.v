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
