// Every integer key width must dispatch to the matching hash/eq/clone helpers
// in map_enum_fn; setting, iterating and cloning such maps is what calls them.
module builtin

fn test_map_enum_fn_u8_keys() {
	mut m := map[u8]int{}
	m[u8(1)] = 11
	m[u8(2)] = 22
	assert m[u8(1)] == 11
	mut sum := 0
	for _, v in m {
		sum += v
	}
	assert sum == 33
	cloned := m.clone()
	assert cloned[u8(2)] == 22
}

fn test_map_enum_fn_u16_keys() {
	mut m := map[u16]int{}
	m[u16(1)] = 1
	m[u16(2)] = 2
	mut sum := 0
	for _, v in m {
		sum += v
	}
	assert sum == 3
	assert m.clone()[u16(1)] == 1
}

fn test_map_enum_fn_u32_keys() {
	mut m := map[u32]int{}
	m[u32(1)] = 1
	m[u32(2)] = 2
	mut sum := 0
	for _, v in m {
		sum += v
	}
	assert sum == 3
	assert m.clone()[u32(2)] == 2
}

fn test_map_enum_fn_u64_keys() {
	mut m := map[u64]int{}
	m[u64(1)] = 1
	m[u64(2)] = 2
	mut sum := 0
	for _, v in m {
		sum += v
	}
	assert sum == 3
	assert m.clone()[u64(1)] == 1
}

fn test_map_enum_fn_u128_keys() {
	mut m := map[u128]int{}
	m[u128(1)] = 1
	m[u128(2)] = 2
	mut sum := 0
	for _, v in m {
		sum += v
	}
	assert sum == 3
	assert m.clone()[u128(2)] == 2
}
