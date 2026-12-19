import hash.fnv1a

struct StrPair {
mut:
	left  u32
	right u32
}

struct MixedBytes {
mut:
	flag  bool
	count int
	tail  [3]u8
}

@[inline]
fn fnv1a_entry_bytes(text string) []u8 {
	// The hash functions only read this view of the fixture.
	return unsafe { text.str.vbytes(text.len) }
}

fn test_fnv1a_string_and_byte_entry_points_agree() {
	for text in ['', 'a', 'apple', 'The quick brown fox', 'héllo wörld'] {
		data := fnv1a_entry_bytes(text)
		assert fnv1a.sum32_string(text) == fnv1a.sum32(data)
		assert unsafe { fnv1a.sum32_bytes(text.str, text.len) } == fnv1a.sum32(data)
		assert fnv1a.sum64_string(text) == fnv1a.sum64(data)
		assert unsafe { fnv1a.sum64_bytes(text.str, text.len) } == fnv1a.sum64(data)
	}
}

fn test_fnv1a_string_golden_values() {
	// The same known answers as fnv1a_test.v, which skips these entry points
	// on Windows, so they are pinned on every platform here.
	text := 'apple'
	assert fnv1a.sum32_string(text) == u32(0x10bc2abf)
	assert fnv1a.sum64_string(text) == u64(0xf74a62a458befdbf)
	assert unsafe { fnv1a.sum32_bytes(text.str, text.len) } == u32(0x10bc2abf)
	assert unsafe { fnv1a.sum64_bytes(text.str, text.len) } == u64(0xf74a62a458befdbf)
}

fn test_fnv1a_struct_hash_matches_its_bytes() {
	mut pair := StrPair{
		left:  0x01234567
		right: 0x89abcdef
	}
	// Both functions read the same in-memory representation of the struct.
	assert fnv1a.sum32_struct(pair) == unsafe {
		fnv1a.sum32_bytes(&u8(&pair), int(sizeof(StrPair)))
	}
	assert fnv1a.sum64_struct(pair) == unsafe {
		fnv1a.sum64_bytes(&u8(&pair), int(sizeof(StrPair)))
	}

	// MixedBytes has padding after `flag` and `tail`, and the struct hashes
	// read it. A struct literal leaves padding uninitialized (MemorySanitizer
	// reports it), so zero the whole value before setting the fields.
	mut mixed := MixedBytes{}
	unsafe { vmemset(&mixed, 0, int(sizeof(MixedBytes))) }
	mixed.flag = true
	mixed.count = -7
	mixed.tail[2] = 9
	assert fnv1a.sum32_struct(mixed) == unsafe {
		fnv1a.sum32_bytes(&u8(&mixed), int(sizeof(MixedBytes)))
	}
	assert fnv1a.sum64_struct(mixed) == unsafe {
		fnv1a.sum64_bytes(&u8(&mixed), int(sizeof(MixedBytes)))
	}

	before32 := fnv1a.sum32_struct(pair)
	before64 := fnv1a.sum64_struct(pair)
	pair.left = 0
	assert fnv1a.sum32_struct(pair) != before32
	assert fnv1a.sum64_struct(pair) != before64
}
