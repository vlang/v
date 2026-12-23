module arm64

// sha256_hex hashes data with the backend's own SHA-256 and formats the digest.
fn sha256_hex(data []u8) string {
	mut digest := []u8{len: 32}
	sha256_hash(data.data, data.len, digest.data)
	mut text := ''
	for byte in digest {
		text += '${byte:02x}'
	}
	return text
}

fn test_sha256_hash_matches_reference_digests() {
	// The published SHA-256 digests of these inputs.
	abc := 'ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad'
	v := 'de5a6f78116eca62d7fc5ce159d23ae6b889b365a1739ad2cf36f925a140d0cc'
	empty := 'e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855'
	assert sha256_hex('abc'.bytes()) == abc
	assert sha256_hex('V'.bytes()) == v
	assert sha256_hex(''.bytes()) == empty
}

fn test_sha256_hash_pads_every_block_boundary() {
	// Reference digests of 'a' repeated n times (a standard SHA-256
	// implementation, not this one). 55 is the last length whose padding
	// fits in the same block, 56 forces a second one, 64 and 128 are whole
	// blocks, and 100 leaves a partial block.
	lengths := [55, 56, 64, 100, 128]
	wanted := [
		'9f4390f8d30c2dd92ec9f095b65e2b9ae9b0a925a5258e241c9f1e910f734318',
		'b35439a4ac6f0948b6d6f9e3c6af0f5f590ce20f1bde7090ef7970686ec6738a',
		'ffe054fe7ae0cb6dc65c3af9b61d5209f439851db43d0ba5997337df154668eb',
		'2816597888e4a0d3a36b82b83316ab32680eb8f00f8cd3b904d681246d285a0e',
		'6836cf13bac400e9105071cd6af47084dfacad4e5e302c94bfed24e013afb73e',
	]
	for i, n in lengths {
		assert sha256_hex('a'.repeat(n).bytes()) == wanted[i], 'length ${n}'
	}
}

fn test_uleb128_int_short_forms() {
	linker := Linker.new(MachOObject.new())
	assert linker.encode_uleb128_int(0) == [u8(0)]
	assert linker.encode_uleb128_int(0x7f) == [u8(0x7f)]
	assert linker.encode_uleb128_int(0x80) == [u8(0x80), 0x01]
	assert linker.encode_uleb128_int(0x3fff) == [u8(0xff), 0x7f]
	assert linker.encode_uleb128_int(0x4000) == [u8(0x80), 0x80, 0x01]
	assert linker.encode_uleb128_int(0x1fffff) == [u8(0xff), 0xff, 0x7f]
	// Past the inlined range the general encoder is used.
	assert linker.encode_uleb128_int(0x200000) == [u8(0x80), 0x80, 0x80, 0x01]
}

fn test_big_endian_and_offset_writers() {
	mut be32 := []u8{}
	write_u32_be(mut be32, 0x01020304)
	assert be32 == [u8(1), 2, 3, 4]
	mut be64 := []u8{}
	write_u64_be(mut be64, 0x0102030405060708)
	assert be64 == [u8(1), 2, 3, 4, 5, 6, 7, 8]
	mut data := []u8{len: 12}
	write_u32_le_at(mut data, 4, 0x0A0B0C0D)
	assert data[4..8] == [u8(0x0D), 0x0C, 0x0B, 0x0A]
	write_u64_le_at(mut data, 4, 0x0102030405060708)
	assert data[4..12] == [u8(8), 7, 6, 5, 4, 3, 2, 1]
	assert data[..4] == [u8(0), 0, 0, 0]
}
