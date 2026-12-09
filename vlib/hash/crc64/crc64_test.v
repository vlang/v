import hash.crc64

const ecma_crc = crc64.new(crc64.ecma)

@[inline]
fn crc64_fixture_bytes(text string) []u8 {
	// The checksum functions only read this view of the fixture.
	return unsafe { text.str.vbytes(text.len) }
}

fn test_crc64_basic() {
	b1 := crc64_fixture_bytes('testing crc64')
	sum1 := crc64.sum(b1)
	// Verify it's not zero for non-empty input
	assert sum1 != u64(0)

	b2 := crc64_fixture_bytes('testing crc64 again')
	sum2 := ecma_crc.checksum(b2)
	// Different input should yield different checksum (with high probability)
	assert sum2 != sum1
}

fn test_crc64_empty() {
	empty := ''.bytes()
	assert crc64.sum(empty) == u64(0)

	assert ecma_crc.checksum(empty) == u64(0)
}

fn test_crc64_single_byte() {
	a := crc64_fixture_bytes('a')
	sum_a := ecma_crc.checksum(a)
	assert sum_a != u64(0)

	b := crc64_fixture_bytes('b')
	sum_b := ecma_crc.checksum(b)
	assert sum_b != sum_a
}

fn test_crc64_roundtrip_known_vector() {
	// Standard test vector: "123456789"
	data := crc64_fixture_bytes('123456789')
	result := ecma_crc.checksum(data)
	// CRC-64-ECMA-182 check value
	assert result == u64(0x6c40df5f0b497347)

	// Verify consistency
	assert crc64.sum(data) == result
	assert crc64.sum_with_poly(crc64.ecma, data) == result
}

fn test_crc64_binary_input() {
	// Test with all byte values
	data := [u8(0), 1, 2, 255, 128, 42, 0x00, 0xff]
	result := ecma_crc.checksum(data)
	assert result != u64(0)
}

fn test_crc64_update() {
	data := crc64_fixture_bytes('123456789')
	part1 := data[..4]
	part2 := data[4..]

	mut acc := u64(0)
	acc = ecma_crc.update(acc, part1)
	acc = ecma_crc.update(acc, part2)

	assert acc == ecma_crc.checksum(data)
}

fn test_crc64_streaming_chunk_sizes() {
	text := 'streaming data block '.repeat(64)
	data := crc64_fixture_bytes(text)
	expected := ecma_crc.checksum(data)

	for chunk_size in [1, 2, 3, 5, 7, 16, 31, 64, 128]! {
		mut state := u64(0)
		mut start := 0
		for start < data.len {
			end := if start + chunk_size < data.len { start + chunk_size } else { data.len }
			state = ecma_crc.update_state(state, data[start..end])
			start = end
		}
		assert state == expected
	}
}

fn test_crc64_update_state() {
	data := crc64_fixture_bytes('stateful streaming')
	part1 := data[..5]
	part2 := data[5..]

	mut state := u64(0)
	state = ecma_crc.update_state(state, part1)
	state = ecma_crc.update_state(state, part2)

	assert state == ecma_crc.checksum(data)
}

fn test_crc64_sum_with_poly() {
	data := 'variant helper'.bytes()
	assert ecma_crc.checksum(data) == crc64.sum_with_poly(crc64.ecma, data)
	assert crc64.sum(data) == crc64.sum_with_poly(crc64.ecma, data)
}

fn test_crc64_sum_with_poly_custom() {
	data := 'custom poly checksum'.bytes()
	// Use a different polynomial to verify custom path
	poly := u64(0xa6fd4db2ef0b0da9)

	assert crc64.sum_with_poly(poly, data) == crc64.new(poly).checksum(data)
}

fn test_crc64_large_input() {
	// Test with large repetitive data
	text := 'large repetitive input '.repeat(1000)
	large_data := crc64_fixture_bytes(text)
	result := ecma_crc.checksum(large_data)
	assert result != u64(0)

	// Verify consistency with streaming
	mut state := u64(0)
	for i := 0; i < large_data.len; i += 512 {
		end := if i + 512 < large_data.len { i + 512 } else { large_data.len }
		state = ecma_crc.update_state(state, large_data[i..end])
	}
	assert state == result
}

fn test_crc64_all_bytes() {
	// Create data with all possible byte values
	all_byte_values := [256]u8{init: u8(index)}
	// Both checksum calls read the fixed array through this view.
	all_bytes := unsafe { (&all_byte_values[0]).vbytes(all_byte_values.len) }
	result := ecma_crc.checksum(all_bytes)
	assert result != u64(0)

	// Verify it's consistent
	assert crc64.sum(all_bytes) == result
}

fn test_crc64_deterministic() {
	data := 'deterministic test'.bytes()

	result1 := ecma_crc.checksum(data)
	result2 := ecma_crc.checksum(data)
	result3 := crc64.sum(data)

	assert result1 == result2
	assert result1 == result3
}

fn test_crc64_prefix_sensitivity() {
	// Verify that different prefixes produce different results
	base := crc64_fixture_bytes('test')

	sum_base := ecma_crc.checksum(base)
	sum_t := ecma_crc.checksum(crc64_fixture_bytes('test_extended'))
	sum_prefix := ecma_crc.checksum(crc64_fixture_bytes('prefix_test'))

	assert sum_base != sum_t
	assert sum_base != sum_prefix
	assert sum_t != sum_prefix
}

fn test_crc64_consistency_across_polys() {
	// If only one poly is defined, at least verify the path works
	data := crc64_fixture_bytes('poly path test')
	direct := crc64.sum(data)
	via_poly := crc64.sum_with_poly(crc64.ecma, data)
	via_table := ecma_crc.checksum(data)

	assert direct == via_poly
	assert direct == via_table
}
