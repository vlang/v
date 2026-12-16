module sha3

fn test_api_call() {
	input := 'abc'.bytes()

	// Digest generation
	mut digest_224 := new_digest(rate_224, size_224)!
	mut digest_256 := new_digest(rate_256, size_256)!
	mut digest_384 := new_digest(rate_384, size_384)!
	mut digest_512 := new_digest(rate_512, size_512)!
	mut digest_keccak_224 := new_digest(rate_224, size_224, padding: .keccak)!
	mut digest_keccak_256 := new_digest(rate_256, size_256, padding: .keccak)!
	mut digest_keccak_384 := new_digest(rate_384, size_384, padding: .keccak)!
	mut digest_keccak_512 := new_digest(rate_512, size_512, padding: .keccak)!

	// Result should be same as shortened version
	assert digest_224 == new224()!
	assert digest_256 == new256()!
	assert digest_384 == new384()!
	assert digest_512 == new512()!
	assert digest_keccak_256 == new256keccak()!
	assert digest_keccak_512 == new512keccak()!

	// Should not panic
	digest_224.write(input)!
	digest_256.write(input)!
	digest_384.write(input)!
	digest_512.write(input)!
	digest_keccak_224.write(input)!
	digest_keccak_256.write(input)!
	digest_keccak_384.write(input)!
	digest_keccak_512.write(input)!

	// Result should be same as shortened version
	assert digest_224.checksum() == sum224(input)
	assert digest_256.checksum() == sum256(input)
	assert digest_384.checksum() == sum384(input)
	assert digest_512.checksum() == sum512(input)
	assert digest_keccak_224.checksum().len == size_224
	assert digest_keccak_256.checksum() == keccak256(input)
	assert digest_keccak_384.checksum().len == size_384
	assert digest_keccak_512.checksum() == keccak512(input)

	for size in 1 .. 65 {
		// Digest generation
		mut digest_xof_128 := new_digest(xof_rate_128, size, padding: .xof)!
		mut digest_xof_256 := new_digest(xof_rate_256, size, padding: .xof)!

		// Result should be same as shortened version
		assert digest_xof_128 == new_xof_digest(xof_rate_128, size)!
		assert digest_xof_256 == new_xof_digest(xof_rate_256, size)!
		assert digest_xof_128 == new128xof(size)!
		assert digest_xof_256 == new256xof(size)!

		// Should not panic
		digest_xof_128.write(input)!
		digest_xof_256.write(input)!
	}

	// Should be AbsorptionRateError
	if _ := new_digest(rate_224, size_256) {
		assert false, 'new_digest(sha3.rate_224, sha3.size_256) should be error'
	}
	if _ := new_digest(rate_224, size_256, padding: .keccak) {
		assert false, 'new_digest(sha3.rate_224, sha3.size_256, padding: .keccak) should be error'
	}
	if _ := new_digest(0, size_256) {
		assert false, 'new_digest(0, sha3.size_256) should be error'
	}
	if _ := new_digest(0, size_256, padding: .keccak) {
		assert false, 'new_digest(0, sha3.size_256, padding: .keccak) should be error'
	}

	// Should be HashSizeError
	if _ := new_digest(rate_256, -1) {
		assert false, 'new_digest(sha3.rate_256, -1) should be error'
	}
	if _ := new_digest(rate_256, -1, padding: .keccak) {
		assert false, 'new_digest(sha3.rate_256, -1, padding: .keccak) should be error'
	}
	if _ := new_digest(rate_256, 100) {
		assert false, 'new_digest(sha3.rate_256, -1) should be error'
	}
	if _ := new_digest(rate_256, 100, padding: .keccak) {
		assert false, 'new_digest(sha3.rate_256, -1, padding: .keccak) should be error'
	}

	// Should be XOFSizeError
	if _ := new128xof(-1) {
		assert false, 'new128xof(-1) should be error'
	}
	if _ := new256xof(-1) {
		assert false, 'new256xof(-1) should be error'
	}
	// Shoud be XOFRateError
	if _ := new_xof_digest(0, size_256) {
		assert false, 'new_xof_digest(0, sha3.size_256) should be error'
	}
}

fn test_digest_hashes_a_second_message() {
	abc := 'abc'.bytes()
	xyz := 'xyz'.bytes()
	ab := abc[..2]
	expected_abc := sum256(abc)
	// a checksum must leave the digest reusable: the next message hashes
	// on its own, and further writes do not panic
	mut d := new256() or { panic(err) }
	d.write(abc) or { panic(err) }
	assert d.checksum() == expected_abc
	d.write(xyz) or { panic(err) }
	assert d.checksum() == sum256(xyz)
	d.write(ab[..1]) or { panic(err) }
	d.write(ab[1..]) or { panic(err) }
	assert d.checksum() == sum256(ab)
	// reset restores the initial state explicitly too
	d.write(abc) or { panic(err) }
	d.reset()
	d.write(abc) or { panic(err) }
	assert d.checksum() == expected_abc
}

fn test_digest_reset_boundaries_and_variants() {
	input := []u8{len: rate_224 * 3 + 1, init: u8(index)}
	discard := 'discard'.bytes()
	for size, rate in {
		size_224: rate_224
		size_256: rate_256
		size_384: rate_384
		size_512: rate_512
	} {
		for padding in [Padding.sha3, .keccak] {
			mut d := new_digest(rate, size, padding: padding)!
			for length in [0, rate - 1, rate, rate + 1, rate * 3 + 1] {
				data := input[..length]
				mut fresh := new_digest(rate, size, padding: padding)!
				fresh.write(data)!
				d.write(data[..length / 2])!
				d.write(data[length / 2..])!
				assert d.checksum() == fresh.checksum()
			}
			d.write(discard)!
			d.reset()
			mut fresh := new_digest(rate, size, padding: padding)!
			empty := fresh.checksum()
			assert d.checksum() == empty
			assert d.checksum() == empty
		}
	}
	// Extended-output digests preserve their output size and absorption rate on reset.
	mut xof := new128xof(xof_rate_128 * 2 + 1)!
	message := 'message'.bytes()
	xof.write(message)!
	first := xof.checksum()
	xof.write(message)!
	assert xof.checksum() == first
}

const streaming_message = 'hello world'.bytes()

fn test_shake256_streaming_matches_oneshot() {
	// oneshot
	expected := shake256(streaming_message, 64)

	// streaming
	mut s := new_shake256()
	s.write(streaming_message)
	result := s.read(64)

	assert result == expected, 'streaming SHAKE-256 output differs from one-shot'
	// Both calls return owned output buffers.
	unsafe {
		expected.free()
		result.free()
	}
}

fn test_shake128_streaming_matches_oneshot() {
	expected := shake128(streaming_message, 64)

	mut s := new_shake128()
	s.write(streaming_message)
	result := s.read(64)

	assert result == expected, 'streaming SHAKE-128 output differs from one-shot'
	// Both calls return owned output buffers.
	unsafe {
		expected.free()
		result.free()
	}
}

fn test_shake256_incremental_write() {
	data_text := 'the quick brown fox jumps over the lazy dog'
	// The hash only reads this literal for the duration of the write.
	data := unsafe { data_text.str.vbytes(data_text.len) }
	expected := shake256(data, 128)

	mut s := new_shake256()
	s.write(data[..10])
	s.write(data[10..25])
	s.write(data[25..])
	result := s.read(128)

	assert result == expected, 'incremental write produced different output'
	// The test owns both output buffers.
	unsafe {
		expected.free()
		result.free()
	}
}

fn test_shake256_incremental_read() {
	data_text := 'test data for incremental reads'
	// The hash only reads this literal for the duration of the write.
	data := unsafe { data_text.str.vbytes(data_text.len) }

	// all at once
	mut s1 := new_shake256()
	s1.write(data)
	all_at_once := s1.read(200)

	// in chunks
	mut s2 := new_shake256()
	s2.write(data)
	assert all_at_once.len == 200
	mut offset := 0
	for length in [50, 80, 70]! {
		next := offset + length
		part := s2.read(length)
		assert part == all_at_once[offset..next], 'incremental read differed at offset ${offset}'
		// read returns an owned buffer for this chunk.
		unsafe { part.free() }
		offset = next
	}
	// Release the full reference output after the comparisons.
	unsafe { all_at_once.free() }
}

fn test_shake128_large_output() {
	data := 'large output test'.bytes()
	mut s := new_shake128()
	s.write(data)
	// more than one block (168 bytes in shake128)
	result := s.read(500)
	assert result.len == 500
}

fn test_shake_reset() {
	data_text := 'reset test'
	// The hash only reads this literal for the duration of the write.
	data := unsafe { data_text.str.vbytes(data_text.len) }

	mut s := new_shake256()
	s.write(data)
	first := s.read(32)

	s.reset()
	s.write(data)
	second := s.read(32)

	assert first == second, 'reset did not restore initial state'
	// The test owns both output buffers.
	unsafe {
		first.free()
		second.free()
	}
}

fn test_shake128_small_reads_across_blocks() {
	data_bytes := [34]u8{init: u8(index)}
	// The streaming and one-shot hashes only read this fixed-size input.
	data := unsafe { (&data_bytes[0]).vbytes(data_bytes.len) }
	expected := shake128(data, 1000)

	mut s := new_shake128()
	s.write(data)
	assert expected.len == 1000
	for offset := 0; offset < 1000; offset += 3 {
		end := int_min(offset + 3, 1000)
		part := s.read(end - offset)
		assert part == expected[offset..end], 'incremental read differed at offset ${offset}'
		// Each read returns an owned buffer for this chunk.
		unsafe { part.free() }
	}
	// Release the full reference output after the comparisons.
	unsafe { expected.free() }
}

fn test_shake128_writes_across_blocks() {
	data_bytes := [700]u8{init: u8(index * 7)}
	// The streaming and one-shot hashes only read this fixed-size input.
	data := unsafe { (&data_bytes[0]).vbytes(data_bytes.len) }
	expected := shake128(data, 64)

	mut s := new_shake128()
	for step in [1, 13, 167, 168, 169]! {
		s.reset()
		mut off := 0
		for off < data.len {
			end := int_min(off + step, data.len)
			s.write(data[off..end])
			off = end
		}
		result := s.read(64)
		assert result == expected, 'writing ${step} bytes at a time produced different output'
		// This read returns an owned output buffer.
		unsafe { result.free() }
	}
	// The test owns the reference output.
	unsafe { expected.free() }
}

fn test_shake_copy_is_independent() {
	first_text := '0123456789abcdeA'
	second_text := '0123456789abcdeB'
	// The writes and reference hashes only read these literals.
	first := unsafe { first_text.str.vbytes(first_text.len) }
	second := unsafe { second_text.str.vbytes(second_text.len) }
	prefix_len := first.len - 1
	mut s := new_shake128()
	s.write(first[..prefix_len])
	mut t := *s
	s.write(first[prefix_len..])
	t.write(second[prefix_len..])

	assert s.read(32) == shake128(first, 32)
	assert t.read(32) == shake128(second, 32)
}

// Known-answer tests for cSHAKE and KMAC. The expected values are the NIST sample
// values for SP 800-185, as published with the XKCP unit tests:
// https://github.com/XKCP/XKCP/blob/master/tests/UnitTests/testSP800-185.c
// (performTestcSHAKE_NIST and performTestKMAC_NIST).

fn sequential_bytes(start int, count int) []u8 {
	mut out := []u8{len: count}
	for i in 0 .. count {
		out[i] = u8(start + i)
	}
	return out
}

fn test_cshake128_nist_vectors() {
	customization := 'Email Signature'.bytes()

	expected := [u8(0xC1), 0xC3, 0x69, 0x25, 0xB6, 0x40, 0x9A, 0x04, 0xF1, 0xB5, 0x04, 0xFC, 0xBC,
		0xA9, 0xD8, 0x2B, 0x40, 0x17, 0x27, 0x7C, 0xB5, 0xED, 0x2B, 0x20, 0x65, 0xFC, 0x1D, 0x38,
		0x14, 0xD5, 0xAA, 0xF5]
	assert cshake128([u8(0x00), 0x01, 0x02, 0x03], customization, 32)! == expected

	expected_long := [u8(0xC5), 0x22, 0x1D, 0x50, 0xE4, 0xF8, 0x22, 0xD9, 0x6A, 0x2E, 0x88, 0x81,
		0xA9, 0x61, 0x42, 0x0F, 0x29, 0x4B, 0x7B, 0x24, 0xFE, 0x3D, 0x20, 0x94, 0xBA, 0xED, 0x2C,
		0x65, 0x24, 0xCC, 0x16, 0x6B]
	assert cshake128(sequential_bytes(0, 200), customization, 32)! == expected_long
}

fn test_cshake256_nist_vectors() {
	customization := 'Email Signature'.bytes()

	expected := [u8(0xD0), 0x08, 0x82, 0x8E, 0x2B, 0x80, 0xAC, 0x9D, 0x22, 0x18, 0xFF, 0xEE, 0x1D,
		0x07, 0x0C, 0x48, 0xB8, 0xE4, 0xC8, 0x7B, 0xFF, 0x32, 0xC9, 0x69, 0x9D, 0x5B, 0x68, 0x96,
		0xEE, 0xE0, 0xED, 0xD1, 0x64, 0x02, 0x0E, 0x2B, 0xE0, 0x56, 0x08, 0x58, 0xD9, 0xC0, 0x0C,
		0x03, 0x7E, 0x34, 0xA9, 0x69, 0x37, 0xC5, 0x61, 0xA7, 0x4C, 0x41, 0x2B, 0xB4, 0xC7, 0x46,
		0x46, 0x95, 0x27, 0x28, 0x1C, 0x8C]
	assert cshake256([u8(0x00), 0x01, 0x02, 0x03], customization, 64)! == expected

	expected_long := [u8(0x07), 0xDC, 0x27, 0xB1, 0x1E, 0x51, 0xFB, 0xAC, 0x75, 0xBC, 0x7B, 0x3C,
		0x1D, 0x98, 0x3E, 0x8B, 0x4B, 0x85, 0xFB, 0x1D, 0xEF, 0xAF, 0x21, 0x89, 0x12, 0xAC, 0x86,
		0x43, 0x02, 0x73, 0x09, 0x17, 0x27, 0xF4, 0x2B, 0x17, 0xED, 0x1D, 0xF6, 0x3E, 0x8E, 0xC1,
		0x18, 0xF0, 0x4B, 0x23, 0x63, 0x3C, 0x1D, 0xFB, 0x15, 0x74, 0xC8, 0xFB, 0x55, 0xCB, 0x45,
		0xDA, 0x8E, 0x25, 0xAF, 0xB0, 0x92, 0xBB]
	assert cshake256(sequential_bytes(0, 200), customization, 64)! == expected_long
}

fn test_kmac128_nist_vectors() {
	key := sequential_bytes(0x40, 32)
	data := [u8(0x00), 0x01, 0x02, 0x03]

	expected := [u8(0xE5), 0x78, 0x0B, 0x0D, 0x3E, 0xA6, 0xF7, 0xD3, 0xA4, 0x29, 0xC5, 0x70, 0x6A,
		0xA4, 0x3A, 0x00, 0xFA, 0xDB, 0xD7, 0xD4, 0x96, 0x28, 0x83, 0x9E, 0x31, 0x87, 0x24, 0x3F,
		0x45, 0x6E, 0xE1, 0x4E]
	assert kmac128(key, data, []u8{}, 32)! == expected

	tagged := 'My Tagged Application'.bytes()
	expected_tagged := [u8(0x3B), 0x1F, 0xBA, 0x96, 0x3C, 0xD8, 0xB0, 0xB5, 0x9E, 0x8C, 0x1A, 0x6D,
		0x71, 0x88, 0x8B, 0x71, 0x43, 0x65, 0x1A, 0xF8, 0xBA, 0x0A, 0x70, 0x70, 0xC0, 0x97, 0x9E,
		0x28, 0x11, 0x32, 0x4A, 0xA5]
	assert kmac128(key, data, tagged, 32)! == expected_tagged

	expected_long := [u8(0x1F), 0x5B, 0x4E, 0x6C, 0xCA, 0x02, 0x20, 0x9E, 0x0D, 0xCB, 0x5C, 0xA6,
		0x35, 0xB8, 0x9A, 0x15, 0xE2, 0x71, 0xEC, 0xC7, 0x60, 0x07, 0x1D, 0xFD, 0x80, 0x5F, 0xAA,
		0x38, 0xF9, 0x72, 0x92, 0x30]
	assert kmac128(key, sequential_bytes(0, 200), tagged, 32)! == expected_long
}

fn test_kmac256_nist_vectors() {
	key := sequential_bytes(0x40, 32)
	data := [u8(0x00), 0x01, 0x02, 0x03]
	tagged := 'My Tagged Application'.bytes()

	expected := [u8(0x20), 0xC5, 0x70, 0xC3, 0x13, 0x46, 0xF7, 0x03, 0xC9, 0xAC, 0x36, 0xC6, 0x1C,
		0x03, 0xCB, 0x64, 0xC3, 0x97, 0x0D, 0x0C, 0xFC, 0x78, 0x7E, 0x9B, 0x79, 0x59, 0x9D, 0x27,
		0x3A, 0x68, 0xD2, 0xF7, 0xF6, 0x9D, 0x4C, 0xC3, 0xDE, 0x9D, 0x10, 0x4A, 0x35, 0x16, 0x89,
		0xF2, 0x7C, 0xF6, 0xF5, 0x95, 0x1F, 0x01, 0x03, 0xF3, 0x3F, 0x4F, 0x24, 0x87, 0x10, 0x24,
		0xD9, 0xC2, 0x77, 0x73, 0xA8, 0xDD]
	assert kmac256(key, data, tagged, 64)! == expected

	expected_untagged := [u8(0x75), 0x35, 0x8C, 0xF3, 0x9E, 0x41, 0x49, 0x4E, 0x94, 0x97, 0x07,
		0x92, 0x7C, 0xEE, 0x0A, 0xF2, 0x0A, 0x3F, 0xF5, 0x53, 0x90, 0x4C, 0x86, 0xB0, 0x8F, 0x21,
		0xCC, 0x41, 0x4B, 0xCF, 0xD6, 0x91, 0x58, 0x9D, 0x27, 0xCF, 0x5E, 0x15, 0x36, 0x9C, 0xBB,
		0xFF, 0x8B, 0x9A, 0x4C, 0x2E, 0xB1, 0x78, 0x00, 0x85, 0x5D, 0x02, 0x35, 0xFF, 0x63, 0x5D,
		0xA8, 0x25, 0x33, 0xEC, 0x6B, 0x75, 0x9B, 0x69]
	assert kmac256(key, sequential_bytes(0, 200), []u8{}, 64)! == expected_untagged

	expected_long := [u8(0xB5), 0x86, 0x18, 0xF7, 0x1F, 0x92, 0xE1, 0xD5, 0x6C, 0x1B, 0x8C, 0x55,
		0xDD, 0xD7, 0xCD, 0x18, 0x8B, 0x97, 0xB4, 0xCA, 0x4D, 0x99, 0x83, 0x1E, 0xB2, 0x69, 0x9A,
		0x83, 0x7D, 0xA2, 0xE4, 0xD9, 0x70, 0xFB, 0xAC, 0xFD, 0xE5, 0x00, 0x33, 0xAE, 0xA5, 0x85,
		0xF1, 0xA2, 0x70, 0x85, 0x10, 0xC3, 0x2D, 0x07, 0x88, 0x08, 0x01, 0xBD, 0x18, 0x28, 0x98,
		0xFE, 0x47, 0x68, 0x76, 0xFC, 0x89, 0x65]
	assert kmac256(key, sequential_bytes(0, 200), tagged, 64)! == expected_long
}

fn test_cshake_with_empty_name_and_customization_is_shake() {
	// SP 800-185 section 3.3: cSHAKE(X, L, "", "") is exactly SHAKE(X, L).
	data := sequential_bytes(0, 200)
	assert cshake128(data, []u8{}, 32)! == shake128(data, 32)
	assert cshake256(data, []u8{}, 64)! == shake256(data, 64)
	assert cshake128(data, []u8{}, 0)!.len == 0
	assert cshake256(data, []u8{}, 0)!.len == 0
}

fn test_output_lengths() {
	data := 'the quick brown fox'.bytes()
	customization := 'application'.bytes()
	key := 'key material'.bytes()
	full128 := cshake128(data, customization, 200)!
	full256 := cshake256(data, customization, 200)!
	for output_len in [0, 1, 32, 200] {
		shake128_out := cshake128(data, customization, output_len)!
		assert shake128_out.len == output_len
		// cSHAKE is an XOF: shorter outputs are prefixes of longer ones.
		assert shake128_out == full128[..output_len]
		assert shake128_out == cshake128(data, customization, output_len)!

		shake256_out := cshake256(data, customization, output_len)!
		assert shake256_out.len == output_len
		assert shake256_out == full256[..output_len]
		assert shake256_out == cshake256(data, customization, output_len)!

		kmac128_out := kmac128(key, data, customization, output_len)!
		assert kmac128_out.len == output_len
		assert kmac128_out == kmac128(key, data, customization, output_len)!

		kmac256_out := kmac256(key, data, customization, output_len)!
		assert kmac256_out.len == output_len
		assert kmac256_out == kmac256(key, data, customization, output_len)!
	}
}

fn test_invalid_output_lengths() {
	data := [u8(0x01), 0x02]
	customization := [u8(0x03)]
	key := [u8(0x04)]
	for output_len in [-1, -100] {
		if _ := cshake128(data, customization, output_len) {
			assert false, 'cshake128 should reject an output length of ${output_len}'
		}
		if _ := cshake256(data, customization, output_len) {
			assert false, 'cshake256 should reject an output length of ${output_len}'
		}
		if _ := kmac128(key, data, customization, output_len) {
			assert false, 'kmac128 should reject an output length of ${output_len}'
		}
		if _ := kmac256(key, data, customization, output_len) {
			assert false, 'kmac256 should reject an output length of ${output_len}'
		}
	}
}

fn test_cshake_padding_digest() {
	mut d := new_digest(xof_rate_128, 32, padding: .cshake)!
	d.write('abc'.bytes())!
	assert d.checksum().len == 32

	if _ := new_digest(rate_512, 32, padding: .cshake) {
		assert false, 'cSHAKE padding should reject a non-XOF absorption rate'
	}
	if _ := new_digest(xof_rate_128, -1, padding: .cshake) {
		assert false, 'cSHAKE padding should reject a negative output size'
	}
}

fn test_sp800_185_encodings() {
	// Values follow directly from the definitions in SP 800-185 section 2.3.
	assert left_encode(0) == [u8(0x01), 0x00]
	assert left_encode(1) == [u8(0x01), 0x01]
	assert left_encode(255) == [u8(0x01), 0xFF]
	assert left_encode(256) == [u8(0x02), 0x01, 0x00]

	assert right_encode(0) == [u8(0x00), 0x01]
	assert right_encode(1) == [u8(0x01), 0x01]
	assert right_encode(255) == [u8(0xFF), 0x01]
	assert right_encode(256) == [u8(0x01), 0x00, 0x02]

	assert encode_string('abc'.bytes()) == [u8(0x01), 0x18, 0x61, 0x62, 0x63]
	assert bytepad([u8(0x01), 0x02, 0x03], 8) == [u8(0x01), 0x08, 0x01, 0x02, 0x03, 0x00, 0x00,
		0x00]
}

fn test_round_constants() {
	assert iota_round_constants[0] == 0x0000000000000001
	assert iota_round_constants[1] == 0x0000000000008082
	assert iota_round_constants[2] == 0x800000000000808A
	assert iota_round_constants[3] == 0x8000000080008000
	assert iota_round_constants[4] == 0x000000000000808B
	assert iota_round_constants[5] == 0x0000000080000001
	assert iota_round_constants[6] == 0x8000000080008081
	assert iota_round_constants[7] == 0x8000000000008009
	assert iota_round_constants[8] == 0x000000000000008A
	assert iota_round_constants[9] == 0x0000000000000088
	assert iota_round_constants[10] == 0x0000000080008009
	assert iota_round_constants[11] == 0x000000008000000A
	assert iota_round_constants[12] == 0x000000008000808B
	assert iota_round_constants[13] == 0x800000000000008B
	assert iota_round_constants[14] == 0x8000000000008089
	assert iota_round_constants[15] == 0x8000000000008003
	assert iota_round_constants[16] == 0x8000000000008002
	assert iota_round_constants[17] == 0x8000000000000080
	assert iota_round_constants[18] == 0x000000000000800A
	assert iota_round_constants[19] == 0x800000008000000A
	assert iota_round_constants[20] == 0x8000000080008081
	assert iota_round_constants[21] == 0x8000000000008080
	assert iota_round_constants[22] == 0x0000000080000001
	assert iota_round_constants[23] == 0x8000000080008008
}
