module lz

const sample_data = ('The quick brown fox jumps over the lazy dog. '.repeat(12) + 'aaaaaaaaabbbbbbbbbcccccccccdddddddddeeeeeeeee').bytes()

fn check_lz_roundtrip(data []u8, format Format) ! {
	compressed := compress(data, format)!
	defer {
		// The round trip owns the compressed buffer.
		unsafe { compressed.free() }
	}
	decompressed := decompress(compressed, format)!
	assert decompressed == data
	// The decoder returns a separate buffer.
	unsafe { decompressed.free() }
}

fn test_roundtrip_all_formats() {
	formats := [Format.lz77, .lz78, .lzw, .lz4, .lzss, .lzma, .lzma2, .lzjb]!
	for format in formats {
		check_lz_roundtrip(sample_data, format)!
	}
}

fn check_lz_api_roundtrip(encode fn ([]u8) ![]u8, decode fn ([]u8) ![]u8) ! {
	compressed := encode(sample_data)!
	defer {
		// The round trip owns the compressed buffer.
		unsafe { compressed.free() }
	}
	decompressed := decode(compressed)!
	assert decompressed == sample_data
	// The decoder returns a separate buffer.
	unsafe { decompressed.free() }
}

fn test_format_specific_api_roundtrip() {
	check_lz_api_roundtrip(compress_lz77, decompress_lz77)!
	check_lz_api_roundtrip(compress_lz78, decompress_lz78)!
	check_lz_api_roundtrip(compress_lzw, decompress_lzw)!
	check_lz_api_roundtrip(compress_lz4, decompress_lz4)!
	check_lz_api_roundtrip(compress_lzss, decompress_lzss)!
	check_lz_api_roundtrip(compress_lzma, decompress_lzma)!
	check_lz_api_roundtrip(compress_lzma2, decompress_lzma2)!
	check_lz_api_roundtrip(compress_lzjb, decompress_lzjb)!
}

fn test_mismatched_format_fails() {
	compressed := compress(sample_data, .lz77)!
	decompress(compressed, .lz4) or {
		assert err.msg().contains('format mismatch')
		return
	}
	assert false
}

fn test_decoded_length_too_large_fails() {
	mut corrupt := []u8{}
	corrupt << stream_magic
	corrupt << u8(Format.lz77)
	encode_uvarint(mut corrupt, u64(max_int) + 1)

	decompress_lz77(corrupt) or {
		assert err.msg().contains('decoded length too large')
		return
	}
	assert false
}

fn test_match_offset_too_large_fails() {
	mut corrupt := []u8{}
	corrupt << stream_magic
	corrupt << u8(Format.lz77)
	encode_uvarint(mut corrupt, u64(4))
	corrupt << u8(0)
	corrupt << `A`
	corrupt << u8(0x80)
	encode_uvarint(mut corrupt, u64(1) << 63)

	decompress_lz77(corrupt) or {
		assert err.msg().contains('bad match offset')
		return
	}
	assert false
}

fn test_high_entropy_roundtrip_large_window_formats() {
	mut data := []u8{len: 128 * 1024}
	mut state := u32(0x9e3779b9)
	for i in 0 .. data.len {
		state = state * 1664525 + 1013904223
		data[i] = u8(state >> 24)
	}
	defer {
		// The round-trip helper borrows the generated input.
		unsafe { data.free() }
	}

	for format in [Format.lz4, .lzma, .lzma2]! {
		check_lz_roundtrip(data, format)!
	}
}
