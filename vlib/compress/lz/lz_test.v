module lz

const sample_data = ('The quick brown fox jumps over the lazy dog. '.repeat(12) + 'aaaaaaaaabbbbbbbbbcccccccccdddddddddeeeeeeeee').bytes()

fn lz_roundtrip(data []u8, format Format) []u8 {
	compressed := compress(data, format) or { panic(err) }
	defer {
		// The round trip owns the compressed buffer.
		unsafe { compressed.free() }
	}
	return decompress(compressed, format) or { panic(err) }
}

fn check_lz_formats(data []u8, formats []Format) {
	mut jobs := []thread []u8{cap: formats.len}
	for format in formats {
		jobs << spawn lz_roundtrip(data, format)
	}
	// Join before checking results so every worker finishes borrowing data.
	for i, decoded in jobs.wait() {
		assert decoded == data, 'round trip failed for ${formats[i]}'
		// Each decoder returns a separate buffer.
		unsafe { decoded.free() }
	}
}

fn test_roundtrip_all_formats() {
	check_lz_formats(sample_data, [.lz77, .lz78, .lzw, .lz4, .lzss, .lzma, .lzma2, .lzjb])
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
	// Reserve the format byte and up to ten bytes for the length.
	mut corrupt := []u8{cap: stream_magic.len + 1 + 10}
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
	// Format, length, literal and match tag precede the ten-byte offset.
	mut corrupt := []u8{cap: stream_magic.len + 5 + 10}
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

fn test_declared_length_cannot_force_allocation() {
	// A tiny stream whose header declares 2^40 uncompressed bytes must be
	// rejected before anything is allocated: the payload can produce at most a
	// few hundred bytes for the profile formats, and only a handful for the
	// dictionary formats.
	for format in [Format.lz4, .lzma, .lz78, .lzw] {
		mut corrupt := []u8{cap: stream_magic.len + 1 + 10}
		corrupt << stream_magic
		corrupt << u8(format)
		encode_uvarint(mut corrupt, u64(1) << 40)
		corrupt << u8(0) // one literal control byte, with no literal data
		if _ := decompress(corrupt, format) {
			assert false, '${format} accepted a huge declared length'
		} else {
			assert err.msg().contains('declared length'), '${format}: ${err.msg()}'
		}
	}
}

fn test_output_beyond_declared_length_fails() {
	// A literal run of ten bytes in a stream that declares only four.
	mut corrupt := []u8{cap: stream_magic.len + 13}
	corrupt << stream_magic
	corrupt << u8(Format.lz77)
	encode_uvarint(mut corrupt, u64(4))
	corrupt << u8(9) // literal control: 10 literal bytes follow
	corrupt << []u8{len: 10, init: u8(`A`)}
	decompress_lz77(corrupt) or {
		assert err.msg().contains('output exceeds declared length')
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

	check_lz_formats(data, [.lz4, .lzma, .lzma2])
}
