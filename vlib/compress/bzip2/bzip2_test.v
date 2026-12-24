module bzip2

import encoding.hex

const four_byte_runs = []u8{len: 100_000, init: u8((index / 4) & 0xff)}

fn literal_bytes(text string) []u8 {
	// The codecs only read these static test literals.
	return unsafe { text.str.vbytes(text.len) }
}

fn must_decode_hex(s string) []u8 {
	return hex.decode(s) or { panic(err) }
}

fn check_bzip2_roundtrip(src []u8, params CompressParams) {
	compressed := compress(src, params) or { panic(err) }
	defer {
		// The test owns the compressor's output.
		unsafe { compressed.free() }
	}
	decompressed := decompress(compressed) or { panic(err) }
	assert decompressed == src
	// The decoder returns a separate buffer.
	unsafe { decompressed.free() }
}

fn test_roundtrip_empty_input() {
	src := []u8{}
	check_bzip2_roundtrip(src)
}

fn test_roundtrip_small_text() {
	src := literal_bytes('hello world\n')
	check_bzip2_roundtrip(src)
}

fn test_roundtrip_binary_data() {
	mut src := []u8{len: 4096}
	for i in 0 .. src.len {
		src[i] = u8((i * 17 + 13) & 0xff)
	}
	check_bzip2_roundtrip(src, block_size: 1)
	// The test owns the generated input.
	unsafe { src.free() }
}

fn test_roundtrip_long_runs() {
	src := []u8{len: 2000, init: `a`}
	check_bzip2_roundtrip(src)
	// The round-trip helper borrows the input.
	unsafe { src.free() }
}

fn test_decompress_known_python_vector_empty() {
	bz2 := must_decode_hex('425a683917724538509000000000')
	plain := decompress(bz2) or { panic(err) }
	assert plain == []u8{}
	// The test owns the encoded input and decoded output.
	unsafe {
		plain.free()
		bz2.free()
	}
}

fn test_decompress_known_python_vector_hello() {
	bz2 :=
		must_decode_hex('425a68393141592653594eece83600000251800010400006449080200031064c4101a7a9a580bb9431f8bb9229c28482776741b0')
	plain := decompress(bz2) or { panic(err) }
	text := plain.bytestr()
	assert text == 'hello world\n'
	// The decoded bytes and their string copy are separate allocations.
	unsafe {
		text.free()
		plain.free()
		bz2.free()
	}
}

fn test_decompress_known_python_vector_text() {
	bz2 :=
		must_decode_hex('425a6839314159265359dc01b0d8000002d9800010410120080a00cc20200021a4d3688cd0806800e28a3de49f0b16b10d177245385090dc01b0d8')
	plain := decompress(bz2) or { panic(err) }
	text := plain.bytestr()
	assert text == '1.test\ncopy &copy;\n'
	// The decoded bytes and their string copy are separate allocations.
	unsafe {
		text.free()
		plain.free()
		bz2.free()
	}
}

fn test_decompress_known_python_vector_repeated_a() {
	bz2 :=
		must_decode_hex('425a6839314159265359ca3d8dfb000000010420000400200021008283177245385090ca3d8dfb')
	plain := decompress(bz2) or { panic(err) }
	expected := []u8{len: 200, init: `a`}
	assert plain == expected
	// The test owns the input, output, and expected bytes.
	unsafe {
		expected.free()
		plain.free()
		bz2.free()
	}
}

fn test_decompress_rejects_invalid_header() {
	_ := decompress(literal_bytes('not-bzip2')) or {
		assert err.msg().contains('invalid header')
		return
	}
	assert false
}

fn test_decompress_rejects_crc_mismatch() {
	mut bz2 :=
		must_decode_hex('425a68393141592653594eece83600000251800010400006449080200031064c4101a7a9a580bb9431f8bb9229c28482776741b0')
	// Corrupt the stored block CRC field (bytes 10..13 in a single-block stream).
	bz2[10] ^= 0x01
	_ := decompress(bz2) or {
		assert err.msg().contains('crc mismatch')
		return
	}
	assert false
}

fn test_decompress_concatenated_streams() {
	mut joined := compress(literal_bytes('first '), block_size: 1)!
	second := compress(literal_bytes('second'), block_size: 9)!
	empty := compress([]u8{})!
	joined << empty
	joined << second
	assert decompress(joined)!.bytestr() == 'first second'
	// Zero bytes after the last stream are still accepted.
	joined << [u8(0), 0]
	assert decompress(joined)!.bytestr() == 'first second'
}

fn test_decompress_rejects_garbage_after_a_stream() {
	mut data := compress(literal_bytes('hello'))!
	data << 'BZ'.bytes()
	_ := decompress(data) or {
		assert err.msg().contains('trailing non-zero bits')
		return
	}
	assert false
}

fn test_decompress_checks_the_crc_of_a_later_stream() {
	mut data := compress(literal_bytes('first'))!
	second := compress(literal_bytes('second'))!
	start := data.len
	data << second
	// Corrupt the stored block CRC field of the second stream.
	data[start + 10] ^= 0x01
	_ := decompress(data) or {
		assert err.msg().contains('crc mismatch')
		return
	}
	assert false
}

fn test_decompress_max_output_size() {
	src := []u8{len: 2 << 20}
	compressed := compress(src)!
	over_limit := decompress(compressed, max_output_size: 1 << 20) or {
		assert err.msg().contains('max_output_size')
		[]u8{}
	}
	assert over_limit.len == 0
	at_limit := decompress(compressed, max_output_size: 2 << 20)!
	assert at_limit == src
	unlimited := decompress(compressed)!
	assert unlimited == src
	// The cap is cumulative across concatenated streams.
	mut joined := compressed.clone()
	joined << compressed
	joined_over_limit := decompress(joined, max_output_size: 2 << 20) or {
		assert err.msg().contains('max_output_size')
		[]u8{}
	}
	assert joined_over_limit.len == 0
	joined_at_limit := decompress(joined, max_output_size: 4 << 20)!
	assert joined_at_limit.len == 2 * src.len
	// The test owns every returned buffer.
	unsafe {
		compressed.free()
		joined.free()
		at_limit.free()
		unlimited.free()
		joined_at_limit.free()
		src.free()
	}
}

fn test_selector_count_limit_boundaries() {
	below_limit := selector_count_from_symbol_count(900050) or { panic(err) }
	at_limit := selector_count_from_symbol_count(900100) or { panic(err) }
	assert below_limit == 18001
	assert at_limit == 18002

	_ := selector_count_from_symbol_count(900101) or {
		assert err.msg().contains('invalid selector count')
		return
	}
	assert false
}

fn test_block_output_limit_guard() {
	ensure_block_output_limit(0, 100000, 100000) or { panic(err) }
	ensure_block_output_limit(99999, 1, 100000) or { panic(err) }

	ensure_block_output_limit(100000, 1, 100000) or {
		assert err.msg().contains('block output exceeds declared block size')
		return
	}
	assert false
}

fn test_find_rle1_block_end_for_four_byte_runs() {
	end := find_rle1_block_end(four_byte_runs, 0, 100000)
	assert end == 80000
	over_limit_job := spawn rle1_encode(four_byte_runs[..end + 4])
	at_limit := rle1_encode(four_byte_runs[..end])
	over_limit := over_limit_job.wait()
	assert at_limit.len == 100000
	assert over_limit.len > 100000
	// The encoder returns a new buffer for each size check.
	unsafe {
		at_limit.free()
		over_limit.free()
	}
}

fn test_roundtrip_block_size_1_four_byte_runs() {
	check_bzip2_roundtrip(four_byte_runs, block_size: 1)
}
