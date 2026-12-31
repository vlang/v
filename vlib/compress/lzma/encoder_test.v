module lzma

// Round-trip tests for the LZMA1 encoder. Interoperability with the reference
// LZMA implementation (liblzma through Python's lzma module) is checked
// manually during development; these tests only need the V module itself.

const enc_test_dict = 1 << 16

fn enc_test_opts(lc int, lp int, pb int) EncodeOptions {
	return EncodeOptions{
		lc:        lc
		lp:        lp
		pb:        pb
		dict_size: enc_test_dict
		level:     6
	}
}

fn pseudo_random(n int) []u8 {
	mut out := []u8{len: n}
	mut x := u32(123456789)
	for i in 0 .. n {
		x = x * 1103515245 + 12345
		out[i] = u8(x >> 16)
	}
	return out
}

fn mixed_data() []u8 {
	mut data := []u8{}
	text := 'The quick brown fox jumps over the lazy dog. '.repeat(20)
	data << text.bytes()
	data << []u8{len: 1000}
	data << pseudo_random(1000)
	for _ in 0 .. 100 {
		data << 'abcabcabc'.bytes()
	}
	data << text.bytes()
	return data
}

fn test_alone_header() {
	configs := [[3, 0, 2], [0, 0, 0], [4, 0, 4], [2, 2, 1], [1, 3, 0]]
	data := 'header check '.repeat(20).bytes()
	for cfg in configs {
		opts := enc_test_opts(cfg[0], cfg[1], cfg[2])
		enc := encode_lzma1_alone(data, opts)!
		assert enc.len > 13
		props := decode_properties(enc[..5])!
		assert props.lc == cfg[0]
		assert props.lp == cfg[1]
		assert props.pb == cfg[2]
		assert props.dict_size == enc_test_dict
		mut size := u64(0)
		for i in 0 .. 8 {
			size |= u64(enc[5 + i]) << (8 * i)
		}
		assert size == u64(data.len)
	}
}

fn test_alone_size_field_is_little_endian() {
	data := []u8{len: 300, init: 7}
	enc := encode_lzma1_alone(data, enc_test_opts(3, 0, 2))!
	assert enc[5] == 0x2c
	assert enc[6] == 0x01
	for i in 7 .. 13 {
		assert enc[i] == 0
	}
}

fn test_alone_empty() {
	enc := encode_lzma1_alone([]u8{}, enc_test_opts(3, 0, 2))!
	assert enc.len == 18
	assert enc[13..] == [u8(0), 0, 0, 0, 0]
}

fn test_raw_empty_has_end_marker() {
	raw := encode_lzma1_raw([]u8{}, enc_test_opts(3, 0, 2))!
	// The end marker needs more range-coded bits than the five-byte flush of
	// a stream without one.
	assert raw.len > 5
	assert raw.len < 20
	props := Properties{
		lc:        3
		lp:        0
		pb:        2
		dict_size: enc_test_dict
	}
	assert decode_lzma1(raw, props, -1, default_memlimit)! == []u8{}
}

fn test_roundtrip_alone() {
	configs := [[3, 0, 2], [0, 0, 0], [4, 0, 4], [2, 2, 1], [1, 3, 0]]
	inputs := [
		[]u8{},
		[u8(0)],
		[u8(0xff)],
		'hello hello hello'.bytes(),
		'aaaa'.repeat(5000).bytes(),
		pseudo_random(2000),
		mixed_data(),
	]
	for cfg in configs {
		opts := enc_test_opts(cfg[0], cfg[1], cfg[2])
		props := Properties{
			lc:        cfg[0]
			lp:        cfg[1]
			pb:        cfg[2]
			dict_size: enc_test_dict
		}
		for data in inputs {
			enc := encode_lzma1_alone(data, opts)!
			dec := decode_lzma1(enc[13..], props, i64(data.len), default_memlimit)!
			assert dec == data, 'alone roundtrip failed for ${data.len} bytes with lc=${cfg[0]} lp=${cfg[1]} pb=${cfg[2]}'
		}
	}
}

fn test_roundtrip_raw() {
	configs := [[3, 0, 2], [0, 0, 0], [2, 2, 1]]
	inputs := [
		[]u8{},
		[u8(0x41)],
		'raw stream test '.repeat(100).bytes(),
		[]u8{len: 10000},
		pseudo_random(1000),
		mixed_data(),
	]
	for cfg in configs {
		opts := enc_test_opts(cfg[0], cfg[1], cfg[2])
		props := Properties{
			lc:        cfg[0]
			lp:        cfg[1]
			pb:        cfg[2]
			dict_size: enc_test_dict
		}
		for data in inputs {
			raw := encode_lzma1_raw(data, opts)!
			dec := decode_lzma1(raw, props, -1, default_memlimit)!
			assert dec == data, 'raw roundtrip failed for ${data.len} bytes with lc=${cfg[0]} lp=${cfg[1]} pb=${cfg[2]}'
		}
	}
}

fn test_small_dictionary() {
	// A dictionary smaller than the input forces the window to slide, so old
	// matches fall out of range.
	data := mixed_data()
	opts := EncodeOptions{
		lc:        3
		pb:        2
		dict_size: 4096
	}
	enc := encode_lzma1_alone(data, opts)!
	props := decode_properties(enc[..5])!
	assert props.dict_size == 4096
	assert decode_lzma1(enc[13..], props, i64(data.len), default_memlimit)! == data
}

fn test_compressible_data_shrinks() {
	zeros := []u8{len: 100000}
	enc := encode_lzma1_alone(zeros, EncodeOptions{
		dict_size: 4096
	})!
	assert enc.len < 400, 'zeros compressed to ${enc.len} bytes'
	text := 'the quick brown fox jumps over the lazy dog '.repeat(500)
	enc_text := encode_lzma1_alone(text.bytes(), enc_test_opts(3, 0, 2))!
	assert enc_text.len < text.len / 4, 'text compressed to ${enc_text.len} bytes'
}

fn test_incompressible_data_stays_bounded() {
	data := pseudo_random(5000)
	enc := encode_lzma1_alone(data, EncodeOptions{
		dict_size: 4096
	})!
	// Random data cannot shrink; the range coder adds only a small overhead.
	assert enc.len >= data.len
	assert enc.len < data.len + data.len / 10 + 64
}

fn test_deterministic() {
	data := mixed_data()
	opts := enc_test_opts(3, 0, 2)
	first := encode_lzma1_alone(data, opts)!
	second := encode_lzma1_alone(data, opts)!
	assert first == second
	raw_first := encode_lzma1_raw(data, opts)!
	raw_second := encode_lzma1_raw(data, opts)!
	assert raw_first == raw_second
}

fn expect_encode_error(opts EncodeOptions, want string) {
	data := [u8(1), 2, 3]
	if _ := encode_lzma1_alone(data, opts) {
		assert false, 'expected an error containing "${want}"'
	} else {
		assert err.msg().contains(want), 'expected "${want}", got "${err.msg()}"'
	}
	if _ := encode_lzma1_raw(data, opts) {
		assert false, 'expected an error containing "${want}"'
	} else {
		assert err.msg().contains(want), 'expected "${want}", got "${err.msg()}"'
	}
}

fn test_validation() {
	expect_encode_error(EncodeOptions{ lc: 9 }, 'lc')
	expect_encode_error(EncodeOptions{ lc: -1 }, 'lc')
	expect_encode_error(EncodeOptions{ lp: 5 }, 'lp')
	expect_encode_error(EncodeOptions{ lp: -1 }, 'lp')
	expect_encode_error(EncodeOptions{ pb: 5 }, 'pb')
	expect_encode_error(EncodeOptions{ pb: -1 }, 'pb')
	expect_encode_error(EncodeOptions{ lc: 3, lp: 2 }, 'lc + lp')
	expect_encode_error(EncodeOptions{ dict_size: 1024 }, 'dictionary')
}

fn test_public_writer_roundtrip() {
	data := 'public api roundtrip '.repeat(50).bytes()
	enc := compress(data, CreateParams{
		format:    .alone
		lc:        3
		pb:        2
		dict_size: enc_test_dict
	})!
	dec := decompress(enc, OpenParams{})!
	assert dec == data
	raw := compress(data, CreateParams{
		format:    .raw
		lc:        2
		lp:        1
		pb:        1
		dict_size: enc_test_dict
	})!
	props := Properties{
		lc:        2
		lp:        1
		pb:        1
		dict_size: enc_test_dict
	}
	assert decode_lzma1(raw, props, -1, default_memlimit)! == data
}
