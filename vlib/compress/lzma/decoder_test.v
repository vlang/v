module lzma

import os

const dec_test_names = ['text.default', 'text.lc0_pb0', 'text.lc4_pb4', 'text.lp2_pb1', 'binary.default',
	'empty.default', 'one.default', 'zeros.default']

fn dec_test_read(name string) []u8 {
	path := os.join_path(os.dir(@FILE), 'testdata', name)
	return os.read_bytes(path) or { panic('cannot read ${path}: ${err}') }
}

// dec_test_plain returns the expected plaintext shared by all variants of a
// fixture: the first dot-separated part names the payload.
fn dec_test_plain(name string) []u8 {
	return dec_test_read(name.split('.')[0] + '.bin')
}

fn dec_test_alone_size(data []u8) i64 {
	size := u64(data[5]) | u64(data[6]) << 8 | u64(data[7]) << 16 | u64(data[8]) << 24 | u64(data[9]) << 32 | u64(data[10]) << 40 | u64(data[11]) << 48 | u64(data[12]) << 56
	if size == unknown_size {
		return i64(-1)
	}
	return i64(size)
}

fn test_decode_alone() {
	for name in dec_test_names {
		data := dec_test_read(name + '.lzma')
		expected := dec_test_plain(name)
		props := decode_properties(data[..5])!
		decoded := decode_lzma1(data[13..], props, dec_test_alone_size(data), default_memlimit)!
		assert decoded == expected, 'alone case ${name}'
	}
}

fn test_decode_raw_end_marker() {
	for name in dec_test_names {
		raw := dec_test_read(name + '.raw')
		props := decode_properties(dec_test_read(name + '.props'))!
		expected := dec_test_plain(name)
		decoded := decode_lzma1(raw, props, -1, default_memlimit)!
		assert decoded == expected, 'raw end-marker case ${name}'
	}
}

fn test_decode_raw_expected_size() {
	for name in dec_test_names {
		raw := dec_test_read(name + '.raw')
		props := decode_properties(dec_test_read(name + '.props'))!
		expected := dec_test_plain(name)
		decoded := decode_lzma1(raw, props, i64(expected.len), default_memlimit)!
		assert decoded == expected, 'raw sized case ${name}'
	}
}

fn test_decode_alone_unknown_size() {
	data := dec_test_read('text.unknown_size.lzma')
	expected := dec_test_read('text.bin')
	props := decode_properties(data[..5])!
	assert dec_test_alone_size(data) == -1
	decoded := decode_lzma1(data[13..], props, -1, default_memlimit)!
	assert decoded == expected
}

fn test_expected_size_caps_output() {
	data := dec_test_read('text.default.lzma')
	expected := dec_test_read('text.bin')
	props := decode_properties(data[..5])!
	decoded := decode_lzma1(data[13..], props, 100, default_memlimit)!
	assert decoded == expected[..100]
}

fn test_zero_expected_size() {
	props := decode_properties(dec_test_read('empty.default.props'))!
	decoded := decode_lzma1([]u8{}, props, 0, default_memlimit)!
	assert decoded.len == 0
}

fn test_preset_dict_is_history() {
	mut d := new_lzma1_decoder(Properties{}, 'abc'.bytes(), default_memlimit)!
	assert d.output() == 'abc'.bytes()
}

fn test_reset_keeps_history() {
	props := decode_properties(dec_test_read('one.default.props'))!
	mut d := new_lzma1_decoder(props, []u8{}, default_memlimit)!
	d.decode_chunk(dec_test_read('one.default.raw'), -1, true)!
	assert d.output().len == 1
	d.reset_state()
	assert d.output().len == 1
	d.reset_props(props)!
	assert d.output().len == 1
}

fn test_memlimit_rejects_dictionary() {
	props := Properties{
		dict_size: 1 << 20
	}
	new_lzma1_decoder(props, []u8{}, 1024) or {
		assert err.msg().contains('memlimit')
		return
	}
	assert false
}

fn test_invalid_properties() {
	props := Properties{
		lc: 9
	}
	new_lzma1_decoder(props, []u8{}, default_memlimit) or {
		assert err.msg().contains('lc')
		return
	}
	assert false
}

fn test_truncated_stream_errors() {
	raw := dec_test_read('text.default.raw')
	props := decode_properties(dec_test_read('text.default.props'))!
	decode_lzma1(raw[..raw.len / 2], props, -1, default_memlimit) or {
		assert err.msg().contains('invalid lzma stream')
		return
	}
	assert false
}

fn test_empty_input_errors() {
	decode_lzma1([]u8{}, Properties{}, -1, default_memlimit) or {
		assert err.msg().contains('invalid lzma stream')
		return
	}
	assert false
}

fn test_bad_distance_errors() {
	// Hand-crafted range coder: is_match=1, is_rep=1, is_rep_g0=0,
	// is_rep0_long=0, i.e. a short repeated match at distance 1 with no
	// history to copy from.
	bad := [u8(0x00), 0xC0, 0x00, 0x00, 0x00]
	decode_lzma1(bad, Properties{}, -1, default_memlimit) or {
		assert err.msg().contains('match distance')
		return
	}
	assert false
}

fn test_expected_size_too_large_errors() {
	raw := dec_test_read('one.default.raw')
	props := decode_properties(dec_test_read('one.default.props'))!
	decode_lzma1(raw, props, 100, default_memlimit) or {
		assert err.msg().contains('end marker')
		return
	}
	assert false
}

fn test_lzma1_match_checks_limit_before_appending() ! {
	props := Properties{
		dict_size: 4096
	}
	mut d := new_lzma1_decoder(props, 'a'.bytes(), 4098)!
	d.copy_match(1, 2, -1) or {
		assert err.msg().contains('memlimit')
		assert d.output() == 'a'.bytes()
		return
	}
	assert false, 'match exceeded the remaining byte budget'
}
