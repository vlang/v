module http2

import encoding.hex

fn qfields(src []u8) ([]string, int) {
	mut out := []u8{}
	mut fs := Fields{}
	r := qpack_decode(src, mut out, mut fs, 1 << 20)
	mut got := []string{}
	for k in 0 .. fs.n {
		f := fs.f[k]
		got << out[f.name_off..f.name_off + f.name_len].bytestr() + ': ' +
			out[f.value_off..f.value_off + f.value_len].bytestr()
	}
	return got, r
}

fn test_qpack_rfc9204_b1() {
	// RFC 9204 B.1: a literal with a static name reference
	src := hex.decode('0000510b2f696e6465782e68746d6c') or { panic(err) }
	got, r := qfields(src)
	assert r == qpack_ok
	assert got == [':path: /index.html']
}

fn test_qpack_roundtrip() {
	mut b := []u8{}
	qpack_begin(mut b)
	qpack_field(mut b, ':status', '200')
	qpack_field(mut b, ':status', '418')
	qpack_field(mut b, 'Content-Type', 'text/plain;charset=utf-8')
	qpack_field(mut b, 'content-length', '42')
	qpack_field(mut b, 'X-Custom', 'v')
	assert b[2] == 0xc0 | 25 // :status 200 is static entry 25
	got, r := qfields(b)
	assert r == qpack_ok
	assert got == [':status: 200', ':status: 418', 'content-type: text/plain;charset=utf-8',
		'content-length: 42', 'x-custom: v']
}

fn test_qpack_huffman_and_static() {
	// :method GET, :scheme https, :path / , then www.example.com Huffman coded as :authority
	src := hex.decode('0000d1d7c1508cf1e3c2e5f23a6ba0ab90f4ff') or { panic(err) }
	got, r := qfields(src)
	assert r == qpack_ok
	assert got == [':method: GET', ':scheme: https', ':path: /', ':authority: www.example.com']
}

fn test_qpack_refuses_dynamic() {
	for s in ['0100d1', '0000' + '10', '0000' + '00', '0000' + '81', '00', '0000' + '5f'] {
		src := hex.decode(s) or { panic(err) }
		_, r := qfields(src)
		assert r == qpack_bad, s
	}
}

fn test_qpack_static_table() {
	assert qpack_names.len == qpack_static_len
	assert qpack_values.len == qpack_static_len
	assert qpack_names[25] == ':status' && qpack_values[25] == '200'
	assert qpack_names[54] == 'content-type' && qpack_values[54] == 'text/plain;charset=utf-8'
	assert qpack_names[98] == 'x-frame-options' && qpack_values[98] == 'sameorigin'
}

fn test_frame_header_round_trip_all_types() {
	for typ in [frame_data, frame_headers, frame_priority, frame_rst_stream, frame_settings,
		frame_push_promise, frame_ping, frame_goaway, frame_window_update, frame_continuation] {
		mut out := []u8{}
		write_frame_header(mut out, 123456, typ, flag_end_headers, 0x12345678)
		assert out.len == frame_header_len
		header := unsafe { read_frame_header(&out[0]) }
		assert header.length == 123456
		assert header.typ == typ
		assert header.flags == flag_end_headers
		assert header.stream == 0x12345678
	}
}

fn test_frame_header_length_boundaries() {
	for length in [0, max_frame_size] {
		mut out := []u8{}
		write_frame_header(mut out, length, frame_data, 0, 0)
		header := unsafe { read_frame_header(&out[0]) }
		assert header.length == length
	}
}

fn test_frame_header_masks_reserved_stream_bit() {
	bytes := [u8(0), 0, 0, frame_data, flag_ack, 0xff, 0xff, 0xff, 0xff]
	header := read_frame_header(&bytes[0])
	assert header.stream == 0x7fffffff
	assert header.flags == flag_ack
}

fn test_get_u32_reads_big_endian_patterns() {
	first := [u8(0x01), 0x23, 0x45, 0x67]
	second := [u8(0xff), 0x80, 0x00, 0x01]
	assert unsafe { get_u32(&first[0]) } == 0x01234567
	assert unsafe { get_u32(&second[0]) } == 0xff800001
}
