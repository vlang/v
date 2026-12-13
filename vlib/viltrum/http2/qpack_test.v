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
