// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module http

import net
import sync
import time

// h2_validate_request_pseudo's own doc comment covers the full RFC 9113
// §8.1.2/§8.3/§8.5 shape it enforces; these are pure, fast unit tests for
// it directly, independent of h2_server_test.v's own connection-level
// coverage -- in particular the CONNECT-specific branch, which nothing
// else in this module exercises. Mirrors h3_server_pseudo_test.v's shape
// exactly (RFC 9114 §4.1.1/§4.4 mirror RFC 9113 §8.1.2.2/§8.5 almost
// verbatim -- the same precedent h3_validate_request_pseudo's own doc
// comment already states for the outgoing side).
fn test_h2_validate_request_pseudo_accepts_an_ordinary_get() {
	h2_validate_request_pseudo([
		H2HeaderField{':method', 'GET'},
		H2HeaderField{':path', '/'},
		H2HeaderField{':scheme', 'https'},
		H2HeaderField{':authority', 'example.com'},
	])!
}

fn test_h2_validate_request_pseudo_rejects_ordinary_request_missing_scheme() {
	h2_validate_request_pseudo([
		H2HeaderField{':method', 'GET'},
		H2HeaderField{':path', '/'},
	]) or { return }
	assert false, 'expected an error for a GET request missing :scheme'
}

// A conforming CONNECT request (RFC 9113 §8.5): :method=CONNECT,
// :authority present, :scheme and :path both OMITTED. Regression test for
// a real bug: h2_validate_request_pseudo required :path/:scheme
// unconditionally, so this exact conforming shape was rejected as
// malformed (400) and never reached the Handler -- the same bug already
// found and fixed in h3_server.v's h3_validate_request_pseudo (Codex
// review, PR #28164 pullrequestreview-5044139767); h2_server.v had the
// identical gap, left as an explicitly out-of-scope follow-up in that
// same round.
fn test_h2_validate_request_pseudo_accepts_a_conforming_connect() {
	h2_validate_request_pseudo([
		H2HeaderField{':method', 'CONNECT'},
		H2HeaderField{':authority', 'example.com:443'},
	])!
}

fn test_h2_validate_request_pseudo_rejects_connect_with_scheme() {
	h2_validate_request_pseudo([
		H2HeaderField{':method', 'CONNECT'},
		H2HeaderField{':scheme', 'https'},
		H2HeaderField{':authority', 'example.com:443'},
	]) or { return }
	assert false, 'expected an error for a CONNECT request carrying :scheme'
}

fn test_h2_validate_request_pseudo_rejects_connect_with_path() {
	h2_validate_request_pseudo([
		H2HeaderField{':method', 'CONNECT'},
		H2HeaderField{':path', '/'},
		H2HeaderField{':authority', 'example.com:443'},
	]) or { return }
	assert false, 'expected an error for a CONNECT request carrying :path'
}

fn test_h2_validate_request_pseudo_rejects_connect_missing_authority() {
	h2_validate_request_pseudo([
		H2HeaderField{':method', 'CONNECT'},
	]) or { return }
	assert false, 'expected an error for a CONNECT request missing :authority'
}

// :authority's own match arm (above) only checks for duplication, never
// emptiness -- unlike :method/:path/:scheme, which all reject an empty
// value inline. That is fine for an ORDINARY request (RFC 9113 doesn't
// mandate a non-empty :authority when present at all), but RFC 9113 §8.5
// says a CONNECT request's :authority "MUST be provided" and "contains
// the host and port to connect to" -- an empty string satisfies neither.
// Found while reviewing this same diff's own CONNECT branch (Angle D,
// full-file read): a CONNECT request with a present-but-empty :authority
// would have set has_authority=true and slipped past the new
// !has_authority check.
fn test_h2_validate_request_pseudo_rejects_connect_with_empty_authority() {
	h2_validate_request_pseudo([
		H2HeaderField{':method', 'CONNECT'},
		H2HeaderField{':authority', ''},
	]) or { return }
	assert false, 'expected an error for a CONNECT request with an empty :authority'
}

// H2NoopPseudoTestTransport is a minimal, do-nothing H2Transport stand-in
// -- build_request (below) never touches c.transport at all (only
// s.headers/s.body), so no real pipe/socket is needed, just something
// satisfying the interface. A local, file-scoped fake rather than reusing
// h2_server_test.v's own new_pipe()/PipeEnd: each _test.v file compiles as
// its own independent unit (confirmed while writing this test -- a first
// attempt to reuse new_pipe() here failed with "unknown function", the
// same isolation h3_server_pseudo_test.v's own module doc comment already
// notes for its file), so a cross-file helper isn't visible here.
struct H2NoopPseudoTestTransport {}

fn (mut t H2NoopPseudoTestTransport) read(mut buf []u8) !int {
	return error_with_code('unused in this test', net.err_timed_out_code)
}

fn (mut t H2NoopPseudoTestTransport) write(buf []u8) !int {
	return buf.len
}

// build_request end-to-end for CONNECT: method decodes correctly and url
// stays empty (there is no :path to populate it from) -- the Handler, not
// this layer, is responsible for CONNECT-specific behavior. Mirrors
// test_h3_build_request_connect_yields_connect_method_and_empty_url
// (h3_server_pseudo_test.v).
fn test_h2_build_request_connect_yields_connect_method_and_empty_url() {
	mut c := &H2ServerConn{
		transport: H2Transport(&H2NoopPseudoTestTransport{})
	}
	s := &H2ServerStream{
		headers: [
			H2HeaderField{':method', 'CONNECT'},
			H2HeaderField{':authority', 'example.com:443'},
		]
	}
	req := c.build_request(s)!
	assert req.method == .connect
	assert req.url == ''
}

// Tests for the HTTP/2 framing layer (RFC 7540 Sections 4 and 6).

fn roundtrip(f H2Frame) !H2Frame {
	encoded := f.encode()
	decoded, consumed := h2_read_frame(encoded)!
	assert consumed == encoded.len, 'consumed ${consumed} != encoded ${encoded.len}'
	return decoded
}

// --- Frame header ---

fn test_frame_header_layout() {
	// DATA frame, length 5, flags END_STREAM, stream 1, payload "hello".
	f := H2Frame(H2DataFrame{
		stream_id:  1
		data:       'hello'.bytes()
		end_stream: true
	})
	enc := f.encode()
	// 9-byte header: length(3) type(1) flags(1) stream_id(4)
	assert enc[0] == 0 && enc[1] == 0 && enc[2] == 5 // length = 5
	assert enc[3] == h2_frame_data
	assert enc[4] == h2_flag_end_stream
	assert enc[5] == 0 && enc[6] == 0 && enc[7] == 0 && enc[8] == 1 // stream 1
	assert enc[9..] == 'hello'.bytes()

	h := h2_parse_frame_header(enc)!
	assert h.length == 5
	assert h.typ == h2_frame_data
	assert h.flags == h2_flag_end_stream
	assert h.stream_id == 1
}

fn test_frame_header_clears_reserved_bit() {
	// The reserved high bit of the stream id must be ignored on read.
	raw := [u8(0), 0, 0, h2_frame_window_update, 0, 0xff, 0xff, 0xff, 0xff, 0, 0, 0, 1]
	h := h2_parse_frame_header(raw)!
	assert h.stream_id == 0x7fff_ffff
}

// --- Round-trips for each frame type ---

fn test_roundtrip_data() {
	data := 'abc'.bytes()
	got := roundtrip(H2DataFrame{
		stream_id:  3
		data:       data
		end_stream: true
	})!
	d := got as H2DataFrame
	assert d.stream_id == 3
	assert d.data == data
	assert d.end_stream
}

fn test_roundtrip_headers_plain() {
	fragment := [u8(0x82), 0x86, 0x84]
	got := roundtrip(H2HeadersFrame{
		stream_id:   1
		fragment:    fragment
		end_stream:  true
		end_headers: true
	})!
	h := got as H2HeadersFrame
	assert h.stream_id == 1
	assert h.fragment == fragment
	assert h.end_stream
	assert h.end_headers
	assert !h.has_priority
}

fn test_roundtrip_headers_with_priority() {
	fragment := [u8(0x88)]
	got := roundtrip(H2HeadersFrame{
		stream_id:    5
		fragment:     fragment
		end_headers:  true
		has_priority: true
		exclusive:    true
		stream_dep:   3
		weight:       201
	})!
	h := got as H2HeadersFrame
	assert h.has_priority
	assert h.exclusive
	assert h.stream_dep == 3
	assert h.weight == 201
	assert h.fragment == fragment
}

fn test_roundtrip_priority() {
	got := roundtrip(H2PriorityFrame{
		stream_id:  7
		exclusive:  false
		stream_dep: 1
		weight:     16
	})!
	p := got as H2PriorityFrame
	assert p.stream_id == 7
	assert p.stream_dep == 1
	assert p.weight == 16
	assert !p.exclusive
}

fn test_roundtrip_rst_stream() {
	got := roundtrip(H2RstStreamFrame{
		stream_id:  9
		error_code: u32(H2ErrorCode.cancel)
	})!
	r := got as H2RstStreamFrame
	assert r.stream_id == 9
	assert r.error_code == u32(H2ErrorCode.cancel)
}

fn test_roundtrip_settings() {
	got := roundtrip(H2SettingsFrame{
		settings: [
			H2Setting{h2_settings_header_table_size, 4096},
			H2Setting{h2_settings_enable_push, 0},
			H2Setting{h2_settings_initial_window_size, 65535},
		]
	})!
	s := got as H2SettingsFrame
	assert !s.ack
	assert s.settings.len == 3
	assert s.settings[0].id == h2_settings_header_table_size
	assert s.settings[0].value == 4096
	assert s.settings[1].id == h2_settings_enable_push
	assert s.settings[1].value == 0
	assert s.settings[2].value == 65535
}

fn test_roundtrip_settings_ack() {
	got := roundtrip(H2SettingsFrame{
		ack: true
	})!
	s := got as H2SettingsFrame
	assert s.ack
	assert s.settings.len == 0
}

fn test_roundtrip_push_promise() {
	fragment := [u8(0x82), 0x84]
	got := roundtrip(H2PushPromiseFrame{
		stream_id:          1
		promised_stream_id: 2
		fragment:           fragment
		end_headers:        true
	})!
	p := got as H2PushPromiseFrame
	assert p.stream_id == 1
	assert p.promised_stream_id == 2
	assert p.fragment == fragment
	assert p.end_headers
}

fn test_roundtrip_ping() {
	data := [u8(1), 2, 3, 4, 5, 6, 7, 8]
	got := roundtrip(H2PingFrame{
		ack:  true
		data: data
	})!
	p := got as H2PingFrame
	assert p.ack
	assert p.data == data
}

fn test_roundtrip_goaway() {
	debug_data := 'oops'.bytes()
	got := roundtrip(H2GoawayFrame{
		last_stream_id: 7
		error_code:     u32(H2ErrorCode.protocol_error)
		debug_data:     debug_data
	})!
	g := got as H2GoawayFrame
	assert g.last_stream_id == 7
	assert g.error_code == u32(H2ErrorCode.protocol_error)
	assert g.debug_data == debug_data
}

fn test_roundtrip_window_update() {
	got := roundtrip(H2WindowUpdateFrame{
		stream_id:             0
		window_size_increment: 65535
	})!
	w := got as H2WindowUpdateFrame
	assert w.stream_id == 0
	assert w.window_size_increment == 65535
}

fn test_roundtrip_continuation() {
	fragment := [u8(0x40), 0x88]
	got := roundtrip(H2ContinuationFrame{
		stream_id:   3
		fragment:    fragment
		end_headers: true
	})!
	c := got as H2ContinuationFrame
	assert c.stream_id == 3
	assert c.fragment == fragment
	assert c.end_headers
}

// --- Padding ---

fn test_data_padding_decode() {
	data := 'hi'.bytes()
	// Hand-built padded DATA frame: pad length 3, data "hi", 3 pad bytes.
	mut payload := [u8(3)] // pad length
	payload << data
	payload << [u8(0), 0, 0] // padding
	raw := h2_frame_bytes(h2_frame_data, h2_flag_padded, 1, payload)
	frame, _ := h2_read_frame(raw)!
	d := frame as H2DataFrame
	assert d.data == data
}

fn test_padding_length_exceeds_frame_rejected() {
	// pad length 5 but only 2 bytes of payload after it -> error.
	payload := [u8(5), 0x61, 0x62]
	raw := h2_frame_bytes(h2_frame_data, h2_flag_padded, 1, payload)
	h2_read_frame(raw) or { return }
	assert false, 'expected pad-length error'
}

// --- Unknown frames ---

fn test_unknown_frame_preserved() {
	payload := [u8(0xde), 0xad, 0xbe, 0xef]
	// Type 0x16 is not defined; it must be preserved, not rejected.
	raw := h2_frame_bytes(0x16, 0x0, 0, payload)
	frame, consumed := h2_read_frame(raw)!
	assert consumed == raw.len
	u := frame as H2UnknownFrame
	assert u.header.typ == 0x16
	assert u.payload == payload
	// And it round-trips back to the same bytes.
	assert frame.encode() == raw
}

// --- Structural validation ---

fn test_read_frame_truncated_payload() {
	// Header claims 10 bytes of payload but none follow.
	raw := [u8(0), 0, 10, h2_frame_data, 0, 0, 0, 0, 1]
	h2_read_frame(raw) or { return }
	assert false, 'expected truncated payload error'
}

fn test_settings_bad_length_rejected() {
	// SETTINGS payload not a multiple of 6.
	raw := h2_frame_bytes(h2_frame_settings, 0, 0, [u8(0), 1, 0, 0, 0])
	h2_read_frame(raw) or { return }
	assert false, 'expected SETTINGS length error'
}

fn test_settings_ack_with_payload_rejected() {
	raw := h2_frame_bytes(h2_frame_settings, h2_flag_ack, 0, [u8(0), 1, 0, 0, 0x10, 0])
	h2_read_frame(raw) or { return }
	assert false, 'expected SETTINGS ACK payload error'
}

fn test_window_update_bad_length_rejected() {
	raw := h2_frame_bytes(h2_frame_window_update, 0, 0, [u8(0), 0, 1])
	h2_read_frame(raw) or { return }
	assert false, 'expected WINDOW_UPDATE length error'
}

fn test_ping_bad_length_rejected() {
	raw := h2_frame_bytes(h2_frame_ping, 0, 0, [u8(1), 2, 3, 4])
	h2_read_frame(raw) or { return }
	assert false, 'expected PING length error'
}

fn test_data_on_stream_zero_rejected() {
	raw := h2_frame_bytes(h2_frame_data, 0, 0, 'x'.bytes())
	h2_read_frame(raw) or { return }
	assert false, 'expected DATA-on-stream-0 error'
}

fn test_settings_on_nonzero_stream_rejected() {
	raw := h2_frame_bytes(h2_frame_settings, 0, 1, [])
	h2_read_frame(raw) or { return }
	assert false, 'expected SETTINGS-on-stream-1 error'
}

// --- Multiple frames back to back ---

fn test_read_consecutive_frames() {
	data := 'one'.bytes()
	mut buf := []u8{}
	buf << H2Frame(H2SettingsFrame{}).encode()
	buf << H2Frame(H2DataFrame{
		stream_id: 1
		data:      data
	}).encode()
	buf << H2Frame(H2PingFrame{
		data: [u8(0), 0, 0, 0, 0, 0, 0, 9]
	}).encode()

	mut pos := 0
	f1, c1 := h2_read_frame(buf[pos..])!
	pos += c1
	f2, c2 := h2_read_frame(buf[pos..])!
	pos += c2
	f3, c3 := h2_read_frame(buf[pos..])!
	pos += c3
	assert pos == buf.len
	assert f1 is H2SettingsFrame
	d := f2 as H2DataFrame
	assert d.data == data
	p := f3 as H2PingFrame
	assert p.data[7] == 9
}

// Tests for the HPACK implementation (RFC 7541). The byte sequences below are
// the worked examples from RFC 7541 Appendix C; decoding them is the canonical
// correctness check for an HPACK decoder.

// hexb parses a hex string (spaces allowed) into bytes.
fn hexb(s string) []u8 {
	clean := s.replace(' ', '').replace('\n', '')
	mut out := []u8{cap: clean.len / 2}
	for i := 0; i + 1 < clean.len; i += 2 {
		hi := hex_nibble(clean[i])
		lo := hex_nibble(clean[i + 1])
		out << u8((hi << 4) | lo)
	}
	return out
}

fn hex_nibble(c u8) u8 {
	return match c {
		`0`...`9` { c - `0` }
		`a`...`f` { c - `a` + 10 }
		`A`...`F` { c - `A` + 10 }
		else { 0 }
	}
}

fn assert_fields(got []H2HeaderField, want [][]string) {
	assert got.len == want.len, 'field count: got ${got.len}, want ${want.len}'
	for i, w in want {
		assert got[i].name == w[0], 'field ${i} name: got "${got[i].name}", want "${w[0]}"'
		assert got[i].value == w[1], 'field ${i} value: got "${got[i].value}", want "${w[1]}"'
	}
}

// --- Integer representation (RFC 7541 Section 5.1) ---

fn test_hpack_integer_examples() {
	// C.1.1: encode 10 with a 5-bit prefix -> single byte 0x0a.
	mut b := []u8{}
	h2_hpack_write_int(mut b, 10, 5, 0)
	assert b == [u8(0x0a)]
	mut r := H2HpackReader{
		buf: b
	}
	assert r.read_int(5)! == 10

	// C.1.2: encode 1337 with a 5-bit prefix -> 0x1f 0x9a 0x0a.
	b = []u8{}
	h2_hpack_write_int(mut b, 1337, 5, 0)
	assert b == [u8(0x1f), 0x9a, 0x0a]
	r = H2HpackReader{
		buf: b
	}
	assert r.read_int(5)! == 1337

	// C.1.3: encode 42 with an 8-bit prefix -> single byte 0x2a.
	b = []u8{}
	h2_hpack_write_int(mut b, 42, 8, 0)
	assert b == [u8(0x2a)]
	r = H2HpackReader{
		buf: b
	}
	assert r.read_int(8)! == 42
}

fn test_hpack_integer_overflow_rejected() {
	// A run of continuation bytes with the high bit always set must not loop
	// forever or overflow; it should error.
	bad := [u8(0x1f), 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80]
	mut r := H2HpackReader{
		buf: bad
	}
	r.read_int(5) or { return }
	assert false, 'expected integer overflow error'
}

// --- Huffman coding (RFC 7541 Section 5.2) ---

fn test_huffman_roundtrip() {
	samples := ['', 'www.example.com', 'no-cache', 'custom-value', '/sample/path',
		'Mon, 21 Oct 2013 20:13:21 GMT', 'https://www.example.com', 'private']
	for s in samples {
		enc := h2_huffman_encode(s.bytes())
		dec := h2_huffman_decode(enc)!
		assert dec.bytestr() == s, 'huffman roundtrip failed for "${s}"'
	}
}

fn test_huffman_known_vector() {
	// "www.example.com" Huffman-encoded, from RFC 7541 C.4.1.
	enc := hexb('f1e3c2e5f23a6ba0ab90f4ff')
	dec := h2_huffman_decode(enc)!
	assert dec.bytestr() == 'www.example.com'
}

fn test_huffman_codes_rebuilt_from_lengths() {
	// The HPACK table now ships only the bit lengths; the canonical codes are
	// rebuilt at startup via compress.huffman. Pin a few known codes from RFC 7541
	// Appendix B so a bad rebuild (or a future builder change) is caught.
	assert h2_huffman_table.codes.len == 257
	assert h2_huffman_table.lengths.len == 257
	// symbol 0 (NUL): 0x1ff8 / 13 bits
	assert h2_huffman_table.codes[0] == 0x1ff8
	assert h2_huffman_table.lengths[0] == 13
	// '0' (0x30): 0x0 / 5 bits, '1': 0x1 / 5 bits, 'a' (0x61): 0x3 / 5 bits
	assert h2_huffman_table.codes[0x30] == 0x0
	assert h2_huffman_table.lengths[0x30] == 5
	assert h2_huffman_table.codes[0x31] == 0x1
	assert h2_huffman_table.codes[0x61] == 0x3
	// EOS (256): 0x3fffffff / 30 bits
	assert h2_huffman_table.codes[256] == 0x3fffffff
	assert h2_huffman_table.lengths[256] == 30
}

fn test_huffman_rejects_padding_not_all_ones() {
	// Valid encoding of "0" is 5 bits (00000); pad the rest of the byte with
	// zeros instead of ones -> invalid per RFC 7541 Section 5.2.
	bad := [u8(0x00)] // '0' code is 00000, then 000 padding (not all ones)
	h2_huffman_decode(bad) or { return }
	assert false, 'expected invalid huffman padding error'
}

// --- C.2: Header field representations ---

fn test_hpack_c_2_1_literal_incremental() {
	mut d := H2HpackDecoder{}
	fields := d.decode(hexb('400a 6375 7374 6f6d 2d6b 6579 0d63 7573 746f 6d2d 6865 6164 6572'))!
	assert_fields(fields, [['custom-key', 'custom-header']])
	// Added to the dynamic table: size = 10 + 13 + 32 = 55.
	assert d.dyn_table.entries.len == 1
	assert d.dyn_table.cur_size == 55
	assert d.dyn_table.entries[0].name == 'custom-key'
}

fn test_hpack_c_2_2_literal_without_indexing() {
	mut d := H2HpackDecoder{}
	fields := d.decode(hexb('040c 2f73 616d 706c 652f 7061 7468'))!
	assert_fields(fields, [[':path', '/sample/path']])
	assert d.dyn_table.entries.len == 0
}

fn test_hpack_c_2_3_never_indexed() {
	mut d := H2HpackDecoder{}
	fields := d.decode(hexb('1008 7061 7373 776f 7264 0673 6563 7265 74'))!
	assert_fields(fields, [['password', 'secret']])
	assert d.dyn_table.entries.len == 0
}

fn test_hpack_c_2_4_indexed() {
	mut d := H2HpackDecoder{}
	fields := d.decode(hexb('82'))!
	assert_fields(fields, [[':method', 'GET']])
}

// --- C.3: Request sequence without Huffman, shared decoder ---

fn test_hpack_c_3_request_sequence() {
	mut d := H2HpackDecoder{}

	f1 := d.decode(hexb('8286 8441 0f77 7777 2e65 7861 6d70 6c65 2e63 6f6d'))!
	assert_fields(f1, [[':method', 'GET'], [':scheme', 'http'], [':path', '/'],
		[':authority', 'www.example.com']])
	assert d.dyn_table.cur_size == 57

	f2 := d.decode(hexb('8286 84be 5808 6e6f 2d63 6163 6865'))!
	assert_fields(f2, [[':method', 'GET'], [':scheme', 'http'], [':path', '/'],
		[':authority', 'www.example.com'], ['cache-control', 'no-cache']])

	f3 :=
		d.decode(hexb('8287 85bf 400a 6375 7374 6f6d 2d6b 6579 0c63 7573 746f 6d2d 7661 6c75 65'))!
	assert_fields(f3, [[':method', 'GET'], [':scheme', 'https'], [':path', '/index.html'],
		[':authority', 'www.example.com'], ['custom-key', 'custom-value']])
}

// --- C.4: Request sequence with Huffman, shared decoder ---

fn test_hpack_c_4_request_sequence_huffman() {
	mut d := H2HpackDecoder{}

	f1 := d.decode(hexb('8286 8441 8cf1 e3c2 e5f2 3a6b a0ab 90f4 ff'))!
	assert_fields(f1, [[':method', 'GET'], [':scheme', 'http'], [':path', '/'],
		[':authority', 'www.example.com']])

	f2 := d.decode(hexb('8286 84be 5886 a8eb 1064 9cbf'))!
	assert_fields(f2, [[':method', 'GET'], [':scheme', 'http'], [':path', '/'],
		[':authority', 'www.example.com'], ['cache-control', 'no-cache']])

	f3 := d.decode(hexb('8287 85bf 4088 25a8 49e9 5ba9 7d7f 8925 a849 e95b b8e8 b4bf'))!
	assert_fields(f3, [[':method', 'GET'], [':scheme', 'https'], [':path', '/index.html'],
		[':authority', 'www.example.com'], ['custom-key', 'custom-value']])
}

// --- Dynamic table eviction (RFC 7541 Sections 4.3, 4.4) ---

fn test_dyn_table_eviction_on_add() {
	// Mirrors python-hpack's eviction test: a 66-byte table holds only one of
	// these two entries at a time.
	mut t := H2DynTable{
		max_size: 66
	}
	t.add('a', 'b') // size = 1 + 1 + 32 = 34
	assert t.entries.len == 1
	assert t.cur_size == 34
	t.add('long-custom-header', 'longish value') // size = 18 + 13 + 32 = 63
	assert t.entries.len == 1
	assert t.entries[0].name == 'long-custom-header'
	assert t.cur_size == 63
}

fn test_dyn_table_oversized_entry_empties_table() {
	mut t := H2DynTable{
		max_size: 64
	}
	t.add('a', 'b')
	assert t.entries.len == 1
	// An entry larger than the whole table empties it and is not added.
	t.add('x'.repeat(100), '')
	assert t.entries.len == 0
	assert t.cur_size == 0
}

fn test_dyn_table_resize_evicts() {
	mut t := H2DynTable{}
	t.add('a', 'b')
	t.add('c', 'd')
	assert t.entries.len == 2
	t.set_max_size(34) // room for exactly one 34-byte entry (the newest)
	assert t.entries.len == 1
	assert t.entries[0].name == 'c'
	t.set_max_size(0)
	assert t.entries.len == 0
	assert t.cur_size == 0
}

// A "size update then re-add" sequence exercised through the decoder: an
// indexed reference to an evicted entry must fail.
fn test_decoder_dynamic_indexing_and_eviction() {
	mut d := H2HpackDecoder{}
	// Literal incremental indexing of custom-key: custom-header (size 55).
	_ := d.decode(hexb('400a 6375 7374 6f6d 2d6b 6579 0d63 7573 746f 6d2d 6865 6164 6572'))!
	assert d.dyn_table.entries.len == 1
	// Index 62 now refers to that entry.
	f := d.decode([u8(0xbe)])!
	assert_fields(f, [['custom-key', 'custom-header']])
	// Shrinking the table to 0 evicts it; index 62 is then out of range.
	d.decode([u8(0x20)])! // dynamic table size update to 0
	assert d.dyn_table.entries.len == 0
	d.decode([u8(0xbe)]) or { return }
	assert false, 'expected out-of-range error after eviction'
}

// --- Encoder + round-trip ---

fn test_hpack_encode_indexed_static() {
	mut e := H2HpackEncoder{}
	// :method GET is static index 2 -> single byte 0x82.
	out := e.encode([H2HeaderField{':method', 'GET'}])
	assert out == [u8(0x82)]
}

fn test_hpack_roundtrip() {
	fields := [
		H2HeaderField{':method', 'GET'},
		H2HeaderField{':scheme', 'https'},
		H2HeaderField{':authority', 'example.com'},
		H2HeaderField{':path', '/index.html'},
		H2HeaderField{'user-agent', 'v.http/0.1'},
		H2HeaderField{'accept', '*/*'},
		H2HeaderField{'cookie', 'session=abc123'},
	]
	mut e := H2HpackEncoder{}
	mut d := H2HpackDecoder{}
	encoded := e.encode(fields)
	decoded := d.decode(encoded)!
	assert_fields(decoded, [[':method', 'GET'], [':scheme', 'https'], [':authority', 'example.com'],
		[':path', '/index.html'], ['user-agent', 'v.http/0.1'], ['accept', '*/*'],
		['cookie', 'session=abc123']])
}

// --- Decoder error handling ---

fn test_hpack_rejects_zero_index() {
	mut d := H2HpackDecoder{}
	d.decode([u8(0x80)]) or { return } // indexed header field, index 0
	assert false, 'expected error for index 0'
}

fn test_hpack_rejects_out_of_range_index() {
	mut d := H2HpackDecoder{}
	d.decode([u8(0xff), 0x00]) or { return } // index 62, dynamic table empty
	assert false, 'expected error for out-of-range index'
}

fn test_hpack_rejects_size_update_after_field() {
	mut d := H2HpackDecoder{}
	// Indexed field (0x82) followed by a dynamic table size update (0x20).
	d.decode([u8(0x82), 0x20]) or { return }
	assert false, 'expected error for size update after field'
}

fn test_hpack_rejects_size_update_over_limit() {
	mut d := H2HpackDecoder{}
	d.set_max_dynamic_size(4096)
	// 0x3f e0 0f = dynamic table size update to 4096+... well over 4096.
	// Dynamic table size update to 8192 (> 4096 limit).
	d.decode([u8(0x3f), 0xe1, 0x3f]) or { return }
	assert false, 'expected error for size update over limit'
}

fn test_hpack_rejects_size_update_with_negative_limit() {
	mut d := H2HpackDecoder{}
	d.set_max_dynamic_size(-1)
	// Even a zero size update exceeds a negative limit.
	d.decode([u8(0x20)]) or {
		assert err.msg() == 'hpack: dynamic table size update 0 exceeds limit -1'
		assert d.dyn_table.max_size == -1
		return
	}
	assert false, 'expected error for size update with a negative limit'
}

fn test_hpack_rejects_truncating_size_update() {
	mut d := H2HpackDecoder{}
	// A size update of 2^63 narrows to 0 as a 32-bit int and to a negative
	// 64-bit int, so it must be checked against the limit before narrowing.
	mut block := []u8{}
	h2_hpack_write_int(mut block, u64(1) << 63, 5, 0x20)
	d.decode(block) or {
		assert d.dyn_table.max_size == h2_hpack_default_table_size
		return
	}
	assert false, 'expected error for size update 2^63, got table size ${d.dyn_table.max_size}'
}

fn test_hpack_rejects_truncating_index() {
	mut d := H2HpackDecoder{}
	// Insert one dynamic entry, so dynamic index 1 (HPACK index 62) is valid.
	_ := d.decode(hexb('400a 6375 7374 6f6d 2d6b 6579 0d63 7573 746f 6d2d 6865 6164 6572'))!
	// Indexed representation with idx = 2^32 + 62: it truncates to 62 (a valid
	// dynamic index) when narrowed to a 32-bit int, but must be rejected.
	mut block := []u8{}
	h2_hpack_write_int(mut block, u64(0x1_0000_0000) + 62, 7, 0x80)
	d.decode(block) or { return }
	assert false, 'expected out-of-range error for truncating index'
}

fn test_hpack_rejects_truncating_string_length() {
	mut d := H2HpackDecoder{}
	mut block := []u8{}
	block << 0x00 // literal without indexing, name index 0
	block << 0x00 // empty name (H=0, length 0)
	// Value string length = 2^32 + 5, which truncates to 5 in a 32-bit int.
	h2_hpack_write_int(mut block, u64(0x1_0000_0000) + 5, 7, 0x00)
	// No value bytes follow; the oversized length must be rejected cleanly.
	d.decode(block) or { return }
	assert false, 'expected length-exceeds-buffer error for truncating string length'
}

// A decoded HTTP/2 field is copied into an `http.Header` before the message
// reaches the application: by `h2_response_to_http` on the client, and by
// `H2ServerConn.build_request` on the server. `Header.add_custom` refuses a
// name that is not a token and a field past `max_headers`, and both callers
// used to ignore that, so the message was delivered without the field.
//
// These tests check that such a message is refused instead (RFC 9113
// sections 8.1.1 and 8.2.1), together with a value that contains CR, LF or
// NUL, and that unusual but legal fields still arrive unchanged. The client
// is driven through the glue that `fetch` uses for both of its HTTP/2 paths:
// `Request.h2_exchange` over an `H2Conn`, and `do_h2` over an `H2MuxConn`.
// The server is `serve_h2_conn`. No socket is involved.

// pipe_read_timeout fails a read that waits this long, so that a missing
// answer fails the test instead of blocking it.
const pipe_read_timeout = 20 * time.second

// FieldPipeBuf is a one-way in-memory byte queue with blocking reads.
struct FieldPipeBuf {
mut:
	mu     &sync.Mutex = sync.new_mutex()
	data   []u8
	closed bool
}

fn (mut p FieldPipeBuf) write(buf []u8) !int {
	p.mu.lock()
	defer {
		p.mu.unlock()
	}
	if p.closed {
		return error('pipe: write to a closed pipe')
	}
	p.data << buf
	return buf.len
}

fn (mut p FieldPipeBuf) read(mut buf []u8) !int {
	start := time.now()
	for {
		p.mu.lock()
		if p.data.len > 0 {
			n := if p.data.len > buf.len { buf.len } else { p.data.len }
			for i in 0 .. n {
				buf[i] = p.data[i]
			}
			p.data = p.data[n..].clone()
			p.mu.unlock()
			return n
		}
		closed := p.closed
		p.mu.unlock()
		if closed {
			return error('pipe: closed')
		}
		if time.since(start) > pipe_read_timeout {
			return error('pipe: nothing to read after ${pipe_read_timeout}')
		}
		time.sleep(time.millisecond)
	}
	return 0
}

fn (mut p FieldPipeBuf) close() {
	p.mu.lock()
	p.closed = true
	p.mu.unlock()
}

// FieldPipeEnd is one end of a two-way pipe. It satisfies H2Transport.
@[heap]
struct FieldPipeEnd {
mut:
	incoming &FieldPipeBuf
	outgoing &FieldPipeBuf
}

fn (mut p FieldPipeEnd) read(mut buf []u8) !int {
	return p.incoming.read(mut buf)!
}

fn (mut p FieldPipeEnd) write(buf []u8) !int {
	return p.outgoing.write(buf)!
}

fn (mut p FieldPipeEnd) close() {
	p.incoming.close()
	p.outgoing.close()
}

fn new_field_pipe() (&FieldPipeEnd, &FieldPipeEnd) {
	mut a := &FieldPipeBuf{}
	mut b := &FieldPipeBuf{}
	return &FieldPipeEnd{
		incoming: b
		outgoing: a
	}, &FieldPipeEnd{
		incoming: a
		outgoing: b
	}
}

// FrameSource reads HTTP/2 frames from a pipe end.
struct FrameSource {
mut:
	end &FieldPipeEnd
	buf []u8
}

fn (mut s FrameSource) fill(n int) ! {
	for s.buf.len < n {
		mut tmp := []u8{len: 4096}
		got := s.end.read(mut tmp)!
		s.buf << tmp[..got]
	}
}

fn (mut s FrameSource) skip(n int) ! {
	s.fill(n)!
	s.buf = s.buf[n..].clone()
}

fn (mut s FrameSource) next() !H2Frame {
	s.fill(h2_frame_header_len)!
	header := h2_parse_frame_header(s.buf)!
	total := h2_frame_header_len + int(header.length)
	s.fill(total)!
	frame := h2_parse_frame(header, s.buf[h2_frame_header_len..total])!
	s.buf = s.buf[total..].clone()
	return frame
}

// message_frames returns the frames of one message on stream `id`: a HEADERS
// block with `fields`, a DATA frame when `body` is not empty, and a trailing
// HEADERS block when `trailers` is not empty.
fn message_frames(mut enc H2HpackEncoder, id u32, fields []H2HeaderField, body string, trailers []H2HeaderField) []u8 {
	mut out := H2Frame(H2HeadersFrame{
		stream_id:   id
		fragment:    enc.encode(fields)
		end_headers: true
		end_stream:  body == '' && trailers.len == 0
	}).encode()
	if body != '' {
		out << H2Frame(H2DataFrame{
			stream_id:  id
			data:       body.bytes()
			end_stream: trailers.len == 0
		}).encode()
	}
	if trailers.len > 0 {
		out << H2Frame(H2HeadersFrame{
			stream_id:   id
			fragment:    enc.encode(trailers)
			end_headers: true
			end_stream:  true
		}).encode()
	}
	return out
}

// with_byte returns `prefix`, the byte `b`, and `suffix`.
fn with_byte(prefix string, b u8, suffix string) string {
	mut bytes := prefix.bytes()
	bytes << b
	bytes << suffix.bytes()
	return bytes.bytestr()
}

// undeliverable_names returns field names that pass the lowercase and
// non-empty checks, and that are not tokens (RFC 9110 section 5.1), so
// that a `Header` can not store them.
fn undeliverable_names() []string {
	return ['x bad', 'x:bad', 'x@bad', 'x(bad)', with_byte('x', 0, 'bad'), 'x\rbad', 'x\nbad',
		with_byte('x', 0x7f, 'bad'), with_byte('x-caf', 0xe9, '')]
}

// forbidden_values returns field values that contain CR, LF or NUL, at the
// start, in the middle and at the end.
fn forbidden_values() []string {
	mut values := []string{}
	for b in [u8(`\r`), `\n`, 0] {
		values << with_byte('a', b, 'x-injected: 1')
		values << with_byte('', b, 'a')
		values << with_byte('a', b, '')
	}
	return values
}

// legal_fields returns fields that are unusual and well-formed: a TAB inside
// a value, bytes above 0x7f, an empty value, and a name made of the token
// characters that are not letters.
fn legal_fields() []H2HeaderField {
	return [
		H2HeaderField{'x-tab', 'a\tb'},
		H2HeaderField{'x-utf8', 'caf\xc3\xa9'},
		H2HeaderField{'x-obs-text', [u8(0x80), 0xe9, 0xff].bytestr()},
		H2HeaderField{'x-empty', ''},
		H2HeaderField{"x!#$%&'*+-.^_`|~0", 'token'},
	]
}

// numbered_fields returns `n` fields `<prefix>0` .. `<prefix><n-1>`, each
// with its number as the value.
fn numbered_fields(prefix string, n int) []H2HeaderField {
	return []H2HeaderField{len: n, init: H2HeaderField{'${prefix}${index}', index.str()}}
}

// assert_in_header checks that `h` holds each of `fields`, with the value unchanged.
fn assert_in_header(h Header, fields []H2HeaderField, label string) {
	for f in fields {
		assert h.custom_values(f.name) == [f.value], '${label}: field `${f.name}`'
	}
}

// --- client -------------------------------------------------------------------

// ScriptedTransport plays a fixed script of server bytes to the synchronous client.
struct ScriptedTransport {
mut:
	inbound []u8
	rpos    int
}

fn (mut t ScriptedTransport) read(mut buf []u8) !int {
	if t.rpos >= t.inbound.len {
		return error('eof')
	}
	n := if t.inbound.len - t.rpos > buf.len { buf.len } else { t.inbound.len - t.rpos }
	for i in 0 .. n {
		buf[i] = t.inbound[t.rpos + i]
	}
	t.rpos += n
	return n
}

fn (mut t ScriptedTransport) write(buf []u8) !int {
	return buf.len
}

// fetch_sync runs a GET over an `H2Conn`, the client of the one-shot https
// path, against a server that answers with the given response.
fn fetch_sync(fields []H2HeaderField, body string, trailers []H2HeaderField) !Response {
	mut enc := H2HpackEncoder{}
	mut inbound := H2Frame(H2SettingsFrame{}).encode()
	inbound << H2Frame(H2SettingsFrame{
		ack: true
	}).encode()
	inbound << message_frames(mut enc, 1, fields, body, trailers)
	mut conn := new_h2_conn(&ScriptedTransport{
		inbound: inbound
	})
	req := Request{}
	return req.h2_exchange(mut conn, .get, 'example.com', 443, '/', '', new_header())
}

// answer_request plays the server of one multiplexed connection: it answers
// the request HEADERS with the given response, and reads what the client
// sends until the pipe is closed.
fn answer_request(mut end FieldPipeEnd, fields []H2HeaderField, body string, trailers []H2HeaderField) {
	mut frames := FrameSource{
		end: end
	}
	frames.skip(h2_client_preface.len) or { return }
	end.write(H2Frame(H2SettingsFrame{}).encode()) or { return }
	mut enc := H2HpackEncoder{}
	for {
		frame := frames.next() or { return }
		match frame {
			H2SettingsFrame {
				if !frame.ack {
					end.write(H2Frame(H2SettingsFrame{
						ack: true
					}).encode()) or { return }
				}
			}
			H2HeadersFrame {
				end.write(message_frames(mut enc, frame.stream_id, fields, body, trailers)) or {
					return
				}
			}
			else {}
		}
	}
}

// fetch_mux runs a GET over an `H2MuxConn`, the client of the pooled https
// path, against a server that answers with the given response.
fn fetch_mux(fields []H2HeaderField, body string, trailers []H2HeaderField) !Response {
	mut client_end, mut server_end := new_field_pipe()
	mut conn := new_h2_mux_conn(client_end, fn [mut client_end] () {
		client_end.close()
	})
	server := spawn answer_request(mut server_end, fields, body, trailers)
	defer {
		// Closes the pipe, which ends the reader of `conn` and the server.
		conn.release()
		server.wait()
	}
	req := &Request{}
	return do_h2(req, mut conn, .get, 'example.com', 443, '/', '', new_header())
}

// ClientResult is what a GET returned: a response, or an error.
struct ClientResult {
	client   string // which client ran the request
	ok       bool
	resp     Response
	err_msg  string
	too_many bool // the error is a HeaderLimitError
}

// summary describes the result for an assert message.
fn (r ClientResult) summary() string {
	if r.ok {
		return '${r.client}: got a ${r.resp.status_code} response with the fields ${r.resp.header.keys()}'
	}
	return '${r.client}: ${r.err_msg}'
}

// client_error returns the result of `client` for a request that failed with `err`.
fn client_error(client string, err IError) ClientResult {
	return ClientResult{
		client:   client
		err_msg:  err.msg()
		too_many: err is HeaderLimitError
	}
}

// fetch_both runs the same exchange over both clients.
fn fetch_both(fields []H2HeaderField, body string, trailers []H2HeaderField) []ClientResult {
	mut results := []ClientResult{}
	if resp := fetch_sync(fields, body, trailers) {
		results << ClientResult{
			client: 'H2Conn'
			ok:     true
			resp:   resp
		}
	} else {
		results << client_error('H2Conn', err)
	}
	if resp := fetch_mux(fields, body, trailers) {
		results << ClientResult{
			client: 'H2MuxConn'
			ok:     true
			resp:   resp
		}
	} else {
		results << client_error('H2MuxConn', err)
	}
	return results
}

// response_with returns the header block of a 200 response with `fields`.
fn response_with(fields ...H2HeaderField) []H2HeaderField {
	mut block := [H2HeaderField{':status', '200'}, H2HeaderField{'content-type', 'text/plain'}]
	block << fields
	return block
}

fn test_client_fails_for_a_response_field_with_an_invalid_name() {
	for name in undeliverable_names() {
		for r in fetch_both(response_with(H2HeaderField{name, 'v'}), 'body', []) {
			assert !r.ok, '${name.bytes()}: ${r.summary()}'
			assert r.err_msg.contains('malformed response: invalid header field name'), '${name.bytes()}: ${r.summary()}'
		}
	}
}

fn test_client_fails_for_a_response_field_value_with_cr_lf_or_nul() {
	for value in forbidden_values() {
		for r in fetch_both(response_with(H2HeaderField{'x-note', value}), 'body', []) {
			assert !r.ok, '${value.bytes()}: ${r.summary()}'
			assert r.err_msg.contains('malformed response: forbidden NUL/CR/LF octet in value of "x-note"'), '${value.bytes()}: ${r.summary()}'
		}
	}
}

fn test_client_fails_for_a_response_with_conflicting_content_length_values() {
	// RFC 9110 section 8.6. The 4-byte body matches one of the two values.
	for lengths in [['0', '4'], ['4', '0']] {
		fields := response_with(H2HeaderField{'content-length', lengths[0]}, H2HeaderField{'content-length', lengths[1]})
		for r in fetch_both(fields, 'body', []) {
			assert !r.ok, '${lengths}: ${r.summary()}'
			assert r.err_msg.contains('malformed response: conflicting content-length values ${lengths[0]} and ${lengths[1]}'), '${lengths}: ${r.summary()}'
		}
	}
}

fn test_client_fails_for_conflicting_content_length_values_past_the_u64_range() {
	// A 304 response has no body length check that would reject them later.
	lengths := ['18446744073709551616', '18446744073709551617']
	for status in ['200', '304'] {
		fields := [H2HeaderField{':status', status}, H2HeaderField{'content-length', lengths[0]},
			H2HeaderField{'content-length', lengths[1]}]
		for r in fetch_both(fields, '', []) {
			assert !r.ok, '${status}: ${r.summary()}'
			assert r.err_msg.contains('malformed response: conflicting content-length values ${lengths[0]} and ${lengths[1]}'), '${status}: ${r.summary()}'
		}
	}
}

fn test_client_delivers_a_response_with_repeated_equal_content_length_values() {
	// Values that differ only in leading zeros are equal.
	cases := [['4', '4', 'body'], ['04', '4', 'body'], ['4', '0004', 'body'], ['00', '0', '']]
	for c in cases {
		fields := response_with(H2HeaderField{'content-length', c[0]}, H2HeaderField{'content-length', c[1]})
		for r in fetch_both(fields, c[2], []) {
			assert r.ok, '${c}: ${r.summary()}'
			assert r.resp.body == c[2]
		}
	}
}

fn test_client_fails_for_an_invalid_field_in_a_trailer_section() {
	for name in undeliverable_names() {
		for r in fetch_both(response_with(), 'body', [H2HeaderField{name, 'v'}]) {
			assert !r.ok, '${name.bytes()}: ${r.summary()}'
			assert r.err_msg.contains('malformed trailers: invalid header field name'), '${name.bytes()}: ${r.summary()}'
		}
	}
	for value in forbidden_values() {
		for r in fetch_both(response_with(), 'body', [H2HeaderField{'x-note', value}]) {
			assert !r.ok, '${value.bytes()}: ${r.summary()}'
			assert r.err_msg.contains('malformed trailers: forbidden NUL/CR/LF octet in value of "x-note"'), '${value.bytes()}: ${r.summary()}'
		}
	}
}

fn test_client_fails_for_a_response_with_more_fields_than_a_header_holds() {
	status := [H2HeaderField{':status', '200'}]
	// one field too many in the header section
	mut fields := status.clone()
	fields << numbered_fields('x-f', max_headers + 1)
	for r in fetch_both(fields, 'body', []) {
		assert !r.ok, r.summary()
		assert r.too_many, r.summary()
	}
	// the trailer section is delivered in the same Header
	fields = status.clone()
	fields << numbered_fields('x-f', max_headers)
	for r in fetch_both(fields, 'body', [H2HeaderField{'x-checksum', 'abc'}]) {
		assert !r.ok, r.summary()
		assert r.too_many, r.summary()
	}
}

fn test_client_delivers_unusual_legal_fields_unchanged() {
	legal := legal_fields()
	for r in fetch_both(response_with(...legal), 'body', []) {
		assert r.ok, r.summary()
		assert r.resp.status_code == 200
		assert r.resp.body == 'body'
		assert_in_header(r.resp.header, legal, r.client)
	}
	for r in fetch_both(response_with(), 'body', legal) {
		assert r.ok, r.summary()
		assert r.resp.body == 'body'
		assert_in_header(r.resp.header, legal, '${r.client} trailers')
	}
}

fn test_client_delivers_a_response_that_fills_the_header() {
	mut fields := [H2HeaderField{':status', '200'}]
	fields << numbered_fields('x-f', max_headers - 1)
	trailers := [H2HeaderField{'x-checksum', 'abc'}]
	for r in fetch_both(fields, 'body', trailers) {
		assert r.ok, r.summary()
		assert r.resp.header.keys().len == max_headers, r.summary()
		assert_in_header(r.resp.header, fields[1..], r.client)
		assert_in_header(r.resp.header, trailers, r.client)
	}
	// without a body and trailers
	fields << H2HeaderField{'x-last', 'z'}
	for r in fetch_both(fields, '', []) {
		assert r.ok, r.summary()
		assert r.resp.header.keys().len == max_headers, r.summary()
		assert_in_header(r.resp.header, fields[1..], r.client)
	}
}

// --- server -------------------------------------------------------------------

// HandledRequests is a Handler that records the requests it is given.
@[heap]
struct HandledRequests {
mut:
	mu   &sync.Mutex = sync.new_mutex()
	reqs []Request
}

fn (mut h HandledRequests) handle(req Request) Response {
	h.mu.lock()
	h.reqs << req
	h.mu.unlock()
	return Response{
		status_code: 200
		body:        'handled ${req.url}'
	}
}

fn (mut h HandledRequests) all() []Request {
	h.mu.lock()
	defer {
		h.mu.unlock()
	}
	return h.reqs.clone()
}

// Answer is what the server did with one request stream.
struct Answer {
	rst_code i64 = -1 // the error code of its RST_STREAM, -1 if there was a response
	status   int // the :status of its response
	body     string
}

// str describes the answer for an assert message.
fn (a Answer) str() string {
	if a.rst_code >= 0 {
		return 'RST_STREAM(${h2_error_code_name(u32(a.rst_code))})'
	}
	return 'a ${a.status} response'
}

// ServerSession is a client that writes raw frames to a `serve_h2_conn`.
struct ServerSession {
mut:
	end     &FieldPipeEnd
	handled &HandledRequests
	frames  FrameSource
	enc     H2HpackEncoder
	dec     H2HpackDecoder
}

// new_server_session starts the server on one end of a pipe, and sends the
// connection preface from the other end.
fn new_server_session() !&ServerSession {
	mut client_end, mut server_end := new_field_pipe()
	mut handled := &HandledRequests{}
	mut handler := Handler(handled)
	spawn fn [mut server_end, mut handler] () {
		mut transport := H2Transport(server_end)
		serve_h2_conn(mut transport, mut handler, '127.0.0.1:1234') or {}
	}()
	mut preface := h2_client_preface.bytes()
	preface << H2Frame(H2SettingsFrame{}).encode()
	client_end.write(preface)!
	return &ServerSession{
		end:     client_end
		handled: handled
		frames:  FrameSource{
			end: client_end
		}
	}
}

// request sends one request on stream `id`, and returns what the server
// answered on that stream.
fn (mut s ServerSession) request(id u32, fields []H2HeaderField, body string, trailers []H2HeaderField) !Answer {
	s.end.write(message_frames(mut s.enc, id, fields, body, trailers))!
	mut status := 0
	mut data := []u8{}
	for {
		frame := s.frames.next()!
		match frame {
			H2RstStreamFrame {
				if frame.stream_id == id {
					return Answer{
						rst_code: i64(frame.error_code)
					}
				}
			}
			H2HeadersFrame {
				// The response blocks of this server fit in one frame.
				for f in s.dec.decode(frame.fragment)! {
					if f.name == ':status' && frame.stream_id == id {
						status = f.value.int()
					}
				}
				if frame.stream_id == id && frame.end_stream {
					break
				}
			}
			H2DataFrame {
				if frame.stream_id == id {
					data << frame.data
					if frame.end_stream {
						break
					}
				}
			}
			H2GoawayFrame {
				return error('the server closed the connection: GOAWAY(${h2_error_code_name(frame.error_code)})')
			}
			else {}
		}
	}
	return Answer{
		status: status
		body:   data.bytestr()
	}
}

// expect_only_the_next_request checks that the connection still serves a
// request, on stream `id`, and that it is the only one the handler was given.
fn (mut s ServerSession) expect_only_the_next_request(id u32, label string) ! {
	answer := s.request(id, request_with('/next'), '', [])!
	assert answer.status == 200, '${label}: the next request got ${answer}'
	assert answer.body == 'handled /next', label
	handled := s.handled.all()
	assert handled.map(it.url) == ['/next'], '${label}: the handler was given ${handled.map(it.url)}'
}

fn (mut s ServerSession) close() {
	s.end.close()
}

// request_with returns the header block of a request for `path` with `fields`.
fn request_with(path string, fields ...H2HeaderField) []H2HeaderField {
	mut block := [
		H2HeaderField{':method', 'POST'},
		H2HeaderField{':scheme', 'https'},
		H2HeaderField{':authority', 'h.example'},
		H2HeaderField{':path', path},
	]
	block << fields
	return block
}

// assert_refused checks that the server reset the stream of a malformed
// request, the way it does for the other malformed requests.
fn assert_refused(answer Answer, label string) {
	assert answer.rst_code == i64(u32(H2ErrorCode.protocol_error)), '${label}: expected RST_STREAM(PROTOCOL_ERROR), got ${answer}'
}

fn test_server_refuses_a_request_field_with_an_invalid_name() {
	for name in undeliverable_names() {
		label := 'field name ${name.bytes()}'
		mut s := new_server_session()!
		answer := s.request(1, request_with('/bad', H2HeaderField{name, 'v'}), 'body', [])!
		assert_refused(answer, label)
		s.expect_only_the_next_request(3, label)!
		s.close()
	}
}

fn test_server_refuses_a_request_field_value_with_cr_lf_or_nul() {
	for value in forbidden_values() {
		label := 'field value ${value.bytes()}'
		mut s := new_server_session()!
		answer := s.request(1, request_with('/bad', H2HeaderField{'x-note', value}), 'body', [])!
		assert_refused(answer, label)
		s.expect_only_the_next_request(3, label)!
		s.close()
	}
}

fn test_server_refuses_an_invalid_field_in_a_trailer_section() {
	mut bad := []H2HeaderField{}
	for name in undeliverable_names() {
		bad << H2HeaderField{name, 'v'}
	}
	for value in forbidden_values() {
		bad << H2HeaderField{'x-note', value}
	}
	for f in bad {
		label := 'trailer field ${f.name.bytes()}: ${f.value.bytes()}'
		mut s := new_server_session()!
		answer := s.request(1, request_with('/bad'), 'body', [f])!
		assert_refused(answer, label)
		s.expect_only_the_next_request(3, label)!
		s.close()
	}
}

fn test_server_answers_431_to_a_request_with_more_fields_than_a_header_holds() {
	for with_body in [false, true] {
		label := 'with_body: ${with_body}'
		body := if with_body { 'body' } else { '' }
		mut s := new_server_session()!
		answer := s.request(1, request_with('/many', ...numbered_fields('x-f', max_headers + 1)),
			body, [])!
		assert answer.status == 431, '${label}: got ${answer}'
		s.expect_only_the_next_request(3, label)!
		s.close()
	}
	// `:authority` is delivered as the Host field, which needs a place in the Header too.
	mut s := new_server_session()!
	mut answer := s.request(1, request_with('/many', ...numbered_fields('x-f', max_headers)),
		'', [])!
	assert answer.status == 431, 'no place for Host: got ${answer}'
	// A request that sends its own `host` field as one of the `max_headers` fields fits.
	mut fields := numbered_fields('x-f', max_headers - 1)
	fields << H2HeaderField{'host', 'h.example'}
	answer = s.request(3, request_with('/fits', ...fields), '', [])!
	assert answer.status == 200, 'got ${answer}'
	assert s.handled.all().map(it.url) == ['/fits']
	s.close()
}

fn test_server_delivers_unusual_legal_fields_unchanged() {
	legal := legal_fields()
	mut s := new_server_session()!
	answer := s.request(1, request_with('/legal', ...legal), 'body', legal)!
	assert answer.status == 200, 'got ${answer}'
	assert answer.body == 'handled /legal'
	handled := s.handled.all()
	assert handled.len == 1
	assert handled[0].data == 'body'
	assert_in_header(handled[0].header, legal, 'request')
	s.close()
}

fn test_server_delivers_a_request_that_fills_the_header() {
	fields := numbered_fields('x-f', max_headers - 1)
	mut s := new_server_session()!
	answer := s.request(1, request_with('/full', ...fields), 'body', [])!
	assert answer.status == 200, 'got ${answer}'
	handled := s.handled.all()
	assert handled.len == 1
	assert handled[0].header.keys().len == max_headers
	assert handled[0].header.custom_values('host') == ['h.example']
	assert_in_header(handled[0].header, fields, 'request')
	assert handled[0].remote_addr == '127.0.0.1:1234'
	s.close()
}
