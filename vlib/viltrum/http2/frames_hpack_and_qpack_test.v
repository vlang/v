module http2

import rand
import os
import encoding.hex

struct ExpectedField {
	name  string
	value string
}

fn fields_match(out []u8, fs Fields, expected ...ExpectedField) bool {
	if fs.n != expected.len {
		eprintln('expected ${expected.len} fields, got ${fs.n}')
		return false
	}
	for i, want in expected {
		name, value := field_parts(out, fs.f[i])
		if name != want.name || value != want.value {
			eprintln('field ${i}: expected ${want}, got ${name}: ${value}')
			return false
		}
	}
	return true
}

fn check_qpack_fields(src []u8, expected ...ExpectedField) {
	mut out := []u8{}
	mut fs := Fields{}
	r := qpack_decode(src, mut out, mut fs, 1 << 20)
	assert r == qpack_ok
	assert fields_match(out, fs, ...expected)
}

const qpack_rfc9204_b1 = [u8(0x00), 0x00, 0x51, 0x0b, 0x2f, 0x69, 0x6e, 0x64, 0x65, 0x78, 0x2e,
	0x68, 0x74, 0x6d, 0x6c]

fn test_qpack_rfc9204_b1() {
	// RFC 9204 B.1: a literal with a static name reference
	check_qpack_fields(qpack_rfc9204_b1, ExpectedField{':path', '/index.html'})
}

fn test_qpack_roundtrip() {
	mut b := []u8{cap: 32}
	qpack_begin(mut b)
	qpack_field(mut b, ':status', '200')
	qpack_field(mut b, ':status', '418')
	qpack_field(mut b, 'Content-Type', 'text/plain;charset=utf-8')
	qpack_field(mut b, 'content-length', '42')
	qpack_field(mut b, 'X-Custom', 'v')
	assert b[2] == 0xc0 | 25 // :status 200 is static entry 25
	check_qpack_fields(b,
		ExpectedField{':status', '200'},
		ExpectedField{':status', '418'},
		ExpectedField{'content-type', 'text/plain;charset=utf-8'},
		ExpectedField{'content-length', '42'},
		ExpectedField{'x-custom', 'v'})
}

const qpack_huffman_and_static = [u8(0x00), 0x00, 0xd1, 0xd7, 0xc1, 0x50, 0x8c, 0xf1, 0xe3, 0xc2,
	0xe5, 0xf2, 0x3a, 0x6b, 0xa0, 0xab, 0x90, 0xf4, 0xff]

fn test_qpack_huffman_and_static() {
	// :method GET, :scheme https, :path / , then www.example.com Huffman coded as :authority
	check_qpack_fields(qpack_huffman_and_static,
		ExpectedField{':method', 'GET'},
		ExpectedField{':scheme', 'https'},
		ExpectedField{':path', '/'},
		ExpectedField{':authority', 'www.example.com'})
}

const rejected_qpack_blocks = [
	[u8(0x01), 0x00, 0xd1],
	[u8(0x00), 0x00, 0x10],
	[u8(0x00), 0x00, 0x00],
	[u8(0x00), 0x00, 0x81],
	[u8(0x00)],
	[u8(0x00), 0x00, 0x5f],
]!

fn test_qpack_refuses_dynamic() {
	mut out := []u8{}
	mut fs := Fields{}
	for src in rejected_qpack_blocks {
		out.clear()
		assert qpack_decode(src, mut out, mut fs, 1 << 20) == qpack_bad, src.hex()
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
	mut out := []u8{cap: frame_header_len}
	for typ in [frame_data, frame_headers, frame_priority, frame_rst_stream, frame_settings,
		frame_push_promise, frame_ping, frame_goaway, frame_window_update, frame_continuation] {
		out.clear()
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
	mut out := []u8{cap: frame_header_len}
	for length in [0, max_frame_size] {
		out.clear()
		write_frame_header(mut out, length, frame_data, 0, 0)
		header := unsafe { read_frame_header(&out[0]) }
		assert header.length == length
	}
}

fn test_frame_header_masks_reserved_stream_bit() {
	bytes := [u8(0), 0, 0, frame_data, flag_ack, 0xff, 0xff, 0xff, 0xff]!
	header := read_frame_header(&bytes[0])
	assert header.stream == 0x7fffffff
	assert header.flags == flag_ack
}

fn test_get_u32_reads_big_endian_patterns() {
	first := [u8(0x01), 0x23, 0x45, 0x67]!
	second := [u8(0xff), 0x80, 0x00, 0x01]!
	assert unsafe { get_u32(&first[0]) } == 0x01234567
	assert unsafe { get_u32(&second[0]) } == 0xff800001
}

struct RfcVector {
	id       string
	block    []u8
	fields   []ExpectedField
	indexing Index = .incremental
	size     int
}

// field_text borrows a bounds-checked slice until the decoder buffer is reused.
fn field_text(b []u8) string {
	if b.len == 0 {
		return ''
	}
	// The decoder buffer stays alive and unchanged while the field is read.
	return unsafe { tos(b.data, b.len) }
}

fn field_parts(out []u8, f HField) (string, string) {
	name := field_text(out[f.name_off..f.name_off + f.name_len])
	value := field_text(out[f.value_off..f.value_off + f.value_len])
	return name, value
}

// huffman is the Huffman coding of s, for building test blocks.
fn huffman(s []u8) []u8 {
	mut out := []u8{}
	mut acc := u64(0)
	mut bits := 0
	for b in s {
		acc = (acc << u64(huff_len[b])) | u64(huff_code[b])
		bits += int(huff_len[b])
		for bits >= 8 {
			bits -= 8
			out << u8(acc >> u64(bits))
		}
	}
	if bits > 0 {
		// pad with the high bits of EOS (all ones)
		out << u8((acc << u64(8 - bits)) | ((u64(1) << u64(8 - bits)) - 1))
	}
	return out
}

fn fuzz_iters(default_n int) int {
	n := os.getenv('VILTRUM_FUZZ_ITERS').int()
	return if n > 0 { n } else { default_n }
}

fn test_static_table() {
	assert static_names.len == static_len + 1
	assert static_values.len == static_len + 1
	assert static_names[1] == ':authority'
	assert static_names[61] == 'www-authenticate'
	assert static_values[16] == 'gzip, deflate'
}

const encoded_1337 = [u8(0x1f), 0x9a, 0x0a]
const overflowing_int = [u8(0x1f), 0xff, 0xff, 0xff, 0xff, 0x0f]

// RFC 7541 C.1
fn test_integers() {
	mut out := []u8{cap: 6}
	write_int(mut out, 0, 5, 10)
	assert out.len == 1 && out[0] == 0x0a
	out.clear()
	write_int(mut out, 0, 5, 1337)
	assert out == encoded_1337
	out.clear()
	write_int(mut out, 0, 8, 42)
	assert out.len == 1 && out[0] == 0x2a
	v, p := read_int(encoded_1337, 0, 5)
	assert v == 1337 && p == 3
	for n in [0, 1, 30, 31, 127, 128, 255, 4096, 65535, 1 << 20, max_int]! {
		for prefix in 4 .. 9 {
			out.clear()
			write_int(mut out, 0, prefix, n)
			got, q := read_int(out, 0, prefix)
			assert got == n && q == out.len, '${n} with a ${prefix}-bit prefix'
		}
	}
	// cut short, and too large
	_, p2 := read_int(encoded_1337[..2], 0, 5)
	assert p2 == -1
	_, p3 := read_int(overflowing_int, 0, 5)
	assert p3 == -1
}

// read_int must never yield a negative value that could become a table index or length.
fn test_read_int_rejects_negative_and_oversized_values() {
	big := [u8(0xff), 0xff, 0xff, 0xff, 0x7f]
	v, q := read_int(big, 0, 7)
	assert q == -1 || (v >= 0 && v <= max_int)
	mut d := new_decoder(default_table_size)
	mut out := []u8{}
	mut fs := Fields{}
	mut blocks := [][]u8{len: 4, init: []u8{}}
	blocks[0] = big // indexed field with an oversized index
	blocks[1] = [u8(0x3f), 0xff, 0xff, 0xff, 0x7f] // size update past the cap
	blocks[2] = [u8(0x7f), 0xff, 0xff, 0xff, 0x7f, `a`] // literal name index past the tables
	blocks[3] = [u8(0x40), 0xff, 0xff, 0xff, 0x7f] // literal name length past the input
	for block in blocks {
		d.reset()
		out.clear()
		assert d.decode(block, mut out, mut fs, 1 << 20) == hpack_bad, block.hex()
	}
}

fn check_decode(mut d Decoder, v RfcVector, mut out []u8, mut fs Fields) {
	out.clear()
	assert d.decode(v.block, mut out, mut fs, 1 << 20) == hpack_ok, v.id
	assert fields_match(out, fs, ...v.fields), v.id
	assert d.t.size == v.size, v.id
}

fn test_rfc_decode() {
	mut out := []u8{cap: 256}
	mut fs := Fields{}
	mut d := new_decoder(default_table_size)
	// Each C.2 example starts with an empty table.
	for v in rfc_c2 {
		d.reset()
		check_decode(mut d, v, mut out, mut fs)
	}
	// Requests share a table within each sequence, plain and Huffman-coded.
	for requests in [rfc_c3, rfc_c4]! {
		d.reset()
		for v in requests {
			check_decode(mut d, v, mut out, mut fs)
		}
	}
	mut small := new_decoder(256)
	for responses in [rfc_c5, rfc_c6]! {
		small.reset()
		for v in responses {
			check_decode(mut small, v, mut out, mut fs)
		}
	}
}

fn check_encode(mut e Encoder, v RfcVector, mut out []u8) {
	out.clear()
	e.begin(mut out)
	for f in v.fields {
		e.field(mut out, f.name, f.value, v.indexing)
	}
	assert out == v.block, v.id
	assert e.t.size == v.size, v.id
}

// The encoder emits plain strings, so only C.2, C.3 and C.5 apply.
fn test_rfc_encode() {
	mut out := []u8{cap: 128}
	mut e := new_encoder(default_table_size)
	for v in rfc_c2 {
		check_encode(mut e, v, mut out)
		e.reset()
	}
	for v in rfc_c3 {
		check_encode(mut e, v, mut out)
	}
	// Reset restores the default table size, so the eviction examples need their own encoder.
	mut small := new_encoder(256)
	for v in rfc_c5 {
		check_encode(mut small, v, mut out)
	}
}

fn test_encoder_lowercases_names() {
	mut e := new_encoder(default_table_size)
	mut out := []u8{cap: 32}
	e.field(mut out, 'Content-Type', 'text/plain', .incremental)
	e.field(mut out, 'X-Custom', 'v', .incremental)
	e.field(mut out, 'CONTENT-TYPE', 'text/plain', .incremental) // the entry just added
	mut d := new_decoder(default_table_size)
	mut dec := []u8{cap: 64}
	mut fs := Fields{}
	assert d.decode(out, mut dec, mut fs, 1 << 20) == hpack_ok
	assert fields_match(dec, fs,
		ExpectedField{'content-type', 'text/plain'},
		ExpectedField{'x-custom', 'v'},
		ExpectedField{'content-type', 'text/plain'})
	assert out.last() == 0x80 | u8(static_len + 2)
}

const huff_valid_padding = [u8(0x1f)]
const huff_zero_padding = [u8(0x18)]
const huff_excess_padding = [u8(0x1f), 0xff]
const huff_encoded_eos = [u8(0xff), 0xff, 0xff, 0xff]

fn test_huffman_padding() {
	all := []u8{len: 256, init: u8(index)}
	enc := huffman(all)
	// huff_decode reserves space for two symbols per encoded byte.
	mut out := []u8{cap: 2 * enc.len}
	// 'a' is 00011: padded with ones it is valid, with zeros it is not
	assert huff_decode(huff_valid_padding, 0, huff_valid_padding.len, mut out) && out.len == 1 && out[0] == `a`
	out.clear()
	assert !huff_decode(huff_zero_padding, 0, huff_zero_padding.len, mut out)
	// eight bits of padding (a whole byte of ones after a symbol) is too many
	assert !huff_decode(huff_excess_padding, 0, huff_excess_padding.len, mut out)
	// EOS itself (30 ones), with two more of padding
	assert !huff_decode(huff_encoded_eos, 0, huff_encoded_eos.len, mut out)
	// every byte value round trips
	out.clear()
	assert huff_decode(enc, 0, enc.len, mut out) && out == all
}

struct InvalidBlock {
	name  string
	block []u8
}

const invalid_blocks = [
	InvalidBlock{'index 0', [u8(0x80)]},
	InvalidBlock{'index past the tables', [u8(0xbe)]},
	InvalidBlock{'size update past limit', [u8(0x3f), 0xe2, 0x1f]}, // 4097
	InvalidBlock{'size update after field', [u8(0x82), 0x20]},
	InvalidBlock{'literal name cut short', [u8(0x40), 0x0a, `c`]},
	InvalidBlock{'literal value cut short', [u8(0x40), 0x01, `a`, 0x05, `b`]},
	InvalidBlock{'name index past tables', [u8(0x7e), 0x01, `a`]},
	InvalidBlock{'integer too large', [u8(0xff), 0xff, 0xff, 0xff, 0xff, 0x0f]},
	InvalidBlock{'bad huffman value', [u8(0x40), 0x01, `a`, 0x81, 0x18]},
]!

const size_updates_then_get = [u8(0x20), 0x3f, 0xe1, 0x1f, 0x82]

fn test_decode_errors() {
	mut d := new_decoder(default_table_size)
	mut out := []u8{}
	mut fs := Fields{}
	for c in invalid_blocks {
		d.reset()
		out.clear()
		assert d.decode(c.block, mut out, mut fs, 1 << 20) == hpack_bad, c.name
	}
	// a size update at the start is fine, and so are two in a row
	d.reset()
	out.clear()
	assert d.decode(size_updates_then_get, mut out, mut fs, 1 << 20) == hpack_ok
	assert d.t.max == default_table_size && fields_match(out, fs, ExpectedField{':method', 'GET'})
}

const indexed_big_and_after = [u8(0x80 | (static_len + 2)), u8(0x80 | (static_len + 1))]

// A list over the limit is refused, but what it added to the table is kept, so the
// next block that refers to it still decodes.
fn test_too_large_keeps_the_table() {
	mut e := new_encoder(default_table_size)
	mut d := new_decoder(default_table_size)
	big := 'x'.repeat(300)
	mut block := []u8{cap: big.len + 32}
	e.field(mut block, ':method', 'GET', .incremental)
	e.field(mut block, 'big', big, .incremental)
	e.field(mut block, 'after', 'kept', .incremental)
	// The last block reports up to max_block_fields copies of :method GET.
	mut out := []u8{cap: max_block_fields * (':method'.len + 'GET'.len)}
	mut fs := Fields{}
	assert d.decode(block, mut out, mut fs, 250) == hpack_too_large
	assert fields_match(out, fs, ExpectedField{':method', 'GET'})
	assert d.t.size == e.t.size && d.t.count == 2
	block.clear()
	e.field(mut block, 'big', big, .incremental)
	e.field(mut block, 'after', 'kept', .incremental)
	assert block == indexed_big_and_after
	out.clear()
	assert d.decode(block, mut out, mut fs, 1 << 20) == hpack_ok
	assert fields_match(out, fs, ExpectedField{'big', big}, ExpectedField{'after', 'kept'})
	// more fields than a block reports is the same refusal
	block.clear()
	for _ in 0 .. max_block_fields + 1 {
		e.field(mut block, ':method', 'GET', .incremental)
	}
	out.clear()
	assert d.decode(block, mut out, mut fs, 1 << 20) == hpack_too_large && fs.n == max_block_fields
}

const repeated_index = []u8{len: 1020, init: 0x80 | u8(static_len + 1)}

// One byte can name a 4 KB entry: a block that refers to it over and over is refused
// as malformed once its list is far past the limit, instead of decoded to the end.
fn test_amplified_block_is_refused() {
	mut d := new_decoder(default_table_size)
	value := 'y'.repeat(4000)
	// The literal uses six framing bytes, then each indexed field uses one.
	mut b := []u8{cap: value.len + 6 + repeated_index.len}
	mut e := new_encoder(default_table_size)
	e.field(mut b, 'x', value, .incremental)
	b << repeated_index[..20]
	mut out := []u8{cap: 64 * 1024}
	mut fs := Fields{}
	assert d.decode(b, mut out, mut fs, 64 * 1024) == hpack_too_large // 21 x 4 KB: past the limit, not far past it
	b << repeated_index[20..]
	out.clear()
	assert d.decode(b, mut out, mut fs, 64 * 1024) == hpack_bad
	assert out.len < 70 * 1024 // what was over the limit was never copied
}

fn test_encoder_size_updates() {
	mut e := new_encoder(default_table_size)
	mut d := new_decoder(default_table_size)
	mut out := []u8{cap: 9}
	e.field(mut out, 'a', 'b', .incremental)
	mut dec := []u8{cap: 2}
	mut fs := Fields{}
	assert d.decode(out, mut dec, mut fs, 1 << 20) == hpack_ok
	// the peer shrinks the table to 0 and back: the next block says both, smallest first
	e.set_limit(0)
	e.set_limit(8192)
	out.clear()
	e.begin(mut out)
	e.field(mut out, 'a', 'b', .incremental)
	assert out[..4] == size_updates_then_get[..4]
	dec.clear()
	assert d.decode(out, mut dec, mut fs, 1 << 20) == hpack_ok
	assert fields_match(dec, fs, ExpectedField{'a', 'b'}) && d.t.size == e.t.size && d.t.count == 1
	// nothing owed now
	out.clear()
	e.begin(mut out)
	assert out.len == 0
}

// enc_block encodes fields (name, value pairs) through cached/keep, the way h2_respond
// does with text standing for the response head; true when the block was replayed.
fn enc_block(mut e Encoder, text string, fields []string, mut out []u8) bool {
	out.clear()
	if e.cached(text.str, text.len, mut out) {
		return true
	}
	for k := 0; k < fields.len; k += 2 {
		e.field(mut out, fields[k], fields[k + 1], .incremental)
	}
	e.keep(text.str, text.len, out.data, out.len)
	return false
}

const replay_mon = ['content-type', 'text/plain', 'date', 'Mon']
const replay_tue = ['content-type', 'text/plain', 'date', 'Tue']

// A block is replayed only when encoding it again would write the same bytes: its own
// encoding left the table alone and nothing changed it since. A decoder in step reads
// the replayed block as it read the first.
fn test_encoder_replays_unchanged_blocks() {
	mut e := new_encoder(default_table_size)
	mut d := new_decoder(default_table_size)
	mut out := []u8{cap: 32}
	mut dec := []u8{cap: 32}
	mut fs := Fields{}
	head_text := '200 OK|text/plain|Mon'
	// first: adds entries, so not remembered; second: all indexed, remembered; third: replayed
	mut indexed := []u8{}
	for i, want in [false, false, true] {
		assert enc_block(mut e, head_text, replay_mon, mut out) == want
		if i == 1 {
			indexed = out.clone()
		}
		dec.clear()
		assert d.decode(out, mut dec, mut fs, 1 << 20) == hpack_ok
		assert fields_match(dec, fs, ExpectedField{'content-type', 'text/plain'}, ExpectedField{'date', 'Mon'})
	}
	assert indexed == out
	// another text is encoded, not replayed
	assert !enc_block(mut e, 'other', replay_tue, mut out)
	dec.clear()
	assert d.decode(out, mut dec, mut fs, 1 << 20) == hpack_ok
	// Tue was added: the table changed, so the first text is encoded again
	assert !enc_block(mut e, head_text, replay_mon, mut out)
	dec.clear()
	assert d.decode(out, mut dec, mut fs, 1 << 20) == hpack_ok
	assert fields_match(dec, fs, ExpectedField{'content-type', 'text/plain'}, ExpectedField{'date', 'Mon'})
	assert enc_block(mut e, head_text, replay_mon, mut out)
	// a size update owed: begin writes it, so no replay, and the update reaches the decoder
	e.set_limit(1024)
	assert !enc_block(mut e, head_text, replay_mon, mut out)
	assert out[0] & 0xe0 == 0x20
	dec.clear()
	assert d.decode(out, mut dec, mut fs, 1 << 20) == hpack_ok
	assert d.t.max == 1024 && d.t.size == e.t.size
	// and a reset forgets the block
	e.reset()
	assert !enc_block(mut e, head_text, replay_mon, mut out)
}

fn test_decoder_generation() {
	mut e := new_encoder(default_table_size)
	mut d := new_decoder(default_table_size)
	mut b := []u8{cap: 5}
	e.field(mut b, ':method', 'GET', .incremental) // static: no entry
	mut dec := []u8{cap: 12}
	mut fs := Fields{}
	g0 := d.generation()
	assert d.decode(b, mut dec, mut fs, 1 << 20) == hpack_ok && d.generation() == g0
	b.clear()
	e.field(mut b, 'x', 'y', .incremental)
	assert d.decode(b, mut dec, mut fs, 1 << 20) == hpack_ok && d.generation() != g0
	g1 := d.generation()
	d.reset()
	assert d.generation() != g1
}

// Use the same bounded generator as rand.intn for the small fuzz ranges.
@[inline]
fn fuzz_draw(bound int) int {
	return int(rand.u32n(u32(bound)) or { panic(err) })
}

// random lists through an Encoder and back, the two tables in step after each block
fn test_round_trip_fuzz() {
	mut e := new_encoder(default_table_size)
	mut d := new_decoder(default_table_size)
	// Keep both halves of rand.string's alphabet so seeded draws stay identical.
	lower_letters := 'abcdefghijklmnopqrstuvwxyz'.repeat(2)
	names := [':status', 'content-type', 'x-a', 'x-b', 'set-cookie', 'date', 'server', 'etag']
	indexing := [Index.incremental, .without, .never]
	mut out := []u8{}
	mut want := [12]ExpectedField{}
	mut dec := []u8{}
	mut fs := Fields{}
	for it in 0 .. fuzz_iters(2000) {
		if it % 97 == 0 {
			e.set_limit(fuzz_draw(default_table_size + 1))
		}
		out.clear()
		e.begin(mut out)
		count := fuzz_draw(want.len)
		for k in 0 .. count {
			name := if fuzz_draw(4) == 0 {
				rand.string_from_set(lower_letters, fuzz_draw(20) + 1)
			} else {
				names[fuzz_draw(names.len)]
			}
			limit := if fuzz_draw(10) == 0 { 5000 } else { 30 }
			value := rand.string(fuzz_draw(limit))
			idx := indexing[fuzz_draw(indexing.len)]
			e.field(mut out, name, value, idx)
			want[k] = ExpectedField{name, value}
		}
		dec.clear()
		assert d.decode(out, mut dec, mut fs, 1 << 24) == hpack_ok
		assert fs.n == count
		for k in 0 .. count {
			expected := want[k]
			name, value := field_parts(dec, fs.f[k])
			assert name == expected.name
			assert value == expected.value
		}
		assert d.t.size == e.t.size && d.t.count == e.t.count && d.t.max == e.t.max
	}
}

// mutated blocks, raw and Huffman-coded, never upset the decoder
fn test_mutation_fuzz() {
	mut seeds := [][]u8{cap: 17} // 16 Appendix C blocks and one literal
	for group in [rfc_c2, rfc_c3, rfc_c4, rfc_c5, rfc_c6]! {
		for v in group {
			seeds << v.block
		}
	}
	mut lit := [u8(0x40), 0x80 | 3]
	lit << huffman('abc'.bytes())
	lit << 0x80 | 3
	lit << huffman('xyz'.bytes())
	seeds << lit
	mut b := []u8{cap: 128}
	mut out := []u8{cap: 256}
	mut fs := Fields{}
	mut d := new_decoder(default_table_size)
	for it in 0 .. fuzz_iters(20000) {
		b.clear()
		b << seeds[it % seeds.len]
		for _ in 0 .. 1 + fuzz_draw(4) {
			match fuzz_draw(3) {
				0 {
					if b.len > 0 {
						pos := fuzz_draw(b.len)
						b[pos] = u8(fuzz_draw(256))
					}
				}
				1 {
					if b.len > 0 {
						b.trim(fuzz_draw(b.len))
					}
				}
				else {
					pos := fuzz_draw(b.len + 1)
					b.insert(pos, u8(fuzz_draw(256)))
				}
			}
		}
		// Start each block with an empty table and the same cap as new_decoder.
		size := 256 + fuzz_draw(default_table_size)
		d.limit = if size < default_table_size { size } else { default_table_size }
		d.reset()
		out.clear()
		r := d.decode(b, mut out, mut fs, 1 << 16)
		assert r == hpack_ok || r == hpack_bad || r == hpack_too_large
		assert d.t.size <= d.t.max
	}
}

// The plain and Huffman-coded examples share the same decoded fields.
const rfc_request_1 = [
	ExpectedField{':method', 'GET'},
	ExpectedField{':scheme', 'http'},
	ExpectedField{':path', '/'},
	ExpectedField{':authority', 'www.example.com'},
]

const rfc_request_2 = [
	ExpectedField{':method', 'GET'},
	ExpectedField{':scheme', 'http'},
	ExpectedField{':path', '/'},
	ExpectedField{':authority', 'www.example.com'},
	ExpectedField{'cache-control', 'no-cache'},
]

const rfc_request_3 = [
	ExpectedField{':method', 'GET'},
	ExpectedField{':scheme', 'https'},
	ExpectedField{':path', '/index.html'},
	ExpectedField{':authority', 'www.example.com'},
	ExpectedField{'custom-key', 'custom-value'},
]

const rfc_response_1 = [
	ExpectedField{':status', '302'},
	ExpectedField{'cache-control', 'private'},
	ExpectedField{'date', 'Mon, 21 Oct 2013 20:13:21 GMT'},
	ExpectedField{'location', 'https://www.example.com'},
]

const rfc_response_2 = [
	ExpectedField{':status', '307'},
	ExpectedField{'cache-control', 'private'},
	ExpectedField{'date', 'Mon, 21 Oct 2013 20:13:21 GMT'},
	ExpectedField{'location', 'https://www.example.com'},
]

const rfc_response_3 = [
	ExpectedField{':status', '200'},
	ExpectedField{'cache-control', 'private'},
	ExpectedField{'date', 'Mon, 21 Oct 2013 20:13:22 GMT'},
	ExpectedField{'location', 'https://www.example.com'},
	ExpectedField{'content-encoding', 'gzip'},
	ExpectedField{'set-cookie', 'foo=ASDJKHQKBZXOQWEOPIUAXQWEOIU; max-age=3600; version=1'},
]

// RFC 7541 Appendix C, copied from the RFC: each block, the list it decodes to, and
// the dynamic table size after it (0 where it is empty).
const rfc_c2 = [
	RfcVector{
		id:     'C.2.1'
		block:  hex.decode('400a637573746f6d2d6b65790d637573746f6d2d686561646572')!
		fields: [ExpectedField{'custom-key', 'custom-header'}]
		size:   55
	},
	RfcVector{
		id:       'C.2.2'
		indexing: .without
		block:    hex.decode('040c2f73616d706c652f70617468')!
		fields:   [ExpectedField{':path', '/sample/path'}]
		size:     0
	},
	RfcVector{
		id:       'C.2.3'
		indexing: .never
		block:    hex.decode('100870617373776f726406736563726574')!
		fields:   [ExpectedField{'password', 'secret'}]
		size:     0
	},
	RfcVector{
		id:     'C.2.4'
		block:  hex.decode('82')!
		fields: [ExpectedField{':method', 'GET'}]
		size:   0
	},
]

const rfc_c3 = [
	RfcVector{
		id:     'C.3.1'
		block:  hex.decode('828684410f7777772e6578616d706c652e636f6d')!
		fields: rfc_request_1
		size:   57
	},
	RfcVector{
		id:     'C.3.2'
		block:  hex.decode('828684be58086e6f2d6361636865')!
		fields: rfc_request_2
		size:   110
	},
	RfcVector{
		id:     'C.3.3'
		block:  hex.decode('828785bf400a637573746f6d2d6b65790c637573746f6d2d76616c7565')!
		fields: rfc_request_3
		size:   164
	},
]

const rfc_c4 = [
	RfcVector{
		id:     'C.4.1'
		block:  hex.decode('828684418cf1e3c2e5f23a6ba0ab90f4ff')!
		fields: rfc_request_1
		size:   57
	},
	RfcVector{
		id:     'C.4.2'
		block:  hex.decode('828684be5886a8eb10649cbf')!
		fields: rfc_request_2
		size:   110
	},
	RfcVector{
		id:     'C.4.3'
		block:  hex.decode('828785bf408825a849e95ba97d7f8925a849e95bb8e8b4bf')!
		fields: rfc_request_3
		size:   164
	},
]

const rfc_c5 = [
	RfcVector{
		id:     'C.5.1'
		block:  hex.decode('4803333032580770726976617465611d4d6f6e2c203231204f637420323031332032303a31333a323120474d546e1768747470733a2f2f7777772e6578616d706c652e636f6d')!
		fields: rfc_response_1
		size:   222
	},
	RfcVector{
		id:     'C.5.2'
		block:  hex.decode('4803333037c1c0bf')!
		fields: rfc_response_2
		size:   222
	},
	RfcVector{
		id:     'C.5.3'
		block:  hex.decode('88c1611d4d6f6e2c203231204f637420323031332032303a31333a323220474d54c05a04677a69707738666f6f3d4153444a4b48514b425a584f5157454f50495541585157454f49553b206d61782d6167653d333630303b2076657273696f6e3d31')!
		fields: rfc_response_3
		size:   215
	},
]

const rfc_c6 = [
	RfcVector{
		id:     'C.6.1'
		block:  hex.decode('488264025885aec3771a4b6196d07abe941054d444a8200595040b8166e082a62d1bff6e919d29ad171863c78f0b97c8e9ae82ae43d3')!
		fields: rfc_response_1
		size:   222
	},
	RfcVector{
		id:     'C.6.2'
		block:  hex.decode('4883640effc1c0bf')!
		fields: rfc_response_2
		size:   222
	},
	RfcVector{
		id:     'C.6.3'
		block:  hex.decode('88c16196d07abe941054d444a8200595040b8166e084a62d1bffc05a839bd9ab77ad94e7821dd7f2e6c7b335dfdfcd5b3960d5af27087f3672c1ab270fb5291f9587316065c003ed4ee5b1063d5007')!
		fields: rfc_response_3
		size:   215
	},
]

// Mutated field sections never upset the decoder, and what it gives stays in bounds.
fn test_qpack_mutation_fuzz() {
	n := os.getenv('VILTRUM_FUZZ_ITERS').int()
	mut seeds := [][]u8{}
	for lines in [':method GET;:path /;:scheme https;:authority a.b',
		':method POST;content-type application/json;x-long ${'v'.repeat(300)}',
		'cookie \x00\xff="";accept */*;x '] {
		mut b := []u8{}
		qpack_begin(mut b)
		for l in lines.split(';') {
			qpack_field(mut b, l.all_before(' '), l.all_after(' '))
		}
		seeds << b
	}
	iters := if n > 0 { n } else { 20000 }
	mut ok := 0
	for it in 0 .. iters {
		mut b := seeds[it % seeds.len].clone()
		for _ in 0 .. rand.intn(5)! {
			match rand.intn(4)! {
				0 {
					b[rand.intn(b.len)!] = u8(rand.intn(256)!)
				}
				1 {
					b = b[..1 + rand.intn(b.len)!].clone()
				}
				2 {
					b.insert(rand.intn(b.len + 1)!, u8(0xff)) // the longest integers
				}
				else {
					b.insert(rand.intn(b.len + 1)!, u8(rand.intn(256)!))
				}
			}
		}
		max := 1 + rand.intn(1000)!
		mut out := []u8{}
		mut fs := Fields{}
		r := qpack_decode(b, mut out, mut fs, max)
		assert r in [qpack_ok, qpack_bad, qpack_too_large]
		assert fs.n <= max_block_fields && fs.size <= max
		mut size := 0
		for k in 0 .. fs.n {
			f := fs.f[k]
			assert f.name_off >= 0 && f.name_len >= 0 && f.value_len >= 0
			assert f.name_off + f.name_len == f.value_off && f.value_off + f.value_len <= out.len
			size += f.name_len + f.value_len + entry_overhead
		}
		assert size == fs.size
		ok += int(r == qpack_ok)
	}
	assert ok > 0
}
