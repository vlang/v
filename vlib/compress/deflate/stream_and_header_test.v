module deflate

import encoding.binary
import hash.adler32
import hash.crc32

// ll_code returns the MSB-first fixed Huffman code from RFC 1951, section 3.2.6.
fn ll_code(sym int) (int, int) {
	match sym {
		0...143 { return 0x30 + sym, 8 }
		144...255 { return 0x190 + sym - 144, 9 }
		256...279 { return sym - 256, 7 }
		280...287 { return 0xc0 + sym - 280, 8 }
		else { panic('fixed literal/length symbol out of range: ${sym}') }
	}
}

fn d_code(sym int) (int, int) {
	if sym < 0 || sym > 31 {
		panic('fixed distance symbol out of range: ${sym}')
	}
	return sym, 5
}

fn lsb_reverse(v int, n int) u32 {
	mut r := u32(0)
	mut x := u32(v)
	for _ in 0 .. n {
		r = (r << 1) | (x & 1)
		x >>= 1
	}
	return r
}

// StreamBitWriter emits the LSB-first bit-packed stream that RFC 1951 requires.
struct StreamBitWriter {
mut:
	out   []u8
	bits  u32
	nbits int
}

fn (mut w StreamBitWriter) write(value u32, n int) {
	if n == 0 {
		return
	}
	w.bits |= (value & ((u32(1) << n) - 1)) << w.nbits
	w.nbits += n
	for w.nbits >= 8 {
		w.out << u8(w.bits & 0xff)
		w.bits >>= 8
		w.nbits -= 8
	}
}

fn (mut w StreamBitWriter) finish() []u8 {
	if w.nbits > 0 {
		w.out << u8(w.bits & 0xff)
		w.bits = 0
		w.nbits = 0
	}
	return w.out
}

// fixed_huffman_stream builds a raw DEFLATE stream from fixed-Huffman
// lit/len symbols. Each entry is `[symbol, distance_symbol]`, with -1 meaning
// the symbol is a literal that carries no distance code.
fn fixed_huffman_stream(pairs [][2]int) []u8 {
	mut w := StreamBitWriter{}
	w.write(1, 1) // BFINAL
	w.write(1, 2) // BTYPE=01, fixed Huffman
	for pair in pairs {
		code, len := ll_code(pair[0])
		w.write(lsb_reverse(code, len), len)
		if pair[1] >= 0 {
			dc, dl := d_code(pair[1])
			w.write(lsb_reverse(dc, dl), dl)
		}
	}
	code256, len256 := ll_code(256)
	w.write(lsb_reverse(code256, len256), len256) // end of block
	return w.finish()
}

// stored_block_stream builds a raw DEFLATE stream of type BTYPE=00 (stored).
fn stored_block_stream(payloads [][]u8, final_on_last bool) []u8 {
	// Each stored block has a five-byte header.
	mut capacity := 5 * payloads.len
	for payload in payloads {
		capacity += payload.len
	}
	mut out := []u8{cap: capacity}
	for i, payload in payloads {
		mut header_byte := u8(0x00) // BTYPE=00, BFINAL=0
		if final_on_last && i == payloads.len - 1 {
			header_byte = 0x01
		}
		out << header_byte
		out << u8(payload.len & 0xff)
		out << u8((payload.len >> 8) & 0xff)
		nlen := u16(~u16(payload.len))
		out << u8(nlen & 0xff)
		out << u8((nlen >> 8) & 0xff)
		out << payload
	}
	return out
}

fn free_stored_block_payloads(payloads [][]u8) {
	// The stream builder copies each test-owned payload into the stream.
	for payload in payloads {
		unsafe { payload.free() }
	}
	unsafe { payloads.free() }
}

// GzipAllFields is a RFC 1952 stream whose header sets FEXTRA, FNAME, FCOMMENT
// and FHCRC, so that the parsed fields can be read back.
struct GzipAllFields {
	bytes []u8
}

fn gzip_all_fields(body []u8) !GzipAllFields {
	raw := compress_raw(body)!
	// The complete header occupies 31 bytes and the trailer adds eight.
	mut hdr := []u8{cap: 31 + raw.len + 8}
	hdr << u8(0x1f)
	hdr << u8(0x8b)
	hdr << u8(0x08)
	hdr << u8(0x04 | 0x08 | 0x10 | 0x02) // FEXTRA | FNAME | FCOMMENT | FHCRC
	hdr << u8(0x78) // MTIME, little endian
	hdr << u8(0x56)
	hdr << u8(0x34)
	hdr << u8(0x12)
	hdr << u8(0x02) // XFL
	hdr << u8(0x03) // OS
	hdr << u8(5) // FEXTRA XLEN
	hdr << u8(0)
	hdr << `A`
	hdr << `B`
	hdr << `C`
	hdr << `D`
	hdr << `E`
	for c in 'hi.txt'.bytes() {
		hdr << c
	}
	hdr << u8(0) // FNAME terminator
	for c in 'note'.bytes() {
		hdr << c
	}
	hdr << u8(0) // FCOMMENT terminator
	crc16 := u16(crc32.sum(hdr) & 0xffff)
	hdr << u8(crc16)
	hdr << u8(crc16 >> 8)
	hdr << raw
	// The trailer stores CRC32 and input size as little-endian words.
	for value in [crc32.sum(body), u32(body.len)]! {
		for shift := 0; shift < 32; shift += 8 {
			hdr << u8(value >> shift)
		}
	}
	return GzipAllFields{
		bytes: hdr
	}
}

fn noise_bytes(len int) []u8 {
	mut data := []u8{len: len}
	mut state := u32(0x9e3779b9)
	for i in 0 .. data.len {
		state = state * 1664525 + 1013904223
		data[i] = u8(state >> 24)
	}
	return data
}

struct ChunkAcc {
mut:
	total  int
	chunks int
	limit  int
}

fn count_chunk(chunk []u8, mut acc ChunkAcc) int {
	acc.total += chunk.len
	acc.chunks++
	return chunk.len
}

fn count_first_chunk_only(chunk []u8, mut acc ChunkAcc) int {
	if acc.limit <= 0 {
		return 0
	}
	acc.total += chunk.len
	acc.chunks++
	acc.limit--
	return chunk.len
}

fn test_stored_block_roundtrip() {
	payloads := [[u8(`a`), `b`, `c`]]
	stored := stored_block_stream(payloads, true)
	free_stored_block_payloads(payloads)
	expected_encoded := [u8(0x01), 0x03, 0x00, 0xfc, 0xff, `a`, `b`, `c`]
	assert stored == expected_encoded
	decoded := decompress(stored)!
	expected_decoded := [u8(`a`), `b`, `c`]
	assert decoded == expected_decoded
	// The test owns the encoded, decoded, and expected buffers.
	unsafe {
		expected_encoded.free()
		expected_decoded.free()
		stored.free()
		decoded.free()
	}
}

fn test_multiple_stored_blocks_roundtrip() {
	payloads := [[u8(`h`), `i`], [u8(`!`)]]
	stored := stored_block_stream(payloads, true)
	free_stored_block_payloads(payloads)
	res := decompress_raw_with_consumed(stored)!
	expected_decoded := [u8(`h`), `i`, `!`]
	assert res.decoded == expected_decoded
	assert res.consumed == stored.len
	// The test owns the encoded, decoded, and expected buffers.
	unsafe {
		expected_decoded.free()
		stored.free()
		res.decoded.free()
	}
}

fn test_decompress_raw_with_consumed_counts_input_bytes() {
	payloads := [[u8(`h`), `i`], [u8(`!`)]]
	stored := stored_block_stream(payloads, true)
	free_stored_block_payloads(payloads)
	mut with_junk := []u8{cap: stored.len + 2}
	with_junk << stored
	with_junk << u8(0xde)
	with_junk << u8(0xad)
	res := decompress_raw_with_consumed(with_junk)!
	expected_decoded := [u8(`h`), `i`, `!`]
	assert res.decoded == expected_decoded
	assert res.consumed == stored.len
	assert res.consumed < with_junk.len
	// The test owns the encoded, decoded, and expected buffers.
	unsafe {
		expected_decoded.free()
		stored.free()
		with_junk.free()
		res.decoded.free()
	}
}

fn test_manual_fixed_huffman_stream_roundtrip() {
	// 'A' followed by a length 3 / distance 1 match repeats it three more times.
	pairs := [[0x41, -1]!, [257, 0]!]!
	stream := fixed_huffman_stream(pairs[..])
	expected_encoded := [u8(0x73), 0x04, 0x02, 0x00]
	assert stream == expected_encoded
	res := decompress_raw_with_consumed(stream)!
	expected_decoded := 'AAAA'.bytes()
	assert res.decoded == expected_decoded
	assert res.consumed == stream.len
	// The test owns the encoded and decoded buffers and their expected values.
	unsafe {
		expected_encoded.free()
		expected_decoded.free()
		stream.free()
		res.decoded.free()
	}
}

fn test_inflate_rejects_bad_stored_block_length() {
	bad := [u8(0x01), 0x03, 0x00, 0x00, 0x00, `a`, `b`, `c`]!
	decompress(bad[..]) or {
		assert err.msg() == 'inflate: bad stored block length'
		return
	}
	assert false
}

fn test_inflate_rejects_reserved_block_type() {
	decompress([u8(0x07)]) or {
		assert err.msg() == 'inflate: reserved block type'
		return
	}
	assert false
}

fn test_inflate_rejects_truncated_stored_block() {
	truncated := [u8(0x01), 0x05, 0x00, 0xfa, 0xff, 0x61]!
	decompress(truncated[..]) or {
		assert err.msg() == 'inflate: unexpected end of stream'
		return
	}
	assert false
}

fn test_inflate_rejects_distance_past_output_start() {
	// A length/distance pair emitted before any literal exists.
	pairs := [[257, 0]!]!
	stream := fixed_huffman_stream(pairs[..])
	assert stream == [u8(0x03), 0x02, 0x00]
	decompress(stream) or {
		assert err.msg() == 'inflate: distance past output start'
		return
	}
	assert false
}

fn test_inflate_rejects_invalid_length_symbol() {
	// Symbol 286 has no RFC 1951 meaning, although it is a valid code point in
	// the fixed lit/len tree.
	pairs := [[286, -1]!]!
	stream := fixed_huffman_stream(pairs[..])
	assert stream == [u8(0x1b), 0x03, 0x00]
	decompress(stream) or {
		assert err.msg() == 'inflate: invalid length symbol 286'
		return
	}
	assert false
}

fn test_decompress_rejects_empty_input() {
	decompress([]u8{}) or {
		assert err.msg() == 'inflate: unexpected end of stream'
		return
	}
	assert false
}

fn test_validate_zlib_header_reports_payload_start() {
	header := validate_zlib_header([u8(0x78), 0x9c, 0x03, 0x00, 0x00, 0x00, 0x01, 0x00])!
	assert header.payload_start == 2
}

fn test_validate_zlib_header_rejects_preset_dictionary() {
	// 0x78bb satisfies (CMF*256+FLG) % 31 == 0 while setting FDICT.
	preset := [u8(0x78), 0xbb, 0x03, 0x00, 0x00, 0x00, 0x01]!
	if _ := validate_zlib_header(preset[..]) {
		assert false, 'header should reject a preset dictionary'
	} else {
		assert err.msg() == 'invalid zlib stream: preset dictionary not supported'
	}
	decompress(preset[..]) or {
		assert err.msg() == 'invalid zlib stream: preset dictionary not supported'
		return
	}
	assert false
}

fn test_validate_zlib_header_rejects_malformed_headers() {
	for data in [[]u8{}, [u8(0x78)]]! {
		if _ := validate_zlib_header(data) {
			assert false, 'truncated header must be rejected'
		} else {
			assert err.msg() == 'invalid zlib stream: too short'
		}
	}
	for i, data in [[u8(0x79), 0x9c]!, [u8(0x78), 0x9d]!]! {
		if _ := validate_zlib_header(data[..]) {
			assert false, 'malformed header must be rejected'
		} else {
			expected := ['unsupported compression method', 'bad header checksum'][i]
			assert err.msg() == 'invalid zlib stream: ${expected}'
		}
	}
}

fn test_validate_zlib_header_rejects_cinfo_above_7() {
	// Both headers have a valid FCHECK, so validation must reject CINFO.
	for data in [[u8(0x88), 0x1c]!, [u8(0xf8), 0x00]!]! {
		if _ := validate_zlib_header(data[..]) {
			assert false, 'invalid CINFO must be rejected: ${data}'
		} else {
			assert err.msg() == 'invalid zlib stream: invalid compression info'
		}
	}
}

fn test_decompress_zlib_rejects_short_streams_after_valid_header() {
	for len in 2 .. 6 {
		mut data := []u8{len: len}
		data[0] = 0x78
		data[1] = 0x9c
		if _ := decompress_zlib(data) {
			assert false, 'truncated zlib stream must be rejected'
		} else {
			assert err.msg() == 'invalid zlib stream: too short'
		}
		mut acc := ChunkAcc{}
		if _ := decompress_with_callback(data, count_chunk, &acc) {
			assert false, 'truncated callback zlib stream must be rejected'
		} else {
			assert err.msg() == 'invalid zlib stream: too short'
		}
		assert acc.total == 0
		assert acc.chunks == 0
	}
}

fn test_validate_zlib_header_accepts_two_byte_header() {
	// Shortest valid zlib header: CM=8, CINFO=4, FCHECK passes.
	header := validate_zlib_header([u8(0x48), 0x0d])!
	assert header.payload_start == 2
}

fn test_validate_gzip_header_parses_all_optional_fields() {
	body := 'header fields test'.bytes()
	stream := gzip_all_fields(body)!.bytes
	header := validate_gzip_header(stream)!
	assert header.flags == u8(0x1e)
	assert header.payload_start == 31
	assert header.modification_time == 0x12345678
	assert header.operating_system == 0x03
	assert header.extra == [u8(`A`), `B`, `C`, `D`, `E`]
	expected_filename := 'hi.txt'.bytes()
	expected_comment := 'note'.bytes()
	assert header.filename == expected_filename
	assert header.comment == expected_comment
	// The extra field borrows the stream through the header checks.
	unsafe {
		expected_filename.free()
		expected_comment.free()
		header.filename.free()
		header.comment.free()
		stream.free()
		body.free()
	}
}

fn test_validate_gzip_header_rejects_truncated_extra() {
	mut data := []u8{len: 18}
	data[0] = 0x1f
	data[1] = 0x8b
	data[2] = 8
	data[3] = 0x04 // FEXTRA
	data[10] = 50 // XLEN overruns the stream
	validate_gzip_header(data) or {
		assert err.msg() == 'invalid gzip stream: truncated extra'
		return
	}
	assert false
}

fn test_validate_gzip_header_rejects_truncated_payload() {
	mut data := []u8{len: 25}
	data[0] = 0x1f
	data[1] = 0x8b
	data[2] = 8
	data[3] = 0x04 // FEXTRA
	data[10] = 8 // XLEN
	validate_gzip_header(data) or {
		assert err.msg() == 'invalid gzip stream: truncated payload'
		return
	}
	assert false
}

fn test_validate_gzip_header_rejects_truncated_fhcrc() {
	mut data := []u8{len: 21}
	data[0] = 0x1f
	data[1] = 0x8b
	data[2] = 8
	data[3] = u8(0x04 | 0x02) // FEXTRA | FHCRC
	data[10] = 8 // XLEN consumes every byte before FHCRC
	validate_gzip_header(data) or {
		assert err.msg() == 'invalid gzip stream: truncated fhcrc'
		return
	}
	assert false
}

fn test_validate_gzip_header_accepts_valid_fhcrc() {
	mut data := []u8{len: 26}
	data[0] = 0x1f
	data[1] = 0x8b
	data[2] = 8
	data[3] = u8(0x04 | 0x02) // FEXTRA | FHCRC
	data[10] = 4 // XLEN
	data[12] = 1
	data[13] = 2
	data[14] = 3
	data[15] = 4
	crc16 := u16(crc32.sum(data[..16]) & 0xffff)
	data[16] = u8(crc16)
	data[17] = u8(crc16 >> 8)
	header := validate_gzip_header(data)!
	assert header.payload_start == 18
	assert header.extra == [u8(1), 2, 3, 4]
	data[17] ^= 0xff
	validate_gzip_header(data) or {
		assert err.msg() == 'invalid gzip stream: header crc16 mismatch'
		return
	}
	assert false
}

fn repeat_byte_block(block string, count int) []u8 {
	mut data := []u8{len: block.len * count}
	mut filled := copy(mut data, block)
	// Copy the filled prefix into the remaining space, doubling it until full.
	for filled < data.len {
		filled += copy(mut data[filled..], data[..filled])
	}
	return data
}

fn test_roundtrip_varied_input_sizes() {
	inputs := [
		[]u8{},
		[u8(0x41)],
		[]u8{len: 256, init: u8(index)},
		repeat_byte_block('A', 100_000),
	]!
	for data in inputs {
		defer {
			// Each input is owned by this iteration.
			unsafe { data.free() }
		}
		// Only the large fixture justifies starting workers.
		if data.len > 256 {
			gzip_job := spawn compress_gzip(data)
			raw_job := spawn compress_raw(data)
			assert_zlib_roundtrip(data) or { panic(err) }
			gzip_data := gzip_job.wait() or { panic(err) }
			raw_data := raw_job.wait()!
			assert_gzip_roundtrip(data, gzip_data)!
			assert_raw_roundtrip(data, raw_data)!
		} else {
			assert_zlib_roundtrip(data)!
			assert_gzip_roundtrip(data, compress_gzip(data)!)!
			assert_raw_roundtrip(data, compress_raw(data)!)!
		}
	}
}

fn assert_zlib_roundtrip(data []u8) ! {
	z := compress_zlib(data)!
	defer {
		// The round trip owns the compressed buffer.
		unsafe { z.free() }
	}
	assert z[0] == 0x78 && z[1] == 0x9c
	assert binary.big_endian_u32_at(z, z.len - 4) == adler32.sum(data)
	auto_decoded := decompress(z)!
	assert auto_decoded == data
	// Each decoder call returns a separate buffer.
	unsafe { auto_decoded.free() }
	decoded := decompress_zlib(z)!
	assert decoded == data
	unsafe { decoded.free() }
}

fn assert_gzip_roundtrip(data []u8, g []u8) ! {
	defer {
		// The round trip owns the compressed buffer.
		unsafe { g.free() }
	}
	assert binary.big_endian_u32_at(g, 0) == 0x1f8b0800 // ID1, ID2, CM, FLG
	assert binary.big_endian_u32_at(g, 4) == 0 // MTIME
	assert g[8] == 0x00 // XFL
	assert g[9] == 0xff // OS
	assert binary.little_endian_u32_at(g, g.len - 8) == crc32.sum(data)
	assert binary.little_endian_u32_at(g, g.len - 4) == u32(data.len)
	auto_decoded := decompress(g)!
	assert auto_decoded == data
	// Each decoder call returns a separate buffer.
	unsafe { auto_decoded.free() }
	decoded := decompress_gzip(g)!
	assert decoded == data
	unsafe { decoded.free() }
}

fn assert_raw_roundtrip(data []u8, r []u8) ! {
	defer {
		// The round trip owns the compressed buffer.
		unsafe { r.free() }
	}
	res := decompress_raw_with_consumed(r)!
	assert res.decoded == data
	assert res.consumed == r.len
	// The raw result owns the decoded buffer.
	unsafe { res.decoded.free() }
}

const stream_formats = [CompressFormat.zlib, .gzip, .raw_deflate]

fn compress_test_stream(data []u8, format CompressFormat) []u8 {
	return compress(data, format: format) or { panic(err) }
}

struct StreamRoundtrip {
	compressed_len int
	decoded        []u8
}

fn roundtrip_test_stream(data []u8, format CompressFormat) StreamRoundtrip {
	compressed := compress_test_stream(data, format)
	defer {
		// Only the encoded size is needed after decoding.
		unsafe { compressed.free() }
	}
	decoded := decompress(compressed) or { panic(err) }
	return StreamRoundtrip{compressed.len, decoded}
}

fn roundtrip_test_streams(data []u8) []StreamRoundtrip {
	mut jobs := []thread StreamRoundtrip{cap: stream_formats.len}
	for format in stream_formats {
		jobs << spawn roundtrip_test_stream(data, format)
	}
	return jobs.wait()
}

fn test_roundtrip_incompressible_data() {
	data := noise_bytes(64 * 1024)
	defer {
		// All format checks share this generated input.
		unsafe { data.free() }
	}
	for i, result in roundtrip_test_streams(data) {
		assert result.decoded == data
		if stream_formats[i] == .raw_deflate {
			assert result.compressed_len <= data.len + data.len / 4
		}
		// The round trip owns the decoded buffer.
		unsafe { result.decoded.free() }
	}
}

fn test_roundtrip_highly_compressible_data() {
	data := repeat_byte_block('abcabc', 20_000)
	defer {
		// All format checks share this generated input.
		unsafe { data.free() }
	}
	for result in roundtrip_test_streams(data) {
		assert result.compressed_len < data.len
		assert result.decoded == data
		// The round trip owns the decoded buffer.
		unsafe { result.decoded.free() }
	}
}

fn test_decompress_routes_by_magic_bytes() {
	magic := [u8(0x78), 0x9c]!
	decompress(magic[..]) or {
		assert err.msg() == 'invalid zlib stream: too short'
		return
	}
	assert false
}

fn test_decompress_rejects_two_byte_gzip_magic() {
	magic := [u8(0x1f), 0x8b]!
	decompress(magic[..]) or {
		assert err.msg() == 'invalid gzip stream: too short'
		return
	}
	assert false
}

struct CallbackRoundtrip {
	total   int
	full    ChunkAcc
	partial int
	stopped ChunkAcc
}

fn callback_roundtrip(data []u8, format CompressFormat) CallbackRoundtrip {
	stream := compress_test_stream(data, format)
	defer {
		// Both callbacks borrow this worker's compressed stream.
		unsafe { stream.free() }
	}
	mut full := ChunkAcc{}
	total := decompress_with_callback(stream, count_chunk, &full) or { panic(err) }
	mut stopped := ChunkAcc{ limit: 1 }
	partial := decompress_with_callback(stream, count_first_chunk_only, &stopped) or { panic(err) }
	return CallbackRoundtrip{total, full, partial, stopped}
}

fn test_decompress_with_callback() {
	data := repeat_byte_block('321323', 10_000)
	defer {
		// All format checks share this generated input.
		unsafe { data.free() }
	}
	mut jobs := []thread CallbackRoundtrip{cap: stream_formats.len}
	for format in stream_formats {
		jobs << spawn callback_roundtrip(data, format)
	}
	for i, result in jobs.wait() {
		assert result.total == data.len
		assert result.full.total == data.len
		if stream_formats[i] == .gzip {
			assert result.full.chunks == 2
		}
		assert result.partial == 32768 // one inflate_callback_chunk_size chunk
		assert result.stopped.chunks == 1
		assert result.stopped.total == 32768
	}
}
