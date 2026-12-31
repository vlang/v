module snappy

import io
import os
import benchmark

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

const framing_ramp = framing_byte_ramp(max_chunk_data_size * 3 + 100, 256)

const framing_hello = literal_bytes('hello')

fn literal_bytes(text string) []u8 {
	// The tests only read these static literals.
	return unsafe { text.str.vbytes(text.len) }
}

fn framing_byte_ramp(size int, period int) []u8 {
	mut input := []u8{len: size}
	block_len := if size < period { size } else { period }
	for i in 0 .. block_len {
		input[i] = u8(i)
	}
	fill_framing_pattern(mut input, block_len)
	return input
}

fn framing_text(pattern string, count int) []u8 {
	mut input := []u8{len: pattern.len * count}
	copy(mut input, pattern)
	fill_framing_pattern(mut input, pattern.len)
	return input
}

// Repeat the initialized prefix without allocating intermediate blocks.
fn fill_framing_pattern(mut input []u8, prefix_len int) {
	mut filled := prefix_len
	for filled < input.len {
		filled += copy(mut input[filled..], input[..filled])
	}
}

fn stream_round_trip(label string, input []u8) ! {
	encoded := encode_stream(input)
	defer {
		// The round trip owns the encoded buffer even if decoding fails.
		unsafe { encoded.free() }
	}
	decoded := decode_stream(encoded)!

	assert decoded == input, '${label}: stream round-trip mismatch (len=${input.len})'
	// The decoder returns an owned byte array.
	unsafe { decoded.free() }
}

// drain_decoder closes dec and reads directly into a buffer of the expected length.
fn drain_decoder(mut dec StreamDecoder, expected_len int) []u8 {
	dec.close() or { panic(err) }
	mut collected := []u8{len: expected_len}
	mut bytes_read := 0
	for bytes_read < expected_len {
		limit := bytes_read + 4096
		end := if limit < expected_len { limit } else { expected_len }
		// The decoder writes through this view without resizing the output buffer.
		mut chunk := unsafe { collected[bytes_read..end] }
		n := dec.read(mut chunk) or { break }
		if n == 0 {
			break
		}
		bytes_read += n
	}
	if bytes_read == expected_len {
		mut probe := []u8{len: 1}
		extra := dec.read(mut probe) or { 0 }
		// The helper owns the buffer used for the final read.
		unsafe { probe.free() }
		if extra != 0 {
			panic('decoder produced more bytes than expected')
		}
	}
	collected.trim(bytes_read)
	return collected
}

// ---------------------------------------------------------------------------
// CRC32C tests
// ---------------------------------------------------------------------------

fn test_crc32c_empty() {
	// Known value: CRC32C("") = 0x00000000
	assert crc32c([]) == u32(0x00000000)
}

fn test_crc32c_known_vector() {
	// CRC32C("123456789") = 0xE3069283 — standard test vector.
	input := literal_bytes('123456789')
	assert crc32c(input) == u32(0xe3069283)
}

fn test_mask_unmask_roundtrip() {
	for v in [u32(0), u32(1), u32(0xdeadbeef), u32(0xffffffff)]! {
		assert unmask_crc(mask_crc(v)) == v, 'mask/unmask failed for 0x${v:08x}'
	}
}

// ---------------------------------------------------------------------------
// One-shot encode / decode
// ---------------------------------------------------------------------------

fn test_stream_empty() {
	stream_round_trip('empty', []u8{}) or { panic(err) }
}

fn test_stream_single_byte() {
	input := [u8(0x42)]
	stream_round_trip('single byte', input) or { panic(err) }
	// The round-trip helper borrows the input.
	unsafe { input.free() }
}

fn test_stream_small() {
	input := literal_bytes('Hello, World!')
	stream_round_trip('hello world', input) or { panic(err) }
}

fn test_stream_compressible() {
	input := framing_byte_ramp(8192, 7)
	stream_round_trip('compressible', input) or { panic(err) }
	// The round-trip helper borrows the input.
	unsafe { input.free() }
}

fn test_stream_incompressible() {
	mut input := []u8{len: 2048}
	mut seed := u32(0xc0ffee42)
	for i in 0 .. input.len {
		seed = seed * 1664525 + 1013904223
		input[i] = u8(seed >> 24)
	}
	stream_round_trip('incompressible', input) or { panic(err) }
	// The test owns the pseudo-random input.
	unsafe { input.free() }
}

fn test_stream_exactly_one_block() {
	// Exactly max_chunk_data_size bytes — exercises the boundary condition.
	input := framing_ramp[..max_chunk_data_size]
	stream_round_trip('one-full-block', input) or { panic(err) }
}

fn test_stream_multi_block() {
	// Spans multiple 64 KiB blocks.
	stream_round_trip('multi-block', framing_ramp) or { panic(err) }
}

fn test_stream_identifier_present() {
	// The encoded stream must start with the identifier chunk.
	input := literal_bytes('test')
	encoded := encode_stream(input)
	assert encoded.len >= 10, 'stream too short to contain identifier'
	assert encoded[0] == chunk_type_stream_id, 'first byte must be stream identifier type'
	// The 6-byte magic must follow the 4-byte header.
	magic := encoded[4..10]
	assert magic == stream_identifier_magic, 'stream identifier magic mismatch'
	// The identifier slice is no longer used.
	unsafe { encoded.free() }
}

fn test_stream_crc_mismatch_detected() {
	mut encoded := encode_stream(framing_hello)
	// Corrupt a byte in the CRC field of the first data chunk (after the
	// 10-byte identifier: 4-byte header + 4-byte CRC starts at byte 14).
	if encoded.len > 14 {
		encoded[14] ^= 0xff
	}
	decode_stream(encoded) or { return } // expected error
	panic('expected decode_stream to fail on CRC mismatch')
}

fn test_stream_missing_identifier() {
	// A stream that starts with a compressed chunk instead of the identifier.
	bad := [u8(chunk_type_compressed), 0x04, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
	decode_stream(bad) or { return }
	panic('expected decode_stream to fail without identifier chunk')
}

fn test_stream_unskippable_reserved_chunk() {
	mut s := encode_stream(framing_hello)
	// Inject a reserved unskippable chunk (type=0x02) before the data.
	injected := [u8(0x02), 0x01, 0x00, 0x00, u8(0x00)] // type + 3-byte len=1 + 1 payload byte
	// Insert after the 10-byte stream identifier.
	s.insert(stream_header.len, injected)
	decode_stream(s) or { return }
	panic('expected decode_stream to fail on unskippable reserved chunk')
}

fn test_stream_padding_skipped() {
	input := literal_bytes('after padding')
	// The padding chunk and the data chunk's header and checksum each take eight bytes.
	mut s := []u8{cap: stream_header.len + 16 + input.len}
	// Stream identifier
	s << stream_header
	// Padding chunk (type=0xfe, length=4, 4 zero bytes)
	s << chunk_type_padding
	write_u24le(mut s, 4)
	write_u32le(mut s, 0)
	write_data_chunk(mut s, input)

	decoded := decode_stream(s) or { panic(err) }
	assert decoded == input, 'padding chunk should be silently skipped'
	// The test owns the padded stream and decoded output.
	unsafe {
		decoded.free()
		s.free()
	}
}

// ---------------------------------------------------------------------------
// Incremental encoder
// ---------------------------------------------------------------------------

fn test_incremental_encoder_matches_oneshot() {
	input := framing_ramp[..max_chunk_data_size + 500]

	// The two encoders can read the same immutable input concurrently.
	reference := spawn encode_stream(input)

	// Incremental: feed in 1000-byte pieces via write/close/peek.
	mut enc := StreamEncoder{}
	mut pos := 0
	for pos < input.len {
		end := if pos + 1000 < input.len { pos + 1000 } else { input.len }
		enc.write(input[pos..end]) or { panic(err) }
		pos = end
	}
	enc.close()
	incremental := enc.peek()
	oneshot := reference.wait()

	assert incremental == oneshot, 'incremental encoder output differs from one-shot'
	// The test owns the buffer returned by encode_stream.
	unsafe { oneshot.free() }
}

fn test_incremental_encoder_decodable() {
	input := framing_text('Streaming is fun!', 3000)

	mut enc := StreamEncoder{}
	enc.write(input[..input.len / 2]) or { panic(err) }
	enc.write(input[input.len / 2..]) or { panic(err) }
	enc.close()
	stream := enc.peek()

	decoded := decode_stream(stream) or { panic(err) }
	assert decoded == input, 'incremental encoder produced undecodable stream'
	// The test owns the original input and decoded output.
	unsafe {
		decoded.free()
		input.free()
	}
}

fn test_incremental_encoder_write_after_close_errors() {
	// write() on a closed encoder must return an error.
	mut enc := StreamEncoder{}
	enc.write(framing_hello) or { panic(err) }
	enc.close()
	enc.write(literal_bytes('world')) or { return } // expected error
	panic('expected write on closed encoder to fail')
}

fn test_incremental_encoder_read_drains_output() {
	// read() should drain bytes from the encoded output incrementally.
	input := framing_ramp[..max_chunk_data_size + 100]
	reference := spawn encode_stream(input)
	mut enc := StreamEncoder{}
	enc.write(input) or { panic(err) }
	enc.close()

	expected := reference.wait()
	mut chunk := []u8{len: 256}
	mut bytes_read := 0
	mut matches := true
	for {
		n := enc.read(mut chunk) or { break }
		if n == 0 {
			break
		}
		end := bytes_read + n
		matches = matches && end <= expected.len && chunk[..n] == expected[bytes_read..end]
		bytes_read = end
	}

	assert matches && bytes_read == expected.len, 'read() did not produce the same bytes as encode_stream'
	// The test owns the read buffer and the one-shot output.
	unsafe {
		chunk.free()
		expected.free()
	}
}

// ---------------------------------------------------------------------------
// Incremental decoder
// ---------------------------------------------------------------------------

fn test_incremental_decoder_byte_by_byte() {
	input := framing_text('Byte by byte delivery', 500)
	stream := encode_stream(input)

	mut dec := StreamDecoder{}
	for offset in 0 .. stream.len {
		dec.write(stream[offset..offset + 1]) or { panic(err) }
	}
	decoded := drain_decoder(mut dec, input.len)
	assert decoded == input, 'incremental decoder failed (byte-by-byte)'
	// The test owns the original input, encoded stream, and collected output.
	unsafe {
		decoded.free()
		stream.free()
		input.free()
	}
}

fn test_incremental_decoder_large_chunks() {
	input := framing_byte_ramp(max_chunk_data_size * 2 + 99, 13)
	stream := encode_stream(input)

	mut dec := StreamDecoder{}
	mut pos := 0
	for pos < stream.len {
		end := if pos + 8192 < stream.len { pos + 8192 } else { stream.len }
		dec.write(stream[pos..end]) or { panic(err) }
		pos = end
	}
	decoded := drain_decoder(mut dec, input.len)
	assert decoded == input, 'incremental decoder failed (large chunks)'
	// The test owns the original input, encoded stream, and collected output.
	unsafe {
		decoded.free()
		stream.free()
		input.free()
	}
}

fn test_incremental_decoder_requires_identifier_even_without_payload() ! {
	mut valid := StreamDecoder{}
	valid.write(encode_stream([]u8{}))!
	valid.close()!

	mut missing := StreamDecoder{}
	missing.close() or {
		assert err.msg().contains('before identifier')
		return
	}
	assert false
}

fn test_incremental_decoder_read_drains_output() {
	// A first read() call should return all decoded bytes; a second call on a
	// closed decoder with no remaining output should return io.Eof.
	input := literal_bytes('hello world')
	stream := encode_stream(input)
	mut dec := StreamDecoder{}
	dec.write(stream) or { panic(err) }
	dec.close() or { panic(err) }

	mut buf := []u8{len: input.len}
	defer {
		// The test owns these buffers through the final read.
		unsafe {
			buf.free()
			stream.free()
		}
	}

	// First read — should yield the decoded payload.
	n := dec.read(mut buf) or { panic(err) }
	assert buf[..n] == input, 'first read should return decoded bytes'

	// Second read — decoder is closed and output is empty; expect Eof.
	dec.read(mut buf) or {
		assert err is io.Eof, 'expected io.Eof after output is drained, got: ${err}'
		return
	}
	panic('expected io.Eof on second read after output is drained')
}

fn test_incremental_decoder_write_after_close_errors() {
	// write() on a closed decoder must return an error.
	stream := encode_stream(framing_hello)
	defer {
		// Keep the encoded stream through the rejected write.
		unsafe { stream.free() }
	}
	mut dec := StreamDecoder{}
	dec.write(stream) or { panic(err) }
	dec.close() or { panic(err) }
	dec.write(stream) or { return } // expected error
	panic('expected write on closed decoder to fail')
}

fn test_incremental_decoder_max_block_size() {
	// Identifier chunk, then a compressed chunk whose block declares 1000
	// bytes while only 100 body bytes follow.
	mut block := []u8{}
	write_uvarint(mut block, 1000)
	block << []u8{len: 100}
	mut stream := []u8{}
	stream << stream_header
	stream << chunk_type_compressed
	write_u24le(mut stream, 4 + block.len)
	write_u32le(mut stream, 0) // the CRC is not reached when the block is rejected
	stream << block

	mut dec := StreamDecoder{
		max_block_size: 512
	}
	dec.write(stream) or {
		assert err.msg().contains('max_output_size')
		return
	}
	assert false, 'StreamDecoder accepted a block larger than max_block_size'
}

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

const block_test_input = block_test_byte_ramp(200_000)

fn block_test_byte_ramp(size int) []u8 {
	mut input := []u8{len: size}
	block_len := if size < 256 { size } else { 256 }
	for i in 0 .. block_len {
		input[i] = u8(i)
	}
	// Use the first block as the source for the rest of the ramp.
	for offset := block_len; offset < size; offset += block_len {
		copy(mut input[offset..], input[..block_len])
	}
	return input
}

fn round_trip(label string, input []u8) ! {
	compressed := compress(input)
	defer {
		// The round trip owns the compressed buffer even if decoding fails.
		unsafe { compressed.free() }
	}
	decompressed := decompress(compressed)!
	assert decompressed == input, '${label}: round-trip mismatch (input len=${input.len})'
	bound := max_compressed_length(input.len)
	assert compressed.len <= bound, '${label}: compressed size ${compressed.len} exceeds bound ${bound}'
	// The decoded buffer belongs to this round trip.
	unsafe { decompressed.free() }
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

fn test_empty() {
	round_trip('empty', []u8{}) or { panic(err) }
}

fn test_single_byte() {
	input := [u8(0x42)]
	round_trip('single byte', input) or { panic(err) }
	// The round-trip helper borrows the input.
	unsafe { input.free() }
}

fn test_two_bytes() {
	input := [u8(0xde), 0xad]
	round_trip('two bytes', input) or { panic(err) }
	// The test owns the input literal.
	unsafe { input.free() }
}

fn test_all_zeros() {
	// Highly compressible — long run of the same byte.
	input := []u8{len: 4096}
	compressed := compress(input)
	decompressed := decompress(compressed) or { panic(err) }
	assert decompressed == input, 'all-zeros round-trip failed'
	// Should compress to much less than input.
	assert compressed.len < input.len / 4, 'all-zeros should compress well'
	// The test owns the input and both codec buffers.
	unsafe {
		decompressed.free()
		compressed.free()
		input.free()
	}
}

fn test_all_same_nonzero() {
	input := []u8{len: 1024, init: u8(0xff)}
	round_trip('all-0xff', input) or { panic(err) }
	// The round-trip helper borrows the input.
	unsafe { input.free() }
}

fn test_incompressible() {
	// Pseudo-random bytes — poor compressibility.
	mut input := []u8{len: 512}
	mut seed := u32(0xdeadbeef)
	for i in 0 .. input.len {
		seed = seed * 1664525 + 1013904223 // LCG
		input[i] = u8(seed >> 24)
	}
	round_trip('pseudo-random', input) or { panic(err) }
	// The test owns the pseudo-random input.
	unsafe { input.free() }
}

fn test_repeated_pattern() {
	// Short repeating pattern — exercises the copy back-reference paths.
	input := literal_bytes('abcdefgh').repeat(200)
	compressed := compress(input)
	decompressed := decompress(compressed) or { panic(err) }
	assert decompressed == input, 'repeated-pattern round-trip failed'
	assert compressed.len < input.len / 2, 'repeated pattern should compress well'
	// The test owns the input and both codec buffers.
	unsafe {
		decompressed.free()
		compressed.free()
		input.free()
	}
}

fn test_lorem_ipsum() {
	lorem := 'Lorem ipsum dolor sit amet, consectetur adipiscing elit. ' +
		'Sed do eiusmod tempor incididunt ut labore et dolore magna aliqua. ' +
		'Ut enim ad minim veniam, quis nostrud exercitation ullamco laboris ' +
		'nisi ut aliquip ex ea commodo consequat. Duis aute irure dolor in ' +
		'reprehenderit in voluptate velit esse cillum dolore eu fugiat nulla ' +
		'pariatur. Excepteur sint occaecat cupidatat non proident, sunt in ' +
		'culpa qui officia deserunt mollit anim id est laborum.'
	input := literal_bytes(lorem).repeat(50)
	round_trip('lorem-ipsum-x50', input) or { panic(err) }
	// The round-trip helper borrows the repeated input.
	unsafe { input.free() }
}

fn test_multi_block() {
	// Larger than one 64 KiB block to exercise the block-splitting path.
	round_trip('multi-block', block_test_input) or { panic(err) }
}

fn check_compressed_bound(n int, compressed []u8) {
	bound := max_compressed_length(n)
	assert compressed.len <= bound, 'max_compressed_length(${n})=${bound} exceeded by ${compressed.len}'
	// Each call receives a fresh compression result.
	unsafe { compressed.free() }
}

fn test_max_compressed_length_bound() {
	// Compress the largest input while checking the smaller prefixes.
	largest := spawn compress(block_test_input)
	for n in [0, 1, 100, 1000, 65536] {
		check_compressed_bound(n, compress(block_test_input[..n]))
	}
	check_compressed_bound(block_test_input.len, largest.wait())
}

fn test_decompress_invalid_varint() {
	// A stream that never terminates the varint (all bytes have MSB set).
	bad := [u8(0xff), 0xff, 0xff, 0xff, 0xff, 0xff]
	decompress(bad) or { return } // expected — an error is correct
	panic('expected decompress to fail on invalid varint')
}

fn test_decompress_truncated_literal() {
	// Header says 10 bytes uncompressed; literal tag claims 10 bytes
	// but the data is truncated.
	bad := [u8(10), u8(9 << 2), u8(0x41)] // varint(10) + tag + 1 byte
	decompress(bad) or { return }
	panic('expected decompress to fail on truncated literal')
}

fn test_decompress_bad_offset() {
	// A COPY_2 that references before the start of output.
	//   varint(5)  tag=COPY_2(len=5, _)  offset=999 (past output)
	bad := [u8(5), u8(2 | ((5 - 1) << 2)), u8(0xe7), u8(0x03)]
	decompress(bad) or { return }
	panic('expected decompress to fail on out-of-range offset')
}

fn test_decompress_rejects_impossible_declared_length() {
	// A 5-byte header declaring 0xFFFFFFFF uncompressed bytes and no body:
	// that length is impossible for this input, so it must be rejected before
	// the output buffer is allocated.
	bad := [u8(0xff), 0xff, 0xff, 0xff, 0x0f]
	if _ := decompress(bad) {
		assert false, 'decompress accepted an impossible declared length'
	} else {
		assert err.msg().contains('maximum expansion')
	}
}

fn test_decompress_bounded() {
	input := framing_text('bounded snappy block ', 500)
	compressed := compress(input)
	// The real block passes exactly at its real length.
	decoded := decompress_bounded(compressed, u64(input.len)) or { panic(err) }
	assert decoded == input
	// One byte below the real length is rejected from the declared length,
	// before the output buffer is allocated.
	if _ := decompress_bounded(compressed, u64(input.len) - 1) {
		assert false, 'decompress_bounded accepted a block larger than max_output_size'
	} else {
		assert err.msg().contains('max_output_size')
	}
	// A cap of 0 keeps the plain decompress behavior.
	assert decompress_bounded(compressed, 0)! == input
	// A crafted header declaring 1000 bytes with 100 body bytes passes the
	// expansion bound, but is rejected by a 512-byte cap.
	mut crafted := []u8{cap: 2 + 100}
	write_uvarint(mut crafted, 1000)
	crafted << []u8{len: 100}
	if _ := decompress_bounded(crafted, 512) {
		assert false, 'decompress_bounded accepted a header above the cap'
	} else {
		assert err.msg().contains('max_output_size')
	}
	// An impossible declared length is rejected even with a generous cap.
	huge := [u8(0xff), 0xff, 0xff, 0xff, 0x0f]
	if _ := decompress_bounded(huge, u64(1) << 32) {
		assert false, 'decompress_bounded accepted an impossible declared length'
	} else {
		assert err.msg().contains('maximum expansion')
	}
}

const samples_folder = os.join_path(os.dir(@FILE), 'samples')
const alice_sample = read_sample('alice29.txt') or { panic(err) }
const alice_sample_text = normalize_alice_text(alice_sample)

fn read_sample(fname string) ![]u8 {
	sample_path := os.join_path(samples_folder, fname)
	defer {
		// The helper owns the path it builds.
		unsafe { sample_path.free() }
	}
	return os.read_bytes(sample_path)
}

fn normalize_alice_text(data []u8) string {
	text := data.bytestr()
	if !text.contains('\r\n') {
		return text
	}
	normalized := text.replace('\r\n', '\n')
	// Normalization returns a separate string.
	unsafe { text.free() }
	return normalized
}

fn test_framing_compress_decompress_alice() {
	mut b := benchmark.start()
	alice_compressed := encode_stream(alice_sample)
	b.measure('framing_alice')
	defer {
		// The compressed buffer belongs to this test.
		unsafe { alice_compressed.free() }
	}
	decompressed := decode_stream(alice_compressed)!
	assert decompressed == alice_sample, 'compressed alice should be the same as decompressed'
	// The decoder returns an owned byte array.
	unsafe { decompressed.free() }
}

fn test_precompressed_framing_alice() {
	alice_compressed := read_sample('alice29_framing.snappy')!
	defer {
		// The compressed buffer belongs to this test.
		unsafe { alice_compressed.free() }
	}
	decompressed := decode_stream(alice_compressed)!
	decompressed_str := normalize_alice_text(decompressed)

	assert decompressed_str == alice_sample_text, 'compressed alice should be the same as decompressed'
	// The decoded bytes and normalized string are separate allocations.
	unsafe {
		decompressed.free()
		decompressed_str.free()
	}
}

fn test_block_compress_decompress_alice() {
	mut b := benchmark.start()
	alice_compressed := compress(alice_sample)
	b.measure('block_alice')
	defer {
		// The compressed buffer belongs to this test.
		unsafe { alice_compressed.free() }
	}
	decompressed := decompress(alice_compressed)!
	assert decompressed == alice_sample, 'compressed alice should be the same as decompressed'
	// The decoder returns an owned byte array.
	unsafe { decompressed.free() }
}

fn test_precompressed_block_alice() {
	alice_compressed := read_sample('alice29_block.snappy')!
	defer {
		// The compressed buffer belongs to this test.
		unsafe { alice_compressed.free() }
	}
	decompressed := decompress(alice_compressed)!
	decompressed_str := normalize_alice_text(decompressed)

	assert decompressed_str == alice_sample_text, 'compressed alice should be the same as decompressed'
	// The decoded bytes and normalized string are separate allocations.
	unsafe {
		decompressed.free()
		decompressed_str.free()
	}
}
