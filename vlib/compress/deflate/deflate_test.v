module deflate

import encoding.binary
import encoding.hex
import hash.adler32
import hash.crc32

fn must_decode_hex(s string) []u8 {
	return hex.decode(s) or { panic(err) }
}

// zlib_stream wraps a raw DEFLATE payload that decodes to `plain` in a zlib container.
fn zlib_stream(payload []u8, plain []u8) []u8 {
	trailer_start := 2 + payload.len
	mut out := []u8{len: trailer_start + 4}
	out[0] = 0x78
	out[1] = 0x9c
	copy(mut out[2..trailer_start], payload)
	binary.big_endian_put_u32_at(mut out, adler32.sum(plain), trailer_start)
	return out
}

// gzip_stream wraps a raw DEFLATE payload that decodes to `plain` in a gzip container.
fn gzip_stream(payload []u8, plain []u8) []u8 {
	trailer_start := 10 + payload.len
	mut out := []u8{len: trailer_start + 8}
	// The other header fields are zero.
	out[0] = 0x1f
	out[1] = 0x8b
	out[2] = 0x08
	out[9] = 0xff
	copy(mut out[10..trailer_start], payload)
	binary.little_endian_put_u32_at(mut out, crc32.sum(plain), trailer_start)
	binary.little_endian_put_u32_at(mut out, u32(plain.len), trailer_start + 4)
	return out
}

fn collect_chunk(chunk []u8, userdata voidptr) int {
	mut out := unsafe { &[]u8(userdata) }
	out << chunk
	return chunk.len
}

fn test_max_safe_inflate_output_len_for_supported_int_widths() {
	chunk_size := i64(inflate_callback_chunk_size)
	int32_limit := max_safe_inflate_output_len_for(i64(max_i32), chunk_size)
	assert int32_limit == i64(max_i32) - chunk_size
	assert (int32_limit + 1) % chunk_size == 0
	assert int32_limit + 1 < i64(max_i32)

	int64_limit := max_safe_inflate_output_len_for(max_i64, chunk_size)
	assert int64_limit == max_i64 / 2
	assert int64_limit + 1 == i64(1) << 62
	assert (int64_limit + 1) % chunk_size == 0

	assert max_safe_inflate_output_len() == int(max_safe_inflate_output_len_for(i64(max_int),
		chunk_size))
}

// decompress_chunked decodes `data` with decompress_with_callback() and joins the chunks.
fn decompress_chunked(data []u8, expected_len int) ![]u8 {
	mut out := []u8{cap: expected_len}
	n := decompress_with_callback(data, collect_chunk, &out)!
	assert n == out.len
	return out
}

struct TrailerErrors {
	decoded  string
	callback string
}

// Each worker flips the eight bits of one trailer byte in its own copy.
fn collect_trailer_errors(stream []u8, i int) []TrailerErrors {
	mut data := stream.clone()
	defer {
		// The mutations are local to this worker.
		unsafe { data.free() }
	}
	mut results := []TrailerErrors{len: 8}
	original := data[i]
	for bit in 0 .. 8 {
		data[i] = original ^ (u8(1) << bit)
		decoded_error := if _ := decompress(data) { '' } else { err.msg() }
		callback_error := if _ := decompress_with_callback(data, fn (chunk []u8, _ voidptr) int {
			return chunk.len
		}, voidptr(0)) {
			''
		} else {
			err.msg()
		}
		results[bit] = TrailerErrors{decoded_error, callback_error}
	}
	return results
}

fn assert_trailer_errors(results []TrailerErrors, reason string) {
	for result in results {
		assert result.decoded == reason
		assert result.callback == reason
	}
}

fn assert_intact_streams(z []u8, gz []u8, plain []u8) ! {
	// The helper owns each decoded output.
	zlib_decoded := decompress(z)!
	assert zlib_decoded == plain
	unsafe { zlib_decoded.free() }

	gzip_decoded := decompress(gz)!
	assert gzip_decoded == plain
	unsafe { gzip_decoded.free() }

	zlib_chunked := decompress_chunked(z, plain.len)!
	assert zlib_chunked == plain
	unsafe { zlib_chunked.free() }

	gzip_chunked := decompress_chunked(gz, plain.len)!
	assert gzip_chunked == plain
	unsafe { gzip_chunked.free() }
}

// assert_checksum_errors checks the Adler-32, CRC32 and size errors of both decoders.
fn assert_checksum_errors(payload []u8, plain []u8) ! {
	z := zlib_stream(payload, plain)
	gz := gzip_stream(payload, plain)
	defer {
		// Both streams are owned here and borrowed until the workers finish.
		unsafe {
			z.free()
			gz.free()
		}
	}
	// Workers mutate private copies while the test thread checks the intact streams.
	mut jobs := []thread []TrailerErrors{cap: 12}
	for i in z.len - 4 .. z.len {
		jobs << spawn collect_trailer_errors(z, i)
	}
	for i in gz.len - 8 .. gz.len {
		jobs << spawn collect_trailer_errors(gz, i)
	}

	assert_intact_streams(z, gz, plain) or {
		jobs.wait()
		return err
	}
	reasons := ['invalid zlib stream: adler32 mismatch', 'invalid gzip stream: crc32 mismatch',
		'invalid gzip stream: size mismatch']!
	for i, results in jobs.wait() {
		assert_trailer_errors(results, reasons[i / 4])
	}
}

fn test_zlib_roundtrip() {
	data := 'Hello world!'.bytes()
	compressed := compress(data)!
	assert compressed[0] == 0x78 && compressed[1] == 0x9c // zlib header
	decoded := decompress(compressed)!
	assert decoded == data
	// The round trip owns the input, compressed, and decoded buffers.
	unsafe {
		decoded.free()
		compressed.free()
		data.free()
	}
}

// repeated_bytes doubles the initialized prefix until the input is full.
fn repeated_bytes(pattern string, count int) []u8 {
	mut data := []u8{len: pattern.len * count}
	mut filled := copy(mut data, pattern)
	for filled < data.len {
		filled += copy(mut data[filled..], data[..filled])
	}
	return data
}

fn test_gzip_roundtrip() {
	data := repeated_bytes('Hello gzip!', 10)
	compressed := compress(data, format: .gzip)!
	assert compressed[0] == 0x1f && compressed[1] == 0x8b // gzip magic
	decoded := decompress(compressed)!
	assert decoded == data
	// The round trip owns the input, compressed, and decoded buffers.
	unsafe {
		decoded.free()
		compressed.free()
		data.free()
	}
}

fn test_raw_deflate_roundtrip() {
	data := repeated_bytes('raw deflate', 20)
	raw := compress(data, format: .raw_deflate)!
	decoded := decompress(raw)! // auto-detected as raw
	assert decoded == data
	// The round trip owns the input and decoded buffers.
	unsafe {
		decoded.free()
		data.free()
	}
}

fn test_decompress_auto_detects_all_formats() {
	data := repeated_bytes('multi-format detection test', 5)
	// The test owns its input, the wrapped streams, and the decoded buffers.
	zlib_encoded := compress(data)!
	zlib_decoded := decompress(zlib_encoded)!
	assert zlib_decoded == data
	unsafe {
		zlib_decoded.free()
		zlib_encoded.free()
	}

	gzip_encoded := compress(data, format: .gzip)!
	gzip_decoded := decompress(gzip_encoded)!
	assert gzip_decoded == data
	unsafe {
		gzip_decoded.free()
		gzip_encoded.free()
	}

	raw_decoded := decompress(compress(data, format: .raw_deflate)!)!
	assert raw_decoded == data
	unsafe {
		raw_decoded.free()
		data.free()
	}
}

fn test_wrapper_helpers_match_unified_api() {
	data := repeated_bytes('wrapper compatibility', 8)
	// The test owns the input and the zlib and gzip streams.
	zlib_default := compress(data)!
	zlib_explicit := compress(data, format: .zlib)!
	assert zlib_default == zlib_explicit
	unsafe {
		zlib_default.free()
		zlib_explicit.free()
	}

	gzip_helper := compress_gzip(data)!
	gzip_explicit := compress(data, format: .gzip)!
	assert gzip_helper == gzip_explicit
	unsafe {
		gzip_helper.free()
		gzip_explicit.free()
	}

	assert compress_raw(data)! == compress(data, format: .raw_deflate)!
	unsafe { data.free() }
}

fn test_roundtrip_repeated() {
	data := repeated_bytes('abcabc', 100)
	compressed := compress(data)!
	assert compressed.len < data.len
	decoded := decompress(compressed)!
	assert decoded == data
	// The round trip owns the input, compressed, and decoded buffers.
	unsafe {
		decoded.free()
		compressed.free()
		data.free()
	}
}

fn test_bad_compression_method_fails() {
	bad := [u8(0x79), 0x18, 0x00, 0x00, 0x00, 0x00]
	decompress(bad) or {
		assert err.msg().len > 0
		return
	}
	assert false
}

fn test_corrupt_checksum_fails() {
	data := repeated_bytes('hello world', 10)
	mut enc := compress(data)!
	defer {
		// The test owns the input and encoded buffer.
		unsafe {
			enc.free()
			data.free()
		}
	}
	// flip a byte in the adler32 footer
	enc[enc.len - 1] ^= 0xff
	decompress(enc) or {
		assert err.msg().contains('adler32')
		return
	}
	assert false
}

fn test_truncated_zlib_payload_fails() {
	decompress([u8(0x78), 0x9c, 0x03, 0x00, 0x00, 0x00, 0x01]) or {
		assert err.msg().contains('unexpected end of stream')
		return
	}
	assert false
}

fn test_zlib_inserted_bytes_before_adler_fails() {
	data := repeated_bytes('zlib injected trailer bytes', 4)
	enc := compress(data)!
	mut bad := []u8{cap: enc.len + 2}
	bad << enc[..enc.len - 4]
	bad << [u8(0xaa), 0x55]
	bad << enc[enc.len - 4..]
	defer {
		// The test owns the input and both stream buffers.
		unsafe {
			bad.free()
			enc.free()
			data.free()
		}
	}
	decompress(bad) or {
		assert err.msg() == 'invalid zlib stream: trailing data before adler32'
		return
	}
	assert false
}

fn test_gzip_inserted_bytes_before_trailer_fails() {
	data := repeated_bytes('gzip injected trailer bytes', 4)
	enc := compress(data, format: .gzip)!
	mut bad := []u8{cap: enc.len + 1}
	bad << enc[..enc.len - 8]
	bad << u8(0x42)
	bad << enc[enc.len - 8..]
	defer {
		// The test owns the input and both stream buffers.
		unsafe {
			bad.free()
			enc.free()
			data.free()
		}
	}
	decompress(bad) or {
		assert err.msg() == 'invalid gzip stream: trailing data before trailer'
		return
	}
	assert false
}

fn test_wrong_checksum_alone_reports_the_checksum() {
	plain := repeated_bytes('abacabad', 16)
	// every block type in one payload, the Huffman blocks made by the reference zlib:
	// dynamic Huffman for plain[..64], followed by the empty stored block of a sync flush
	mut payload := must_decode_hex('04c10101000008c3a0acccf7cf20c8c9e464723239999c4c4e262793933d000000ffff')
	payload << [u8(0x00), 0x20, 0x00, 0xdf, 0xff] // stored, LEN=32: plain[64..96]
	payload << plain[64..96]
	final_block := must_decode_hex('4b4c4a4c4e4c4a4c49c4410300') // final, fixed Huffman: plain[96..]
	payload << final_block
	// The append copies the final block into the payload.
	unsafe { final_block.free() }
	assert_checksum_errors(payload, plain)!
	// This case owns both fixture inputs.
	unsafe {
		payload.free()
		plain.free()
	}
	// compress() output: the empty input, and more than one callback chunk
	for data in [[]u8{}, repeated_bytes('abcdefghij', 4_000)] {
		assert_checksum_errors(compress_raw(data)!, data)!
		// This iteration owns the uncompressed input.
		unsafe { data.free() }
	}
}

fn test_stored_block_after_huffman_block_with_short_end_of_block_code() {
	// A dynamic Huffman block whose end-of-block code is 1 bit long while its longest literal
	// code is 15 bits long, followed by a stored block. Decoding the end-of-block code loads
	// 15 bits ahead, so LEN and NLEN of the stored block are in the bit buffer by the time the
	// stored block starts. Both payloads are valid; the reference zlib decodes them.
	payloads := {
		'stored':      '04e1019224499224cb9e9558d43cb27af6fd7f7f00000044140600f9ff73746f726564'
		'aaaaastored': '04e1019224499224cb9e9558d43cb27af6fd7f7f00000044ac4a000600f9ff73746f726564'
	}
	for text, hex_payload in payloads {
		plain := text.bytes()
		payload := must_decode_hex(hex_payload)
		res := decompress_raw_with_consumed(payload)!
		assert res.decoded == plain
		assert res.consumed == payload.len
		assert_checksum_errors(payload, plain)!
		// This iteration owns the fixture bytes and the raw decoder result.
		unsafe {
			res.decoded.free()
			payload.free()
			plain.free()
		}
	}
	// The map owns its keys and backing storage.
	unsafe { payloads.free() }
}

@[unsafe]
fn test_gzip_callback_abort_does_not_validate_unread_trailer() {
	data := 'partial decoding'.bytes()
	mut compressed := compress_gzip(data)!
	compressed[compressed.len - 8] ^= 1
	if decoded := decompress_gzip(compressed) {
		assert false, 'accepted corrupted complete stream: ${decoded}'
	} else {
		assert err.msg() == 'invalid gzip stream: crc32 mismatch'
	}
	assert decompress_with_callback(compressed, fn (_ []u8, _ voidptr) int {
		return 0
	}, unsafe { nil })! == 0
	// The test owns the input and encoded buffer.
	unsafe {
		compressed.free()
		data.free()
	}
}
