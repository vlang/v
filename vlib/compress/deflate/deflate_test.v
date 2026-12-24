module deflate

import encoding.binary
import encoding.hex
import hash.adler32
import hash.crc32

fn literal_bytes(text string) []u8 {
	// The tests only read these static string literals.
	return unsafe { text.str.vbytes(text.len) }
}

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
	data := literal_bytes('Hello world!')
	compressed := compress(data)!
	assert compressed[0] == 0x78 && compressed[1] == 0x9c // zlib header
	decoded := decompress(compressed)!
	assert decoded == data
	// The round trip owns the compressed and decoded buffers.
	unsafe {
		decoded.free()
		compressed.free()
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

fn test_gzip_callback_abort_does_not_validate_unread_trailer() {
	data := literal_bytes('partial decoding')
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
	// The test owns the encoded buffer.
	unsafe { compressed.free() }
}

const all_levels = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
const sample_levels = [1, 6, 9]

fn repeated_input(pattern string, count int) []u8 {
	mut data := []u8{len: pattern.len * count}
	mut filled := copy(mut data, pattern)
	for filled < data.len {
		filled += copy(mut data[filled..], data[..filled])
	}
	return data
}

fn compress_test_level(data []u8, format CompressFormat, level int) []u8 {
	return compress(data, format: format, level: level) or { panic(err) }
}

// Join all workers before checking results or freeing the shared input.
fn compress_raw_levels(data []u8, levels []int) [][]u8 {
	mut jobs := []thread []u8{cap: levels.len}
	for level in levels {
		jobs << spawn compress_test_level(data, .raw_deflate, level)
	}
	return jobs.wait()
}

struct LevelRoundtrip {
	encoded_len int
	back        RawInflateResult
}

fn roundtrip_level(data []u8, level int) !LevelRoundtrip {
	out := compress(data, format: .raw_deflate, level: level)!
	defer {
		// The decoder returns a separate buffer.
		unsafe { out.free() }
	}
	back := decompress_raw_with_consumed(out)!
	return LevelRoundtrip{out.len, back}
}

fn roundtrip_levels(data []u8, levels []int) ! {
	// Worker startup costs more than encoding the small fixtures.
	if data.len < 8192 {
		for level in levels {
			check_raw_roundtrip(data, roundtrip_level(data, level)!, level)
		}
		return
	}
	mut jobs := []thread !LevelRoundtrip{cap: levels.len}
	for level in levels {
		jobs << spawn roundtrip_level(data, level)
	}
	for i, result in jobs.wait()! {
		check_raw_roundtrip(data, result, levels[i])
	}
}

fn check_raw_roundtrip(data []u8, result LevelRoundtrip, level int) {
	back := result.back
	assert back.decoded == data, 'level ${level} did not round-trip on ${data.len} bytes'
	assert back.consumed == result.encoded_len, 'level ${level} left ${result.encoded_len - back.consumed} bytes unread'
	// The round trip owns the decoded buffer.
	unsafe { back.decoded.free() }
}

fn test_every_level_round_trips() {
	cases := {
		'empty':          []u8{}
		'one byte':       [u8(42)]
		'two bytes':      [u8(1), 2]
		'a run':          []u8{len: 1000, init: u8(65)}
		'text':           repeated_input('the quick brown fox jumps over the lazy dog. ', 200)
		'incompressible': incompressible(20000)
		'long match':     []u8{len: 600, init: u8(7)}
	}
	for name, data in cases {
		roundtrip_levels(data, all_levels) or { assert false, '${name}: ${err}' }
		// Each case owns its input buffer.
		unsafe { data.free() }
	}
	// The map owns its keys and backing storage.
	unsafe { cases.free() }
}

fn test_level_zero_stores() {
	// Level 0 must not compress at all: the output is the input plus a
	// header every 65535 bytes.
	data := repeated_input('compress me', 1000)
	out := compress(data, format: .raw_deflate, level: 0)!
	assert out.len >= data.len
	assert out.len <= data.len + 16
	// BFINAL=1, BTYPE=00 in the first byte.
	assert out[0] & 0x07 == 0x01
	// The test owns the repeated input.
	unsafe { data.free() }
}

fn test_incompressible_data_barely_grows() {
	// A container hands already-compressed members to the encoder, and the
	// one thing it must never do is make them bigger. Without a stored
	// block to fall back on, this grows by about 5 %.
	data := incompressible(200_000)
	defer {
		// The test owns the input shared across all levels.
		unsafe { data.free() }
	}
	for i, out in compress_raw_levels(data, sample_levels) {
		level := sample_levels[i]
		overhead := f64(out.len - data.len) / f64(data.len)
		// Only the size of the encoded buffer is needed.
		unsafe { out.free() }
		assert overhead < 0.001, 'level ${level} grew incompressible data by ${overhead * 100:.2f}%'
	}
}

fn test_higher_levels_do_not_compress_worse() {
	data := repeated_input('module main\nfn main() { println("hello") }\n', 500)
	mut previous := int(1) << 30
	levels := [1, 4, 6, 9]
	for i, out in compress_raw_levels(data, levels) {
		level := levels[i]
		assert out.len <= previous + previous / 20, 'level ${level} is much worse than the level before it'
		previous = out.len
		// Only the length is used in the next comparison.
		unsafe { out.free() }
	}
	// The test owns the repeated input.
	unsafe { data.free() }
}

fn test_a_single_distinct_byte() {
	// One literal and one match symbol: both alphabets end up with fewer
	// than two used symbols, which is the case a Huffman code cannot express
	// and that several readers reject if it is written literally.
	data := []u8{len: 5000, init: u8(0xaa)}
	roundtrip_levels(data, sample_levels)!
	// The test owns the input shared across all levels.
	unsafe { data.free() }
}

fn test_literals_only_leaves_the_distance_code_empty() {
	// Data with no repeat at all produces a block with no distance symbol,
	// so the distance alphabet has no used code.
	data := []u8{len: 256, init: u8(index)}
	roundtrip_levels(data, sample_levels)!
	// The test owns the input shared across all levels.
	unsafe { data.free() }
}

fn test_maximum_length_match() {
	// A 258 byte match is the longest the format can express, and has its
	// own code with no extra bits - encoding it as 284 plus extra bits is
	// the classic off-by-one and some decoders reject it.
	prefix := 'prefix'
	suffix := 'suffix'
	mut data := []u8{len: prefix.len + 2 * 258 + suffix.len, init: u8(3)}
	copy(mut data, prefix)
	copy(mut data[data.len - suffix.len..], suffix)
	roundtrip_levels(data, sample_levels)!
	// The test owns the input shared across all levels.
	unsafe { data.free() }
}

fn test_matches_across_a_block_boundary() {
	// Blocks close every 16 384 symbols; a match that starts before the
	// boundary and reaches past it must still resolve.
	half_len := 80_000
	mut data := []u8{len: 2 * half_len}
	defer {
		// The test owns the input shared across all levels.
		unsafe { data.free() }
	}
	mut state := u32(12345)
	// Fill both halves with the same byte sequence.
	for i := 0; i < half_len; i += 2 {
		state = state * 1103515245 + 12345
		data[i] = u8(state >> 16)
		data[i + 1] = u8(state >> 20)
	}
	copy(mut data[half_len..], data[..half_len])
	roundtrip_levels(data, sample_levels)!
}

fn test_invalid_level_is_refused() {
	data := [u8(1)]!
	if _ := compress(data[..], format: .raw_deflate, level: 10) {
		assert false, 'level 10 should not be accepted'
	} else {
		assert err.msg().contains('out of the range')
	}
	if _ := compress(data[..], format: .raw_deflate, level: -1) {
		assert false, 'level -1 should not be accepted'
	} else {
		assert err.msg().contains('out of the range')
	}
}

fn test_zlib_and_gzip_wrappers_carry_the_level() {
	data := repeated_input('wrap me up', 400)
	zlib_job := spawn compress_test_level(data, .zlib, 9)
	fast := compress_test_level(data, .gzip, 1)
	best := compress_test_level(data, .gzip, 9)
	zlib := zlib_job.wait()
	assert best.len <= fast.len
	gzip_decoded := decompress(best)!
	assert gzip_decoded == data
	zlib_decoded := decompress(zlib)!
	assert zlib_decoded == data
	// The copied input and codec outputs each have their own buffer.
	unsafe {
		data.free()
		fast.free()
		best.free()
		zlib.free()
		gzip_decoded.free()
		zlib_decoded.free()
	}
}

// incompressible builds `n` bytes with no exploitable structure, from a
// fixed seed so that a failure can be reproduced.
fn incompressible(n int) []u8 {
	mut out := []u8{len: n}
	mut state := u64(0x2545_f491_4f6c_dd1d)
	for i in 0 .. n {
		state ^= state << 13
		state ^= state >> 7
		state ^= state << 17
		out[i] = u8(state >> 24)
	}
	return out
}

fn test_code_tables_match_the_base_tables() {
	mut want := 0
	for length in min_match .. max_match + 1 {
		if want + 1 < length_bases.len && length >= length_bases[want + 1] {
			want++
		}
		assert length_code(length) == want, 'length ${length}'
	}
	want = 0
	for dist in 1 .. window_size + 1 {
		if want + 1 < dist_bases.len && dist >= dist_bases[want + 1] {
			want++
		}
		assert dist_code(dist) == want, 'distance ${dist}'
	}
}

// kraft_sum returns the Kraft sum of `lens` in units of 2^-max_len: a complete
// prefix code sums to exactly 2^max_len, an over-subscribed one to more.
fn kraft_sum(lens []int, max_len int) u64 {
	mut total := u64(0)
	for l in lens {
		assert l <= max_len, 'length ${l} exceeds ${max_len}'
		if l > 0 {
			total += u64(1) << u64(max_len - l)
		}
	}
	return total
}

fn check_lengths(mut c Compressor, freq []u32, max_len int, mut lens []int) {
	c.huffman_lengths(freq, max_len, mut lens)
	mut used := 0
	for i, f in freq {
		if f > 0 {
			used++
			assert lens[i] > 0, 'symbol ${i} has a frequency but no code'
		} else {
			assert lens[i] == 0, 'symbol ${i} has no frequency but a code'
		}
	}
	if used > 1 {
		assert kraft_sum(lens, max_len) == u64(1) << u64(max_len), 'incomplete or over-subscribed code for ${freq}'
	}
}

fn new_huffman_length_test_compressor() Compressor {
	return Compressor{
		hl_keys:   []u64{cap: num_litlen_codes}
		hl_weight: []u64{cap: 2 * num_litlen_codes}
		hl_parent: []int{len: 2 * num_litlen_codes}
		hl_count:  []int{len: max_code_bits + 2}
	}
}

fn (c &Compressor) free_huffman_length_test_buffers() {
	// The length tests own the four Huffman scratch buffers.
	unsafe {
		c.hl_keys.free()
		c.hl_weight.free()
		c.hl_parent.free()
		c.hl_count.free()
	}
}

fn test_length_limiting_keeps_the_code_complete() {
	mut c := new_huffman_length_test_compressor()
	// These precode frequencies made the former repair, which counted
	// clamped leaves instead of the Kraft sum, produce an over-subscribed
	// code (sum 129/128) that zlib rejects.
	freq := [u32(34), 1, 6, 5, 13, 4, 5, 6, 130, 1, 24, 14, 1, 6, 1, 11, 14, 26, 10]
	mut lens := []int{len: freq.len}
	check_lengths(mut c, freq, max_precode_bits, mut lens)
	// The test owns both arrays, and the check only borrows them.
	unsafe {
		freq.free()
		lens.free()
	}
	c.free_huffman_length_test_buffers()
}

fn test_length_limiting_on_skewed_frequencies() {
	// Fibonacci frequencies build the deepest possible tree, so they always
	// overrun the limit; every permutation must still give a complete code.
	mut fib := []u32{len: 30}
	fib[0] = 1
	fib[1] = 1
	for i in 2 .. fib.len {
		fib[i] = fib[i - 1] + fib[i - 2]
	}
	mut c := new_huffman_length_test_compressor()
	mut wide_lens := []int{len: num_litlen_codes}
	mut state := u32(7)
	for n in [19, 30] {
		mut freq := []u32{len: n}
		mut pre_lens := []int{len: n}
		// Each permutation of this size overwrites the same slots in wide.
		mut wide := []u32{len: num_litlen_codes}
		for _ in 0 .. 200 {
			copy(mut freq, fib)
			for i := n - 1; i > 0; i-- {
				state = state * 1103515245 + 12345
				j := int((state >> 16) % u32(i + 1))
				freq[i], freq[j] = freq[j], freq[i]
			}
			check_lengths(mut c, freq, max_precode_bits, mut pre_lens)
			for i, f in freq {
				wide[i * 9] = f
			}
			check_lengths(mut c, wide, max_code_bits, mut wide_lens)
		}
		// These buffers are shared by the permutations of this size.
		unsafe {
			freq.free()
			pre_lens.free()
			wide.free()
		}
	}
	// Both sizes share the sequence and the wide code-length buffer.
	unsafe {
		fib.free()
		wide_lens.free()
	}
	c.free_huffman_length_test_buffers()
}

fn test_zlib_header_carries_the_level_and_a_valid_check() {
	expected_flevel := [0, 0, 1, 1, 1, 1, 2, 3, 3, 3]!
	data := repeated_input('level', 100)
	for level in all_levels {
		z := compress(data, format: .zlib, level: level)!
		assert (u32(z[0]) * 256 + u32(z[1])) % 31 == 0, 'level ${level}: bad FCHECK'
		want := expected_flevel[level]
		assert int(z[1] >> 6) == want, 'level ${level}: FLEVEL ${z[1] >> 6}'
		decoded := decompress_zlib(z)!
		assert decoded == data
		// The wrapped stream and decoded data each have their own buffer.
		unsafe {
			z.free()
			decoded.free()
		}
	}
	// The test owns the repeated input.
	unsafe { data.free() }
}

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
	for c in 'hi.txt' {
		hdr << c
	}
	hdr << u8(0) // FNAME terminator
	for c in 'note' {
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
	expected_decoded := literal_bytes('AAAA')
	assert res.decoded == expected_decoded
	assert res.consumed == stream.len
	// The test owns both codec buffers and the expected encoding.
	unsafe {
		expected_encoded.free()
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
	body := literal_bytes('header fields test')
	stream := gzip_all_fields(body)!.bytes
	header := validate_gzip_header(stream)!
	assert header.flags == u8(0x1e)
	assert header.payload_start == 31
	assert header.modification_time == 0x12345678
	assert header.operating_system == 0x03
	assert header.extra == [u8(`A`), `B`, `C`, `D`, `E`]
	expected_filename := literal_bytes('hi.txt')
	expected_comment := literal_bytes('note')
	assert header.filename == expected_filename
	assert header.comment == expected_comment
	// The extra field borrows the stream through the header checks.
	unsafe {
		header.filename.free()
		header.comment.free()
		stream.free()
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

fn test_decompress_with_callback_and_consumed() {
	data := repeat_byte_block('321323', 10_000)
	defer {
		// All format checks share this generated input.
		unsafe { data.free() }
	}
	for format in stream_formats {
		stream := compress_test_stream(data, format)
		mut full := ChunkAcc{}
		res := decompress_with_callback_and_consumed(stream, count_chunk, &full)!
		assert res.delivered == data.len
		assert full.total == data.len
		assert res.consumed == stream.len

		mut stopped := ChunkAcc{ limit: 1 }
		aborted := decompress_with_callback_and_consumed(stream, count_first_chunk_only, &stopped)!
		assert stopped.chunks == 1
		assert aborted.delivered == 32768
		// The stream of this iteration has been used up.
		unsafe { stream.free() }
	}

	// Trailing bytes after a raw DEFLATE stream are not consumed.
	raw := compress_test_stream(data, .raw_deflate)
	mut with_junk := raw.clone()
	with_junk << [u8(0xde), 0xad]
	mut junk_acc := ChunkAcc{}
	junk := decompress_with_callback_and_consumed(with_junk, count_chunk, &junk_acc)!
	assert junk.delivered == data.len
	assert junk.consumed == raw.len
	assert junk.consumed < with_junk.len
	unsafe {
		with_junk.free()
		raw.free()
	}
}

fn test_compress_raw_into_reuses_buffer_without_allocations() {
	data := repeated_input('reusable raw output buffer ', 200)
	defer {
		// The compressor only borrows this input during each call.
		unsafe { data.free() }
	}
	mut c := new_compressor(6)!
	mut out := []u8{}
	// Warm up the match finder tables and the caller's output capacity.
	c.compress_raw_into(data, mut out)!
	c.compress_raw_into(data, mut out)!
	before := u64(gc_heap_usage().total_bytes)
	for _ in 0 .. 100 {
		c.compress_raw_into(data, mut out)!
	}
	allocated := u64(gc_heap_usage().total_bytes) - before
	assert allocated == 0, 'compress_raw_into allocated ${allocated} bytes after warm-up'
	decoded := decompress_raw_with_consumed(out)!
	assert decoded.decoded == data
	assert decoded.consumed == out.len
	unsafe {
		decoded.decoded.free()
		out.free()
	}
}

fn test_compress_zlib_into_reuses_buffer_without_allocations() {
	data := repeated_input('reusable zlib output buffer ', 200)
	defer {
		// The compressor only borrows this input during each call.
		unsafe { data.free() }
	}
	mut c := new_compressor(6)!
	mut out := []u8{}
	// Warm up the match finder tables and the caller's output capacity.
	c.compress_zlib_into(data, mut out)!
	c.compress_zlib_into(data, mut out)!
	before := u64(gc_heap_usage().total_bytes)
	for _ in 0 .. 100 {
		c.compress_zlib_into(data, mut out)!
	}
	allocated := u64(gc_heap_usage().total_bytes) - before
	assert allocated == 0, 'compress_zlib_into allocated ${allocated} bytes after warm-up'
	decoded := decompress(out)!
	assert decoded == data
	unsafe {
		decoded.free()
		out.free()
	}
}

fn test_compress_gzip_into_reuses_buffer_without_allocations() {
	data := repeated_input('reusable gzip output buffer ', 200)
	defer {
		// The compressor only borrows this input during each call.
		unsafe { data.free() }
	}
	mut c := new_compressor(6)!
	mut out := []u8{}
	// Warm up the match finder tables and the caller's output capacity.
	c.compress_gzip_into(data, mut out)!
	c.compress_gzip_into(data, mut out)!
	before := u64(gc_heap_usage().total_bytes)
	for _ in 0 .. 100 {
		c.compress_gzip_into(data, mut out)!
	}
	allocated := u64(gc_heap_usage().total_bytes) - before
	assert allocated == 0, 'compress_gzip_into allocated ${allocated} bytes after warm-up'
	decoded := decompress_gzip(out)!
	assert decoded == data
	unsafe {
		decoded.free()
		out.free()
	}
}

fn test_compress_into_roundtrips_varied_sizes_with_reused_buffers() {
	inputs := [
		[]u8{},
		[u8(0x41)],
		repeated_input('abc', 100),
		incompressible(4096),
		repeated_input('the quick brown fox ', 1000),
	]!
	mut c := new_compressor(6)!
	mut out := []u8{}
	for data in inputs {
		defer {
			// Each input is owned by this iteration.
			unsafe { data.free() }
		}
		c.compress_zlib_into(data, mut out)!
		zlib_decoded := decompress(out)!
		assert zlib_decoded == data
		unsafe { zlib_decoded.free() }

		c.compress_gzip_into(data, mut out)!
		gzip_decoded := decompress_gzip(out)!
		assert gzip_decoded == data
		unsafe { gzip_decoded.free() }

		c.compress_raw_into(data, mut out)!
		raw := decompress_raw_with_consumed(out)!
		assert raw.decoded == data
		assert raw.consumed == out.len
		unsafe { raw.decoded.free() }
	}
	unsafe { out.free() }
}

fn test_compress_into_shrinking_input_has_no_stale_bytes() {
	big := repeated_input('a much larger body ', 300)
	small := literal_bytes('short body')
	mut c := new_compressor(6)!
	mut out := []u8{len: 256, init: u8(0xaa)}
	c.compress_gzip_into(big, mut out)!
	large_len := out.len
	capacity := out.cap
	c.compress_gzip_into(small, mut out)!
	assert out.len < large_len
	assert out.cap >= capacity
	expected := compress(small, format: .gzip, level: 6)!
	assert out == expected
	assert binary.little_endian_u32_at(out, out.len - 4) == u32(small.len)
	assert binary.little_endian_u32_at(out, out.len - 8) == crc32.sum(small)
	decoded := decompress_gzip(out)!
	assert decoded == small
	unsafe {
		decoded.free()
		expected.free()
	}

	c.compress_zlib_into(big, mut out)!
	zlib_large_len := out.len
	zlib_capacity := out.cap
	c.compress_zlib_into(small, mut out)!
	assert out.len < zlib_large_len
	assert out.cap >= zlib_capacity
	zlib_expected := compress(small, format: .zlib, level: 6)!
	assert out == zlib_expected
	zlib_decoded := decompress(out)!
	assert zlib_decoded == small
	unsafe {
		zlib_decoded.free()
		zlib_expected.free()
		big.free()
		out.free()
	}
}

fn test_compress_into_levels_match_one_shot() {
	data := repeated_input('level and trailer check ', 200)
	defer {
		// The compressor only borrows this input during each call.
		unsafe { data.free() }
	}
	expected_xfl := [u8(0), 4, 0, 0, 0, 0, 0, 0, 0, 2]
	for level in [0, 1, 6, 9] {
		mut c := new_compressor(level)!

		mut gz_out := []u8{}
		c.compress_gzip_into(data, mut gz_out)!
		gz_expected := compress(data, format: .gzip, level: level)!
		assert gz_out == gz_expected
		assert gz_out[8] == expected_xfl[level]
		assert binary.little_endian_u32_at(gz_out, gz_out.len - 8) == crc32.sum(data)
		assert binary.little_endian_u32_at(gz_out, gz_out.len - 4) == u32(data.len)
		gz_decoded := decompress_gzip(gz_out)!
		assert gz_decoded == data

		mut zlib_out := []u8{}
		c.compress_zlib_into(data, mut zlib_out)!
		zlib_expected := compress(data, format: .zlib, level: level)!
		assert zlib_out == zlib_expected
		zlib_decoded := decompress(zlib_out)!
		assert zlib_decoded == data

		mut raw_out := []u8{}
		c.compress_raw_into(data, mut raw_out)!
		raw_expected := compress(data, format: .raw_deflate, level: level)!
		assert raw_out == raw_expected
		raw_decoded := decompress_raw_with_consumed(raw_out)!
		assert raw_decoded.decoded == data
		assert raw_decoded.consumed == raw_out.len
		unsafe {
			raw_decoded.decoded.free()
			raw_expected.free()
			raw_out.free()
			zlib_decoded.free()
			zlib_expected.free()
			zlib_out.free()
			gz_decoded.free()
			gz_expected.free()
			gz_out.free()
		}
	}
}

fn test_compressor_releases_input_view() {
	data := repeated_input('release input', 100)
	defer {
		// The compressor only borrows this input during each call.
		unsafe { data.free() }
	}
	mut c := new_compressor(6)!
	mut out := []u8{}
	raw := c.compress_raw(data)!
	assert c.input.len == 0
	unsafe { raw.free() }
	c.compress_raw_into(data, mut out)!
	assert c.input.len == 0
	c.compress_zlib_into(data, mut out)!
	assert c.input.len == 0
	c.compress_gzip_into(data, mut out)!
	assert c.input.len == 0
	unsafe { out.free() }
}

fn test_compress_into_rejects_overlapping_buffers() {
	mut buf := repeated_input('overlap check', 20)
	snapshot := buf.clone()
	defer {
		unsafe {
			buf.free()
			snapshot.free()
		}
	}
	mut c := new_compressor(6)!
	overlap_msg := 'deflate: input and output buffers must not overlap'

	mut raw_rejected := false
	c.compress_raw_into(buf, mut buf) or {
		assert err.msg() == overlap_msg
		raw_rejected = true
	}
	assert raw_rejected, 'compress_raw_into must reject overlapping buffers'
	assert buf == snapshot

	mut zlib_rejected := false
	c.compress_zlib_into(buf, mut buf) or {
		assert err.msg() == overlap_msg
		zlib_rejected = true
	}
	assert zlib_rejected, 'compress_zlib_into must reject overlapping buffers'
	assert buf == snapshot

	mut gzip_rejected := false
	c.compress_gzip_into(buf, mut buf) or {
		assert err.msg() == overlap_msg
		gzip_rejected = true
	}
	assert gzip_rejected, 'compress_gzip_into must reject overlapping buffers'
	assert buf == snapshot
}

fn test_compress_into_rejects_partially_overlapping_buffers() {
	mut backing := repeated_input('partial overlap check', 32)
	snapshot := backing.clone()
	defer {
		unsafe {
			backing.free()
			snapshot.free()
		}
	}
	mut c := new_compressor(6)!
	mut out := unsafe { backing[backing.len / 2..] }
	mut rejected := false
	c.compress_gzip_into(backing, mut out) or {
		assert err.msg() == 'deflate: input and output buffers must not overlap'
		rejected = true
	}
	assert rejected, 'compress_gzip_into must reject a partially overlapping slice'
	assert backing == snapshot
}
