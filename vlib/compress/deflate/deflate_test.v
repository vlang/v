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
