module deflate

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
