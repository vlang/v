module brotli

import arrays
import compress.huffman
import strings
import encoding.hex

const repeated_byte_fixture = []u8{len: 8, init: u8(0x5a)}

const final_block_fixture = 'final block'.bytes()

const abcd_fixture = 'ABCD'.repeat(4096).bytes()

struct WindowBitsCase {
	bits  u32
	nbits int
	want  int
}

struct MetaBlockLengthCase {
	nibbles int
	value   int
}

struct ImplicitDistanceCopyCase {
	cmd_sym    int
	insert_len int
	copy_len   int
}

struct RoundtripCase {
	data []u8
}

fn fixture_bytes(text string) []u8 {
	// The tests only read these views of string literals.
	return unsafe { text.str.vbytes(text.len) }
}

fn test_decompress_respects_max_output_size() {
	plain := fixture_bytes('hello hello hello hello')
	compressed := compress(plain, CompressParams{})!
	exact := decompress(compressed, DecompressParams{
		max_output_size: u64(plain.len)
	})!
	assert exact == plain
	limited := decompress(compressed, DecompressParams{
		max_output_size: u64(plain.len - 1)
	}) or {
		assert err.msg().contains('max_output_size')
		return
	}
	assert false, 'expected the output limit to refuse ${limited.len} bytes'
}

fn find_implicit_distance_copy_case(min_insert int) !ImplicitDistanceCopyCase {
	for sym in 0 .. 704 {
		cmd := cmd_lut(sym)
		insert_min := cmd.insert_len_offset
		insert_max := cmd.insert_len_offset + (1 << cmd.insert_len_extra_bits) - 1
		copy_min := if cmd.copy_len_offset > 0 {
			cmd.copy_len_offset
		} else if cmd.copy_len_extra_bits > 0 {
			1
		} else {
			0
		}
		if copy_min <= 0 {
			continue
		}
		if insert_max < min_insert {
			continue
		}
		insert_len := if min_insert > insert_min { min_insert } else { insert_min }
		return ImplicitDistanceCopyCase{
			cmd_sym:    sym
			insert_len: insert_len
			copy_len:   copy_min
		}
	}
	return error('brotli: no implicit-distance command symbol for copy case')
}

fn write_metadata_skip_block(mut w BitWriter, skip_len int, is_last bool) {
	w.write_bit(u8(if is_last { 1 } else { 0 }))
	if is_last {
		w.write_bit(0) // ISLASTEMPTY
	}
	w.write_bits(3, 2) // MNIBBLES = 0 => metadata block
	w.write_bit(0) // reserved
	if skip_len == 0 {
		w.write_bits(0, 2) // MSKIPBYTES = 0
		w.align_byte()
		return
	}
	assert skip_len - 1 <= 0xffffff
	mskip_bytes := if skip_len - 1 <= 0xff {
		1
	} else if skip_len - 1 <= 0xffff {
		2
	} else {
		3
	}
	w.write_bits(u32(mskip_bytes), 2)
	w.write_bits(u32(skip_len - 1), mskip_bytes * 8)
}

// fill_pattern doubles the initialized prefix until the buffer is full.
fn fill_pattern(mut data []u8, pattern string) {
	if pattern.len == 0 {
		panic('empty test pattern')
	}
	mut filled := copy(mut data, pattern)
	for filled < data.len {
		filled += copy(mut data[filled..], data[..filled])
	}
}

fn repeated_input(pattern string, count int) []u8 {
	mut data := []u8{len: pattern.len * count}
	fill_pattern(mut data, pattern)
	return data
}

fn two_runs(first string, first_count int, second string, second_count int) []u8 {
	split := first.len * first_count
	mut data := []u8{len: split + second.len * second_count}
	fill_pattern(mut data[..split], first)
	fill_pattern(mut data[split..], second)
	return data
}

fn roundtrip_test_byte_pattern(size int, multiplier int, bias int) []u8 {
	// The low byte repeats every 256 positions.
	mut data := []u8{len: size}
	mut filled := if size < 256 { size } else { 256 }
	for i in 0 .. filled {
		data[i] = u8((i * multiplier + bias) & 0xff)
	}
	// Keep the source of each copy small enough to stay in cache.
	for filled < size {
		chunk := if filled < 16384 { filled } else { 16384 }
		filled += copy(mut data[filled..], data[..chunk])
	}
	return data
}

fn roundtrip_byte_pattern(data []u8) []u8 {
	compressed := compress(data) or { panic(err) }
	return decompress(compressed) or { panic(err) }
}

fn roundtrip_byte_pattern_sizes(input []u8, sizes []int, start int, stride int) [][]u8 {
	mut results := [][]u8{}
	for i := start; i < sizes.len; i += stride {
		results << roundtrip_byte_pattern(input[..sizes[i]])
	}
	return results
}

fn check_byte_pattern_roundtrips(sizes []int, multiplier int, bias int) ! {
	// Each size uses a prefix of the same pattern.
	input := roundtrip_test_byte_pattern(arrays.max(sizes)!, multiplier, bias)
	defer {
		// All round trips have finished borrowing the generated input.
		unsafe { input.free() }
	}
	if sizes.len == 1 {
		decoded := roundtrip_byte_pattern(input)
		assert decoded == input
		// The decoder returns an independent buffer.
		unsafe { decoded.free() }
		return
	}
	// Spread adjacent sizes across workers so one slow case cannot stall the next batch.
	workers := if sizes.len < 4 { sizes.len } else { 4 }
	mut jobs := []thread [][]u8{cap: workers}
	for i in 0 .. workers {
		jobs << spawn roundtrip_byte_pattern_sizes(input, sizes, i, workers)
	}
	results := jobs.wait()
	for i, size in sizes {
		decoded := results[i % workers][i / workers]
		assert decoded == input[..size], 'size ${size}'
		// The decoder returns an independent buffer.
		unsafe { decoded.free() }
	}
}

fn test_trivial_roundtrip_very_large_uncompressed_block() {
	check_byte_pattern_roundtrips([(1 << 24) + 7], 23, 9)!
}

fn test_trivial_roundtrip_stress_sizes() {
	check_byte_pattern_roundtrips([
		0,
		1,
		2,
		3,
		7,
		15,
		31,
		63,
		64,
		65,
		127,
		255,
		256,
		257,
		1023,
		1024,
		1025,
		trivial_block_size - 1,
		trivial_block_size,
		trivial_block_size + 1,
		(1 << 20) - 1,
		1 << 20,
		(1 << 20) + 1,
	], 37, 5)!
}

fn test_compress_options() {
	data := repeated_input('option-aware Brotli payload ', 32)
	commented := compress(data, comment: fixture_bytes('test comment'), large_window: 25)!
	assert decompress(commented, comment: fixture_bytes('test comment'))! == data
	assert decompress(compress(data, large_window: 25)!)! == data
	dictionary := fixture_bytes('custom dictionary payload')
	dictionary_compressed := compress(dictionary, dictionary: dictionary)!
	assert dictionary_compressed.len < dictionary.len
	assert decompress(dictionary_compressed, dictionary: dictionary)! == dictionary
	if _ := compress(data, quality: -1) {
		assert false
	}
	if _ := compress(data, quality: 12) {
		assert false
	}
	if _ := compress(data, window_size: 15) {
		assert false
	}
	if _ := compress(data, window_size: 25) {
		assert false
	}
	if _ := compress(data, comment: []u8{len: 81}) {
		assert false
	}
	if _ := compress(data, large_window: 9) {
		assert false
	}
	if _ := compress(data, large_window: 31) {
		assert false
	}
}

fn test_prefix_decoder_uses_flat_table() {
	decoder := build_prefix_decoder([1, 1])!
	assert decoder.flat.len == 2
	mut reader := BitReader{ data: [u8(1)] }
	assert reader.read_prefix_symbol(decoder)! == 1
}

fn test_quality_and_window_select_periodic_strategy() {
	pattern := []u8{len: 120, init: u8((index * 37 + index / 7) & 63)}
	data := pattern.repeat(4)
	high_job := spawn compress(data, quality: 11, window_size: 24)
	small_job := spawn compress(data, quality: 11, window_size: 16)
	low_effort := compress(data, quality: 1, window_size: 16)!
	high_effort := high_job.wait()!
	small_window := small_job.wait()!
	assert decompress(low_effort)! == data
	assert decompress(high_effort)! == data
	assert decompress(small_window)! == data
	assert high_effort.len < low_effort.len
	assert high_effort.len <= small_window.len
}

fn test_cost_based_lz_roundtrip() {
	suffix := 'cost-based Brotli parser '
	mut data := []u8{len: 4096 + 128 * suffix.len}
	for i in 0 .. 4096 {
		data[i] = u8((i * 29 + i / 11) & 255)
	}
	fill_pattern(mut data[4096..], suffix)
	compressed := compress(data, quality: 8, window_size: 16)!
	assert decompress(compressed)! == data
	assert compressed.len < data.len
}

fn test_concatenated_streams_share_output_limit() {
	plain := fixture_bytes('first stream')
	mut streams := compress(plain)!
	params := DecompressParams{
		concatenated:    true
		max_output_size: u64(plain.len)
	}
	streams << u8(6) // An empty stream still fits the exhausted budget.
	assert decompress(streams, params)! == plain
	streams << compress(fixture_bytes('extra'))!
	if _ := decompress(streams, params) {
		assert false, 'a non-empty stream must respect the remaining output limit'
	} else {
		assert err.msg().contains('max_output_size')
	}
}

fn test_concatenated_decompression() {
	mut combined := compress(fixture_bytes('first stream'))!
	second := compress(fixture_bytes('second stream'))!
	combined << second
	assert decompress(combined, concatenated: true)! == fixture_bytes('first streamsecond stream')
	if _ := decompress(combined) {
		assert false
	}
}

fn compress_window_cases(data []u8, window_size int) ![][]u8 {
	mut cases := [][]u8{cap: 3}
	for quality in [0, 5, 11] {
		cases << compress(data, quality: quality, window_size: window_size)!
	}
	return cases
}

fn test_quality_and_window_dispatch_roundtrip() {
	data := repeated_input('quality and window dispatch ', 64)
	windows := [16, 17, 22, 24]
	mut jobs := []thread ![][]u8{cap: windows.len}
	for window_size in windows {
		jobs << spawn compress_window_cases(data, window_size)
	}
	for i, job in jobs {
		for compressed in job.wait()! {
			mut reader := BitReader{ data: compressed }
			assert decode_window_bits(mut reader)! == windows[i]
			assert decompress(compressed)! == data
		}
	}
}

fn test_static_and_custom_dictionary_matches() {
	static_word_len := 20
	static_word_offset := brotli_dictionary_offsets[static_word_len - 4]
	static_word := brotli_dictionary_data[static_word_offset..static_word_offset + static_word_len]
	static_data := transform_dictionary_word(static_word, 0)!
	static_job := spawn compress(static_data, quality: 5, window_size: 16)

	dictionary := 'custom dictionary match '.repeat(8).bytes()
	custom_data := 'custom dictionary match '.repeat(2).bytes()
	custom_compressed := compress(custom_data, dictionary: dictionary, quality: 5, window_size: 16)!
	static_compressed := static_job.wait()!
	assert static_compressed.len < static_data.len
	assert decompress(static_compressed)! == static_data
	assert custom_compressed.len < custom_data.len
	assert decompress(custom_compressed, dictionary: dictionary)! == custom_data
}

fn test_dictionary_transform_lengths_match_output() {
	for word_len in [4, 8, 20, 24] {
		offset := brotli_dictionary_offsets[word_len - 4]
		word := brotli_dictionary_data[offset..offset + word_len]
		for transform_idx in 0 .. brotli_transforms.len / 3 {
			transformed := transform_dictionary_word(word, transform_idx) or { continue }
			assert dictionary_transform_output_len(word_len, transform_idx)! == transformed.len
		}
	}
}

fn test_trivial_roundtrip_exact_block_boundaries() {
	check_byte_pattern_roundtrips([trivial_block_size, 1 << 20, 1 << 24], 13, 7)!
}

fn test_decompress_rejects_compressed_meta_block() {
	mut w := new_small_stream_writer()
	w.write_bit(1) // ISLAST
	w.write_bit(0) // not last-empty
	w.write_bits(0, 2) // MNIBBLES = 4
	write_meta_block_length(mut w, 1, 4)
	if _ := decompress(w.finish()) {
		assert false
	}
}

fn test_decompress_rejects_large_window_stream() {
	// Read least significant bit first: 1, n = 0, n2 = 1 selects a large window.
	if _ := decompress([u8(0b001_000_1)]) {
		assert false
	}
}

fn test_decompress_rejects_non_trivial_streams() {
	if _ := decompress([u8(0)]) {
		assert false
	}
}

fn test_last_empty_meta_block_rejects_non_zero_padding() {
	mut w := new_small_stream_writer()
	w.write_bit(1) // ISLAST
	w.write_bit(1) // ISLASTEMPTY
	w.align_byte()
	w.write_bits(1, 8)
	if _ := decompress(w.finish()) {
		assert false
	}
}

fn test_last_empty_meta_block_rejects_extra_zero_byte() {
	mut w := new_small_stream_writer()
	w.write_bit(1) // ISLAST
	w.write_bit(1) // ISLASTEMPTY
	w.align_byte()
	w.write_bits(0, 8)
	if _ := decompress(w.finish()) {
		assert false
	}
}

fn test_minimal_compressed_meta_block_roundtrip() {
	data := []u8{len: 8, init: 0}
	mut w := new_small_stream_writer()
	mut recent_distances := [16, 15, 11, 4]
	pattern := data[..1]
	lit_symbols := collect_small_alphabet_symbols(pattern, 256)
	cmd_sym := if data.len == pattern.len {
		find_literal_only_cmd_symbol_for_insert_len(pattern.len)!
	} else {
		find_copy_cmd_symbol(pattern.len, data.len - pattern.len)!
	}
	write_periodic_pattern_compressed_meta_block_with_symbols_and_cmd(mut w, pattern, data.len, true,
		lit_symbols, cmd_sym, mut recent_distances)!
	out := decompress(w.finish()) or {
		panic(err.msg())
	}
	assert out == data
}

fn test_implicit_distance_copy_compressed_meta_block_roundtrip() {
	implicit := find_implicit_distance_copy_case(0) or { panic(err.msg()) }
	explicit_sym := find_copy_cmd_symbol(1, 2) or { panic(err.msg()) }
	explicit_cmd := cmd_lut(explicit_sym)
	implicit_cmd := cmd_lut(implicit.cmd_sym)
	mlen := 1 + 2 + implicit.insert_len + implicit.copy_len
	data := []u8{len: mlen, init: u8(0x2a)}
	mut w := new_small_stream_writer()
	w.write_bit(1) // ISLAST
	w.write_bit(0) // not last-empty
	mnibbles := meta_block_nibbles(data.len)
	w.write_bits(u32(match mnibbles {
		4 { 0 }
		5 { 1 }
		6 { 2 }
		else { 3 }
	}), 2)
	write_meta_block_length(mut w, data.len, mnibbles)
	write_varlen_uint8(mut w, 0) // 1 literal block type
	write_varlen_uint8(mut w, 0) // 1 insert-copy block type
	write_varlen_uint8(mut w, 0) // 1 distance block type
	w.write_bits(0, 2) // NPOSTFIX = 0
	w.write_bits(0, 4) // NDIRECT = 0
	w.write_bits(0, 2) // literal context mode
	write_varlen_uint8(mut w, 0) // 1 literal tree
	write_varlen_uint8(mut w, 0) // 1 distance tree
	write_simple_prefix_tree(mut w, 256, 0x2a)
	mut cmd_symbols := [explicit_sym, implicit.cmd_sym]
	sort_small(mut cmd_symbols)
	write_simple_prefix_tree_symbols(mut w, 704, cmd_symbols)!
	write_simple_prefix_tree(mut w, 64, 16)
	cmd_lengths := simple_prefix_lengths(704, cmd_symbols)!
	cmd_enc := huffman.build(
		lengths:   cmd_lengths
		max_bits:  max_length(cmd_lengths)
		bit_order: .lsb_first
	)!
	w.write_bits(cmd_enc.codes[explicit_sym], cmd_lengths[explicit_sym])
	w.write_bits(u32(1 - explicit_cmd.insert_len_offset), explicit_cmd.insert_len_extra_bits)
	w.write_bits(u32(2 - explicit_cmd.copy_len_offset), explicit_cmd.copy_len_extra_bits)
	w.write_bit(0) // distance symbol 16 extra bit
	w.write_bits(cmd_enc.codes[implicit.cmd_sym], cmd_lengths[implicit.cmd_sym])
	w.write_bits(u32(implicit.insert_len - implicit_cmd.insert_len_offset),
		implicit_cmd.insert_len_extra_bits)
	w.write_bits(u32(implicit.copy_len - implicit_cmd.copy_len_offset),
		implicit_cmd.copy_len_extra_bits)
	out := decompress(w.finish()) or { panic(err.msg()) }
	assert out == data
}

fn test_implicit_distance_copy_across_compressed_metablocks() {
	implicit := find_implicit_distance_copy_case(0) or { panic(err.msg()) }
	second_len := implicit.insert_len + implicit.copy_len
	mut w := new_small_stream_writer()
	mut recent_distances := [16, 15, 11, 4]
	pattern := repeated_byte_fixture[..1]
	lit_symbols := collect_small_alphabet_symbols(pattern, 256)
	cmd_sym := find_copy_cmd_symbol(pattern.len, 3 - pattern.len) or { panic(err.msg()) }
	write_periodic_pattern_compressed_meta_block_with_symbols_and_cmd(mut w, pattern, 3, false,
		lit_symbols, cmd_sym, mut recent_distances) or { panic(err.msg()) }
	w.write_bit(1) // ISLAST
	w.write_bit(0) // not last-empty
	mnibbles := meta_block_nibbles(second_len)
	w.write_bits(u32(match mnibbles {
		4 { 0 }
		5 { 1 }
		6 { 2 }
		else { 3 }
	}), 2)
	write_meta_block_length(mut w, second_len, mnibbles)
	write_varlen_uint8(mut w, 0) // 1 literal block type
	write_varlen_uint8(mut w, 0) // 1 insert-copy block type
	write_varlen_uint8(mut w, 0) // 1 distance block type
	w.write_bits(0, 2) // NPOSTFIX = 0
	w.write_bits(0, 4) // NDIRECT = 0
	w.write_bits(0, 2) // literal context mode
	write_varlen_uint8(mut w, 0) // 1 literal tree
	write_varlen_uint8(mut w, 0) // 1 distance tree
	write_simple_prefix_tree(mut w, 256, 0x5a)
	write_simple_prefix_tree(mut w, 704, implicit.cmd_sym)
	write_simple_prefix_tree(mut w, 64, 0) // unused for distance_code == 0
	cmd := cmd_lut(implicit.cmd_sym)
	w.write_bits(u32(implicit.insert_len - cmd.insert_len_offset), cmd.insert_len_extra_bits)
	w.write_bits(u32(implicit.copy_len - cmd.copy_len_offset), cmd.copy_len_extra_bits)
	want := []u8{len: 3 + second_len, init: u8(0x5a)}
	out := decompress(w.finish()) or { panic(err.msg()) }
	assert out == want
}

fn test_ndirect_distance_code_roundtrip() {
	data := repeated_byte_fixture
	mut w := new_small_stream_writer()
	w.write_bit(1) // ISLAST
	w.write_bit(0) // not last-empty
	w.write_bits(0, 2) // MNIBBLES = 4
	write_meta_block_length(mut w, data.len, 4)
	write_varlen_uint8(mut w, 0) // 1 literal block type
	write_varlen_uint8(mut w, 0) // 1 insert-copy block type
	write_varlen_uint8(mut w, 0) // 1 distance block type
	w.write_bits(0, 2) // NPOSTFIX = 0
	w.write_bits(1, 4) // NDIRECT = 1
	w.write_bits(0, 2) // literal context mode
	write_varlen_uint8(mut w, 0) // 1 literal tree
	write_varlen_uint8(mut w, 0) // 1 distance tree
	write_simple_prefix_tree(mut w, 256, 0x5a)
	cmd_sym := find_copy_cmd_symbol(1, 7)!
	write_simple_prefix_tree(mut w, 704, cmd_sym)
	write_simple_prefix_tree(mut w, 65, 16) // direct distance code => distance 1
	cmd := cmd_lut(cmd_sym)
	w.write_bits(u32(1 - cmd.insert_len_offset), cmd.insert_len_extra_bits)
	w.write_bits(u32(7 - cmd.copy_len_offset), cmd.copy_len_extra_bits)
	assert decompress(w.finish())! == data
}

fn test_nonzero_literal_context_mode_roundtrip() {
	data := repeated_byte_fixture
	mut w := new_small_stream_writer()
	w.write_bit(1) // ISLAST
	w.write_bit(0) // not last-empty
	w.write_bits(0, 2) // MNIBBLES = 4
	write_meta_block_length(mut w, data.len, 4)
	write_varlen_uint8(mut w, 0) // 1 literal block type
	write_varlen_uint8(mut w, 0) // 1 insert-copy block type
	write_varlen_uint8(mut w, 0) // 1 distance block type
	w.write_bits(0, 2) // NPOSTFIX = 0
	w.write_bits(0, 4) // NDIRECT = 0
	w.write_bits(3, 2) // literal context mode (nonzero)
	write_varlen_uint8(mut w, 0) // 1 literal tree
	write_varlen_uint8(mut w, 0) // 1 distance tree
	write_simple_prefix_tree(mut w, 256, 0x5a)
	cmd_sym := find_copy_cmd_symbol(1, 7)!
	write_simple_prefix_tree(mut w, 704, cmd_sym)
	write_simple_prefix_tree(mut w, 64, 16) // explicit distance code => distance 1
	cmd := cmd_lut(cmd_sym)
	w.write_bits(u32(1 - cmd.insert_len_offset), cmd.insert_len_extra_bits)
	w.write_bits(u32(7 - cmd.copy_len_offset), cmd.copy_len_extra_bits)
	w.write_bit(0) // distance symbol 16 extra bit
	assert decompress(w.finish())! == data
}

fn test_utf8_literal_context_lead_byte_boundaries() {
	assert compute_literal_context_id(1, 32, 2) == 0
	assert compute_literal_context_id(1, 33, 2) == 1
	assert compute_literal_context_id(1, 48, 2) == 2
	assert compute_literal_context_id(1, 97, 2) == 3
	assert compute_literal_context_id(1, 192, 2) == 0
	assert compute_literal_context_id(1, 223, 2) == 0
	assert compute_literal_context_id(1, 224, 2) == 2
}

fn test_short_distance_symbol_roundtrip() {
	data := repeated_byte_fixture
	mut w := new_small_stream_writer()
	w.write_bit(1) // ISLAST
	w.write_bit(0) // not last-empty
	w.write_bits(0, 2) // MNIBBLES = 4
	write_meta_block_length(mut w, data.len, 4)
	write_varlen_uint8(mut w, 0) // 1 literal block type
	write_varlen_uint8(mut w, 0) // 1 insert-copy block type
	write_varlen_uint8(mut w, 0) // 1 distance block type
	w.write_bits(0, 2) // NPOSTFIX = 0
	w.write_bits(0, 4) // NDIRECT = 0
	w.write_bits(0, 2) // literal context mode
	write_varlen_uint8(mut w, 0) // 1 literal tree
	write_varlen_uint8(mut w, 0) // 1 distance tree
	write_simple_prefix_tree(mut w, 256, 0x5a)
	cmd_sym := find_copy_cmd_symbol(5, 3)!
	write_simple_prefix_tree(mut w, 704, cmd_sym)
	write_simple_prefix_tree(mut w, 64, 5) // short code: last distance + 1 => 5
	cmd := cmd_lut(cmd_sym)
	w.write_bits(u32(5 - cmd.insert_len_offset), cmd.insert_len_extra_bits)
	w.write_bits(u32(3 - cmd.copy_len_offset), cmd.copy_len_extra_bits)
	assert decompress(w.finish())! == data
}

fn new_small_stream_writer() BitWriter {
	// Reserve space for the header and short payload in these fixtures.
	mut w := BitWriter{ out: []u8{cap: 32} }
	w.write_bit(0) // WBITS = 16
	return w
}

fn test_repeated_byte_compressed_meta_block_roundtrip() {
	data := []u8{len: 97, init: u8(0x5a)}
	mut w := new_small_stream_writer()
	mut recent_distances := [16, 15, 11, 4]
	pattern := data[..1]
	lit_symbols := collect_small_alphabet_symbols(pattern, 256)
	cmd_sym := find_copy_cmd_symbol(pattern.len, data.len - pattern.len)!
	write_periodic_pattern_compressed_meta_block_with_symbols_and_cmd(mut w, pattern, data.len, true,
		lit_symbols, cmd_sym, mut recent_distances)!
	assert decompress(w.finish())! == data
}

fn test_repeated_byte_compressed_meta_block_single_byte_roundtrip() {
	data := repeated_byte_fixture[..1]
	mut w := new_small_stream_writer()
	mut recent_distances := [16, 15, 11, 4]
	pattern := data
	lit_symbols := collect_small_alphabet_symbols(pattern, 256)
	cmd_sym := find_literal_only_cmd_symbol_for_insert_len(pattern.len)!
	write_periodic_pattern_compressed_meta_block_with_symbols_and_cmd(mut w, pattern, data.len, true,
		lit_symbols, cmd_sym, mut recent_distances)!
	assert decompress(w.finish())! == data
}

fn test_decompress_rejects_invalid_copy_distance() {
	mut w := new_small_stream_writer()
	mut recent_distances := [16, 15, 11, 4]
	pattern := repeated_byte_fixture[..1]
	lit_symbols := collect_small_alphabet_symbols(pattern, 256)
	cmd_sym := find_copy_cmd_symbol(pattern.len, 12 - pattern.len)!
	write_periodic_pattern_compressed_meta_block_with_symbols_and_cmd(mut w, pattern, 12, true,
		lit_symbols, cmd_sym, mut recent_distances)!
	mut bad := w.finish()
	if bad.len > 0 {
		bad[bad.len - 1] = 0xff
	}
	if _ := decompress(bad) {
		assert false
	}
}

fn test_small_alphabet_compressed_meta_block_roundtrip() {
	data := fixture_bytes('ABCDABACABADABCDABACABAD')
	mut w := new_small_stream_writer()
	write_small_alphabet_compressed_meta_block(mut w, data,
		[int(`A`), int(`B`), int(`C`), int(`D`)], true)!
	assert decompress(w.finish())! == data
}

fn test_two_byte_pattern_compressed_meta_block_roundtrip() {
	data := repeated_input('AB', 256)
	mut w := new_small_stream_writer()
	mut recent_distances := [16, 15, 11, 4]
	pattern := [u8(`A`), u8(`B`)]
	lit_symbols := collect_small_alphabet_symbols(pattern, 256)
	cmd_sym := find_copy_cmd_symbol(pattern.len, data.len - pattern.len)!
	write_periodic_pattern_compressed_meta_block_with_symbols_and_cmd(mut w, pattern, data.len, true,
		lit_symbols, cmd_sym, mut recent_distances)!
	assert decompress(w.finish())! == data
}

fn test_three_byte_pattern_compressed_meta_block_roundtrip() {
	data := repeated_input('ABC', 256)
	mut w := new_small_stream_writer()
	mut recent_distances := [16, 15, 11, 4]
	pattern := [u8(`A`), u8(`B`), u8(`C`)]
	lit_symbols := collect_small_alphabet_symbols(pattern, 256)
	cmd_sym := find_copy_cmd_symbol(pattern.len, data.len - pattern.len)!
	write_periodic_pattern_compressed_meta_block_with_symbols_and_cmd(mut w, pattern, data.len, true,
		lit_symbols, cmd_sym, mut recent_distances)!
	assert decompress(w.finish())! == data
}

fn test_four_byte_pattern_compressed_meta_block_roundtrip() {
	data := abcd_fixture[..4 * 256]
	mut w := new_small_stream_writer()
	mut recent_distances := [16, 15, 11, 4]
	pattern := [u8(`A`), u8(`B`), u8(`C`), u8(`D`)]
	lit_symbols := collect_small_alphabet_symbols(pattern, 256)
	cmd_sym := find_copy_cmd_symbol(pattern.len, data.len - pattern.len)!
	write_periodic_pattern_compressed_meta_block_with_symbols_and_cmd(mut w, pattern, data.len, true,
		lit_symbols, cmd_sym, mut recent_distances)!
	assert decompress(w.finish())! == data
}

fn test_trivial_roundtrip_chunked() {
	check_byte_pattern_roundtrips([trivial_block_size + 17], 31, 0)!
}

fn test_quality_five_random_block_boundary_roundtrip() {
	mut state := u32(0x13579bdf)
	mut data := []u8{len: 65537}
	for index in 0 .. data.len {
		state = state * 1664525 + 1013904223
		data[index] = u8(state >> 24)
	}
	compressed := compress(data, quality: 5)!
	assert decompress(compressed)! == data
}

fn test_trivial_roundtrip_cases() {
	cases := [
		RoundtripCase{ data: []u8{} },
		RoundtripCase{ data: repeated_input('Hello Brotli! ', 2000) },
		RoundtripCase{ data: []u8{len: 4096, init: u8(index * 31 + (index >> 2))} },
	]
	for c in cases {
		compressed := compress(c.data)!
		assert decompress(compressed)! == c.data
	}
}

fn test_trivial_roundtrip_empty_stream() {
	compressed := compress([]u8{})!
	assert compressed == [u8(6)]
	assert decompress(compressed)! == []u8{}
}

fn test_trivial_roundtrip_large_uncompressed_block() {
	check_byte_pattern_roundtrips([(1 << 20) + 1], 17, 3)!
}

fn test_trivial_roundtrip_repeated_byte_prefers_compressed() {
	data := []u8{len: 16384, init: u8(0x7f)}
	compressed := compress(data)!
	assert compressed.len < 128
	assert decompress(compressed)! == data
}

fn uncompressed_stream_len(data []u8) int {
	mut w := new_compressor_writer(data.len, 16, false, []u8{})
	write_uncompressed_meta_block(mut w, data, true)
	return w.finish().len
}

fn test_trivial_roundtrip_two_byte_pattern_prefers_compressed() {
	data := repeated_input('AB', 4096)
	compressed := compress(data)!
	assert compressed.len < uncompressed_stream_len(data)
	assert decompress(compressed)! == data
}

fn test_trivial_roundtrip_three_byte_pattern_prefers_compressed() {
	data := repeated_input('ABC', 3072)
	compressed := compress(data)!
	assert compressed.len < uncompressed_stream_len(data)
	assert decompress(compressed)! == data
}

fn test_trivial_roundtrip_four_byte_pattern_prefers_compressed() {
	data := abcd_fixture[..4 * 3072]
	compressed := compress(data)!
	assert compressed.len < uncompressed_stream_len(data)
	assert decompress(compressed)! == data
}

fn test_trivial_roundtrip_two_periodic_runs() {
	first := 'V Brotli interop payload: the quick brown fox jumps over the lazy dog.\n'
	second := '0123456789 abcdefghijklmnopqrstuvwxyz\n'
	data := two_runs(first, 256, second, 128)
	compressed := compress(data)!
	assert compressed.len < data.len
	assert decompress(compressed)! == data
}

fn test_trivial_roundtrip_two_small_alphabet_runs() {
	data := two_runs('AB', 1024, 'CD', 1024)
	compressed := compress(data)!
	assert compressed.len < data.len
	assert decompress(compressed)! == data
}

fn test_trivial_roundtrip_five_byte_periodic_prefers_compressed() {
	data := repeated_input('ABCDA', 2048)
	compressed := compress(data)!
	assert compressed.len < uncompressed_stream_len(data)
	assert decompress(compressed)! == data
}

fn test_trivial_roundtrip_small_alphabet_prefers_compressed() {
	data := abcd_fixture
	compressed := compress(data)!
	assert compressed.len < uncompressed_stream_len(data)
	assert decompress(compressed)! == data
}

fn test_small_alphabet_strategy_selected_when_smaller() {
	mut data := []u8{len: 128}
	for index in 0 .. data.len {
		data[index] = u8((index * 13 + index / 5) & 3)
	}
	params := CompressParams{ quality: 0, window_size: 16 }
	general := compress_general(data, params, 16)!
	candidate := specialized_compress_candidate(data, params, 16)!
	assert candidate.len > 0
	compressed := compress(data, params)!
	assert compressed.len == if candidate.len < general.len { candidate.len } else { general.len }
	assert decompress(compressed)! == data
}

fn new_last_block_writer() BitWriter {
	mut w := new_small_stream_writer()
	w.write_bit(1) // ISLAST
	w.write_bit(0) // ISLASTEMPTY
	return w
}

fn test_decompress_rejects_invalid_meta_block_length_nibble() {
	mut w := new_last_block_writer()
	w.write_bits(1, 2) // MNIBBLES = 5
	w.write_bits(0x2345, 16)
	w.write_bits(0, 4) // invalid final nibble for 5 nibbles
	if _ := decompress(w.finish()) {
		assert false
	}
}

fn test_decompress_rejects_truncated_meta_block_length() {
	mut w := new_last_block_writer()
	w.write_bits(2, 2) // MNIBBLES = 6
	w.write_bits(0x1234, 16) // truncated length bits
	if _ := decompress(w.finish()) {
		assert false
	}
}

fn test_decompress_rejects_invalid_stream() {
	if _ := decompress(fixture_bytes('not brotli')) {
		assert false
	}
}

fn test_prefix_decoder_roundtrip() {
	lengths := [1, 2, 2]
	dec := build_prefix_decoder(lengths)!
	enc := huffman.build(lengths: lengths, max_bits: 2, bit_order: .lsb_first)!
	mut w := BitWriter{}
	w.write_bits(enc.codes[0], lengths[0])
	w.write_bits(enc.codes[1], lengths[1])
	w.write_bits(enc.codes[2], lengths[2])
	data := w.finish()
	mut br := BitReader{
		data: data
	}
	assert br.read_prefix_symbol(dec)! == 0
	assert br.read_prefix_symbol(dec)! == 1
	assert br.read_prefix_symbol(dec)! == 2
}

fn test_bit_io_crosses_byte_boundaries() {
	values := [u32(1), 0x5a, 0x101, 0x5, 0xabcd, 0x12]!
	widths := [1, 7, 9, 3, 16, 5]!
	mut w := BitWriter{ out: []u8{cap: 6} }
	for index, value in values {
		w.write_bits(value, widths[index])
	}
	mut r := BitReader{ data: w.finish() }
	for index, value in values {
		assert r.read_bits(widths[index])! == value
	}
	assert r.pos == 5
	assert r.bit_pos == 1
}

fn test_huffman_empty_and_single_symbol_trees() {
	assert compute_huffman_lengths([0, 0, 0], 15)! == [0, 0, 0]
	assert compute_huffman_lengths([0, 4, 0], 15)! == [0, -1, 0]
	if _ := build_prefix_decoder([0, 0, 0]) {
		assert false
	}
	decoder := build_prefix_decoder([0, 1, 0])!
	mut w := BitWriter{}
	w.write_bit(0)
	mut r := BitReader{ data: w.finish() }
	assert r.read_prefix_symbol(decoder)! == 1
}

fn test_lz_matches_respect_window_limit() {
	marker := 'window-limit-marker'.bytes()
	mut data := roundtrip_test_byte_pattern(65540, 37, 11)
	for index, value in marker {
		data[index] = value
		data[65520 + index] = value
	}
	job := spawn compress(data, quality: 5, window_size: 16)
	commands := parse_lz_commands(data, 16, 5, [16, 15, 11, 4])
	compressed := job.wait()!
	mut found_match := false
	for command in commands {
		assert command.distance <= lz_max_distance(16)
		if command.copy_len > 0 {
			found_match = true
		}
	}
	assert found_match
	assert decompress(compressed)! == data
}

fn test_lz_matches_use_large_window_distance() {
	marker := 'large-window-distance-marker'.bytes()
	marker_offset := 90_000
	// The matcher can consume the zero run in one copy before reaching the repeated marker.
	mut data := []u8{len: marker_offset + marker.len}
	for index, value in marker {
		data[index] = value
		data[marker_offset + index] = value
	}
	job := spawn compress(data, quality: 5, window_size: 22)
	commands := parse_lz_commands(data, 22, 5, [16, 15, 11, 4])
	compressed := job.wait()!
	assert commands.any(it.copy_len == marker.len && it.distance == marker_offset)
	assert decompress(compressed)! == data
}

fn test_lz_dp_prices_copy_length_code_boundaries() {
	next_lengths := lz_dp_next_copy_lengths()
	mut priced := []int{}
	for length := 4; length <= 256; length = next_lengths[length] {
		priced << length
	}
	mut boundaries := []int{}
	for length in 4 .. 257 {
		if length == 4 || cmd_copy_offsets.any(length == int(it) || length == int(it) - 1) {
			boundaries << length
		}
	}
	assert priced == boundaries
}

fn test_specialized_periodic_run_needs_a_long_period() {
	assert !has_specialized_periodic_run(abcd_fixture, 96)
	header := 'header'
	mut data := []u8{len: header.len + 3 * 40}
	copy(mut data, header.bytes())
	for i in 0 .. 3 * 40 {
		data[header.len + i] = u8((i % 40) * 7 + 1)
	}
	assert has_specialized_periodic_run(data, 96)
	assert !has_specialized_periodic_run(data, 39)
}

fn test_stable_fixture_size_and_roundtrip() {
	data := abcd_fixture
	compressed := compress(data, quality: 5, window_size: 16)!
	assert compressed.len < 128
	assert decompress(compressed)! == data
}

fn test_json_like_quality_five_size_and_roundtrip() {
	// The item number and active flag repeat together every 62 rows.
	mut tails := []string{cap: 62}
	for i in 0 .. 62 {
		tails << ',"name":"item-${i % 31}","active":${i % 2 == 0}}\n'
	}
	mut builder := strings.new_builder(96 * 1024)
	for index in 0 .. 2048 {
		builder.write_string('{"id":')
		builder.write_u_decimal(u64(index))
		builder.write_string(tails[index % tails.len])
	}
	// Transfer the completed buffer without copying it or using the builder again.
	data := unsafe { builder.reuse_as_plain_u8_array() }
	compressed := compress(data, quality: 5, window_size: 22)!
	assert compressed.len < 4500
	assert decompress(compressed)! == data
}

fn test_short_input_compares_uncompressed_candidate() {
	data := fixture_bytes('tiny Brotli input')
	compressed := compress(data, quality: 5, window_size: 22)!
	mut writer := new_compressor_writer(data.len, 22, false, []u8{})
	write_uncompressed_meta_block(mut writer, data, true)
	uncompressed := writer.finish()
	assert compressed.len == uncompressed.len
	assert decompress(compressed)! == data
}

fn test_simple_prefix_code_three_symbols() {
	mut w := BitWriter{ out: []u8{cap: 2} }
	w.write_bits(1, 2)
	w.write_bits(2, 2)
	w.write_bits(5, 3)
	w.write_bits(2, 3)
	w.write_bits(7, 3)
	mut br := BitReader{
		data: w.finish()
	}
	lengths := decode_simple_prefix_code(mut br, 8)!
	assert lengths[5] == 1
	assert lengths[2] == 2
	assert lengths[7] == 2
}

fn test_simple_prefix_code_four_symbols_tree_select() {
	mut w := BitWriter{ out: []u8{cap: 3} }
	w.write_bits(1, 2)
	w.write_bits(3, 2)
	w.write_bits(6, 3)
	w.write_bits(2, 3)
	w.write_bits(1, 3)
	w.write_bits(4, 3)
	w.write_bit(1)
	mut br := BitReader{
		data: w.finish()
	}
	lengths := decode_simple_prefix_code(mut br, 8)!
	assert lengths[6] == 1
	assert lengths[2] == 2
	assert lengths[1] == 3
	assert lengths[4] == 3
}

fn test_window_bits_patterns() {
	cases := [
		WindowBitsCase{
			bits:  0b0
			nbits: 1
			want:  16
		},
		WindowBitsCase{
			bits:  0b0100001
			nbits: 7
			want:  10
		},
		WindowBitsCase{
			bits:  0b0110001
			nbits: 7
			want:  11
		},
		WindowBitsCase{
			bits:  0b1000001
			nbits: 7
			want:  12
		},
		WindowBitsCase{
			bits:  0b1010001
			nbits: 7
			want:  13
		},
		WindowBitsCase{
			bits:  0b1100001
			nbits: 7
			want:  14
		},
		WindowBitsCase{
			bits:  0b1110001
			nbits: 7
			want:  15
		},
		WindowBitsCase{
			bits:  0b0000001
			nbits: 7
			want:  17
		},
		WindowBitsCase{
			bits:  0b0011
			nbits: 4
			want:  18
		},
		WindowBitsCase{
			bits:  0b0101
			nbits: 4
			want:  19
		},
		WindowBitsCase{
			bits:  0b0111
			nbits: 4
			want:  20
		},
		WindowBitsCase{
			bits:  0b1001
			nbits: 4
			want:  21
		},
		WindowBitsCase{
			bits:  0b1011
			nbits: 4
			want:  22
		},
		WindowBitsCase{
			bits:  0b1101
			nbits: 4
			want:  23
		},
		WindowBitsCase{
			bits:  0b1111
			nbits: 4
			want:  24
		},
	]!
	mut w := BitWriter{}
	for c in cases {
		w.out.clear()
		w.write_bits(c.bits, c.nbits)
		mut br := BitReader{
			data: w.finish()
		}
		assert decode_window_bits(mut br)! == c.want
	}
}

fn test_varlen_u8_roundtrip() {
	mut w := BitWriter{}
	for value in 0 .. 256 {
		w.out.clear()
		write_varlen_uint8(mut w, value)
		mut br := BitReader{
			data: w.finish()
		}
		assert br.read_varlen_uint8()! == value
	}
}

const metadata_byte = [u8(0xaa)]

fn test_metadata_block_is_skipped() {
	mut w := new_small_stream_writer()
	write_metadata_skip_block(mut w, 1, false)
	w.write_bytes(metadata_byte)
	w.write_bit(1) // ISLAST
	w.write_bit(1) // ISLASTEMPTY
	assert decompress(w.finish())! == []u8{}
}

fn test_metadata_block_zero_skip_is_skipped() {
	mut w := new_small_stream_writer()
	write_metadata_skip_block(mut w, 0, false)
	w.write_bit(1) // ISLAST
	w.write_bit(1) // ISLASTEMPTY
	assert decompress(w.finish())! == []u8{}
}

fn test_zero_skip_then_data_roundtrip() {
	data := fixture_bytes('zero skip')
	mut w := new_small_stream_writer()
	write_metadata_skip_block(mut w, 0, false)
	write_uncompressed_meta_block(mut w, data, true)
	assert decompress(w.finish())! == data
}

fn test_metadata_block_large_skip_is_skipped() {
	skip_len := 300
	skip := []u8{len: skip_len, init: u8((index * 19 + 11) & 0xff)}
	mut w := BitWriter{ out: []u8{cap: skip_len + 8} }
	w.write_bit(0) // WBITS = 16
	write_metadata_skip_block(mut w, skip_len, false)
	w.write_bytes(skip)
	w.write_bit(1) // ISLAST
	w.write_bit(1) // ISLASTEMPTY
	assert decompress(w.finish())! == []u8{}
}

fn test_metadata_block_then_data_roundtrip() {
	data := fixture_bytes('after meta')
	mut w := new_small_stream_writer()
	write_metadata_skip_block(mut w, 1, false)
	w.write_bytes(metadata_byte)
	write_uncompressed_meta_block(mut w, data, true)
	assert decompress(w.finish())! == data
}

fn test_metadata_block_rejects_reserved_bit() {
	mut w := new_last_block_writer()
	w.write_bits(3, 2) // MNIBBLES = 0 => metadata block
	w.write_bit(1) // reserved (invalid)
	w.write_bits(0, 2) // MSKIPBYTES = 0
	if _ := decompress(w.finish()) {
		assert false
	}
}

fn test_metadata_block_rejects_truncated_skip_payload() {
	mut w := new_small_stream_writer()
	write_metadata_skip_block(mut w, 2, true)
	w.write_bytes(metadata_byte) // truncated: need 2 bytes
	if _ := decompress(w.finish()) {
		assert false
	}
}

fn test_metadata_block_rejects_huge_skip_payload() {
	mut w := new_last_block_writer()
	w.write_bits(3, 2) // MNIBBLES = 0 => metadata block
	w.write_bit(0) // reserved
	w.write_bits(3, 2) // MSKIPBYTES = 3
	w.write_bits(0xff_ff_ff, 24) // MSKIPLEN - 1
	if _ := decompress(w.finish()) {
		assert false
	}
}

fn test_last_metadata_block_is_skipped() {
	mut w := new_small_stream_writer()
	write_metadata_skip_block(mut w, 1, true)
	w.write_bytes(metadata_byte)
	assert decompress(w.finish())! == []u8{}
}

fn test_last_metadata_block_rejects_non_zero_padding() {
	mut w := new_small_stream_writer()
	write_metadata_skip_block(mut w, 1, true)
	w.write_bytes(metadata_byte)
	w.write_bits(1, 8)
	if _ := decompress(w.finish()) {
		assert false
	}
}

fn test_last_uncompressed_meta_block_roundtrip() {
	data := final_block_fixture
	mut w := new_small_stream_writer()
	write_uncompressed_meta_block(mut w, data, true)
	assert decompress(w.finish())! == data
}

fn test_last_uncompressed_meta_block_rejects_non_zero_padding() {
	data := final_block_fixture
	mut w := new_small_stream_writer()
	write_uncompressed_meta_block(mut w, data, true)
	w.write_bits(1, 8)
	if _ := decompress(w.finish()) {
		assert false
	}
}

fn test_last_uncompressed_meta_block_rejects_truncated_payload() {
	mut w := new_last_block_writer()
	w.write_bits(0, 2) // MNIBBLES = 4
	write_meta_block_length(mut w, 5, 4) // mlen = 5
	w.write_bit(1) // ISUNCOMPRESSED
	w.write_bytes([u8(1), 2, 3]) // truncated
	if _ := decompress(w.finish()) {
		assert false
	}
}

fn test_multi_block_uncompressed_roundtrip() {
	blocks := [
		fixture_bytes('hello '),
		fixture_bytes('world'),
	]!
	mut w := new_small_stream_writer()
	write_uncompressed_meta_block(mut w, blocks[0], false)
	write_uncompressed_meta_block(mut w, blocks[1], true)
	assert decompress(w.finish())! == fixture_bytes('hello world')
}

const meta_block_length_cases = [
	MetaBlockLengthCase{
		nibbles: 4
		value:   0x1234
	},
	MetaBlockLengthCase{
		nibbles: 5
		value:   0x54321
	},
	MetaBlockLengthCase{
		nibbles: 6
		value:   0x654321
	},
]!

fn test_meta_block_length_roundtrip() {
	mut w := BitWriter{}
	for c in meta_block_length_cases {
		w.out.clear()
		for i in 0 .. c.nibbles {
			w.write_bits(u32((c.value >> (i * 4)) & 0xf), 4)
		}
		mut br := BitReader{
			data: w.finish()
		}
		assert read_meta_block_length(mut br, c.nibbles)! == c.value + 1
	}
}

fn test_meta_block_length_rejects_trailing_zero_nibble() {
	// The low four nibbles encode 0x2345, followed by an invalid zero nibble.
	mut br := BitReader{ data: [u8(0x45), 0x23, 0] }
	if _ := read_meta_block_length(mut br, 5) {
		assert false
	}
}

fn test_meta_block_length_writer_roundtrip() {
	mut w := BitWriter{}
	for c in meta_block_length_cases {
		w.out.clear()
		write_meta_block_length(mut w, c.value + 1, c.nibbles)
		mut br := BitReader{
			data: w.finish()
		}
		assert read_meta_block_length(mut br, c.nibbles)! == c.value + 1
	}
}

fn test_decode_dictionary_utf8_uppercase_first() {
	// Reference Brotli decodes this static dictionary transform as "За".
	data := [u8(0x62), 0, 0, 0, 0x04, 0x40, 0x08, 0x12, 0xe6, 0xeb, 0x01]!
	assert decompress(data[..])!.bytestr() == 'За'
}

fn test_decode_dictionary_utf8_uppercase_all() {
	data := [u8(0x62), 0, 0, 0, 0x04, 0x40, 0x08, 0x12, 0xea, 0xeb, 0x0c]!
	assert decompress(data[..])!.bytestr() == 'ЗА'
}

fn test_decode_dictionary_three_byte_uppercase_first() {
	data := [u8(0x62), 0, 0, 0, 0x04, 0x40, 0x08, 0x12, 0xe6, 0x84, 0x01]!
	assert decompress(data[..])!.bytestr() == '“s'
}

fn test_decode_dictionary_three_byte_uppercase_all() {
	data := [u8(0x62), 0, 0, 0, 0x04, 0x40, 0x08, 0x12, 0xea, 0x84, 0x0c]!
	assert decompress(data[..])!.bytestr() == '“S'
}

fn test_decode_dictionary_copy_shortened_below_base_word_length() {
	data := [u8(0x42), 0, 0, 0, 0x04, 0x40, 0x08, 0x12, 0x27, 0x01, 0]!
	assert decompress(data[..])!.bytestr() == 'tim'
}

fn test_decode_dictionary_copy_omitting_entire_word_before_literal() {
	data := [u8(0x02), 0, 0, 0, 0x44, 0x50, 0x09, 0x82, 0x48, 0xb0, 0x08, 0, 0x01]!
	assert decompress(data[..])!.bytestr() == 'A'
}

fn test_reject_dictionary_transform_exceeding_metablock() {
	data := [u8(0x62), 0, 0, 0, 0x04, 0x40, 0x08, 0x12, 0x20, 0x01]!
	if _ := decompress(data[..]) {
		assert false, 'the transformed dictionary word must fit the remaining metablock'
	} else {
		assert err.msg() == 'brotli: transformed dictionary word exceeds metablock'
	}
}

fn test_reject_metadata_alignment_padding() {
	data := [u8(0x8c), 0x03]!
	if _ := decompress(data[..]) {
		assert false, 'metadata alignment padding must be zero'
	} else {
		assert err.msg() == 'brotli: non-zero padding before metadata block'
	}
}

fn test_reject_uncompressed_alignment_padding() {
	data := [u8(0x00), 0, 0x30, 0x41, 0x03]!
	if _ := decompress(data[..]) {
		assert false, 'uncompressed alignment padding must be zero'
	} else {
		assert err.msg() == 'brotli: non-zero padding before uncompressed block'
	}
}

fn test_reject_noncanonical_metadata_length() {
	data := [u8(0x4c), 0, 0, 0x42, 0x03]!
	if _ := decompress(data[..]) {
		assert false, 'metadata length must not have a redundant high byte'
	} else {
		assert err.msg() == 'brotli: non-canonical metadata length'
	}
}

fn test_decode_metadata_with_zero_alignment_padding() {
	assert decompress(hex.decode('0c03')!)! == []u8{}
}

fn test_decode_uncompressed_with_zero_alignment_padding() {
	assert decompress(hex.decode('0000104103')!)!.bytestr() == 'A'
}

fn test_decode_metadata_with_canonical_length() {
	assert decompress(hex.decode('2c004203')!, comment: fixture_bytes('B'))! == []u8{}
}

fn test_decompress_rejects_missing_stream() {
	if _ := decompress([]u8{}) {
		assert false, 'empty input is not an encoded empty stream'
	} else {
		assert err.msg() == 'brotli: empty input'
	}
	if _ := decompress([]u8{}, concatenated: true) {
		assert false, 'concatenated decoding requires an encoded stream'
	} else {
		assert err.msg() == 'brotli: empty input'
	}
}

fn test_decompress_rejects_reserved_window_marker() {
	if _ := decompress([u8(0x91), 0x03]) {
		assert false, 'a reserved window marker must not decode as an empty stream'
	} else {
		assert err.msg() == 'brotli: invalid large window marker'
	}
}

fn test_decompress_accepts_encoded_empty_streams() {
	assert decompress([u8(6)])! == []u8{}
	assert decompress([u8(6), 6], concatenated: true)! == []u8{}
	encoded := compress(fixture_bytes('payload'))!
	mut streams := [u8(6)]
	streams << encoded
	streams << u8(6)
	assert decompress(streams, concatenated: true)! == fixture_bytes('payload')
}

const callback_input = 'abcdefghij'.bytes().repeat(10_000)
// Generated with compress(callback_input[..40_000]) and compress(callback_input).
const short_callback_stream = [u8(0xe2), 0x87, 0x13, 0x80, 0xa8, 0x70, 0x0c, 0x88, 0x97, 0x8f,
	0x38, 0x30, 0x14, 0xe0, 0x27, 0x01, 0x40, 0x39, 0x9d, 0xbd, 0x07]
const callback_stream = [u8(0xea), 0xd3, 0x30, 0x00, 0x88, 0x0a, 0xc7, 0x80, 0x78, 0xf9, 0x88,
	0x03, 0x43, 0x01, 0xca, 0x2f, 0x00, 0x94, 0xd3, 0xd9, 0x7b]

// compress([]u8{len: 131_072, init: `a`}) followed by an invalid trailing byte.
const trailing_stream = [u8(0xea), 0xff, 0x3f, 0x00, 0x48, 0x84, 0xc5, 0x63, 0x81, 0xe4, 0xde,
	0x07, 0x00, 0xff]

fn test_decompress_with_callback_matches_decompress() {
	for size in [0, 1, 12, 40_000, 100_000] {
		plain := callback_input[..size]
		compressed := match size {
			40_000 { short_callback_stream }
			callback_input.len { callback_stream }
			else { compress(plain)! }
		}
		expected := decompress(compressed)!
		assert expected == plain
		mut collected := []u8{cap: size}
		defer {
			// Each case owns both decoded buffers.
			unsafe {
				collected.free()
				expected.free()
			}
		}
		mut ref := &collected
		delivered := decompress_with_callback(compressed, fn (chunk []u8, ref &[]u8) int {
			unsafe {
				*ref << chunk
			}
			return chunk.len
		}, ref)!
		assert delivered == expected.len
		assert collected == expected
	}
}

fn test_decompress_with_callback_stops_early_without_error() {
	mut calls := 0
	mut ref := &calls
	delivered := decompress_with_callback(callback_stream, fn (chunk []u8, calls &int) int {
		unsafe {
			*calls += 1
		}
		return 0
	}, ref)!
	assert calls == 1
	assert delivered == 0
}

fn test_decompress_with_callback_propagates_decode_errors() {
	bad := [u8(0x00), 0x01, 0x02]
	decompress(bad) or { assert err.msg() != '' }
	decompress_with_callback(bad, fn (chunk []u8, _ voidptr) int {
		return chunk.len
	}, unsafe { nil }) or {
		assert err.msg() != ''
		return
	}
	assert false, 'invalid input must fail in both decompress and decompress_with_callback'
}

fn test_decompress_with_callback_early_stop_skips_trailing_validation() {
	mut calls := 0
	mut ref := &calls
	delivered := decompress_with_callback(trailing_stream, fn (chunk []u8, calls &int) int {
		unsafe {
			*calls += 1
		}
		return 0
	}, ref)!
	assert calls == 1
	assert delivered == 0
}

fn test_decompress_with_callback_trailing_errors_after_delivery() {
	mut calls := 0
	mut ref := &calls
	decompress_with_callback(trailing_stream, fn (chunk []u8, calls &int) int {
		unsafe {
			*calls += 1
		}
		return chunk.len
	}, ref) or {
		assert err.msg() != ''
		assert calls > 0
		return
	}
	assert false, 'trailing data must fail when the callback keeps going'
}
