module gzip

import encoding.binary
import encoding.hex
import hash.crc32
import os

const test_ftext = u8(0b0000_0001)
const test_fhcrc = u8(0b0000_0010)
const test_fextra = u8(0b0000_0100)
const test_fname = u8(0b0000_1000)
const test_fcomment = u8(0b0001_0000)
const samples_folder = os.join_path(os.dir(@FILE), 'samples')
const block_type_plain = 'abacabad'.repeat(16)

fn test_gzip() {
	uncompressed := 'Hello world!'
	input := uncompressed.bytes()
	compressed := compress(input)!
	decompressed := decompress(compressed)!
	assert decompressed == input
	// The test owns the input and codec buffers.
	unsafe {
		decompressed.free()
		compressed.free()
		input.free()
	}
}

fn assert_decompress_error(data []u8, reason string) ! {
	decompress(data) or {
		assert err.msg() == reason
		return
	}
	return error('did not error')
}

// decompress_error returns the error message of decompress() for `data`, '' for no error.
fn decompress_error(data []u8) string {
	decoded := decompress(data) or { return err.msg() }
	// Only the decode status is needed.
	unsafe { decoded.free() }
	return ''
}

// callback_error returns the error message of decompress_with_callback() for `data`,
// '' for no error.
@[unsafe]
fn callback_error(data []u8) string {
	decompress_with_callback(data, fn (chunk []u8, _ voidptr) int {
		return chunk.len
	}, unsafe { nil }) or { return err.msg() }
	return ''
}

fn must_decode_hex(s string) []u8 {
	return hex.decode(s) or { panic(err) }
}

// block_type_payloads returns raw DEFLATE payloads of 'abacabad' x 16, one per block type and
// indexed by it: 0 stored, 1 fixed Huffman, 2 dynamic Huffman. The reference zlib made them.
fn block_type_payloads(plain []u8) [3][]u8 {
	mut stored := []u8{len: 5 + plain.len}
	// BFINAL=1, BTYPE=00, LEN=128, NLEN=~LEN.
	stored[0] = 0x01
	stored[1] = 0x80
	stored[3] = 0x7f
	stored[4] = 0xff
	copy(mut stored[5..], plain)
	fixed := [u8(0x4b), 0x4c, 0x4a, 0x4c, 0x4e, 0x4c, 0x4a, 0x4c, 0x49, 0x1c, 0x20, 0x1a, 0x00]
	dynamic := [u8(0x05), 0xc1, 0x01, 0x01, 0x00, 0x00, 0x08, 0xc3, 0xa0, 0xac, 0xcc, 0xf7, 0xcf,
		0x20, 0xc8, 0xc9, 0xe4, 0x64, 0x72, 0x32, 0x39, 0x99, 0x9c, 0x4c, 0x4e, 0x26, 0x27, 0x93,
		0x93, 0xc9, 0xc9, 0xe4, 0x64, 0x72, 0x32, 0x39, 0x99, 0x9c, 0x4c, 0x4e, 0x26, 0x27, 0x93,
		0x93, 0x3d]
	return [stored, fixed, dynamic]!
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

// valid_streams returns gzip streams with every kind of payload: one per DEFLATE block type,
// what compress() writes for a few sizes, and the multi-block files written by gzip(1).
fn valid_streams() ![][]u8 {
	// The checks only read the bytes borrowed from the constant string.
	plain := unsafe { block_type_plain.str.vbytes(block_type_plain.len) }
	payloads := block_type_payloads(plain)
	defer {
		// Wrapping copies the payloads.
		for payload in payloads {
			unsafe { payload.free() }
		}
	}
	max_prefix_size := 40_000
	prefix_sizes := [0, 1, 12, max_prefix_size]!
	sample_names := ['known.gz', 'readme_level_1.gz', 'readme_level_9.gz']!
	mut streams := [][]u8{cap: payloads.len + prefix_sizes.len + sample_names.len}
	for btype, payload in payloads {
		assert (payload[0] >> 1) & 3 == btype
		streams << gzip_stream(payload, plain)
		decoded := decompress(streams.last())!
		assert decoded == plain
		// The fixture owns the decoded buffer.
		unsafe { decoded.free() }
	}
	// the empty input, short ones, and more than one callback chunk
	pattern := 'abcdefghij'
	data := []u8{len: max_prefix_size, init: pattern[index % pattern.len]}
	defer {
		// The fixture owns the input shared across the prefix compressions.
		unsafe { data.free() }
	}
	for size in prefix_sizes {
		streams << compress(data[..size])!
	}
	for name in sample_names {
		sample_path := s(name)
		defer {
			// The fixture owns the path returned by s.
			unsafe { sample_path.free() }
		}
		streams << os.read_bytes(sample_path)!
	}
	for i, good in streams {
		// The reference streams already had their decoded bytes checked above.
		if i >= payloads.len {
			assert decompress_error(good) == ''
		}
		assert callback_error(good) == ''
	}
	return streams
}

// assert_trailer_field_error checks that flipping any single bit of the 4 trailer bytes at
// `offset_from_end`, with the payload intact, is reported as `reason`.
fn assert_trailer_field_error(mut stream []u8, offset_from_end int, reason string) {
	start := stream.len - offset_from_end
	for i in start .. start + 4 {
		original := stream[i]
		for bit in 0 .. 8 {
			stream[i] = original ^ (u8(1) << bit)
			decoded_error := decompress_error(stream)
			chunked_error := callback_error(stream)
			stream[i] = original
			assert decoded_error == reason
			assert chunked_error == reason
		}
	}
}

fn test_gzip_invalid_too_short() {
	assert_decompress_error([]u8{}, 'invalid gzip stream: too short')!
}

fn test_gzip_invalid_magic_numbers() {
	assert_decompress_error([]u8{len: 100}, 'invalid gzip stream: bad magic')!
}

fn test_gzip_invalid_compression() {
	mut data := []u8{len: 100}
	data[0] = 0x1f
	data[1] = 0x8b
	assert_decompress_error(data, 'invalid gzip stream: unsupported compression method')!
}

fn test_gzip_with_ftext() {
	uncompressed := 'Hello world!'
	input := uncompressed.bytes()
	mut compressed := compress(input)!
	compressed[3] |= test_ftext
	decompressed := decompress(compressed)!
	assert decompressed == input
	// The test owns the input and codec buffers.
	unsafe {
		decompressed.free()
		compressed.free()
		input.free()
	}
}

fn test_gzip_with_fname() {
	uncompressed := 'Hello world!'
	input := uncompressed.bytes()
	mut compressed := compress(input)!
	compressed[3] |= test_fname
	compressed.insert(10, `h`)
	compressed.insert(11, `i`)
	compressed.insert(12, 0x00)
	decompressed := decompress(compressed)!
	assert decompressed == input
	// The test owns the input and codec buffers.
	unsafe {
		decompressed.free()
		compressed.free()
		input.free()
	}
}

fn test_gzip_with_fcomment() {
	uncompressed := 'Hello world!'
	input := uncompressed.bytes()
	mut compressed := compress(input)!
	compressed[3] |= test_fcomment
	compressed.insert(10, `h`)
	compressed.insert(11, `i`)
	compressed.insert(12, 0x00)
	decompressed := decompress(compressed)!
	assert decompressed == input
	// The test owns the input and codec buffers.
	unsafe {
		decompressed.free()
		compressed.free()
		input.free()
	}
}

fn test_gzip_with_fname_fcomment() {
	uncompressed := 'Hello world!'
	input := uncompressed.bytes()
	mut compressed := compress(input)!
	compressed[3] |= (test_fname | test_fcomment)
	compressed.insert(10, `h`)
	compressed.insert(11, `i`)
	compressed.insert(12, 0x00)
	compressed.insert(10, `h`)
	compressed.insert(11, `i`)
	compressed.insert(12, 0x00)
	decompressed := decompress(compressed)!
	assert decompressed == input
	// The test owns the input and codec buffers.
	unsafe {
		decompressed.free()
		compressed.free()
		input.free()
	}
}

fn test_gzip_with_fextra() {
	uncompressed := 'Hello world!'
	input := uncompressed.bytes()
	mut compressed := compress(input)!
	compressed[3] |= test_fextra
	// XLEN is 2-byte little-endian value
	xlen := u16(2)
	compressed.insert(10, u8(xlen))
	compressed.insert(11, u8(xlen >> 8))
	compressed.insert(12, `h`)
	compressed.insert(13, `i`)
	decompressed := decompress(compressed)!
	assert decompressed == input
	// The test owns the input and codec buffers.
	unsafe {
		decompressed.free()
		compressed.free()
		input.free()
	}
}

fn test_gzip_with_hcrc() {
	uncompressed := 'Hello world!'
	input := uncompressed.bytes()
	mut compressed := compress(input)!
	compressed[3] |= test_fhcrc
	// FHCRC is 2-byte CRC-16 (low 16 bits of CRC32) in little-endian format
	checksum := crc32.sum(compressed[..10])
	crc16 := u16(checksum & 0xffff)
	compressed.insert(10, u8(crc16))
	compressed.insert(11, u8(crc16 >> 8))
	decompressed := decompress(compressed)!
	assert decompressed == input
	// The test owns the input and codec buffers.
	unsafe {
		decompressed.free()
		compressed.free()
		input.free()
	}
}

fn test_gzip_with_invalid_hcrc() {
	uncompressed := 'Hello world!'
	mut compressed := compress(uncompressed.bytes())!
	compressed[3] |= test_fhcrc
	// FHCRC is 2-byte CRC-16 (low 16 bits of CRC32) in little-endian format
	checksum := crc32.sum(compressed[..10])
	crc16 := u16(checksum & 0xffff)
	compressed.insert(10, u8(crc16))
	compressed.insert(11, u8((crc16 >> 8) + 1)) // corrupt high byte
	assert_decompress_error(compressed, 'invalid gzip stream: header crc16 mismatch')!
}

fn test_gzip_with_invalid_checksum() {
	uncompressed := 'Hello world!'
	mut compressed := compress(uncompressed.bytes())!
	compressed[compressed.len - 5] += 1
	assert_decompress_error(compressed, 'invalid gzip stream: crc32 mismatch')!
}

fn test_gzip_with_invalid_length() {
	uncompressed := 'Hello world!'
	mut compressed := compress(uncompressed.bytes())!
	compressed[compressed.len - 1] += 1
	assert_decompress_error(compressed, 'invalid gzip stream: size mismatch')!
}

fn test_gzip_wrong_trailer_field_reports_its_mismatch() {
	mut streams := valid_streams()!
	for mut stream in streams {
		// Each check restores the byte it changes.
		assert_trailer_field_error(mut stream, 8, 'invalid gzip stream: crc32 mismatch')
		assert_trailer_field_error(mut stream, 4, 'invalid gzip stream: size mismatch')
		// The test owns the stream buffer.
		unsafe { stream.free() }
	}
	// The test owns the list of streams.
	unsafe { streams.free() }
}

fn test_gzip_damaged_payload_is_reported_as_such_whatever_the_trailer() {
	mut damaged := must_decode_hex('1f8b08000000000000fff348cdc9c95728cf2fca495104009519851b0c000000')
	decoded := decompress(damaged)!
	expected := 'Hello world!'.bytes()
	assert decoded == expected
	// Only the compressed stream is needed for the remaining checks.
	unsafe {
		decoded.free()
		expected.free()
	}
	// Inverting the first payload byte turns the block header into the one of a dynamic
	// Huffman block, and what follows is not a valid code length table.
	damaged[10] ^= 0xff
	payload_error := decompress_error(damaged)
	assert payload_error != ''
	assert payload_error !in ['invalid gzip stream: crc32 mismatch',
		'invalid gzip stream: size mismatch']
	assert callback_error(damaged) == payload_error
	// Nothing was decoded, so there is nothing to compare the trailer with:
	// a wrong crc32 or int on top of that does not change the error.
	for i in [damaged.len - 8, damaged.len - 4] {
		damaged[i] ^= 0x01
		assert decompress_error(damaged) == payload_error
		assert callback_error(damaged) == payload_error
		damaged[i] ^= 0x01
	}
	// The test owns the stream decoded from the hex fixture.
	unsafe { damaged.free() }
}

fn test_gzip_with_invalid_flags() {
	uncompressed := 'Hello world!'
	mut compressed := compress(uncompressed.bytes())!
	compressed[3] |= 0b1000_0000
	assert_decompress_error(compressed, 'invalid gzip stream: reserved flags set')!
}

fn test_gzip_decompress_callback() {
	mut uncompressed := []u8{len: 60_000}
	mut filled := copy(mut uncompressed, '321323')
	// Copy the initialized prefix until the buffer is full.
	for filled < uncompressed.len {
		filled += copy(mut uncompressed[filled..], uncompressed[..filled])
	}
	input_len := uncompressed.len
	gz := compress(uncompressed)!
	// The callback reads the compressed stream.
	unsafe { uncompressed.free() }
	mut size := 0
	mut ref := &size
	decoded := decompress_with_callback(gz, fn (chunk []u8, ref &int) int {
		unsafe {
			*ref += chunk.len
		}
		return chunk.len
	}, ref)!
	assert decoded == size
	assert decoded == input_len
	// The test owns the compressed stream.
	unsafe { gz.free() }
}

@[unsafe]
fn test_gzip_decompress_callback_rejects_non_gzip() {
	z := [u8(0x78), 0x9c, 0x03, 0x00, 0x00, 0x00, 0x01]
	decompress_with_callback(z, fn (chunk []u8, _ voidptr) int {
		return chunk.len
	}, unsafe { nil }) or {
		assert err.msg() == 'invalid gzip stream: too short'
		return
	}
	assert false
}

fn s(fname string) string {
	return os.join_path(samples_folder, fname)
}

fn read_and_decode_file(fpath string) ![]u8 {
	compressed := os.read_bytes(fpath)!
	defer {
		// The file bytes are only needed for decoding.
		unsafe { compressed.free() }
	}
	return decompress(compressed)
}

fn read_and_decode_sample(fname string) ![]u8 {
	sample_path := s(fname)
	defer {
		// The helper owns the path it builds.
		unsafe { sample_path.free() }
	}
	return read_and_decode_file(sample_path)
}

fn test_reading_and_decoding_a_known_gziped_file() {
	sample_path := s('known.gz')
	compressed := os.read_bytes(sample_path)!
	// The test owns the path returned by s.
	unsafe { sample_path.free() }
	defer {
		// Header and trailer checks use the compressed bytes.
		unsafe { compressed.free() }
	}
	mut decoded := decompress(compressed)!
	defer {
		// Keep the decoded bytes alive while the text view is in use.
		unsafe { decoded.free() }
	}
	decoded << u8(0)
	// tos borrows the null-terminated buffer.
	content := unsafe { tos(&u8(decoded.data), decoded.len - 1) }
	assert compressed[0] == 0x1f && compressed[1] == 0x8b && compressed[2] == 0x08
	// Check the last CRC byte and the uncompressed size.
	assert compressed[compressed.len - 5] == 0x7f && binary.little_endian_u32_end(compressed) == 371
	assert content.contains('## Description')
	assert content.contains('## Examples:')
	assert content.ends_with('```\n')
}

fn test_decoding_all_samples_files() {
	mut sample_paths := os.walk_ext(samples_folder, '.gz')
	for gz_file in sample_paths {
		content := read_and_decode_file(gz_file)!
		assert content.len > 0, 'decoded content should not be empty: `${content.bytestr()}`'
		// Each sample returns a new decoded buffer.
		unsafe { content.free() }
	}
	// The test owns the list and its path strings.
	unsafe { sample_paths.free() }
}

fn test_reading_gzip_files_compressed_with_different_options() {
	reference := read_and_decode_sample('readme_level_1.gz')!
	defer {
		// The reference is shared by all three comparisons.
		unsafe { reference.free() }
	}
	for name in ['readme_level_5.gz', 'readme_level_9.gz', 'readme_level_9_rsyncable.gz']! {
		content := read_and_decode_sample(name)!
		defer {
			// Release this sample before reading the next one.
			unsafe { content.free() }
		}
		assert content == reference, 'decoded bytes differ for ${name}'
	}
}

fn test_gzip_multiple_members() {
	first_input := 'first member'.bytes()
	first := compress(first_input)!
	second_input := 'second member'.bytes()
	second := compress(second_input)!
	empty := compress([]u8{})!
	// Compression has finished reading the fixture inputs.
	unsafe {
		first_input.free()
		second_input.free()
	}

	joined := join_gzip_members(first, second)
	decoded := decompress(joined)!
	expected := 'first membersecond member'.bytes()
	assert decoded == expected
	// Joining and decoding each return a test-owned buffer.
	unsafe {
		decoded.free()
		joined.free()
	}

	joined_with_empty := join_gzip_members(empty, first, empty, second, empty)
	decoded_with_empty := decompress(joined_with_empty)!
	assert decoded_with_empty == expected
	// The test owns the remaining output, stream, and expected buffers.
	unsafe {
		decoded_with_empty.free()
		joined_with_empty.free()
		expected.free()
		first.free()
		second.free()
		empty.free()
	}
}

fn test_gzip_multiple_members_with_optional_header() {
	first_input := 'first'.bytes()
	first := compress(first_input)!
	second_input := 'second'.bytes()
	mut second := compress(second_input)!
	second[3] |= test_fname | test_fcomment | test_fextra | test_fhcrc
	// The last two bytes reserve space for the header checksum.
	header_fields := [u8(2), 0, `e`, `x`, `n`, 0, `c`, 0, 0, 0]
	second.insert(10, header_fields)
	crc_start := 10 + header_fields.len - 2
	checksum := crc32.sum(second[..crc_start])
	binary.little_endian_put_u16_at(mut second, u16(checksum), crc_start)
	joined := join_gzip_members(first, second)
	decoded := decompress(joined)!
	expected := 'firstsecond'.bytes()
	assert decoded == expected
	// The test owns the input, inserted header bytes, and codec buffers.
	unsafe {
		expected.free()
		decoded.free()
		joined.free()
		header_fields.free()
		second.free()
		first.free()
		second_input.free()
		first_input.free()
	}
}

fn test_gzip_multiple_members_validate_each_trailer() {
	first_input := 'first'.bytes()
	second_input := 'second'.bytes()
	first := compress(first_input)!
	second := compress(second_input)!
	mut joined := join_gzip_members(first, second)
	defer {
		// Compression and joining both return buffers owned by the test.
		unsafe {
			joined.free()
			second.free()
			first.free()
			second_input.free()
			first_input.free()
		}
	}
	joined[joined.len - 8] ^= 1
	assert_decompress_error(joined, 'invalid gzip stream: crc32 mismatch')!
	joined[joined.len - 8] ^= 1
	joined[joined.len - 4] ^= 1
	assert_decompress_error(joined, 'invalid gzip stream: size mismatch')!
}

fn test_gzip_multiple_members_reject_partial_member() {
	first_input := 'first'.bytes()
	second_input := 'second'.bytes()
	first := compress(first_input)!
	second := compress(second_input)!
	joined := join_gzip_members(first, second)
	defer {
		// The joined buffer is borrowed by every prefix checked below.
		unsafe {
			joined.free()
			second.free()
			first.free()
			second_input.free()
			first_input.free()
		}
	}
	for length in 1 .. second.len {
		if decoded := decompress(joined[..first.len + length]) {
			assert false, 'accepted truncated member of ${length} bytes: ${decoded}'
		} else {
			assert err.msg().len > 0
		}
	}
}

fn test_gzip_multiple_members_callback() {
	first_input := 'first'.bytes()
	second_input := 'second'.bytes()
	members := [compress(first_input)!, compress([]u8{})!, compress(second_input)!]
	input := join_gzip_members(...members)
	// Joining copies the member bytes into the input for the callback.
	for member in members {
		unsafe { member.free() }
	}
	// Compression and joining have finished reading these arrays.
	unsafe {
		members.free()
		first_input.free()
		second_input.free()
	}
	expected := 'firstsecond'.bytes()
	mut collected := []u8{cap: expected.len}
	decoded := decompress_with_callback(input, fn (chunk []u8, userdata voidptr) int {
		// The caller passes the mutable collection as callback userdata.
		mut output := unsafe { &[]u8(userdata) }
		unsafe { *output << chunk }
		return chunk.len
	}, &collected)!
	assert collected == expected
	assert decoded == collected.len
	// The callback has returned and the test owns the remaining buffers.
	unsafe {
		expected.free()
		collected.free()
		input.free()
	}
}

fn test_gzip_multiple_members_callback_abort() {
	first_input := 'first'.bytes()
	second_input := 'second'.bytes()
	members := [compress(first_input)!, compress(second_input)!]
	input := join_gzip_members(...members)
	// Joining copies the compressed members into the input stream.
	for member in members {
		unsafe { member.free() }
	}
	// Compression and joining have finished reading these arrays.
	unsafe {
		members.free()
		first_input.free()
		second_input.free()
	}
	defer {
		// The input stream must stay live while the decoder calls back.
		unsafe { input.free() }
	}
	mut calls := 0
	decoded := decompress_with_callback(input, fn (_ []u8, calls &int) int {
		unsafe {
			*calls += 1
		}
		return 0
	}, &calls)!
	assert decoded == 0
	assert calls == 1
}

fn join_gzip_members(members ...[]u8) []u8 {
	mut size := 0
	for member in members {
		size += member.len
	}
	mut joined := []u8{cap: size}
	for member in members {
		joined << member
	}
	return joined
}
