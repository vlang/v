module zlib

import encoding.binary
import encoding.hex
import hash.adler32

const hello_input = literal_bytes('Hello world!')
const empty_input = []u8{}

fn literal_bytes(text string) []u8 {
	// The tests only read these static string literals.
	return unsafe { text.str.vbytes(text.len) }
}

fn must_decode_hex(s string) []u8 {
	return hex.decode(s) or { panic(err) }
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
	// A successful decode returns a buffer owned by this helper.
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
	return [
		stored,
		must_decode_hex('4b4c4a4c4e4c4a4c491c201a00'),
		must_decode_hex('05c10101000008c3a0acccf7cf20c8c9e464723239999c4c4e26279393c9c9e464723239999c4c4e262793933d'),
	]!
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

fn check_roundtrip(data []u8) ! {
	compressed := compress(data)!
	decompressed := decompress(compressed)!
	assert decompressed == data
	// The helper owns both codec buffers.
	unsafe {
		decompressed.free()
		compressed.free()
	}
}

fn test_zlib_roundtrip_text() {
	check_roundtrip(hello_input)!
}

fn test_zlib_roundtrip_empty() {
	check_roundtrip(empty_input)!
}

fn test_zlib_roundtrip_binary() {
	data := [u8(0), 1, 2, 3, 127, 128, 254, 255]!
	check_roundtrip(data[..])!
}

fn repeated_bytes(pattern string, count int) []u8 {
	mut data := []u8{len: pattern.len * count}
	mut filled := copy(mut data, pattern)
	for filled < data.len {
		filled += copy(mut data[filled..], data[..filled])
	}
	return data
}

fn test_zlib_roundtrip_large() {
	data := repeated_bytes('abcdefgh', 1_000)
	compressed := compress(data)!
	assert compressed.len < data.len
	decompressed := decompress(compressed)!
	assert decompressed == data
	// The round trip owns its input and both codec buffers.
	unsafe {
		decompressed.free()
		compressed.free()
		data.free()
	}
}

fn test_zlib_decompress_known_python_vector() {
	compressed := [u8(0x78), 0x9c, 0xcb, 0x48, 0xcd, 0xc9, 0xc9, 0x57, 0x28, 0xcf, 0x2f, 0xca,
		0x49, 0xe1, 0x02, 0x00, 0x1e, 0x72, 0x04, 0x67]!
	decompressed := decompress(compressed[..])!
	expected := literal_bytes('hello world\n')
	assert decompressed == expected
	// The decoder returns a separate buffer.
	unsafe { decompressed.free() }
}

fn test_zlib_invalid_too_short() {
	assert_decompress_error(empty_input, 'invalid zlib stream: too short')!
}

fn test_zlib_invalid_header_checksum() {
	data := [u8(0x78), 0x9d, 0x00, 0x00, 0x00, 0x01]!
	assert_decompress_error(data[..], 'invalid zlib stream: bad header checksum')!
}

fn test_zlib_invalid_truncated_payload() {
	data := [u8(0x78), 0x9c, 0x03, 0x00, 0x00, 0x00, 0x01]!
	decompress(data[..]) or {
		assert err.msg().contains('unexpected end of stream')
		return
	}
	assert false
}

fn test_zlib_invalid_inserted_bytes_before_adler() {
	input := repeated_bytes('zlib edge-case regression', 5)
	enc := compress(input)!
	mut bad := []u8{cap: enc.len + 1}
	bad << enc[..enc.len - 4]
	bad << u8(0x7f)
	bad << enc[enc.len - 4..]
	assert_decompress_error(bad, 'invalid zlib stream: trailing data before adler32')!
}

fn test_zlib_wrong_adler32_alone_is_an_adler32_mismatch() {
	mut streams := [][]u8{cap: 7}
	plain := repeated_bytes('abacabad', 16)
	for btype, payload in block_type_payloads(plain) {
		assert (payload[0] >> 1) & 3 == btype
		stream := zlib_stream(payload, plain)
		decoded := decompress(stream)!
		assert decoded == plain
		assert callback_error(stream) == ''
		streams << stream
		// The wrapped stream owns a copy of the payload.
		unsafe {
			decoded.free()
			payload.free()
		}
	}
	// Check compressor output for the empty input, short inputs, and more than one callback chunk.
	data := repeated_bytes('abcdefghij', 4_000)
	for size in [0, 1, 12, 40_000] {
		stream := compress(data[..size])!
		assert decompress_error(stream) == ''
		assert callback_error(stream) == ''
		streams << stream
	}
	assert_adler32_bit_flips(streams)
	// All workers have finished borrowing the test inputs.
	for stream in streams {
		unsafe { stream.free() }
	}
	unsafe {
		streams.free()
		data.free()
		plain.free()
	}
}

struct AdlerErrors {
	decoded  string
	callback string
}

// Each worker flips the same four bits in every stream's Adler-32 field.
fn check_adler_bits(streams [][]u8, byte int, start int) []AdlerErrors {
	mut errors := []AdlerErrors{cap: streams.len * 4}
	for input in streams {
		mut stream := input.clone()
		i := input.len - 4 + byte
		for bit in start .. start + 4 {
			stream[i] = input[i] ^ (u8(1) << bit)
			errors << AdlerErrors{decompress_error(stream), callback_error(stream)}
		}
		// Each worker owns its mutated copy.
		unsafe { stream.free() }
	}
	return errors
}

fn assert_adler32_bit_flips(streams [][]u8) {
	mut jobs := []thread []AdlerErrors{cap: 8}
	for byte in 0 .. 4 {
		jobs << spawn check_adler_bits(streams, byte, 0)
		jobs << spawn check_adler_bits(streams, byte, 4)
	}
	results := jobs.wait()
	for i in 0 .. streams.len {
		for group, errors in results {
			byte := group / 2
			for offset in 0 .. 4 {
				bit := (group % 2) * 4 + offset
				result := errors[i * 4 + offset]
				assert result.decoded == 'invalid zlib stream: adler32 mismatch', 'stream ${i}, byte ${byte}, bit ${bit}'
				assert result.callback == 'invalid zlib stream: adler32 mismatch', 'stream ${i}, byte ${byte}, bit ${bit}'
			}
		}
	}
}

fn test_zlib_damaged_payload_is_reported_as_such_whatever_the_adler32() {
	mut stream := must_decode_hex('789cf348cdc9c95728cf2fca495104001d09045e')
	assert decompress(stream)! == hello_input
	// Inverting the first payload byte turns the block header into the one of a dynamic
	// Huffman block, and what follows is not a valid code length table.
	stream[2] ^= 0xff
	payload_error := decompress_error(stream)
	assert payload_error != ''
	assert payload_error != 'invalid zlib stream: adler32 mismatch'
	assert callback_error(stream) == payload_error
	// Nothing was decoded, so there is nothing to compare the adler32 with:
	// a wrong adler32 on top of that does not change the error.
	stream[stream.len - 1] ^= 0x01
	assert decompress_error(stream) == payload_error
	assert callback_error(stream) == payload_error
}

fn test_zlib_decompress_callback() {
	// Generated with compress('321323'.repeat(10_000).bytes()).
	gz := must_decode_hex('789cedc4310100000c02a04cd3fedd56c3030e9a6b6adbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb66ddbb6bdf303965e1793')
	mut size := 0
	mut ref := &size
	decoded := decompress_with_callback(gz, fn (chunk []u8, ref &int) int {
		unsafe {
			*ref += chunk.len
		}
		return chunk.len
	}, ref)!
	assert decoded == size
	assert decoded == 60_000
	// The callback has finished reading this test's compressed input.
	unsafe { gz.free() }
}
