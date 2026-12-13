module brotli

const callback_input = 'abcdefghij'.bytes().repeat(10_000)
const callback_stream = compress(callback_input) or { panic(err) }
const trailing_stream = new_trailing_stream()

fn new_trailing_stream() []u8 {
	mut stream := compress([]u8{len: 131072, init: `a`}) or { panic(err) }
	stream << u8(0xff)
	return stream
}

fn test_decompress_with_callback_matches_decompress() {
	for size in [0, 1, 12, 40_000, 100_000] {
		plain := callback_input[..size]
		compressed := if size == callback_input.len { callback_stream } else { compress(plain)! }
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
