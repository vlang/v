module brotli

fn new_callback_test_input() []u8 {
	seed := 'abcdefghij'.bytes()
	input := seed.repeat(10_000)
	// Repeating the seed creates a separate buffer.
	unsafe { seed.free() }
	return input
}

fn test_decompress_with_callback_matches_decompress() {
	input := new_callback_test_input()
	defer {
		// All the size cases borrow this input.
		unsafe { input.free() }
	}
	for size in [0, 1, 12, 40_000, 100_000] {
		plain := input[..size]
		compressed := compress(plain)!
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
	plain := new_callback_test_input()
	compressed := compress(plain)!
	// Only the compressed stream is needed for the callback.
	unsafe { plain.free() }
	mut calls := 0
	mut ref := &calls
	delivered := decompress_with_callback(compressed, fn (chunk []u8, calls &int) int {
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
	plain := 'a'.repeat(131072).bytes()
	compressed := compress(plain)!
	mut trailing := compressed.clone()
	trailing << u8(0xff)
	mut calls := 0
	mut ref := &calls
	delivered := decompress_with_callback(trailing, fn (chunk []u8, calls &int) int {
		unsafe {
			*calls += 1
		}
		return 0
	}, ref)!
	assert calls == 1
	assert delivered == 0
}

fn test_decompress_with_callback_trailing_errors_after_delivery() {
	plain := 'a'.repeat(131072).bytes()
	compressed := compress(plain)!
	mut trailing := compressed.clone()
	trailing << u8(0xff)
	mut calls := 0
	mut ref := &calls
	decompress_with_callback(trailing, fn (chunk []u8, calls &int) int {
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
