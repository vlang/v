module sha3

const streaming_message = 'hello world'.bytes()

fn test_shake256_streaming_matches_oneshot() {
	// oneshot
	expected := shake256(streaming_message, 64)

	// streaming
	mut s := new_shake256()
	s.write(streaming_message)
	result := s.read(64)

	assert result == expected, 'streaming SHAKE-256 output differs from one-shot'
	// Both calls return owned output buffers.
	unsafe {
		expected.free()
		result.free()
	}
}

fn test_shake128_streaming_matches_oneshot() {
	expected := shake128(streaming_message, 64)

	mut s := new_shake128()
	s.write(streaming_message)
	result := s.read(64)

	assert result == expected, 'streaming SHAKE-128 output differs from one-shot'
	// Both calls return owned output buffers.
	unsafe {
		expected.free()
		result.free()
	}
}

fn test_shake256_incremental_write() {
	data := 'the quick brown fox jumps over the lazy dog'.bytes()
	expected := shake256(data, 128)

	mut s := new_shake256()
	s.write(data[..10])
	s.write(data[10..25])
	s.write(data[25..])
	result := s.read(128)

	assert result == expected, 'incremental write produced different output'
	// The test owns the message and both output buffers.
	unsafe {
		data.free()
		expected.free()
		result.free()
	}
}

fn test_shake256_incremental_read() {
	data := 'test data for incremental reads'.bytes()

	// all at once
	mut s1 := new_shake256()
	s1.write(data)
	all_at_once := s1.read(200)

	// in chunks
	mut s2 := new_shake256()
	s2.write(data)
	assert all_at_once.len == 200
	mut offset := 0
	for length in [50, 80, 70]! {
		next := offset + length
		part := s2.read(length)
		assert part == all_at_once[offset..next], 'incremental read differed at offset ${offset}'
		// read returns an owned buffer for this chunk.
		unsafe { part.free() }
		offset = next
	}
	// Release the message and full reference output after the comparisons.
	unsafe {
		data.free()
		all_at_once.free()
	}
}

fn test_shake128_large_output() {
	data := 'large output test'.bytes()
	mut s := new_shake128()
	s.write(data)
	// more than one block (168 bytes in shake128)
	result := s.read(500)
	assert result.len == 500
}

fn test_shake_reset() {
	data := 'reset test'.bytes()

	mut s := new_shake256()
	s.write(data)
	first := s.read(32)

	s.reset()
	s.write(data)
	second := s.read(32)

	assert first == second, 'reset did not restore initial state'
	// The message and the two outputs are owned by this test.
	unsafe {
		data.free()
		first.free()
		second.free()
	}
}

fn test_shake128_small_reads_across_blocks() {
	data := []u8{len: 34, init: u8(index)}
	expected := shake128(data, 1000)

	mut s := new_shake128()
	s.write(data)
	mut chunked := []u8{cap: expected.len}
	for chunked.len < 1000 {
		chunked << s.read(int_min(3, 1000 - chunked.len))
	}

	assert chunked == expected, 'reading 3 bytes at a time produced different output'
	// The message and output buffers belong to this test.
	unsafe {
		data.free()
		expected.free()
		chunked.free()
	}
}

fn test_shake128_writes_across_blocks() {
	data := []u8{len: 700, init: u8(index * 7)}
	expected := shake128(data, 64)

	mut s := new_shake128()
	for step in [1, 13, 167, 168, 169] {
		s.reset()
		mut off := 0
		for off < data.len {
			end := int_min(off + step, data.len)
			s.write(data[off..end])
			off = end
		}
		result := s.read(64)
		assert result == expected, 'writing ${step} bytes at a time produced different output'
		// This read returns an owned output buffer.
		unsafe { result.free() }
	}
	// The test owns the message and reference output.
	unsafe {
		data.free()
		expected.free()
	}
}

fn test_shake_copy_is_independent() {
	first := '0123456789abcdeA'.bytes()
	second := '0123456789abcdeB'.bytes()
	prefix_len := first.len - 1
	mut s := new_shake128()
	s.write(first[..prefix_len])
	mut t := *s
	s.write(first[prefix_len..])
	t.write(second[prefix_len..])

	assert s.read(32) == shake128(first, 32)
	assert t.read(32) == shake128(second, 32)
}
