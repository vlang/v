module snappy

import os
import benchmark

const samples_folder = os.join_path(os.dir(@FILE), 'samples')
const alice_sample = read_sample('alice29.txt') or { panic(err) }
const alice_sample_text = normalize_alice_text(alice_sample)

fn read_sample(fname string) ![]u8 {
	sample_path := os.join_path(samples_folder, fname)
	defer {
		// The helper owns the path it builds.
		unsafe { sample_path.free() }
	}
	return os.read_bytes(sample_path)
}

fn normalize_alice_text(data []u8) string {
	text := data.bytestr()
	if !text.contains('\r\n') {
		return text
	}
	normalized := text.replace('\r\n', '\n')
	// Normalization returns a separate string.
	unsafe { text.free() }
	return normalized
}

fn test_framing_compress_decompress_alice() {
	alice_compressed := encode_stream(alice_sample)
	defer {
		// The compressed buffer belongs to this test.
		unsafe { alice_compressed.free() }
	}
	decompressed := decode_stream(alice_compressed)!
	assert decompressed == alice_sample, 'compressed alice should be the same as decompressed'
	// The decoder returns an owned byte array.
	unsafe { decompressed.free() }
}

fn test_precompressed_framing_alice() {
	alice_compressed := read_sample('alice29_framing.snappy')!
	defer {
		// The compressed buffer belongs to this test.
		unsafe { alice_compressed.free() }
	}
	decompressed := decode_stream(alice_compressed)!
	decompressed_str := normalize_alice_text(decompressed)

	assert decompressed_str == alice_sample_text, 'compressed alice should be the same as decompressed'
	// The decoded bytes and normalized string are separate allocations.
	unsafe {
		decompressed.free()
		decompressed_str.free()
	}
}

fn test_benchmark_framing_alice() {
	mut b := benchmark.start()

	encoded := encode_stream(alice_sample)

	b.measure('framing_alice')
	// Release the encoded result after measuring compression.
	unsafe { encoded.free() }
}

fn test_benchmark_block_alice() {
	mut b := benchmark.start()

	encoded := compress(alice_sample)

	b.measure('block_alice')
	// Release the encoded result after measuring compression.
	unsafe { encoded.free() }
}

fn test_block_compress_decompress_alice() {
	alice_compressed := compress(alice_sample)
	defer {
		// The compressed buffer belongs to this test.
		unsafe { alice_compressed.free() }
	}
	decompressed := decompress(alice_compressed)!
	assert decompressed == alice_sample, 'compressed alice should be the same as decompressed'
	// The decoder returns an owned byte array.
	unsafe { decompressed.free() }
}

fn test_precompressed_block_alice() {
	alice_compressed := read_sample('alice29_block.snappy')!
	defer {
		// The compressed buffer belongs to this test.
		unsafe { alice_compressed.free() }
	}
	decompressed := decompress(alice_compressed)!
	decompressed_str := normalize_alice_text(decompressed)

	assert decompressed_str == alice_sample_text, 'compressed alice should be the same as decompressed'
	// The decoded bytes and normalized string are separate allocations.
	unsafe {
		decompressed.free()
		decompressed_str.free()
	}
}
