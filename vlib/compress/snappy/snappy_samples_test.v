module snappy

import os
import benchmark

const samples_folder = os.join_path(os.dir(@FILE), 'samples')
const alice_sample = os.read_bytes(s('alice29.txt')) or { panic(err) }
const alice_sample_text = alice_sample.bytestr().replace('\r\n', '\n')

fn s(fname string) string {
	return os.join_path(samples_folder, fname)
}

fn test_framing_compress_decompress_alice() {
	alice_compressed := encode_stream(alice_sample)
	assert decode_stream(alice_compressed)! == alice_sample, 'compressed alice should be the same as decompressed'
}

fn test_precompressed_framing_alice() {
	alice_compressed := os.read_bytes(s('alice29_framing.snappy'))!
	// Normalize line endings before comparing
	decompressed_str := decode_stream(alice_compressed)!.bytestr().replace('\r\n', '\n')

	assert decompressed_str == alice_sample_text, 'compressed alice should be the same as decompressed'
}

fn test_benchmark_framing_alice() {
	mut b := benchmark.start()

	encode_stream(alice_sample)

	b.measure('framing_alice')
}

fn test_benchmark_block_alice() {
	mut b := benchmark.start()

	compress(alice_sample)

	b.measure('block_alice')
}

fn test_block_compress_decompress_alice() {
	alice_compressed := compress(alice_sample)
	assert decompress(alice_compressed)! == alice_sample, 'compressed alice should be the same as decompressed'
}

fn test_precompressed_block_alice() {
	alice_compressed := os.read_bytes(s('alice29_block.snappy'))!
	decompressed := decompress(alice_compressed)!

	// Normalize line endings before comparing
	decompressed_str := decompressed.bytestr().replace('\r\n', '\n')

	assert decompressed_str == alice_sample_text, 'compressed alice should be the same as decompressed'
}
