// Copyright (c) 2026 metif12. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module sha256d

import crypto.sha256
import encoding.hex

fn sample_input(n int) []u8 {
	mut data := []u8{cap: n}
	for i in 0 .. n {
		data << u8((i * 7 + 13) % 251)
	}
	return data
}

fn reverse_bytes(b []u8) []u8 {
	mut r := []u8{len: b.len}
	for i in 0 .. b.len {
		r[i] = b[b.len - 1 - i]
	}
	return r
}

fn test_constants() {
	assert block_size == 64
	assert digest_size == 32
}

fn test_sum256_matches_stdlib() {
	// crypto.sha256 is FIPS-tested; agreeing on every padding edge checks the
	// one-shot and the state API.
	for n in [0, 1, 3, 55, 56, 57, 63, 64, 65, 127, 128, 129, 1000] {
		data := sample_input(n)
		assert sum256(data) == sha256.sum256(data), 'length ${n}'
		assert state_to_bytes(sum256_state(data)) == sha256.sum256(data), 'state length ${n}'
	}
}

fn test_sum256d() {
	for n in [0, 1, 64, 80, 300] {
		data := sample_input(n)
		assert sum256d(data) == sha256.sum256(sha256.sum256(data)), 'length ${n}'
		assert state_to_bytes(sum256d_state(data)) == sum256d(data)
	}
}

fn test_midstate_matches_full_hash() {
	for total in [64, 80, 96, 128, 200] {
		data := sample_input(total)
		prefix_len := 64
		mid := midstate(data[..prefix_len])
		rest := data[prefix_len..]
		got256 := sum_from_midstate(mid, u64(prefix_len), rest)
		assert state_to_bytes(got256) == sum256(data), 'single ${total}'
		got256d := sumd_from_midstate(mid, u64(prefix_len), rest)
		assert state_to_bytes(got256d) == sum256d(data), 'double ${total}'
	}
}

fn test_state_roundtrip() {
	s := sum256_state(sample_input(80))
	assert state_from_bytes(state_to_bytes(s)) == s
}

fn test_genesis_header_vector() {
	// First Bitcoin block header (80 bytes); the expected value is the
	// explorer-visible hash, i.e. the digest in reverse byte order.
	header := hex.decode('0100000000000000000000000000000000000000000000000000000000000000000000003ba3edfd7a7b12b27ac72c3e67768f617fc81bc3888a51323a9fb8aa4b1e5e4a29ab5f49ffff001d1dac2b7c')!
	assert header.len == 80
	digest := sum256d(header)
	assert hex.encode(reverse_bytes(digest)) == '000000000019d6689c085ae165831e934ff763ae46a2a6c172b3f1b60a8ce26f'
}
