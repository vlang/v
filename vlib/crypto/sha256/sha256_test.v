// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module sha256

import encoding.binary
import hash

// verify sha256.Digest implements hash.Hash
fn test_digest_implements_hash() {
	get_digest := fn () hash.Hash {
		return new()
	}
	mut digest := get_digest()
	assert digest.size() == size
	// This test owns the digest and has finished using it.
	unsafe { digest.free() }
}

fn test_crypto_sha256() {
	assert sum('This is a sha256 checksum.'.bytes()).hex() == 'dc7163299659529eae29683eb1ffec50d6c8fc7275ecb10c145fde0e125b8727'
}

fn test_crypto_sha256_writer() {
	mut digest := new()
	digest.write('This is a'.bytes()) or { assert false }
	digest.write(' sha256 checksum.'.bytes()) or { assert false }
	mut sum := digest.sum([])
	assert sum.hex() == 'dc7163299659529eae29683eb1ffec50d6c8fc7275ecb10c145fde0e125b8727'
	sum = digest.sum([])
	assert sum.hex() == 'dc7163299659529eae29683eb1ffec50d6c8fc7275ecb10c145fde0e125b8727'
}

fn test_crypto_sha256_writer_reset() {
	mut digest := new()
	digest.write('This is a'.bytes()) or { assert false }
	digest.write(' sha256 checksum.'.bytes()) or { assert false }
	_ = digest.sum([])
	digest.reset()
	digest.write('This is a'.bytes()) or { assert false }
	digest.write(' sha256 checksum.'.bytes()) or { assert false }
	sum := digest.sum([])
	assert sum.hex() == 'dc7163299659529eae29683eb1ffec50d6c8fc7275ecb10c145fde0e125b8727'
}

fn test_crypto_sha256_224() {
	data := 'hello world\n'.bytes()
	mut digest := new224()
	expected := '95041dd60ab08c0bf5636d50be85fe9790300f39eb84602858a9b430'

	// with sum224 function
	sum224 := sum224(data)
	assert sum224.hex() == expected

	// with sum
	_ := digest.write(data)!
	sum := digest.sum([])
	assert sum.hex() == expected

	// with checksum
	digest.reset()
	_ := digest.write(data)!
	chksum := digest.sum([])
	assert chksum.hex() == expected
}

fn test_checksum_into_matches_sum() {
	guard := [u8(0xaa), 0xaa, 0xaa]!
	// Each prefix check compares against the same read-only guard bytes.
	guard_bytes := unsafe { (&guard[0]).vbytes(guard.len) }
	input := []u8{len: 199, init: u8(index * 7 + 1)}
	mut d := new()
	mut d224 := new224()
	// A longer buffer keeps its bytes after the checksum.
	mut out := []u8{len: size + 3, init: 0xaa}
	mut out224 := []u8{len: size224}
	defer {
		// These buffers and digest states belong to this test.
		unsafe {
			d.free()
			d224.free()
			input.free()
			out.free()
			out224.free()
		}
	}
	for n in 0 .. input.len + 1 {
		data := input[..n]
		d.reset()
		d.write(data)!
		d.checksum_into(mut out)
		assert out[..size] == sum256(data), 'n=${n}'
		assert out[size..] == guard_bytes

		d224.reset()
		d224.write(data)!
		d224.checksum_into(mut out224)
		assert out224 == sum224(data), 'n=${n}'
	}
}

fn test_copy_from() {
	data := 'The quick brown fox jumps over the lazy dog, again and again and again.'.bytes()
	unrelated := 'unrelated'.bytes()
	for is224 in [false, true] {
		expected := if is224 { sum224(data) } else { sum256(data) }
		for split in [0, 1, 55, 56, 63, 64, 65, data.len] {
			mut src := if is224 { new224() } else { new() }
			src.write(data[..split])!
			// `dst` starts as the other variant, with unrelated data in it
			mut dst := if is224 { new() } else { new224() }
			dst.write(unrelated)!
			dst.copy_from(src)
			dst.write(data[split..])!
			mut out := []u8{len: dst.size()}
			dst.checksum_into(mut out)
			assert out == expected, 'split=${split} is224=${is224}'
			// `src` is not changed by copy_from
			assert src.sum([]) == if is224 {
				sum224(data[..split])
			} else {
				sum256(data[..split])
			}
		}
	}
}

fn test_checksum_into_with_large_cumulative_length() {
	input := []u8{len: chunk, init: u8(index * 7 + 1)}
	mut workspace := []u8{len: 2 * chunk}
	defer {
		// Release the two test-owned message buffers.
		unsafe {
			input.free()
			workspace.free()
		}
	}
	for is224 in [false, true]! {
		mut digest := if is224 { new224() } else { new() }
		mut reference := if is224 { new224() } else { new() }
		digest_len := digest.size()
		mut out := []u8{len: digest_len + 3, init: 0xaa}
		defer {
			// Release the state and destination buffer after these checks.
			unsafe {
				digest.free()
				reference.free()
				out.free()
			}
		}
		for remainder in 0 .. chunk {
			data := input[..remainder]
			// Build the reference message without using the digest's padding code or state.
			padded_len := if remainder + 1 + 8 <= chunk { chunk } else { 2 * chunk }
			// Borrow the workspace for this case and clear its previous padding.
			mut padded := unsafe { workspace[..padded_len] }
			unsafe { padded.reset() }
			copy(mut padded, data)
			padded[remainder] = 0x80

			// Seed the cumulative counter to exercise large streams without hashing gigabytes.
			for base in [(u64(1) << 31) - u64(chunk), u64(1) << 31, u64(1) << 32, u64(1) << 40]! {
				message_len := base + u64(remainder)
				binary.big_endian_put_u64_end(mut padded, message_len << 3)

				digest.reset()
				digest.write(data)!
				digest.len = message_len

				reference.reset()
				reference.write(padded)!

				digest.checksum_into(mut out)
				assert digest.h == reference.h, 'base=${base} remainder=${remainder} is224=${is224}'
				assert digest.nx == 0
				assert out.len == digest_len + 3 && out[digest_len] == 0xaa && out[digest_len + 1] == 0xaa && out[digest_len + 2] == 0xaa
			}
		}
	}
}
