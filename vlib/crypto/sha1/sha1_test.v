// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module sha1

import encoding.binary
import hash

// verify sha1.Digest implements hash.Hash
fn test_digest_implements_hash() {
	get_digest := fn () hash.Hash {
		return new()
	}
	mut digest := get_digest()
	assert digest.size() == size
	// This test owns the digest and has finished using it.
	unsafe { digest.free() }
}

fn test_crypto_sha1() {
	assert sum('This is a sha1 checksum.'.bytes()).hex() == 'e100d74442faa5dcd59463b808983c810a8eb5a1'
}

fn test_crypto_sha1_writer() {
	mut digest := new()
	digest.write('This is a'.bytes()) or { assert false }
	digest.write(' sha1 checksum.'.bytes()) or { assert false }
	mut sum := digest.sum([])
	assert sum.hex() == 'e100d74442faa5dcd59463b808983c810a8eb5a1'
	sum = digest.sum([])
	assert sum.hex() == 'e100d74442faa5dcd59463b808983c810a8eb5a1'
}

fn test_crypto_sha1_writer_reset() {
	mut digest := new()
	digest.write('This is a'.bytes()) or { assert false }
	digest.write(' sha1 checksum.'.bytes()) or { assert false }
	_ = digest.sum([])
	digest.reset()
	digest.write('This is a'.bytes()) or { assert false }
	digest.write(' sha1 checksum.'.bytes()) or { assert false }
	sum := digest.sum([])
	assert sum.hex() == 'e100d74442faa5dcd59463b808983c810a8eb5a1'
}

fn test_checksum_into_matches_sum() {
	guard := [u8(0xaa), 0xaa, 0xaa]!
	// Each prefix check compares against the same read-only guard bytes.
	guard_bytes := unsafe { (&guard[0]).vbytes(guard.len) }
	input := []u8{len: 199, init: u8(index * 7 + 1)}
	mut d := new()
	// A longer buffer keeps its bytes after the checksum.
	mut out := []u8{len: size + 3, init: 0xaa}
	defer {
		// These buffers and digest state belong to this test.
		unsafe {
			d.free()
			input.free()
			out.free()
		}
	}
	for n in 0 .. input.len + 1 {
		data := input[..n]
		d.reset()
		d.write(data)!
		d.checksum_into(mut out)
		assert out[..size] == sum(data), 'n=${n}'
		assert out[size..] == guard_bytes
	}
}

fn test_copy_from() {
	data := 'The quick brown fox jumps over the lazy dog, again and again and again.'.bytes()
	unrelated := 'unrelated'.bytes()
	expected := sum(data)
	for split in [0, 1, 55, 56, 63, 64, 65, data.len] {
		mut src := new()
		src.write(data[..split])!
		// `dst` starts with unrelated data in it
		mut dst := new()
		dst.write(unrelated)!
		dst.copy_from(src)
		dst.write(data[split..])!
		mut out := []u8{len: size}
		dst.checksum_into(mut out)
		assert out == expected, 'split=${split}'
		// `src` is not changed by copy_from
		assert src.sum([]) == sum(data[..split])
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
	mut digest := new()
	mut reference := new()
	digest_len := size
	mut out := []u8{len: digest_len + 3, init: 0xaa}
	defer {
		// Release the state and destination buffer after these checks.
		unsafe {
			digest.free()
			reference.free()
			out.free()
		}
	}
	// Seed the cumulative counter to exercise large streams without hashing gigabytes.
	for base in [(u64(1) << 31) - u64(chunk), u64(1) << 31, u64(1) << 32, u64(1) << 40]! {
		for remainder in 0 .. chunk {
			data := input[..remainder]
			message_len := base + u64(remainder)

			// Build the reference message without using the digest's padding code or state.
			padded_len := if remainder + 1 + 8 <= chunk { chunk } else { 2 * chunk }
			// Borrow the workspace for this case and clear its previous padding.
			mut padded := unsafe { workspace[..padded_len] }
			unsafe { padded.reset() }
			copy(mut padded, data)
			padded[remainder] = 0x80
			binary.big_endian_put_u64_end(mut padded, message_len << 3)

			digest.reset()
			digest.write(data)!
			digest.len = message_len

			reference.reset()
			reference.write(padded)!

			digest.checksum_into(mut out)
			assert digest.h == reference.h, 'base=${base} remainder=${remainder}'
			assert digest.nx == 0
			assert out.len == digest_len + 3 && out[digest_len] == 0xaa && out[digest_len + 1] == 0xaa && out[digest_len + 2] == 0xaa
		}
	}
}
