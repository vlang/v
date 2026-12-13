// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
import crypto.sha512
import hash

// verify sha512.Digest implements hash.Hash
fn test_digest_implements_hash() {
	get_digest := fn () hash.Hash {
		return sha512.new()
	}
	mut digest := get_digest()
	assert digest.size() == sha512.size
	// This test owns the digest and has finished using it.
	unsafe { digest.free() }
}

const final_result = '4143e55fcba7e39b20f62a1368e5eb28f64a8859458886117ac66027832e0f9f5263daec688c439d2d0fa07059334668d39e59543039703dbb7e03ec9da7f8d7'

fn test_crypto_sha512() {
	assert sha512.sum512('This is a sha512 checksum.'.bytes()).hex() == final_result
}

fn test_crypto_sha512_writer() {
	mut digest := sha512.new_digest(.sha512)
	digest.write('This is a'.bytes()) or { assert false }
	digest.write(' sha512 checksum.'.bytes()) or { assert false }
	// mut sum := digest.checksum()
	mut sum := digest.sum([])
	assert sum.hex() == final_result
	sum = digest.sum([])
	assert sum.hex() == final_result
}

fn test_crypto_sha512_writer_reset() {
	mut digest := sha512.new_digest(.sha512)
	digest.write('This is a'.bytes()) or { assert false }
	digest.write(' sha512 checksum.'.bytes()) or { assert false }
	_ = digest.sum([])
	digest.reset()
	digest.write('This is a'.bytes()) or { assert false }
	digest.write(' sha512 checksum.'.bytes()) or { assert false }
	sum := digest.sum([])
	assert sum.hex() == final_result
}

fn test_crypto_sha512_384() {
	data := 'example bytes'.bytes()
	sum384 := sha512.sum384(data)
	expected := '8004e0038985a2d4dc40802b149f02cdd5868eaa58d87fae02f0cce2a3b566a6af63e34b11d5ba88c6035b96e587a6d6'
	assert sum384.hex() == expected

	mut d := sha512.new384()
	d.write(data) or { assert false }
	sum := d.sum([])
	assert sum.hex() == expected

	d.reset()
	d.write(data) or { assert false }
	chksum := d.sum([])
	assert chksum.hex() == expected
}

fn test_crypto_sha512_224() {
	data := 'example bytes'.bytes()
	sum512_224 := sha512.sum512_224(data)
	expected := '2bcbe17a1c3cb7b2b8b75c3118ed8525b6a4c505f2e59f3dc5dfe462'
	assert sum512_224.hex() == expected

	mut d := sha512.new512_224()
	d.write(data) or { assert false }
	sum := d.sum([])
	assert sum.hex() == expected

	d.reset()
	d.write(data) or { assert false }
	chksum := d.sum([])
	assert chksum.hex() == expected
}

fn test_crypto_sha512_256() {
	data := 'example bytes'.bytes()
	sum512_256 := sha512.sum512_256(data)
	expected := '984512a8f874623cf1e2d5bd85c7d1240214163db0ebd0919922768f94879563'
	assert sum512_256.hex() == expected

	mut d := sha512.new512_256()
	d.write(data) or { assert false }
	sum := d.sum([])
	assert sum.hex() == expected

	d.reset()
	d.write(data) or { assert false }
	chksum := d.sum([])
	assert chksum.hex() == expected
}

fn new_variant(i int) &sha512.Digest {
	return match i {
		0 { sha512.new() }
		1 { sha512.new384() }
		2 { sha512.new512_224() }
		else { sha512.new512_256() }
	}
}

fn sum_variant(i int, data []u8) []u8 {
	return match i {
		0 { sha512.sum512(data) }
		1 { sha512.sum384(data) }
		2 { sha512.sum512_224(data) }
		else { sha512.sum512_256(data) }
	}
}

fn test_checksum_into_matches_sum() {
	guard := [u8(0xaa), 0xaa, 0xaa]!
	// Each prefix check compares against the same read-only guard bytes.
	guard_bytes := unsafe { (&guard[0]).vbytes(guard.len) }
	input := []u8{len: 299, init: u8(index * 7 + 1)}
	defer {
		// The input buffer belongs to this test.
		unsafe { input.free() }
	}
	for v in 0 .. 4 {
		mut d := new_variant(v)
		size := d.size()
		// A longer buffer keeps its bytes after the checksum.
		mut out := []u8{len: size + 3, init: 0xaa}
		defer {
			// Release the state and buffer after this variant's checks.
			unsafe {
				d.free()
				out.free()
			}
		}
		for n in 0 .. input.len + 1 {
			data := input[..n]
			d.reset()
			d.write(data)!
			d.checksum_into(mut out)
			assert out[..size] == sum_variant(v, data), 'n=${n} variant=${v}'
			assert out[size..] == guard_bytes
		}
	}
}

fn test_copy_from() {
	data := 'The quick brown fox jumps over the lazy dog, again and again and again. '.repeat(3).bytes()
	unrelated := 'unrelated'.bytes()
	for v in 0 .. 4 {
		expected := sum_variant(v, data)
		for split in [0, 1, 111, 112, 127, 128, 129, data.len] {
			mut src := new_variant(v)
			src.write(data[..split])!
			// `dst` starts as another variant, with unrelated data in it
			mut dst := new_variant((v + 1) % 4)
			dst.write(unrelated)!
			dst.copy_from(src)
			dst.write(data[split..])!
			mut out := []u8{len: dst.size()}
			dst.checksum_into(mut out)
			assert out == expected, 'split=${split} variant=${v}'
			// `src` is not changed by copy_from
			assert src.sum([]) == sum_variant(v, data[..split])
		}
	}
}
