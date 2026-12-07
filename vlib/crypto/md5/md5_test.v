// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
import crypto.md5
import hash

// verify md5.Digest implements hash.Hash
fn test_digest_implements_hash() {
	get_digest := fn () hash.Hash {
		return md5.new()
	}
	mut digest := get_digest()
	assert digest.size() == md5.size
	digest.free()
}

fn test_crypto_md5() {
	assert md5.sum('this is a md5 checksum.'.bytes()).hex() == '6fb421ff99036547655984da12973431'
}

fn test_crypto_md5_writer() {
	expected := [u8(0x6f), 0xb4, 0x21, 0xff, 0x99, 0x03, 0x65, 0x47, 0x65, 0x59, 0x84, 0xda, 0x12,
		0x97, 0x34, 0x31]
	mut digest := md5.new()
	digest.write('this is a'.bytes()) or { assert false }
	digest.write(' md5 checksum.'.bytes()) or { assert false }
	assert digest.sum([]) == expected
	assert digest.sum([]) == expected
}

fn test_crypto_md5_writer_reset() {
	mut digest := md5.new()
	first := 'this is a'.bytes()
	second := ' md5 checksum.'.bytes()
	digest.write(first) or { assert false }
	digest.write(second) or { assert false }
	_ = digest.sum([])
	digest.reset()
	digest.write(first) or { assert false }
	digest.write(second) or { assert false }
	sum := digest.sum([])
	assert sum.hex() == '6fb421ff99036547655984da12973431'
}
