// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
import crypto.md5
import hash

const message = 'this is a md5 checksum.'
const first_write_len = 9
const expected_bytes = [u8(0x6f), 0xb4, 0x21, 0xff, 0x99, 0x03, 0x65, 0x47, 0x65, 0x59, 0x84, 0xda,
	0x12, 0x97, 0x34, 0x31]!
// The digest only reads these views of the fixtures.
const message_bytes = unsafe { message.str.vbytes(message.len) }
const expected = unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }

// verify md5.Digest implements hash.Hash
fn test_digest_implements_hash() {
	get_digest := fn () hash.Hash {
		return md5.new()
	}
	mut digest := get_digest()
	assert digest.size() == md5.size
	// This test owns the digest and has finished using it.
	unsafe { digest.free() }
}

fn test_crypto_md5() {
	assert md5.sum(message_bytes) == expected
}

fn test_crypto_md5_writer() {
	mut digest := md5.new()
	digest.write(message_bytes[..first_write_len]) or { assert false }
	digest.write(message_bytes[first_write_len..]) or { assert false }
	assert digest.sum([]) == expected
	assert digest.sum([]) == expected
}

fn test_crypto_md5_writer_reset() {
	mut digest := md5.new()
	first := message_bytes[..first_write_len]
	second := message_bytes[first_write_len..]
	digest.write(first) or { assert false }
	digest.write(second) or { assert false }
	_ = digest.sum([])
	digest.reset()
	digest.write(first) or { assert false }
	digest.write(second) or { assert false }
	assert digest.sum([]) == expected
}
