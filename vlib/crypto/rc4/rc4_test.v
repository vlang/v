// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
import crypto.cipher
import crypto.rc4

const test_key = 'tthisisourrc4key'
// RC4 reads the key during construction.
const test_key_bytes = unsafe { test_key.str.vbytes(test_key.len) }

struct StreamCipher {
	cipher cipher.Stream
}

fn test_cfb_stream_cipher() ! {
	c := rc4.new_cipher(test_key_bytes)!

	_ := StreamCipher{
		cipher: c
	}
}

fn test_crypto_rc4() {
	mut c := rc4.new_cipher(test_key_bytes) or {
		println(err)
		return
	}

	mut src_bytes := [9]u8{}
	// The in-place call needs a writable view of the input.
	mut src := unsafe { (&src_bytes[0]).vbytes(src_bytes.len) }
	copy(mut src, 'toencrypt')

	// src & dst same, encrypt in place
	c.xor_key_stream(mut src, src) // encrypt data

	c.reset()

	expected_bytes := [u8(0x18), 0x9a, 0x39, 0xa9, 0x1a, 0xea, 0x8a, 0xfa, 0x65]!
	// Compare the output directly against the fixed expected bytes.
	expected := unsafe { (&expected_bytes[0]).vbytes(expected_bytes.len) }
	assert src == expected
}

fn test_xor_key_stream_rejects_short_dst() {
	mut c := rc4.new_cipher(test_key_bytes)!
	mut backing := [8]u8{init: u8(0xAA)}
	mut short := unsafe { (&backing[0]).vbytes(1) }
	mut msg := ''
	defer {
		msg = recover() or { '' }
		assert msg.contains('output smaller than input')
		assert backing == [8]u8{init: u8(0xAA)}
	}
	c.xor_key_stream(mut short, [u8(1), 2, 3, 4])
}

fn test_crypto_rc4_reset_zeroes_sbox() ! {
	key_text := 'Key'
	plain_bytes := [16]u8{init: u8(`A`)}
	mut first_bytes := [16]u8{}
	mut continued_bytes := [16]u8{}
	mut after_reset_bytes := [16]u8{}

	// The three calls need independent, writable output buffers.
	key := unsafe { key_text.str.vbytes(key_text.len) }
	plain := unsafe { (&plain_bytes[0]).vbytes(plain_bytes.len) }
	mut first := unsafe { (&first_bytes[0]).vbytes(first_bytes.len) }
	mut continued := unsafe { (&continued_bytes[0]).vbytes(continued_bytes.len) }
	mut after_reset := unsafe { (&after_reset_bytes[0]).vbytes(after_reset_bytes.len) }
	mut c := rc4.new_cipher(key)!
	c.xor_key_stream(mut first, plain)

	// a second pass without a reset continues the keystream
	c.xor_key_stream(mut continued, plain)
	assert continued != first

	c.reset()

	// after a reset the s box is zeroed and i/j restart, so the cipher
	// is degenerate: this matches Go's crypto/rc4 Reset, which is
	// clear(c.s[:]) plus zeroed i and j
	c.xor_key_stream(mut after_reset, plain)
	assert after_reset != first
	assert after_reset != continued

	// with an all-zero s box the keystream is all zero, so the output is
	// the plaintext unchanged
	assert after_reset == plain
}
