// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module age

import crypto.hkdf
import crypto.rand
import crypto.sha256
import x.crypto.chacha20
import x.crypto.chacha20poly1305

// stream_chunk_size is the plaintext size of a STREAM chunk: 64 KiB.
const stream_chunk_size = 64 * 1024

// stream_tag_size is the Poly1305 tag size appended to every STREAM chunk.
const stream_tag_size = 16

// payload_nonce_size is the size of the random payload nonce.
const payload_nonce_size = 16

// payload_label is the HKDF info string used to derive the payload key.
const payload_label = 'payload'

// stream_nonce builds the 12-byte STREAM nonce from an 11-byte big-endian
// chunk counter and the final-chunk flag.
fn stream_nonce(counter u64, last bool) []u8 {
	mut nonce := []u8{len: 12}
	mut c := counter
	for i := 10; i >= 0; i-- {
		nonce[i] = u8(c & 0xff)
		c >>= 8
	}
	if last {
		nonce[11] = 1
	}
	return nonce
}

// encrypt_payload encrypts plaintext with the STREAM construction, prefixed
// by a fresh 16-byte nonce.
fn encrypt_payload(plaintext []u8, file_key []u8) ![]u8 {
	nonce := rand.bytes(payload_nonce_size)!
	payload_key := hkdf.key(sha256.new, file_key, nonce, payload_label, 32)!
	mut out := nonce.clone()
	mut pos := 0
	mut counter := u64(0)
	for {
		remaining := plaintext.len - pos
		if remaining <= stream_chunk_size {
			out << chacha20poly1305.encrypt(plaintext[pos..], payload_key, stream_nonce(counter,
				true), []u8{}, chacha20.Options{})!
			return out
		}
		out << chacha20poly1305.encrypt(plaintext[pos..pos + stream_chunk_size], payload_key,
			stream_nonce(counter, false), []u8{}, chacha20.Options{})!
		pos += stream_chunk_size
		counter++
	}
	return payload_error('unreachable')
}

// decrypt_payload decrypts a STREAM payload, which starts with the 16-byte
// nonce. It requires exactly one final chunk and rejects trailing data.
fn decrypt_payload(payload []u8, file_key []u8) ![]u8 {
	if payload.len < payload_nonce_size {
		return header_error('truncated payload nonce')
	}
	nonce := payload[..payload_nonce_size]
	payload_key := hkdf.key(sha256.new, file_key, nonce, payload_label, 32)!
	mut out := []u8{}
	mut pos := payload_nonce_size
	mut counter := u64(0)
	for {
		remaining := payload.len - pos
		if remaining == 0 {
			return payload_error('missing final chunk')
		}
		last := remaining <= stream_chunk_size + stream_tag_size
		chunk_len := if last { remaining } else { stream_chunk_size + stream_tag_size }
		chunk := chacha20poly1305.decrypt(payload[pos..pos + chunk_len], payload_key, stream_nonce(counter,
			last), []u8{}, chacha20.Options{}) or {
			return payload_error('chunk authentication failed')
		}
		if last {
			if chunk.len == 0 && out.len != 0 {
				return payload_error('final chunk is empty before the end of the payload')
			}
			out << chunk
			pos += chunk_len
			if pos != payload.len {
				return payload_error('trailing data after the final chunk')
			}
			return out
		}
		out << chunk
		pos += chunk_len
		counter++
	}
	return payload_error('unreachable')
}
