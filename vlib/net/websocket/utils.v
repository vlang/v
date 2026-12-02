module websocket

import crypto.rand
import crypto.sha1
import encoding.base64
import encoding.binary
import log
import os

const default_logger = setup_default_logger()

fn setup_default_logger() &log.Log {
	mut l := &log.Log{}
	l.set_output_stream(os.stderr())
	l.set_level(.info)
	return l
}

// htonl64 converts payload length to header bits
fn htonl64(payload_len u64) []u8 {
	mut ret := []u8{len: 8}
	binary.big_endian_put_u64(mut ret, payload_len)
	return ret
}

// create_masking_key returns a new masking key to use when masking websocket messages.
// It uses the OS random source (`crypto.rand`), because the global `rand` generator
// is not thread safe, and frames can be written from several threads.
fn create_masking_key() []u8 {
	return rand.bytes(4) or { [u8(0), 0, 0, 0] }
}

// new_uuid_v4 returns a random version 4 UUID string, like `rand.uuid_v4()`,
// but it is safe to call from several threads at once (it does not use the global `rand` generator).
fn new_uuid_v4() string {
	mut b := rand.bytes(16) or { panic('websocket: no system random source: ${err}') }
	b[6] = (b[6] & 0x0f) | 0x40
	b[8] = (b[8] & 0x3f) | 0x80
	h := b.hex()
	return '${h[0..8]}-${h[8..12]}-${h[12..16]}-${h[16..20]}-${h[20..32]}'
}

// create_key_challenge_response creates a key challenge response from security key
fn create_key_challenge_response(seckey string) !string {
	if seckey.len == 0 {
		return error('unexpected seckey length zero')
	}
	guid := '258EAFA5-E914-47DA-95CA-C5AB0DC85B11'
	sha1buf := seckey + guid
	shabytes := sha1buf.bytes()
	hash := sha1.sum(shabytes)
	b64 := base64.encode(hash)
	unsafe {
		hash.free()
		shabytes.free()
	}
	return b64
}

// get_nonce creates a randomized array used in handshake process
fn get_nonce(nonce_size int) string {
	charset := '0123456789ABCDEFGHIJKLMNOPQRSTUVXYZabcdefghijklmnopqrstuvwxyz'
	bytes := rand.bytes(nonce_size) or { panic('websocket: no system random source: ${err}') }
	mut nonce := []u8{cap: nonce_size}
	for b in bytes {
		nonce << charset[int(b) % charset.len]
	}
	return nonce.bytestr()
}
