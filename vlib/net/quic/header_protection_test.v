module quic

import encoding.hex

// RFC 9001 Appendix A.1 test inputs.
const client_hp_key = hex.decode('9f50449e04a0e810283a1e9933adedd2')!
const server_hp_key = hex.decode('c206b8d9b9f0f37644430b490eeaa314')!
const test_dcid = hex.decode('8394c8f03e515708')!

// Initial with no reserved bits and a one-byte packet number.
const long_header_prefix = [u8(0xc0), 0xaa, 0xbb, 0xcc, 0xdd]
const long_header_packet = make_long_header_packet()

fn make_long_header_packet() []u8 {
	payload := []u8{len: 32, init: 0x11}
	mut packet := []u8{cap: long_header_prefix.len + 1 + payload.len}
	packet << long_header_prefix
	packet << u8(0x99)
	packet << payload
	return packet
}

fn test_protect_header_then_unprotect_header_round_trips_long_header_all_pn_lengths() {
	header_bytes := [u8(0xde), 0xad, 0xbe, 0xef] // stand-in for the version/dcid/scid/length bytes
	// The sample is sixteen 0x43 bytes for every packet number length.
	// Expected protected bytes were calculated independently with OpenSSL AES-128-ECB.
	payload := []u8{len: 32, init: 0x43}
	protected_pn := [u8(0xc7), 0xb8, 0x21, 0xfb]!
	mut packet := []u8{cap: 1 + header_bytes.len + 4 + payload.len}
	mut original := []u8{cap: packet.cap}
	for pn_length in 1 .. 5 {
		packet.clear()
		packet << u8(0xc0 | (pn_length - 1)) // long header, Initial type; low bits carry pn_length-1
		packet << header_bytes
		pn_offset := packet.len
		for i in 0 .. pn_length {
			packet << u8(0x10 + i) // arbitrary plaintext packet-number bytes
		}
		packet << payload // stand-in AEAD ciphertext (>= 4+16 bytes past pn_offset)
		original.clear()
		original << packet

		protect_header(mut packet, pn_offset, pn_length, client_hp_key, .long)!
		assert packet[0] == original[0] ^ 0x0e
		assert packet[1..pn_offset] == header_bytes
		assert packet[pn_offset + pn_length..] == payload
		for i in 0 .. pn_length {
			assert packet[pn_offset + i] == protected_pn[i]
		}
		recovered_pn_length := unprotect_header(mut packet, pn_offset, client_hp_key, .long)!
		assert recovered_pn_length == pn_length
		assert packet == original
	}
}

fn test_protect_header_then_unprotect_header_round_trips_short_header_all_pn_lengths() {
	// The sample is sixteen 0x79 bytes for every packet number length.
	// Expected protected bytes were calculated independently with OpenSSL AES-128-ECB.
	payload := []u8{len: 32, init: 0x79}
	protected_pn := [u8(0x22), 0xb9, 0xb4, 0x8a]!
	mut packet := []u8{cap: 1 + test_dcid.len + 4 + payload.len}
	mut original := []u8{cap: packet.cap}
	for pn_length in 1 .. 5 {
		packet.clear()
		packet << u8(0x40 | (pn_length - 1)) // short header; fixed bit set, form bit clear
		packet << test_dcid
		pn_offset := packet.len
		for i in 0 .. pn_length {
			packet << u8(0x20 + i)
		}
		packet << payload
		original.clear()
		original << packet

		protect_header(mut packet, pn_offset, pn_length, server_hp_key, .short)!
		assert packet[0] == original[0] ^ 0x1a
		assert packet[1..pn_offset] == test_dcid
		assert packet[pn_offset + pn_length..] == payload
		for i in 0 .. pn_length {
			assert packet[pn_offset + i] == protected_pn[i]
		}
		recovered_pn_length := unprotect_header(mut packet, pn_offset, server_hp_key, .short)!
		assert recovered_pn_length == pn_length
		assert packet == original
	}
}

fn test_protect_header_only_touches_declared_bits() {
	// Header protection for a long header must only ever touch the low 4
	// bits of the first byte (reserved + pn-length) -- never the header
	// form, fixed, or long-header-type bits (top 4 bits), which are always
	// sent in the clear.
	mut packet := long_header_packet.clone()
	pn_offset := long_header_prefix.len

	protect_header(mut packet, pn_offset, 1, client_hp_key, .long)!
	assert packet[0] & 0xf0 == 0xc0
}

fn test_protect_header_rejects_invalid_pn_length() {
	mut packet := []u8{len: 64}
	protect_header(mut packet, 5, 0, client_hp_key, .long) or {
		assert err.msg().contains('invalid packet number length')
		return
	}
	assert false, 'expected an error for pn_length 0'
}

fn test_protect_header_rejects_pn_length_over_four() {
	mut packet := []u8{len: 64}
	protect_header(mut packet, 5, 5, client_hp_key, .long) or {
		assert err.msg().contains('invalid packet number length')
		return
	}
	assert false, 'expected an error for pn_length 5'
}

fn test_protect_header_rejects_packet_too_short_to_sample() {
	// pn_offset=5, pn_length=2, but only 10 bytes total: not enough room for
	// the mandatory 4+16-byte sample window past pn_offset.
	mut packet := []u8{len: 10}
	protect_header(mut packet, 5, 2, client_hp_key, .long) or {
		assert err.msg().contains('too short')
		return
	}
	assert false, 'expected an error for a too-short packet'
}

fn test_unprotect_header_rejects_packet_too_short_to_sample() {
	mut packet := []u8{len: 10}
	unprotect_header(mut packet, 5, client_hp_key, .long) or {
		assert err.msg().contains('too short')
		return
	}
	assert false, 'expected an error for a too-short packet'
}

fn test_unprotect_header_rejects_non_zero_reserved_bits_long_header() {
	mut packet := long_header_packet.clone()
	pn_offset := long_header_prefix.len

	protect_header(mut packet, pn_offset, 1, client_hp_key, .long)!
	// Flip one of the two reserved-bit positions (0x0c) directly on the
	// still-protected byte -- XOR commutes, so this has the same effect as
	// if the ORIGINAL plaintext packet had carried a non-zero reserved bit
	// (RFC 9000 §17.2 requires senders always zero these; a receiver seeing
	// a non-zero value after unmasking must treat it as PROTOCOL_VIOLATION,
	// not accept the packet).
	packet[0] ^= 0x04

	unprotect_header(mut packet, pn_offset, client_hp_key, .long) or {
		assert err.msg().contains('reserved bits')
		return
	}
	assert false, 'expected non-zero reserved bits to be rejected'
}

fn test_unprotect_header_rejects_non_zero_reserved_bits_short_header() {
	mut packet := []u8{cap: 1 + test_dcid.len + 1 + 32}
	packet << u8(0x40) // short header, reserved=00, key_phase=0, pn_length_bits=0
	packet << test_dcid
	pn_offset := packet.len
	packet << u8(0x22)
	payload := []u8{len: 32, init: 0x33}
	packet << payload

	protect_header(mut packet, pn_offset, 1, server_hp_key, .short)!
	packet[0] ^= 0x08 // one of the short-header reserved bits (0x18)

	unprotect_header(mut packet, pn_offset, server_hp_key, .short) or {
		assert err.msg().contains('reserved bits')
		return
	}
	assert false, 'expected non-zero reserved bits to be rejected'
}

fn test_header_protection_mask_rejects_wrong_key_length() {
	mut packet := []u8{len: 64}
	protect_header(mut packet, 0, 1, []u8{len: 32}, .long) or {
		assert err.msg().contains('16 bytes')
		return
	}
	assert false, 'expected an error for a non-16-byte header protection key'
}
