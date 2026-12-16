module quic

import crypto.aes
import encoding.hex

// quiche_client_initial_capture is the raw bytes of the very first UDP
// datagram in a real quiche handshake capture (testdata/tls13_vectors/
// quiche_p256_handshake.pcap, frame 1: client 172.18.0.3:53012 -> server
// 172.18.0.2:4433) -- a single, non-coalesced Client Initial packet, 1200
// bytes including UDP-level padding. See testdata/tls13_vectors/README.md
// for full provenance (image digest, capture date, tooling). Extracted with
// a minimal standalone pcap parser (no Wireshark dependency needed here,
// since only raw UDP payload bytes are wanted, not TLS dissection) reading
// the SAME pcap file tls13_quiche_vector_test.v's TLS-layer vectors came
// from -- this is the plan's own suggested Phase 3 test strategy ("known-
// answer tests against Phase 2's captured Initial packets"), giving
// packet_protection.v/header_protection.v a REAL independent-implementation
// packet to decrypt, not just a self-round-trip.
const quiche_client_initial_capture = 'cd0000000110a38666b5dd3bb8eb36857f2e457adaf214d7af43d3ec88a36d745b07a58c8cd29bffa3158400412083db96d220e31b0a0c77efaee5a1d1f6fa78f754c7dae50bb0c2313b2d69a6ccb42f63137431eb6d044cbcb845170e42e1c34c3d311c155ab7b0e19cc7e5b2ed5d984bb6e161ca1c898e3594d9faf092ab6214d834c0ba075a08a6854eae840f6468bdaea98ca99758c40ea933ae2cbed77cdff84a02e5648260758dcbfcb4c1f6f42345404cc893808ecd003ccf8152877a4051fe8f88f3a9f308c7b2cc0854427f1a8ed9c704840452f31d7d1dd8a2dbcd3a8f4bb51954871f69fecda9a3aee950c3345a26a3f29efb495784d487a6bbfd1264acb114820f4870e2c5149b7682d102da2daff0dbb751231f7d30c8f65ce4694c9b169a07c9975fd8ff86d9d33f204bc51eea14ea60b635399269db1ed37f7476dd6ed9a54448402c5a98a0240000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000'
const quiche_client_initial_bytes = hex.decode(quiche_client_initial_capture)!

// RFC 9001 Appendix A.1 vectors, same values already used directly against
// hkdf_expand_label in initial_secrets_test.v -- duplicated here (rather than
// referenced) because V compiles each _test.v file as its own independent
// unit alongside the module's non-test files, so top-level consts are not
// shared across sibling _test.v files.
const rfc9001_client_dcid = '8394c8f03e515708'
const rfc9001_client_quic_key = '1f369613dd76d5467730efcbe3b1a22d'
const rfc9001_client_quic_iv = 'fa044b2f42a3fd3b46fb255c'
const rfc9001_client_quic_hp = '9f50449e04a0e810283a1e9933adedd2'
const rfc9001_server_quic_key = 'cf3a5331653c364c88f0f379b6067e37'
const rfc9001_server_quic_iv = '0ac1493ca1905853b0bba03e'
const rfc9001_server_quic_hp = 'c206b8d9b9f0f37644430b490eeaa314'

// real_capture_client_hello is the exact same ClientHello handshake message
// already declared as `quiche_vector_client_hello` in
// tls13_quiche_vector_test.v (obtained there via tshark's PDML-based TLS
// dissection of this SAME pcap file) -- duplicated here under a distinct
// name for the same file-isolation reason as the RFC constants above. Using
// the identical value obtained through a completely different extraction
// path (that file: Wireshark/tshark TLS dissection; this file: a standalone
// raw pcap/UDP parser with no TLS awareness at all, see
// testdata/tls13_vectors/README.md) is itself a small independent
// cross-check that neither extraction made the same mistake.
const real_capture_client_hello = '010001070303aae46c569ed2c383818039c15f2b9b2136b22d570eac6bce08f02caa38249a32000006130113021303010000d800000010000e00000b717569635f736572766572000a00080006001d001700180010001900170268330a68712d696e7465726f7008687474702f302e39000d00140012040308040401050308050501080606010201003300260024001d00202248ca6660c73714e4fcd54feab9983b52af11f84bd65fcc3b8d36a2c4e3723c002d00020101002b000302030400390048010480007530030245460404809896800504800f42400604800f42400704800f424008024064090240640a01030b01190c000f14d7af43d3ec88a36d745b07a58c8cd29bffa31584'

// test_packet_protection_decrypts_real_quiche_client_initial_capture derives
// Initial secrets purely from this real packet's own (always-visible,
// unprotected) DCID -- exactly as a real client/server would -- then removes
// header protection and AEAD-decrypts the payload. The decrypted plaintext
// is checked for containing the EXACT ClientHello bytes this session already
// independently verified in tls13_quiche_vector_test.v (byte-for-byte,
// cross-checked there against its own transcript/signature/MAC chain) --
// proving packet_protection.v + header_protection.v correctly unprotect a
// genuine third-party-produced packet, not just data this module produced
// and consumed itself. CRYPTO/PADDING frame parsing is Phase 4's job, so
// this checks containment of the known-good bytes within the decrypted
// payload rather than re-implementing frame parsing here.
fn test_packet_protection_decrypts_real_quiche_client_initial_capture() {
	raw := quiche_client_initial_bytes

	long_header, header_len := parse_long_header(raw)!
	assert long_header.typ == .initial
	assert long_header.version == quic_v1

	// The UDP datagram (1200 bytes) is padded well past this single QUIC
	// packet's own end: `long_header.length` (the packet's own declared
	// pn+payload length) says the real packet ends far short of the
	// datagram's full size -- the rest is plain zero bytes appended outside
	// any packet, not part of the AEAD-protected payload. Feeding those
	// trailing bytes into the AEAD as if they were ciphertext (as an earlier
	// version of this test did) breaks tag verification, since the real
	// 16-byte tag would then be buried mid-buffer instead of at the end of
	// whatever's handed to unprotect_packet. Splitting a datagram at a
	// packet's own Length field is Phase 4's job (coalesce.v); this trims to
	// exactly one packet's bytes by hand since Phase 4 doesn't exist yet.
	mut packet := raw[..header_len + int(long_header.length)].clone()

	secrets := derive_initial_secrets(long_header.dcid)!
	keys := derive_packet_protection_keys(secrets.client)!

	unprotected := unprotect_packet(mut packet, header_len, .long, keys, none)!

	client_hello_bytes := hex.decode(real_capture_client_hello)!
	assert contains_subslice(unprotected.payload, client_hello_bytes)
}

// test_packet_protection_real_capture_rejects_tampered_payload flips one bit
// deep in the same real captured packet's ciphertext and confirms AEAD
// authentication fails cleanly (an error, never a panic or a silently wrong
// plaintext) -- the plan's explicitly requested negative test, run against
// genuine captured bytes rather than self-crafted ones.
fn test_packet_protection_real_capture_rejects_tampered_payload() {
	raw := quiche_client_initial_bytes
	long_header, header_len := parse_long_header(raw)!
	// Trim to exactly this one packet's own bytes -- see the sibling
	// positive-path test's comment for why the full 1200-byte UDP datagram
	// (mostly trailing zero padding outside this packet) can't be handed to
	// unprotect_packet as-is.
	mut packet := raw[..header_len + int(long_header.length)].clone()
	packet[100] ^= 0x01 // byte 100 is well inside the real ciphertext region

	secrets := derive_initial_secrets(long_header.dcid)!
	keys := derive_packet_protection_keys(secrets.client)!

	unprotect_packet(mut packet, header_len, .long, keys, none) or { return }
	assert false, 'expected AEAD authentication to fail on tampered ciphertext'
}

const packet_test_payload = []u8{len: 50, init: u8(index)}

const packet_test_initial_header = QuicLongHeader{
	dcid:    hex.decode(rfc9001_client_dcid)!
	scid:    hex.decode('0102030405060708')!
	typ:     .initial
	version: quic_v1
}

const packet_test_secrets = derive_initial_secrets(packet_test_initial_header.dcid)!
const packet_test_client_keys = derive_packet_protection_keys(packet_test_secrets.client)!
const packet_test_server_keys = derive_packet_protection_keys(packet_test_secrets.server)!

// Check the keys used by the synthetic packet tests against RFC 9001 Appendix A.1.
fn test_derive_packet_protection_keys_matches_rfc9001_initial_vectors() {
	client_keys := packet_test_client_keys
	assert client_keys.key == hex.decode(rfc9001_client_quic_key)!
	assert client_keys.iv == hex.decode(rfc9001_client_quic_iv)!
	assert client_keys.hp == hex.decode(rfc9001_client_quic_hp)!

	server_keys := packet_test_server_keys
	assert server_keys.key == hex.decode(rfc9001_server_quic_key)!
	assert server_keys.iv == hex.decode(rfc9001_server_quic_iv)!
	assert server_keys.hp == hex.decode(rfc9001_server_quic_hp)!
}

fn append_packet_number(mut header []u8, full_pn u64, pn_length int) {
	for i in 0 .. pn_length {
		shift := u32((pn_length - 1 - i) * 8)
		header << u8(full_pn >> shift)
	}
}

fn contains_subslice(haystack []u8, needle []u8) bool {
	if needle.len == 0 {
		return true
	}
	if needle.len > haystack.len {
		return false
	}
	for i in 0 .. haystack.len - needle.len + 1 {
		mut matched := true
		for j in 0 .. needle.len {
			if haystack[i + j] != needle[j] {
				matched = false
				break
			}
		}
		if matched {
			return true
		}
	}
	return false
}

fn test_protect_packet_then_unprotect_packet_round_trips_long_header_all_pn_lengths() {
	keys := packet_test_client_keys
	payload := packet_test_payload

	// (pn_length, packet_number) pairs, each packet number sized to fit
	// exactly within its paired encoded length so the round trip's decoded
	// value (with largest_pn: none, i.e. "first packet in this space") is
	// exactly recoverable without truncation ambiguity.
	cases := [[u64(1), 200]!, [u64(2), 50000]!, [u64(3), 12_000_000]!, [u64(4), 3_000_000_000]!]!

	for c in cases {
		pn_length := int(c[0])
		packet_number := c[1]

		h := QuicLongHeader{
			...packet_test_initial_header
			length: u64(pn_length) + u64(payload.len) + 16 // + AEAD tag
		}
		mut header := encode_long_header(h, 0, u8(pn_length - 1))!
		append_packet_number(mut header, packet_number, pn_length)
		pn_offset := header.len - pn_length

		mut packet := protect_packet(header, .long, packet_number, pn_length, payload, keys)!
		unprotected := unprotect_packet(mut packet, pn_offset, .long, keys, none)!
		assert unprotected.header == header
		assert unprotected.packet_number == packet_number
		assert unprotected.payload == payload
	}
}

fn test_encrypt_packet_payload_rejects_iv_shorter_than_a_packet_number() {
	// QuicPacketProtectionKeys's fields are public and externally
	// constructible (not only ever produced by derive_packet_protection_keys),
	// so a malformed `iv` must fail cleanly here rather than let
	// packet_protection_nonce index out of bounds trying to XOR a full
	// 8-byte packet number into fewer than 8 bytes of IV.
	keys := QuicPacketProtectionKeys{
		key: []u8{len: 16}
		iv:  []u8{len: 4}
		hp:  []u8{len: 16}
	}
	encrypt_packet_payload(keys, 1, []u8{len: 8}, []u8{len: 10}) or {
		assert err.msg().contains('IV')
		return
	}
	assert false, 'expected a too-short IV to be rejected'
}

fn test_protect_packet_then_unprotect_packet_round_trips_short_header() {
	keys := packet_test_server_keys
	payload := packet_test_payload[..40]
	pn_length := 2
	packet_number := u64(12345)

	mut header := []u8{cap: 1 + packet_test_initial_header.dcid.len + pn_length}
	header << u8(0x40 | (pn_length - 1))
	header << packet_test_initial_header.dcid
	append_packet_number(mut header, packet_number, pn_length)
	pn_offset := header.len - pn_length

	mut packet := protect_packet(header, .short, packet_number, pn_length, payload, keys)!
	// Independently computed with Node.js AES-128-GCM and AES-128-ECB using the
	// RFC 9001 A.1 server keys, packet number 12345 and payload bytes 0 through 39.
	expected := hex.decode('5e8394c8f03e515708ff338aa3b1854e1190b17d1a67e07fbe418c1a3dfbb24a573c' +
		'aa9532e21682dcafdad3539b037eaf128df64b4604e845224bbf7b15082151d4c1')!
	assert packet == expected
	unprotected := unprotect_packet(mut packet, pn_offset, .short, keys, none)!
	assert unprotected.header == header
	assert unprotected.packet_number == packet_number
	assert unprotected.payload == payload
}

fn test_unprotect_packet_rejects_tampered_ciphertext() {
	keys := packet_test_client_keys
	payload := packet_test_payload
	pn_length := 2
	packet_number := u64(7)

	h := QuicLongHeader{
		...packet_test_initial_header
		length: u64(pn_length) + u64(payload.len) + 16
	}
	mut header := encode_long_header(h, 0, u8(pn_length - 1))!
	append_packet_number(mut header, packet_number, pn_length)
	pn_offset := header.len - pn_length

	mut packet := protect_packet(header, .long, packet_number, pn_length, payload, keys)!
	packet[packet.len - 1] ^= 0x01 // flip a bit inside the AEAD tag itself

	unprotect_packet(mut packet, pn_offset, .long, keys, none) or { return }
	assert false, 'expected AEAD authentication to fail on tampered ciphertext'
}

fn test_unprotect_packet_rejects_wrong_direction_keys() {
	client_keys := packet_test_client_keys
	wrong_keys := packet_test_server_keys
	payload := packet_test_payload
	pn_length := 2
	packet_number := u64(9)

	h := QuicLongHeader{
		...packet_test_initial_header
		length: u64(pn_length) + u64(payload.len) + 16
	}
	mut header := encode_long_header(h, 0, u8(pn_length - 1))!
	append_packet_number(mut header, packet_number, pn_length)
	pn_offset := header.len - pn_length

	mut packet := protect_packet(header, .long, packet_number, pn_length, payload, client_keys)!
	unprotect_packet(mut packet, pn_offset, .long, wrong_keys, none) or { return }
	assert false, 'expected decryption with the wrong direction keys to fail'
}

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

fn packet_crypto_test_bytes(n int, seed int) []u8 {
	return []u8{len: n, init: u8((index * 31 + seed) & 0xff)}
}

// The mbedTLS-backed seal must be byte-for-byte identical to crypto.aes's
// AES-GCM (the implementation it replaces) at every payload size boundary.
fn test_aes128_gcm_seal_matches_crypto_aes() {
	key := packet_crypto_test_bytes(16, 1)
	nonce := packet_crypto_test_bytes(12, 2)
	reference := aes.new_aes_gcm(key)!
	sizes := [0, 1, 15, 16, 17, 31, 32, 33, 1150, 1200]!
	aad_lengths := [0, 1, 20, 64]!
	payload := packet_crypto_test_bytes(sizes[sizes.len - 1], 3)
	associated_data := packet_crypto_test_bytes(aad_lengths[aad_lengths.len - 1], 4)
	for size in sizes {
		plaintext := payload[..size]
		for aad_len in aad_lengths {
			aad := associated_data[..aad_len]
			want := reference.encrypt(plaintext, nonce, aad)!
			got := aes128_gcm_seal(key, nonce, aad, plaintext)!
			assert got == want, 'size=${size} aad=${aad_len}'
			opened := aes128_gcm_open(key, nonce, aad, got)!
			assert opened == plaintext, 'round trip size=${size} aad=${aad_len}'
		}
	}
}

fn test_aes128_gcm_open_rejects_any_modification() {
	key := packet_crypto_test_bytes(16, 5)
	nonce := packet_crypto_test_bytes(12, 6)
	aad := packet_crypto_test_bytes(20, 7)
	sealed := aes128_gcm_seal(key, nonce, aad, packet_crypto_test_bytes(100, 8))!
	// A flipped bit in the ciphertext body, and one in the tag.
	mut tampered := sealed.clone()
	positions := [0, 50, sealed.len - 1]!
	for i in positions {
		tampered[i] ^= 0x01
		if _ := aes128_gcm_open(key, nonce, aad, tampered) {
			assert false, 'accepted a ciphertext modified at byte ${i}'
		}
		tampered[i] = sealed[i]
	}
	mut other_aad := aad.clone()
	other_aad[0] ^= 0x80
	if _ := aes128_gcm_open(key, nonce, other_aad, sealed) {
		assert false, 'accepted mismatched associated data'
	}
	if _ := aes128_gcm_open(key, nonce, aad, sealed[..15]) {
		assert false, 'accepted a ciphertext shorter than its tag'
	}
	if _ := aes128_gcm_seal(key[..15], nonce, aad, []u8{}) {
		assert false, 'accepted a 15-byte key'
	}
}

// Header protection's single-block AES must match crypto.aes's block cipher.
fn test_aes128_encrypt_block_matches_crypto_aes() {
	mut want := []u8{len: 16}
	for seed in 0 .. 8 {
		key := packet_crypto_test_bytes(16, seed)
		block := packet_crypto_test_bytes(16, seed + 100)
		reference := aes.new_cipher(key)!
		reference.encrypt(mut want, block)
		assert aes128_encrypt_block(key, block)! == want, 'seed=${seed}'
	}
	if _ := aes128_encrypt_block([]u8{len: 16}, []u8{len: 15}) {
		assert false, 'accepted a 15-byte block'
	}
}
