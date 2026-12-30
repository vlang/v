// vtest build: !sanitize-memory-clang
module quic

import encoding.hex
import crypto.ecdsa

// RFC 8448 §3's own ClientHello contains sub-structures that are wire-
// identical to what this file's encoders must produce for the SAME
// extension with the SAME input, even though RFC 8448's overall
// ClientHello differs from ours (x25519 instead of P-256, no QUIC
// extension, a different signature_algorithms/supported_groups list) --
// these two are exact, real, independently-sourced cross-checks, not
// self-referential round trips.
const rfc8448_supported_versions_extension = '002b0003020304'
const rfc8448_server_name_extension_hostname_server = '0000000b0009000006736572766572'

fn test_encode_supported_versions_extension_matches_rfc8448_vector() {
	got := encode_supported_versions_extension()!
	assert got == hex.decode(rfc8448_supported_versions_extension)!
}

fn test_encode_server_name_extension_matches_rfc8448_vector() {
	got := encode_server_name_extension('server')!
	assert got == hex.decode(rfc8448_server_name_extension_hostname_server)!
}

fn test_encode_server_name_extension_rejects_empty_hostname() {
	encode_server_name_extension('') or {
		assert err.msg().contains('out of range')
		return
	}
	assert false, 'expected an error for an empty hostname'
}

// test_encode_server_name_extension_rejects_hostname_near_65535_bound is a
// regression test for a Codex finding (vlang/v#27680
// pullrequestreview-4806500473): the bound only checked
// `name_bytes.len > 0xffff`, ignoring that a hostname entry (NameType(1) +
// length(2) + name_bytes) is ITSELF wrapped in the ServerNameList's own
// length(2) prefix -- 5 bytes of combined overhead that must fit in the
// SAME u16 space as `data` overall (enforced generically by
// encode_extension). Empirically, encode_extension's own generic guard
// already rejected every value this loose bound let through (so no
// malformed ClientHello was ever actually producible), but with a
// misattributed "extension data too large" message instead of naming the
// hostname; this fix makes the bound and the message correct at the right
// layer.
fn test_encode_server_name_extension_rejects_hostname_near_65535_bound() {
	encode_server_name_extension('a'.repeat(65531)) or {
		assert err.msg().contains('out of range')
		return
	}
	assert false, 'expected an error for a hostname whose entry would overflow the available u16 space'
}

fn test_encode_server_name_extension_accepts_boundary_hostname_length() {
	// 65530 is the largest hostname length that still leaves room for the
	// 5 bytes of combined NameType/length/ServerNameList-length overhead
	// under the u16 space encode_extension's own `data` is limited to:
	// server_name.len = 3+65530 = 65533, data.len = 2+65533 = 65535 (fits
	// exactly).
	got := encode_server_name_extension('a'.repeat(65530))!
	declared_len := (u32(got[4]) << 8) | u32(got[5])
	assert declared_len == u32(65533)
	assert got.len - 6 == 65533
}

fn test_encode_supported_groups_extension_wire_format() {
	got := encode_supported_groups_extension()!
	// type=000a, ext_data_len=0004, named_group_list_len=0002, secp256r1=0017
	expected := [u8(0x00), 0x0a, 0x00, 0x04, 0x00, 0x02, 0x00, 0x17]
	assert got == expected
}

fn test_encode_signature_algorithms_extension_wire_format() {
	got := encode_signature_algorithms_extension()!
	// type=000d, ext_data_len=000a (2+8), list_len=0008 (4 schemes x 2 bytes)
	expected := [u8(0x00), 0x0d, 0x00, 0x0a, 0x00, 0x08, 0x04, 0x03, 0x08, 0x04, 0x08, 0x05, 0x08,
		0x06]
	assert got == expected
}

// test_encode_signature_algorithms_cert_extension_wire_format is a
// regression test for a Codex finding (vlang/v#27680
// pullrequestreview-4791164664): the ClientHello never advertised
// signature_algorithms_cert, so a server whose certificate chain is signed
// with a common RSA-PKCS1v1.5 algorithm (still very common among real-world
// CAs) had no matching entry to select against and could refuse the chain
// entirely, even though this client's own certificate-chain verification
// (mbedTLS's generic X.509 verifier) already supports validating such
// signatures -- CertificateVerify itself (signature_algorithms, unchanged)
// stays strict and never accepts RSA-PKCS1v1.5.
fn test_encode_signature_algorithms_cert_extension_wire_format() {
	got := encode_signature_algorithms_cert_extension()!
	// type=0032 (IANA registry value 50), ext_data_len=0014 (2+18),
	// list_len=0012 (9 schemes x 2 bytes): ecdsa_secp256r1_sha256,
	// ecdsa_secp384r1_sha384, ecdsa_secp521r1_sha512 (the latter two added
	// for a Codex finding, vlang/v#27680 pullrequestreview-4806500473),
	// rsa_pss_rsae_sha256/384/512, rsa_pkcs1_sha256/384/512.
	expected := [u8(0x00), 0x32, 0x00, 0x14, 0x00, 0x12, 0x04, 0x03, 0x05, 0x03, 0x06, 0x03, 0x08,
		0x04, 0x08, 0x05, 0x08, 0x06, 0x04, 0x01, 0x05, 0x01, 0x06, 0x01]
	assert got == expected
}

fn test_encode_key_share_extension_wire_format() {
	key_exchange := []u8{len: 65, init: 0x42}
	got := encode_key_share_extension(named_group_secp256r1, key_exchange)!
	// entry = group(2) + key_exchange_len(2) + key_exchange(65) = 69 = 0x45.
	// data = client_shares_len_prefix(2) + entry(69) = 71 = 0x47.
	expected_header := [u8(0x00), 0x33, 0x00, 0x47, 0x00, 0x45, 0x00, 0x17, 0x00, 0x41]
	assert got[0..4] == expected_header[0..4]
	assert got[4..6] == expected_header[4..6]
	assert got[6..8] == expected_header[6..8]
	assert got[8..10] == expected_header[8..10]
	assert got[10..].len == 65
	assert got[10..] == key_exchange
}

fn test_encode_key_share_extension_rejects_empty_key_exchange() {
	encode_key_share_extension(named_group_secp256r1, []u8{}) or {
		assert err.msg().contains('out of range')
		return
	}
	assert false, 'expected an error for an empty key_exchange'
}

fn test_encode_quic_transport_parameters_extension_wraps_inner_encoding() {
	params := QuicTransportParameters{
		max_idle_timeout: 30000
	}
	inner := encode_transport_parameters(params)!
	got := encode_quic_transport_parameters_extension(params)!
	expected_header := [u8(0x00), 0x39, u8(inner.len >> 8), u8(inner.len)]
	assert got[0..2] == expected_header[0..2]
	assert got[2..4] == expected_header[2..4]
	assert got[4..] == inner
}

const client_hello_defaults = ClientHelloParams{
	random:           []u8{len: 32}
	server_name:      'example.com'
	ecdhe_public_key: []u8{len: 65, init: 0x04}
}
const client_hello_scid = [u8(1), 2, 3, 4]
const server_cid = [u8(1), 2, 3]
const server_reset_token = []u8{len: 16}
const h3_protocols = ['h3']

fn test_build_client_hello_rejects_wrong_random_length() {
	build_client_hello(ClientHelloParams{
		random: client_hello_defaults.random[..31]
	}) or {
		assert err.msg().contains('32 bytes')
		return
	}
	assert false, 'expected an error for a random value that is not 32 bytes'
}

// test_build_client_hello_rejects_empty_alpn_protocols is a regression test
// for a Codex finding (vlang/v#27680 pullrequestreview-4781706846): the
// ClientHello never advertised ALPN at all, so a real HTTP/3 server would
// terminate the handshake with no_application_protocol. RFC 9001 §8.1 makes
// ALPN mandatory for QUIC (no fallback protocol-negotiation mechanism), so
// an empty offered-protocols list must be rejected here rather than
// silently producing an ALPN-less ClientHello.
fn test_build_client_hello_rejects_empty_alpn_protocols() {
	build_client_hello(client_hello_defaults) or {
		assert err.msg().contains('ALPN')
		return
	}
	assert false, 'expected an error for an empty ALPN protocol list'
}

// test_build_client_hello_rejects_duplicate_alpn_protocols: RFC 7301 itself
// has no uniqueness requirement for ProtocolNameList entries (checked
// directly against §3.1's text, Codex P2 on vlang/v#27680
// pullrequestreview-4822597219, correctly refuted as an RFC violation at the
// time), but a maintainer requested rejecting duplicates anyway as hygiene
// (discussion_r3690498809): a repeated entry wastes wire bytes for no
// negotiation benefit, since the server can select at most one match no
// matter how many times it appears.
fn test_build_client_hello_rejects_duplicate_alpn_protocols() {
	build_client_hello(ClientHelloParams{
		...client_hello_defaults
		alpn_protocols:       ['h3', 'h3']
		transport_parameters: QuicTransportParameters{
			initial_source_connection_id: client_hello_scid
		}
	}) or {
		assert err.msg().contains('duplicate')
		return
	}
	assert false, 'expected an error for a duplicate ALPN protocol entry'
}

// test_build_client_hello_accepts_distinct_alpn_protocols is the sibling
// positive case: multiple DISTINCT protocol names must still succeed
// unaffected by the duplicate check above.
fn test_build_client_hello_accepts_distinct_alpn_protocols() {
	client_hello := build_client_hello(ClientHelloParams{
		...client_hello_defaults
		alpn_protocols:       ['h3', 'http/1.1']
		transport_parameters: QuicTransportParameters{
			initial_source_connection_id: client_hello_scid
		}
	})!
	assert client_hello.len > 0
}

// test_build_client_hello_rejects_missing_initial_source_connection_id is a
// regression test for a gap this session's QUIC conformance-matrix audit
// found (not a Codex report): build_client_hello validated that four
// server-only transport parameters were ABSENT from the client's own
// ClientHello, but never validated that initial_source_connection_id --
// mandatory on BOTH sides per RFC 9000 §7.3 -- was actually PRESENT. Every
// ClientHello this code could produce omitted it, which a conforming server
// MUST treat as TRANSPORT_PARAMETER_ERROR.
fn test_build_client_hello_rejects_missing_initial_source_connection_id() {
	build_client_hello(ClientHelloParams{
		...client_hello_defaults
		alpn_protocols: h3_protocols
	}) or {
		assert err.msg().contains('initial_source_connection_id')
		return
	}
	assert false, 'expected an error for a ClientHello missing initial_source_connection_id'
}

fn test_build_client_hello_rejects_original_destination_connection_id() {
	p := ClientHelloParams{
		...client_hello_defaults
		alpn_protocols:       h3_protocols
		transport_parameters: QuicTransportParameters{
			initial_source_connection_id:       client_hello_scid
			original_destination_connection_id: server_cid
		}
	}
	build_client_hello(p) or {
		assert err.msg().contains('original_destination_connection_id')
		return
	}
	assert false, 'expected an error for a client-side original_destination_connection_id'
}

fn test_build_client_hello_rejects_stateless_reset_token() {
	p := ClientHelloParams{
		...client_hello_defaults
		alpn_protocols:       h3_protocols
		transport_parameters: QuicTransportParameters{
			initial_source_connection_id: client_hello_scid
			stateless_reset_token:        server_reset_token
		}
	}
	build_client_hello(p) or {
		assert err.msg().contains('stateless_reset_token')
		return
	}
	assert false, 'expected an error for a client-side stateless_reset_token'
}

fn test_build_client_hello_rejects_preferred_address() {
	p := ClientHelloParams{
		...client_hello_defaults
		alpn_protocols:       h3_protocols
		transport_parameters: QuicTransportParameters{
			initial_source_connection_id: client_hello_scid
			preferred_address:            PreferredAddress{
				connection_id:         server_cid
				stateless_reset_token: server_reset_token
			}
		}
	}
	build_client_hello(p) or {
		assert err.msg().contains('preferred_address')
		return
	}
	assert false, 'expected an error for a client-side preferred_address'
}

fn test_build_client_hello_rejects_retry_source_connection_id() {
	p := ClientHelloParams{
		...client_hello_defaults
		alpn_protocols:       h3_protocols
		transport_parameters: QuicTransportParameters{
			initial_source_connection_id: client_hello_scid
			retry_source_connection_id:   server_cid
		}
	}
	build_client_hello(p) or {
		assert err.msg().contains('retry_source_connection_id')
		return
	}
	assert false, 'expected an error for a client-side retry_source_connection_id'
}

// test_build_client_hello_structure parses the encoded message back apart
// by hand (there is no production ClientHello parser -- a client never
// needs to parse its own message) and checks every field against RFC
// 8446 §4.1.2, including extension order and the encoded key share.
fn test_build_client_hello_structure() {
	// The uncompressed P-256 generator is a valid, deterministic key share.
	ecdhe_public_key := hex.decode('04' +
		'6b17d1f2e12c4247f8bce6e563a440f277037d812deb33a0f4a13945d898c296' +
		'4fe342e2fe1a7f9b8ee7eb4a7c0f9e162bce33576b315ececbb6406837bf51f5')!
	random := []u8{len: 32, init: 0xab}

	params := ClientHelloParams{
		random:               random
		server_name:          'example.com'
		ecdhe_public_key:     ecdhe_public_key
		alpn_protocols:       h3_protocols
		transport_parameters: QuicTransportParameters{
			initial_source_connection_id: client_hello_scid
		}
	}
	encoded := build_client_hello(params)!

	msg, consumed := parse_handshake_message(encoded)!
	assert consumed == encoded.len
	assert msg.typ == .client_hello

	body := msg.body
	mut cursor := 0
	assert body[cursor] == 0x03 && body[cursor + 1] == 0x03 // legacy_version

	cursor += 2
	assert body[cursor..cursor + 32] == random
	cursor += 32
	session_id_len := int(body[cursor])
	assert session_id_len == 0
	cursor += 1 + session_id_len
	cipher_suites_len := int((u32(body[cursor]) << 8) | u32(body[cursor + 1]))
	assert cipher_suites_len == 2
	cursor += 2
	assert body[cursor] == 0x13 && body[cursor + 1] == 0x01 // TLS_AES_128_GCM_SHA256

	cursor += cipher_suites_len
	compression_len := int(body[cursor])
	assert compression_len == 1
	cursor += 1
	assert body[cursor] == 0
	cursor += compression_len
	extensions_len := int((u32(body[cursor]) << 8) | u32(body[cursor + 1]))
	cursor += 2
	assert cursor + extensions_len == body.len

	expected_types := [
		ext_server_name,
		ext_supported_versions,
		ext_supported_groups,
		ext_signature_algorithms,
		ext_signature_algorithms_cert,
		ext_alpn,
		ext_key_share,
		ext_quic_transport_parameters,
	]
	mut seen_types := []u16{cap: expected_types.len}
	mut alpn_data := []u8{}
	mut ext_cursor := cursor
	for ext_cursor < body.len {
		typ := (u16(body[ext_cursor]) << 8) | u16(body[ext_cursor + 1])
		length := int((u32(body[ext_cursor + 2]) << 8) | u32(body[ext_cursor + 3]))
		if typ == ext_alpn {
			alpn_data = body[ext_cursor + 4..ext_cursor + 4 + length].clone()
		} else if typ == ext_key_share {
			// Vector length, secp256r1 group, and public key length.
			share := body[ext_cursor + 4..ext_cursor + 4 + length]
			assert share[..6] == [u8(0), 69, 0, 23, 0, 65]
			assert share[6..] == ecdhe_public_key
		}
		ext_cursor += 4 + length
		seen_types << typ
	}
	assert ext_cursor == body.len
	assert seen_types == expected_types

	// RFC 7301 §3.1 ProtocolNameList: 2-byte list length, then a 1-byte
	// length + bytes per protocol name -- verify the wire bytes, not just
	// that SOME data is present under the right extension type.
	assert alpn_data.len == 5
	list_len := (u32(alpn_data[0]) << 8) | u32(alpn_data[1])
	assert list_len == 3
	assert alpn_data[2] == 2 // protocol name length

	assert alpn_data[3] == `h` && alpn_data[4] == `3`
}

// parse_client_hello / decode_alpn_offer (Phase 13a, server-role parsing).
// Round-tripped through this same file's own build_client_hello -- the
// perfect pair, same discipline as every other build/parse cross-check in
// this module.

fn test_parse_client_hello_round_trips_through_build_client_hello() {
	generated_pub_key, priv_key := ecdsa.generate_key()!
	pub_key := priv_key.public_key()!
	ecdhe_public_key := pub_key.uncompressed_bytes()!
	// The mbedTLS-backed keys own C allocations that the GC does not track.
	generated_pub_key.free()
	pub_key.free()
	priv_key.free()

	tp := QuicTransportParameters{
		initial_source_connection_id: []u8{len: 8, init: 0xcc}
	}
	msg := build_client_hello(
		random:               []u8{len: 32, init: 0x22}
		server_name:          'example.com'
		ecdhe_public_key:     ecdhe_public_key
		transport_parameters: tp
		alpn_protocols:       ['h3', 'h3-29']
	)!
	parsed_msg, consumed := parse_handshake_message(msg)!
	assert consumed == msg.len
	assert parsed_msg.typ == .client_hello

	result := parse_client_hello(parsed_msg.body)!
	assert result.random == []u8{len: 32, init: 0x22}
	assert result.cipher_suites == [cipher_suite_tls_aes_128_gcm_sha256]

	ks_ext := find_extension(result.extensions, ext_key_share) or { panic('missing key_share') }
	// Client-side key_share is list-wrapped (KeyShareClientHello) -- skip
	// the 2-byte client_shares length prefix before the single entry's own
	// group(2)+key_exchange_len(2)+key_exchange, matching
	// encode_key_share_extension's own wire shape (this file).
	assert ks_ext.data[2..4] == [u8(named_group_secp256r1 >> 8), u8(named_group_secp256r1)]
	assert ks_ext.data[6..] == ecdhe_public_key

	alpn_ext := find_extension(result.extensions, ext_alpn) or { panic('missing alpn') }
	assert decode_alpn_offer(alpn_ext.data)! == ['h3', 'h3-29']

	tp_ext := find_extension(result.extensions, ext_quic_transport_parameters) or {
		panic('missing quic_transport_parameters')
	}
	decoded_tp := decode_transport_parameters(tp_ext.data)!
	assert decoded_tp.initial_source_connection_id? == []u8{len: 8, init: 0xcc}
}

fn test_parse_client_hello_rejects_nonempty_session_id() {
	mut body := []u8{}
	body << u8(0x03)
	body << u8(0x03)
	body << []u8{len: 32}
	body << u8(1) // non-empty session id -- always wrong, RFC 9001 §8.4
	body << u8(0xaa)
	body << u8(0)
	body << u8(2)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256 >> 8)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256)
	body << u8(1)
	body << u8(0)
	versions := encode_supported_versions_extension()!
	body << u8(versions.len >> 8)
	body << u8(versions.len)
	body << versions
	parse_client_hello(body) or {
		assert err.msg().contains('legacy_session_id')
		assert err.code() == int(quic_error_protocol_violation)
		return
	}
	assert false, 'expected an error for a non-empty legacy_session_id'
}

fn test_parse_client_hello_rejects_wrong_legacy_version() {
	mut body := []u8{}
	body << u8(0x03)
	body << u8(0x01) // wrong: must be 0x0303
	body << []u8{len: 32}
	body << u8(0)
	body << u8(0)
	body << u8(2)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256 >> 8)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256)
	body << u8(1)
	body << u8(0)
	versions := encode_supported_versions_extension()!
	body << u8(versions.len >> 8)
	body << u8(versions.len)
	body << versions
	parse_client_hello(body) or {
		assert err.msg().contains('legacy_version')
		assert err.code() == int(tls_alert_to_quic_error(.protocol_version))
		return
	}
	assert false, 'expected an error for a wrong legacy_version'
}

fn test_parse_client_hello_rejects_wrong_compression_methods() {
	mut body := []u8{}
	body << u8(0x03)
	body << u8(0x03)
	body << []u8{len: 32}
	body << u8(0)
	body << u8(0)
	body << u8(2)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256 >> 8)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256)
	body << u8(2) // wrong: must be exactly [0]
	body << u8(0)
	body << u8(1)
	versions := encode_supported_versions_extension()!
	body << u8(versions.len >> 8)
	body << u8(versions.len)
	body << versions
	parse_client_hello(body) or {
		assert err.msg().contains('legacy_compression_methods')
		assert err.code() == int(tls_alert_to_quic_error(.illegal_parameter))
		return
	}
	assert false, 'expected an error for a malformed legacy_compression_methods'
}

// client_hello_test_body returns a ClientHello body made of the fixed prefix (legacy_version
// and random) followed by `after`, the raw bytes of everything after the random.
fn client_hello_test_body(after []u8) []u8 {
	mut body := [u8(0x03), 0x03]
	body << []u8{len: 32}
	body << after
	return body
}

struct MalformedClientHello {
	name   string
	after  []u8
	reason string
}

fn test_parse_client_hello_rejects_malformed_shapes() {
	suite := [u8(cipher_suite_tls_aes_128_gcm_sha256 >> 8), u8(cipher_suite_tls_aes_128_gcm_sha256)]
	versions := encode_supported_versions_extension()!
	mut with_versions := [u8(versions.len >> 8), u8(versions.len)]
	with_versions << versions
	mut too_long := [u8((versions.len + 1) >> 8), u8(versions.len + 1)]
	too_long << versions
	mut too_short := [u8((versions.len - 1) >> 8), u8(versions.len - 1)]
	too_short << versions
	mut after_suites := [u8(0), 0, 2]
	after_suites << suite
	mut rows := [
		MalformedClientHello{'no session id length', []u8{}, 'need at least 35 bytes'},
		MalformedClientHello{'session id length is the last byte', [u8(0)], 'after legacy_session_id'},
		MalformedClientHello{'session id runs past the end', [u8(5), 1, 2, 3], 'after legacy_session_id'},
		MalformedClientHello{'cipher_suites length is the last thing', [u8(0), 0, 2], 'cipher_suites: declares'},
		MalformedClientHello{'cipher_suites longer than the body', [u8(0), 0, 8, 0x13, 0x01], 'cipher_suites: declares'},
		MalformedClientHello{'compression vector missing', after_suites, 'missing legacy_compression_methods'},
		MalformedClientHello{'compression longer than the body', [u8(0), 0, 2, 0x13, 0x01, 5, 0], 'truncated ClientHello legacy_compression_methods'},
	]
	mut no_suites := [u8(0), 0, 0, 1, 0]
	no_suites << with_versions
	rows << MalformedClientHello{'no cipher suites', no_suites, 'non-zero, even'}
	mut odd_suites := [u8(0), 0, 3, 0x13, 0x01, 0xaa, 1, 0]
	odd_suites << with_versions
	rows << MalformedClientHello{'odd cipher_suites length', odd_suites, 'non-zero, even'}
	mut empty_compression := after_suites.clone()
	empty_compression << u8(0)
	rows << MalformedClientHello{'compression of length 0 ends the body', empty_compression, 'no supported_versions'}
	mut exact_compression := after_suites.clone()
	exact_compression << [u8(1), 0]
	rows << MalformedClientHello{'compression ends the body', exact_compression, 'no supported_versions'}
	mut half_length := exact_compression.clone()
	half_length << u8(0)
	rows << MalformedClientHello{'one byte of extensions length', half_length, 'missing extensions length'}
	mut empty_block := exact_compression.clone()
	empty_block << [u8(0), 0]
	rows << MalformedClientHello{'empty extension block', empty_block, 'no supported_versions'}
	mut long_block := exact_compression.clone()
	long_block << too_long
	rows << MalformedClientHello{'extensions length larger than the body', long_block, 'does not match'}
	mut short_block := exact_compression.clone()
	short_block << too_short
	rows << MalformedClientHello{'extensions length smaller than the body', short_block, 'does not match'}
	for row in rows {
		parse_client_hello(client_hello_test_body(row.after)) or {
			assert err.msg().contains(row.reason), '${row.name}: ${err.msg()}'
			continue
		}
		assert false, '${row.name}: no error'
	}
}

fn test_parse_client_hello_rejects_either_byte_of_a_wrong_legacy_version() {
	// 0x0203 and 0x0403 differ from 0x0303 in the high byte only.
	for high in [u8(0x02), 0x04] {
		mut body := client_hello_test_body([u8(0)])
		body[0] = high
		parse_client_hello(body) or {
			assert err.code() == int(tls_alert_to_quic_error(.protocol_version)), 'high byte ${high}: ${err.msg()}'
			continue
		}
		assert false, 'high byte ${high}: no error'
	}
}

struct ServerNameRefusal {
	data   []u8
	reason string
}

fn test_parse_server_name_extension_client_framing() {
	refusals := [
		ServerNameRefusal{[u8(0)], 'missing ServerNameList length'},
		ServerNameRefusal{[u8(0), 0], 'ServerNameList must not be empty'},
		ServerNameRefusal{[u8(0), 5, 0, 0, 1, 0x61], 'does not match'},
		ServerNameRefusal{[u8(0), 2, 0, 0, 1, 0x61], 'does not match'},
		ServerNameRefusal{[u8(0), 2, 0, 0], 'truncated ServerName entry'},
		ServerNameRefusal{[u8(0), 3, 0, 0, 0], 'name must not be empty'},
		ServerNameRefusal{[u8(0), 4, 0, 0, 5, 0x61], 'exceeding the remaining list'},
		ServerNameRefusal{[u8(0), 8, 0, 0, 1, 0x61, 0, 0, 1, 0x62], 'duplicate name type'},
	]
	for row in refusals {
		parse_server_name_extension_client(row.data) or {
			assert err.msg().contains(row.reason), '${row.data}: ${err.msg()}'
			continue
		}
		assert false, '${row.data}: no error'
	}
	// A host_name is reported; a name of another type is accepted and not reported.
	assert parse_server_name_extension_client([u8(0), 4, 0, 0, 1, 0x61])! == true
	assert parse_server_name_extension_client([u8(0), 4, 1, 0, 1, 0x61])! == false
}

// test_parse_server_name_extension_client_names_illegal_parameter_for_a_repeated_type: a name
// type given twice is semantically invalid, RFC 9846 section 6, and carries that alert's code.
fn test_parse_server_name_extension_client_names_illegal_parameter_for_a_repeated_type() {
	// host_name (0), an unknown type, and the largest type a one-byte name type can hold.
	for name_type in [u8(0), 1, 7, 199, 200, 255] {
		parse_server_name_extension_client([u8(0), 8, name_type, 0, 1, 0x61, name_type, 0, 1, 0x62]) or {
			assert err.code() == int(tls_alert_to_quic_error(.illegal_parameter)), 'type ${name_type}: ${err.code()}: ${err.msg()}'
			continue
		}
		assert false, 'expected an error for the repeated name type ${name_type}'
	}
}

// A name that is malformed is a plain error, whether or not its type was given before: the
// name is read before the type is looked up, so a repeated type with an empty or an overlong
// second name is not the repeat that illegal_parameter names.
fn test_parse_server_name_extension_client_reads_a_name_before_it_looks_for_a_repeat() {
	rows := [
		ServerNameRefusal{[u8(0), 7, 0, 0, 1, 0x61, 0, 0, 0], 'name must not be empty'},
		ServerNameRefusal{[u8(0), 8, 0, 0, 1, 0x61, 0, 0, 5, 0x62], 'exceeding the remaining list'},
	]
	for row in rows {
		parse_server_name_extension_client(row.data) or {
			assert err.msg().contains(row.reason), '${row.data}: ${err.msg()}'
			assert err.code() == 0, '${row.data}: ${err.code()}: ${err.msg()}'
			continue
		}
		assert false, '${row.data}: no error'
	}
}

fn test_decode_alpn_offer_rejects_empty_entry() {
	// A zero-length protocol name -- RFC 7301 §3.1: opaque ProtocolName<1..255>.
	data := [u8(0), 1, 0]
	decode_alpn_offer(data) or {
		assert err.msg().contains('must not be empty')
		return
	}
	assert false, 'expected an error for an empty protocol name'
}
