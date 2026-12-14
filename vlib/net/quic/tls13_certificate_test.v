module quic

import encoding.hex

// RFC 8446 §4.4.3's own worked example: transcript hash = 32 bytes of
// 0x01, server context -> this exact 130-byte signed content. Extracted
// programmatically from the raw RFC text, independently reconstructed
// from the pad/context/separator/hash pieces, and cross-checked to match
// byte-for-byte before use (see PROGRESS.md).
const rfc8446_certificate_verify_worked_example = '20202020202020202020202020202020202020202020202020202020202020202020202020202020202020202020202020202020202020202020202020202020544c5320312e332c20736572766572204365727469666963617465566572696679000101010101010101010101010101010101010101010101010101010101010101'

const certificate_test_empty_bytes = []u8{}
const certificate_test_hash = []u8{len: 32, init: 0x01}

fn test_certificate_verify_signed_content_matches_rfc8446_worked_example() {
	got := certificate_verify_signed_content(.server, certificate_test_hash)
	assert got == hex.decode(rfc8446_certificate_verify_worked_example)!
}

fn test_certificate_verify_signed_content_client_context_differs() {
	server_content := certificate_verify_signed_content(.server, certificate_test_hash)
	client_content := certificate_verify_signed_content(.client, certificate_test_hash)
	assert server_content != client_content
	assert server_content.len == client_content.len
	// Both share the identical 64-byte pad prefix and the identical
	// transcript hash suffix -- only the context string in the middle
	// differs.
	assert server_content[..64] == client_content[..64]
	assert server_content[server_content.len - 32..] == client_content[client_content.len - 32..]
}

fn build_test_certificate_entry(cert_data []u8, extensions []u8) []u8 {
	mut entry := []u8{cap: 3 + cert_data.len + 2 + extensions.len}
	entry << u8(cert_data.len >> 16)
	entry << u8(cert_data.len >> 8)
	entry << u8(cert_data.len)
	entry << cert_data
	entry << u8(extensions.len >> 8)
	entry << u8(extensions.len)
	entry << extensions
	return entry
}

fn build_test_certificate_body(entries []u8) []u8 {
	mut body := []u8{cap: 4 + entries.len}
	body << u8(0) // empty certificate_request_context
	body << u8(entries.len >> 16)
	body << u8(entries.len >> 8)
	body << u8(entries.len)
	body << entries
	return body
}

fn test_parse_certificate_single_entry_round_trip() {
	input := [300]u8{init: 0x42}
	cert_data := input[..]
	entry := build_test_certificate_entry(cert_data, certificate_test_empty_bytes)
	body := build_test_certificate_body(entry)

	parsed := parse_certificate(body)!
	assert parsed.certificate_request_context.len == 0
	assert parsed.certificate_list.len == 1
	assert parsed.certificate_list[0].cert_data == cert_data
	assert parsed.certificate_list[0].extensions.len == 0
}

// test_parse_certificate_rejects_entry_with_illegal_extension is a
// regression test for a Codex finding (vlang/v#27680
// pullrequestreview-4822597219): parse_certificate previously parsed and
// stored each CertificateEntry's extensions unconditionally, with no check
// against RFC 8446 §4.2's own extension-applicability table (which permits
// only status_request/signed_certificate_timestamp in a CertificateEntry,
// "CT") -- a server could smuggle supported_versions (CH/SH/HRR-only) or
// any other extension through unchallenged. This client's ClientHello
// never offers either of the two extensions §4.2 permits there, so the
// correct legal set is empty: ANY extension present is now rejected,
// verified here on the first (leaf) entry even though a later entry has
// none, matching this function's existing all-or-nothing parse contract
// (a failure anywhere aborts the whole parse, never partially succeeds).
fn test_parse_certificate_rejects_entry_with_illegal_extension() {
	leaf_cert := [200]u8{init: 0xaa}
	intermediate_cert := [150]u8{init: 0xbb}

	sv := [u8(tls_version_1_3 >> 8), u8(tls_version_1_3)]!
	leaf_ext := encode_extension(ext_supported_versions, sv[..])!

	leaf_entry := build_test_certificate_entry(leaf_cert[..], leaf_ext)
	intermediate_entry := build_test_certificate_entry(intermediate_cert[..], certificate_test_empty_bytes)
	mut entries := []u8{cap: leaf_entry.len + intermediate_entry.len}
	entries << leaf_entry
	entries << intermediate_entry
	body := build_test_certificate_body(entries)

	parse_certificate(body) or {
		assert err.msg().contains('did not offer')
		return
	}
	assert false, 'expected an error for a CertificateEntry containing any extension: this client offers neither status_request nor signed_certificate_timestamp, the only two RFC 8446 §4.2 permits in a CertificateEntry'
}

fn test_parse_certificate_rejects_empty_certificate_list() {
	body := build_test_certificate_body(certificate_test_empty_bytes)
	parse_certificate(body) or {
		assert err.msg().contains('must not be empty')
		return
	}
	assert false, 'expected an error for an empty certificate_list'
}

fn test_parse_certificate_rejects_empty_cert_data() {
	entry := build_test_certificate_entry(certificate_test_empty_bytes, certificate_test_empty_bytes)
	body := build_test_certificate_body(entry)
	parse_certificate(body) or {
		assert err.msg().contains('must not be empty')
		return
	}
	assert false, 'expected an error for an empty cert_data'
}

fn test_parse_certificate_rejects_truncated_context() {
	// Declares a 5-byte certificate_request_context but supplies none.
	truncated := [u8(0x05)]!
	parse_certificate(truncated[..]) or {
		assert err.msg().contains('truncated')
		return
	}
	assert false, 'expected an error for a truncated certificate_request_context'
}

fn test_parse_certificate_rejects_list_length_mismatch() {
	cert_data := [10]u8{init: 0x01}
	entry := build_test_certificate_entry(cert_data[..], certificate_test_empty_bytes)
	mut body := build_test_certificate_body(entry)
	// Corrupt the declared certificate_list length (at offset 1..4, since
	// certificate_request_context is empty) to claim one extra byte.
	body[3] += 1
	parse_certificate(body) or {
		assert err.msg().contains('does not match')
		return
	}
	assert false, 'expected an error for a certificate_list length not matching the body'
}

fn build_test_certificate_verify_body(algorithm u16, signature []u8) []u8 {
	mut body := []u8{cap: 4 + signature.len}
	body << u8(algorithm >> 8)
	body << u8(algorithm)
	body << u8(signature.len >> 8)
	body << u8(signature.len)
	body << signature
	return body
}

fn test_parse_certificate_verify_round_trip() {
	input := [64]u8{init: 0x99}
	signature := input[..]
	body := build_test_certificate_verify_body(sig_scheme_ecdsa_secp256r1_sha256, signature)
	parsed := parse_certificate_verify(body)!
	assert parsed.algorithm == sig_scheme_ecdsa_secp256r1_sha256
	assert parsed.signature == signature
}

const certificate_test_signature = [u8(1), 2, 3]

fn test_parse_certificate_verify_accepts_all_offered_algorithms() {
	schemes := [sig_scheme_ecdsa_secp256r1_sha256, sig_scheme_rsa_pss_rsae_sha256,
		sig_scheme_rsa_pss_rsae_sha384, sig_scheme_rsa_pss_rsae_sha512]!
	for s in schemes {
		body := build_test_certificate_verify_body(s, certificate_test_signature)
		parsed := parse_certificate_verify(body)!
		assert parsed.algorithm == s
	}
}

fn test_parse_certificate_verify_rejects_unoffered_algorithm() {
	// rsa_pkcs1_sha256 (0x0401) -- a real SignatureScheme, just not one
	// v1 offers.
	body := build_test_certificate_verify_body(0x0401, certificate_test_signature)
	parse_certificate_verify(body) or {
		assert err.msg().contains('not offered')
		// Regression test for a Codex finding (vlang/v#27680
		// pullrequestreview-4806500473): this used to be a plain error()
		// (code 0), so process_certificate_verify's caller always
		// remapped it to the generic decode_error alert instead of RFC
		// 8446 §4.4.3's "not one offered" violation getting the same
		// illegal_parameter classification this file already uses for the
		// identical class of violation on cipher_suite.
		assert err.code() == int(tls_alert_to_quic_error(.illegal_parameter))
		return
	}
	assert false, 'expected an error for an algorithm not in signature_algorithms'
}

fn test_parse_certificate_verify_accepts_empty_signature() {
	// RFC 8446 §4.4.3 declares `opaque signature<0..2^16-1>` -- zero
	// length is syntactically legal at the wire-parsing layer, even
	// though no real signature is ever actually empty. Rejecting it here
	// would exceed what the grammar itself requires.
	body := build_test_certificate_verify_body(sig_scheme_ecdsa_secp256r1_sha256, certificate_test_empty_bytes)
	parsed := parse_certificate_verify(body)!
	assert parsed.signature.len == 0
}

fn test_parse_certificate_verify_rejects_length_mismatch() {
	mut body := build_test_certificate_verify_body(sig_scheme_ecdsa_secp256r1_sha256, certificate_test_signature)
	body[3] += 1 // claim one extra byte of signature that isn't there
	parse_certificate_verify(body) or {
		assert err.msg().contains('length mismatch')
		return
	}
	assert false, 'expected an error for a signature length not matching the body'
}

fn test_parse_certificate_verify_rejects_truncated_header() {
	parse_certificate_verify([u8(0x04), 0x03, 0x00]) or {
		assert err.msg().contains('truncated')
		return
	}
	assert false, 'expected an error for a header shorter than 4 bytes'
}
