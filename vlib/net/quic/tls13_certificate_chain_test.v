module quic

import encoding.base64
import encoding.hex
import crypto.ecdsa
import net.mbedtls

// Duplicated locally (rather than referenced from any other _test.v file)
// deliberately, per this module's own established convention — see
// tls13_keyschedule_test.v's rfc9001_client_dcid and others.
const chain_test_cert_pem = '-----BEGIN CERTIFICATE-----\nMIIEOTCCAyECFG64Q2g46jZb3kRbDOJWX/BwjSp6MA0GCSqGSIb3DQEBCwUAMEUx\nCzAJBgNVBAYTAkFVMRMwEQYDVQQIDApTb21lLVN0YXRlMSEwHwYDVQQKDBhJbnRl\ncm5ldCBXaWRnaXRzIFB0eSBMdGQwIBcNMjMwODAyMTcyOTQyWhgPMjA1MDEyMTcx\nNzI5NDJaMGsxCzAJBgNVBAYTAlVTMRMwEQYDVQQIDApDYWxpZm9ybmlhMRQwEgYD\nVQQHDAtMb3MgQW5nZWxlczEdMBsGA1UECgwUQ2F0YWx5c3QgRGV2ZWxvcG1lbnQx\nEjAQBgNVBAMMCWxvY2FsaG9zdDCCAiIwDQYJKoZIhvcNAQEBBQADggIPADCCAgoC\nggIBALqAI4fqUi+QBVWcsXglouLdOML5+w0+1hSR1KdO0Q5XPdQAs/yYWJ+KUkDw\nG++rfy9DUPq7FNRBVurXQkcAtn6gXdllGUSjwUiDo/N4mMOyS/2sufBuaeww7jVi\nrppH+zwP1tUnjRd6khl6bi1Ian9VSzr3Iy9CkXIg1GU4CPXkOydLeoQfepXxWoK1\nOUNwT3VKC/stAfY3j/NIIeiJYkyuRGFCkxn/BUjN+AsXiTugRcYKEFHdIPkOuCXp\nYbhf+lLsczpxCs3rdZG9b/N6mEDCzXTmeHkmsjdPTf+1k5DZZvKzVBBrgdxCgBb7\n5RwjF5v9WmnIc33wWgfJC6FaUzj9NYxYUbPHD+jTz0rJB/jj4u/xJlM/e5NRmXdW\n70pOMKXtWjRSolLOFIPKLY1qs3KMTAZxKKWPDDF7WlMJxMRt7nnnks5yw43Nog4C\njDLk1ZgETnPpLgo3jbmJdIv+OHKTJrBlVvDq7VTyixCoS5G8KoOmyQJhaXG6NwE2\niVhH5JIKgzgCfetfDsnjxqJ/qtrFXPa8FF2TsomD0NK/GZmIcs+9OeVB75Jn5uhF\nfLHScpiTbuu5w3P/LI/MqihLRB6RRNnRzPH8fIg5bYC9b770ta/8GcFRuYE8t+UR\nGtqXJoIKixbDlqV54kal8FQzYzhETf9+NM6Kb/lKEfG/pslvAgMBAAEwDQYJKoZI\nhvcNAQELBQADggEBALI3uNiNO0QE1brA3QYFK+d9ZroB72NrJ0UNkzYHDg2Fc6xg\n4aVVfaxY08+TmKc0JlMOW+pUxeCW/+UBSngdQiR9EE9xm0k0XIrAsy9RXxRvEtPu\nM1VI2h7ayp1Y2BrnQinevTSgtqLRyS1VbOFRl1FiyVvinw2I0KsDdAMNevAPXcOa\nQ8pUgUq6f56DkhocQaj+hxD/uV8HryNxuoSXnPhvfTN3z4YRGzsaWevJ9EYJliOM\n+XugcqfFJ+W7/QCEcAHCL+Bw6OydG5NFORr3p57PXjjcL/uKmxPBrWg2Bz6uT4uR\nMhj0zttiFHLAt9jGfyk6W57UNUja1e1ggftJJhs=\n-----END CERTIFICATE-----\n'

// chain_test_p256_certificate_msg is the SAME real, genuinely-captured P-256
// certificate tls13_quiche_vector_test.v uses (captured from a live
// ngtcp2/quiche interop session -- see that file's own provenance note),
// duplicated locally rather than referenced across test files per this
// module's own established convention (see the doc comment on
// chain_test_cert_pem above): `v test` compiles each _test.v file
// independently, so a sibling file's const isn't visible here.
const chain_test_p256_certificate_msg = '0b00018a000001860001813082017d30820123a003020102021445362cb8dc601b0f3ee50e3da9f2118f95871e36300a06082a8648ce3d04030230143112301006035504030c096c6f63616c686f7374301e170d3236303732303132313431375a170d3236303831393132313431375a30143112301006035504030c096c6f63616c686f73743059301306072a8648ce3d020106082a8648ce3d030107034200047d89f3da057b835fca650463769596af45fe7a8181f834bf1604ecb286afe96bfbca9d11ea4c27d337909a09005ebbe81a01862457d7869f79c7d634f04f7566a3533051301d0603551d0e04160414e987a4681b949e0994a8aa2d76564aa9dd54f727301f0603551d23041830168014e987a4681b949e0994a8aa2d76564aa9dd54f727300f0603551d130101ff040530030101ff300a06082a8648ce3d0403020348003045022100ef425e98d88999e7f08989e14ea4a227db08a5a163e8f66f03df9df13a31dcf7022030d8e4e43d2fb2be5dd6f1a38b70a45088d177fd166759d584a0bde678f3b8ad0000'
const chain_test_rsa_der = chain_test_pem_to_der(chain_test_cert_pem)
const chain_test_rsa_certs = [chain_test_rsa_der]
const chain_test_p256_certs = chain_test_p256_leaf_certs()!
const chain_test_signature = []u8{len: 8, init: 0x11}
const chain_test_transcript_hash = []u8{len: 32, init: 0xcd}

fn chain_test_p256_leaf_certs() ![][]u8 {
	cert_msg, _ := parse_handshake_message(hex.decode(chain_test_p256_certificate_msg)!)!
	parsed_cert := parse_certificate(cert_msg.body)!
	return [parsed_cert.certificate_list[0].cert_data]
}

fn chain_test_pem_to_der(pem string) []u8 {
	body :=
		pem.replace('-----BEGIN CERTIFICATE-----', '').replace('-----END CERTIFICATE-----', '').replace('\n', '').trim_space()
	return base64.decode(body)
}

// test_verify_server_certificate_chain_end_to_end exercises the full
// pipeline from raw Certificate message bytes (as parse_certificate would
// hand them off) through mbedTLS chain building and validation. Uses the
// same real self-signed test cert as net.mbedtls's own tests; expects the
// identical "not a CA" failure for the identical reason (this cert has no
// CA:TRUE basic constraint) — proving this integration layer doesn't
// alter that outcome by mishandling the DER bytes along the way.
fn test_verify_server_certificate_chain_end_to_end() {
	parsed := ParsedCertificate{
		certificate_request_context: []u8{}
		certificate_list:            [
			CertificateEntry{
				cert_data:  chain_test_rsa_der
				extensions: []TlsExtension{}
			},
		]
	}

	verify_server_certificate_chain(parsed, chain_test_cert_pem, 'localhost') or {
		assert err.msg().contains('verification failed')
		return
	}
	assert false, 'expected verification to fail: chain_test_cert_pem has no CA:TRUE basic constraint'
}

fn test_verify_server_certificate_chain_rejects_malformed_der() {
	parsed := ParsedCertificate{
		certificate_request_context: []u8{}
		certificate_list:            [
			CertificateEntry{
				cert_data:  [u8(0xff), 0xff, 0xff, 0xff]
				extensions: []TlsExtension{}
			},
		]
	}
	verify_server_certificate_chain(parsed, chain_test_cert_pem, 'localhost') or { return }
	assert false, 'expected an error for malformed DER data'
}

// test_verified_certificate_chain_free_is_idempotent exercises the exact
// bug /vreview caught and fixed in VerifiedCertificateChain.free(): a
// second free() call must be a harmless no-op, not a double-free. Neither
// of the two tests above ever reaches a live VerifiedCertificateChain
// (both exercise verification-failure paths, which clean up internally
// and never construct one) -- this test builds a real chain directly via
// net.mbedtls to exercise the struct's own cleanup discipline in
// isolation, since this codebase has no CA-flagged test certificate to
// drive a genuine successful chain verification end-to-end yet.
//
// Like the DER-length exact-size requirement in
// net.mbedtls/x509_standalone.c.v, this is verified by REASONING, not by
// this test's pass/fail status: empirically, removing the `c.chain =
// unsafe { nil }` line and calling free() twice on this platform's
// allocator still passes cleanly (no crash) -- a double-free of a
// moderate-sized heap allocation isn't reliably detected without ASan/
// valgrind. Trust the fix (nulling the pointer makes a second free() see
// `!= nil` fail and skip the call entirely, so there is provably no
// second mbedtls_x509_crt_free call, not just "nothing crashed this
// time"), not this test's outcome, for the actual guarantee.
fn test_verified_certificate_chain_free_is_idempotent() {
	real_chain := mbedtls.build_certificate_chain(chain_test_rsa_certs)!
	mut vcc := &VerifiedCertificateChain{
		chain: real_chain
	}
	vcc.free()
	vcc.free() // must not double-free
}

// test_verify_certificate_verify_signature_rejects_use_after_free is a
// regression test for a /vreview finding: calling
// verify_certificate_verify_signature on an already-freed
// VerifiedCertificateChain used to be undefined behavior, not a clean
// error. free() nulls c.chain; mbedtls.get_leaf_public_key's C shim then
// computes `&crt->pk` (pointer arithmetic on a NULL crt), handing back a
// small near-zero, non-null "pointer" that only actually crashes once
// something dereferences it (confirmed by a standalone Phase-R probe:
// mbedtls_pk_verify_ext reading `ctx->pk_info` through that pointer
// segfaults reliably, address 0xa8 -- the pk field's offset in
// mbedtls_x509_crt). The guard added alongside this test checks
// `c.chain == unsafe { nil }` before ever reaching get_leaf_public_key.
fn test_verify_certificate_verify_signature_rejects_use_after_free() {
	real_chain := mbedtls.build_certificate_chain(chain_test_rsa_certs)!
	mut vcc := &VerifiedCertificateChain{
		chain: real_chain
	}
	vcc.free()

	cv := ParsedCertificateVerify{
		algorithm: sig_scheme_rsa_pss_rsae_sha256
		signature: chain_test_signature
	}
	vcc.verify_certificate_verify_signature(cv, .server, chain_test_transcript_hash) or {
		assert err.msg().contains('freed VerifiedCertificateChain')
		return
	}
	assert false, 'expected use-after-free to be rejected cleanly, not crash or silently proceed'
}

// test_verify_certificate_verify_signature_rejects_garbage exercises
// verify_certificate_verify_signature's dispatch (algorithm ->
// digest -> net.mbedtls call) and signed-content construction end to end,
// for all four algorithms parse_certificate_verify can ever hand it. A
// genuine POSITIVE case (a real signature that verifies) is deliberately
// not attempted here: net.mbedtls's own
// x509_standalone_signature_test.v already proves
// verify_rsa_pss_signature/verify_ecdsa_signature work correctly against
// real cryptography (a genuine RSA-PSS sign+verify round trip using this
// same test certificate's matching private key), and reproducing that
// round trip at this layer would need to reach into net.mbedtls's
// RNG/key-parsing internals that are deliberately private to that module
// (this codebase's own convention: net.quic only ever calls net.mbedtls's
// pub API, never raw C.mbedtls_* symbols directly -- see
// tls13_certificate_chain.v's free()/verify_server_certificate_chain,
// neither of which touches a C.mbedtls_* symbol itself). What IS new and
// worth testing at this layer is the DISPATCH and the
// certificate_verify_signed_content construction that feeds it, which this
// test exercises via the reject path for all four schemes.
fn test_verify_certificate_verify_signature_rejects_garbage() {
	// Built directly (not via verify_server_certificate_chain), same as
	// test_verified_certificate_chain_free_is_idempotent above: this cert
	// isn't a CA, so the trust-validating constructor always fails for it,
	// and trust validation is orthogonal to what this test exercises
	// (signature verification against the leaf key).
	real_chain := mbedtls.build_certificate_chain(chain_test_rsa_certs)!
	mut vcc := &VerifiedCertificateChain{
		chain: real_chain
	}
	defer {
		vcc.free()
	}

	transcript_hash := []u8{len: 32, init: 0xab}
	garbage_signature := []u8{len: 64, init: 0x42}

	for algorithm in [sig_scheme_ecdsa_secp256r1_sha256, sig_scheme_rsa_pss_rsae_sha256,
		sig_scheme_rsa_pss_rsae_sha384, sig_scheme_rsa_pss_rsae_sha512] {
		cv := ParsedCertificateVerify{
			algorithm: algorithm
			signature: garbage_signature
		}
		vcc.verify_certificate_verify_signature(cv, .server, transcript_hash) or { continue }
		assert false, 'expected a garbage signature to be rejected for algorithm 0x${algorithm:04x}'
	}
}

// test_verify_certificate_verify_signature_rejects_unknown_algorithm covers
// the match's `else` arm -- unreachable via parse_certificate_verify's own
// validation in real use, but ParsedCertificateVerify is a public struct
// nothing stops a test (or a future caller who skips parse_certificate_verify)
// from constructing directly with an out-of-range algorithm.
fn test_verify_certificate_verify_signature_rejects_unknown_algorithm() {
	real_chain := mbedtls.build_certificate_chain(chain_test_rsa_certs)!
	mut vcc := &VerifiedCertificateChain{
		chain: real_chain
	}
	defer {
		vcc.free()
	}

	cv := ParsedCertificateVerify{
		algorithm: 0x9999
		signature: chain_test_signature
	}
	vcc.verify_certificate_verify_signature(cv, .server, chain_test_transcript_hash) or {
		assert err.msg().contains('no signature-verification dispatch')
		return
	}
	assert false, 'expected an unrecognized algorithm to be rejected'
}

// test_check_server_cert_usage_accepts_existing_test_certs is a regression
// test for a Codex P1 finding (vlang/v#27680
// pullrequestreview-4783410111): verify_server_certificate_chain never
// checked leaf KeyUsage/ExtendedKeyUsage, so a certificate restricted to a
// non-server purpose could still authenticate a QUIC server. This proves
// the fix (mbedtls.check_server_cert_usage, called from
// verify_server_certificate_chain) does NOT over-reject the existing test
// certificates, which have no restrictive KeyUsage/EKU extensions at all --
// X.509's own "absent means unrestricted" rule, which
// mbedtls_x509_crt_check_key_usage/check_extended_key_usage both already
// implement. This repo has no certificate fixture with a RESTRICTIVE
// KeyUsage/EKU (e.g. clientAuth-only) to prove the rejection path directly
// with a real certificate; the shim delegates straight to mbedTLS's own
// check_key_usage/check_extended_key_usage functions with no additional
// logic, so this positive-path coverage plus a read of those functions'
// own (unmodified) implementation is the practical verification available
// here.
fn test_check_server_cert_usage_accepts_existing_test_certs() {
	rsa_chain := mbedtls.build_certificate_chain(chain_test_rsa_certs)!
	defer {
		mbedtls.free_certificate_chain(rsa_chain)
	}
	mbedtls.check_server_cert_usage(rsa_chain)!

	p256_chain := mbedtls.build_certificate_chain(chain_test_p256_certs)!
	defer {
		mbedtls.free_certificate_chain(p256_chain)
	}
	mbedtls.check_server_cert_usage(p256_chain)!
}

// test_public_key_curve_is_secp256r1_true is a sanity check that the curve
// check (added for the regression test below) correctly identifies a REAL
// P-256 certificate's key as P-256 -- using tls13_quiche_vector_test.v's
// genuinely-captured P-256 certificate (this repo has no P-256 PRIVATE key
// to sign anything with, but this is a real, independently-captured leaf
// cert, not a synthetic one).
fn test_public_key_curve_is_secp256r1_true() {
	chain := mbedtls.build_certificate_chain(chain_test_p256_certs)!
	defer {
		mbedtls.free_certificate_chain(chain)
	}
	pk := mbedtls.get_leaf_public_key(chain)
	assert mbedtls.public_key_curve_is_secp256r1(pk)
}

// test_verify_certificate_verify_signature_rejects_wrong_key_type_for_ecdsa
// is a regression test for a Codex finding (vlang/v#27680
// pullrequestreview-4783410111): mbedtls_pk_verify_ext alone only confirms
// a key is SOME EC key of the right general shape, never which curve, so a
// certificate whose key isn't secp256r1 could otherwise be accepted under
// the ecdsa_secp256r1_sha256 scheme name. This repo has no non-P256 EC
// certificate fixture to prove the P-384/P-521 case specifically (see this
// module's own repeated note that no EC private key exists in this repo to
// SIGN anything with), so this proves the adjacent, definitely-available
// case: an RSA key is not EC at all, so `public_key_curve_is_secp256r1`
// must report false for it (proven directly below) and
// verify_certificate_verify_signature's ecdsa branch must therefore reject
// it -- both exercise the exact same guard clause a wrong-curve EC key
// would also hit.
fn test_verify_certificate_verify_signature_rejects_wrong_key_type_for_ecdsa() {
	rsa_chain := mbedtls.build_certificate_chain(chain_test_rsa_certs)!
	rsa_pk := mbedtls.get_leaf_public_key(rsa_chain)
	assert !mbedtls.public_key_curve_is_secp256r1(rsa_pk)

	mut vcc := &VerifiedCertificateChain{
		chain: rsa_chain
	}
	defer {
		vcc.free()
	}
	cv := ParsedCertificateVerify{
		algorithm: sig_scheme_ecdsa_secp256r1_sha256
		signature: chain_test_signature
	}
	vcc.verify_certificate_verify_signature(cv, .server, chain_test_transcript_hash) or {
		assert err.msg().contains('P-256')
		return
	}
	assert false, 'expected a non-secp256r1 key to be rejected under the ecdsa_secp256r1_sha256 scheme'
}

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
	cert_data := []u8{len: 300, init: 0x42}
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
	leaf_cert := []u8{len: 200, init: 0xaa}
	intermediate_cert := []u8{len: 150, init: 0xbb}

	sv := [u8(tls_version_1_3 >> 8), u8(tls_version_1_3)]
	leaf_ext := encode_extension(ext_supported_versions, sv)!

	leaf_entry := build_test_certificate_entry(leaf_cert, leaf_ext)
	intermediate_entry := build_test_certificate_entry(intermediate_cert, certificate_test_empty_bytes)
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
	truncated := [u8(0x05)]
	parse_certificate(truncated) or {
		assert err.msg().contains('truncated')
		return
	}
	assert false, 'expected an error for a truncated certificate_request_context'
}

fn test_parse_certificate_rejects_list_length_mismatch() {
	cert_data := []u8{len: 10, init: 0x01}
	entry := build_test_certificate_entry(cert_data, certificate_test_empty_bytes)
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
	signature := []u8{len: 64, init: 0x99}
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

// encode_certificate / encode_certificate_verify (Phase 13a, server-role
// construction). Round-tripped through this same file's own
// parse_certificate/parse_certificate_verify, the same real cross-check
// discipline as tls13_server_hello_test.v's build_server_hello tests.

fn test_encode_certificate_round_trips_through_parse_certificate() {
	entries := [
		CertificateEntry{
			cert_data: []u8{len: 300, init: 0x30}
		},
		CertificateEntry{
			cert_data: []u8{len: 150, init: 0x31}
		},
	]
	msg := encode_certificate(entries)!
	parsed_msg, consumed := parse_handshake_message(msg)!
	assert consumed == msg.len
	assert parsed_msg.typ == .certificate
	result := parse_certificate(parsed_msg.body)!
	assert result.certificate_request_context.len == 0
	assert result.certificate_list.len == 2
	assert result.certificate_list[0].cert_data == entries[0].cert_data
	assert result.certificate_list[1].cert_data == entries[1].cert_data
}

fn test_encode_certificate_rejects_empty_list() {
	encode_certificate([]CertificateEntry{}) or {
		assert err.msg().contains('must not be empty')
		return
	}
	assert false, 'expected an error for an empty certificate_list'
}

fn test_encode_certificate_rejects_entry_with_extensions() {
	entries := [
		CertificateEntry{
			cert_data:  []u8{len: 10, init: 0x30}
			extensions: [TlsExtension{
				typ:  0x1234
				data: []u8{}
			}]
		},
	]
	encode_certificate(entries) or {
		assert err.msg().contains('extensions must be empty')
		return
	}
	assert false, 'expected an error for a CertificateEntry carrying extensions'
}

// test_encode_certificate_verify_round_trips_through_parse_certificate_verify
// verifies the WIRE FRAMING (algorithm field, signature length prefix) is
// correct AND cryptographically verifies the produced signature via
// crypto.ecdsa's own PublicKey.verify() -- proving encode_certificate_verify
// actually signs the right content (certificate_verify_signed_content's
// output) with the right key, not just that it produces plausible-looking
// bytes. This is a same-library round trip (OpenSSL signs, OpenSSL
// verifies), not independent-library cross-verification the way this
// module's client-side chain verification eventually gets from a real
// peer's mbedTLS -- this repo has no EC certificate fixture to build an
// mbedtls_pk_context from for that, the same gap Phase 2c's own
// x509_standalone_signature_test.v documents for the identical reason. What
// IS proven here: the signed content, the key, and the DER encoding all
// actually agree -- the exact seam this function's own code introduces, as
// opposed to crypto.ecdsa's sign/verify primitives themselves, which are
// pre-existing and already used elsewhere in this codebase.
fn test_encode_certificate_verify_round_trips_through_parse_certificate_verify() {
	pub_key, priv_key := ecdsa.generate_key()!
	// The mbedTLS keys own C memory that the GC does not track.
	defer {
		pub_key.free()
		priv_key.free()
	}
	transcript_hash := []u8{len: 32, init: 0x01}

	msg := encode_certificate_verify(sig_scheme_ecdsa_secp256r1_sha256, priv_key, transcript_hash)!
	parsed_msg, consumed := parse_handshake_message(msg)!
	assert consumed == msg.len
	assert parsed_msg.typ == .certificate_verify

	result := parse_certificate_verify(parsed_msg.body)!
	assert result.algorithm == sig_scheme_ecdsa_secp256r1_sha256
	assert result.signature.len > 0

	signed_content := certificate_verify_signed_content(.server, transcript_hash)
	assert pub_key.verify(signed_content, result.signature, hash_config: .with_recommended_hash)!

	other_transcript_hash := []u8{len: 32, init: 0x02}
	other_msg := encode_certificate_verify(sig_scheme_ecdsa_secp256r1_sha256, priv_key,
		other_transcript_hash)!
	_, other_consumed := parse_handshake_message(other_msg)!
	other_parsed, _ := parse_handshake_message(other_msg)!
	other_result := parse_certificate_verify(other_parsed.body)!
	assert other_consumed == other_msg.len
	assert other_result.signature != result.signature

	other_signed_content := certificate_verify_signed_content(.server, other_transcript_hash)
	assert pub_key.verify(other_signed_content, other_result.signature,
		hash_config: .with_recommended_hash
	)!
	// Cross-wired inputs must NOT verify -- confirms verify() is actually
	// checking the content, not just the key/signature pair in isolation.
	assert !pub_key.verify(signed_content, other_result.signature,
		hash_config: .with_recommended_hash
	)!
}

// test_encode_certificate_verify_signature_rejected_by_wrong_public_key
// confirms a signature this function produces is rejected by a DIFFERENT
// key's public half -- the negative-space complement to the positive
// verification above, ruling out a verify() that accepts anything.
fn test_encode_certificate_verify_signature_rejected_by_wrong_public_key() {
	pub_key, priv_key := ecdsa.generate_key()!
	other_pub_key, other_priv_key := ecdsa.generate_key()!
	// The mbedTLS keys own C memory that the GC does not track.
	defer {
		pub_key.free()
		priv_key.free()
		other_pub_key.free()
		other_priv_key.free()
	}
	transcript_hash := []u8{len: 32, init: 0x03}

	msg := encode_certificate_verify(sig_scheme_ecdsa_secp256r1_sha256, priv_key, transcript_hash)!
	parsed_msg, _ := parse_handshake_message(msg)!
	result := parse_certificate_verify(parsed_msg.body)!

	signed_content := certificate_verify_signed_content(.server, transcript_hash)
	assert !other_pub_key.verify(signed_content, result.signature,
		hash_config: .with_recommended_hash
	)!
}

fn test_encode_certificate_verify_rejects_unimplemented_algorithm() {
	pub_key, priv_key := ecdsa.generate_key()!
	// The mbedTLS keys own C memory that the GC does not track.
	defer {
		pub_key.free()
		priv_key.free()
	}
	encode_certificate_verify(sig_scheme_rsa_pss_rsae_sha256, priv_key, []u8{len: 32}) or {
		assert err.msg().contains('not implemented yet')
		return
	}
	assert false, 'expected an error for an unimplemented signing algorithm'
}
