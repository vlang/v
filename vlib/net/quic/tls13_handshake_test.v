// vtest build: !sanitize-memory-clang
module quic

import crypto.ecdsa
import crypto.sha256
import encoding.base64
import net.mbedtls
import crypto.x25519

// Duplicated locally (rather than referenced from any other _test.v file)
// deliberately, per this module's own established convention -- see
// tls13_certificate_chain_test.v's own note. Same real self-signed test
// cert + matching RSA private key used throughout net.mbedtls's test suite
// (net.mbedtls/x509_standalone_signature_test.v's own note explains the
// provenance) -- reused here so this file's fake server can produce a
// GENUINE RSA-PSS CertificateVerify signature, not a mocked one.
const handshake_test_cert_pem = '-----BEGIN CERTIFICATE-----\nMIIEOTCCAyECFG64Q2g46jZb3kRbDOJWX/BwjSp6MA0GCSqGSIb3DQEBCwUAMEUx\nCzAJBgNVBAYTAkFVMRMwEQYDVQQIDApTb21lLVN0YXRlMSEwHwYDVQQKDBhJbnRl\ncm5ldCBXaWRnaXRzIFB0eSBMdGQwIBcNMjMwODAyMTcyOTQyWhgPMjA1MDEyMTcx\nNzI5NDJaMGsxCzAJBgNVBAYTAlVTMRMwEQYDVQQIDApDYWxpZm9ybmlhMRQwEgYD\nVQQHDAtMb3MgQW5nZWxlczEdMBsGA1UECgwUQ2F0YWx5c3QgRGV2ZWxvcG1lbnQx\nEjAQBgNVBAMMCWxvY2FsaG9zdDCCAiIwDQYJKoZIhvcNAQEBBQADggIPADCCAgoC\nggIBALqAI4fqUi+QBVWcsXglouLdOML5+w0+1hSR1KdO0Q5XPdQAs/yYWJ+KUkDw\nG++rfy9DUPq7FNRBVurXQkcAtn6gXdllGUSjwUiDo/N4mMOyS/2sufBuaeww7jVi\nrppH+zwP1tUnjRd6khl6bi1Ian9VSzr3Iy9CkXIg1GU4CPXkOydLeoQfepXxWoK1\nOUNwT3VKC/stAfY3j/NIIeiJYkyuRGFCkxn/BUjN+AsXiTugRcYKEFHdIPkOuCXp\nYbhf+lLsczpxCs3rdZG9b/N6mEDCzXTmeHkmsjdPTf+1k5DZZvKzVBBrgdxCgBb7\n5RwjF5v9WmnIc33wWgfJC6FaUzj9NYxYUbPHD+jTz0rJB/jj4u/xJlM/e5NRmXdW\n70pOMKXtWjRSolLOFIPKLY1qs3KMTAZxKKWPDDF7WlMJxMRt7nnnks5yw43Nog4C\njDLk1ZgETnPpLgo3jbmJdIv+OHKTJrBlVvDq7VTyixCoS5G8KoOmyQJhaXG6NwE2\niVhH5JIKgzgCfetfDsnjxqJ/qtrFXPa8FF2TsomD0NK/GZmIcs+9OeVB75Jn5uhF\nfLHScpiTbuu5w3P/LI/MqihLRB6RRNnRzPH8fIg5bYC9b770ta/8GcFRuYE8t+UR\nGtqXJoIKixbDlqV54kal8FQzYzhETf9+NM6Kb/lKEfG/pslvAgMBAAEwDQYJKoZI\nhvcNAQELBQADggEBALI3uNiNO0QE1brA3QYFK+d9ZroB72NrJ0UNkzYHDg2Fc6xg\n4aVVfaxY08+TmKc0JlMOW+pUxeCW/+UBSngdQiR9EE9xm0k0XIrAsy9RXxRvEtPu\nM1VI2h7ayp1Y2BrnQinevTSgtqLRyS1VbOFRl1FiyVvinw2I0KsDdAMNevAPXcOa\nQ8pUgUq6f56DkhocQaj+hxD/uV8HryNxuoSXnPhvfTN3z4YRGzsaWevJ9EYJliOM\n+XugcqfFJ+W7/QCEcAHCL+Bw6OydG5NFORr3p57PXjjcL/uKmxPBrWg2Bz6uT4uR\nMhj0zttiFHLAt9jGfyk6W57UNUja1e1ggftJJhs=\n-----END CERTIFICATE-----\n'

const handshake_test_key_pem = '-----BEGIN RSA PRIVATE KEY-----\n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\n-----END RSA PRIVATE KEY-----\n'

const handshake_test_cert_der = handshake_test_pem_to_der(handshake_test_cert_pem)
const handshake_test_certificate = parse_test_message(build_fake_certificate([]u8{}, []u8{})!, .certificate)!
const handshake_server_random = []u8{len: 32, init: 0x22}
const handshake_versions_ext = encode_extension(ext_supported_versions, [
	u8(tls_version_1_3 >> 8),
	u8(tls_version_1_3),
])!
// Each server ALPN selection contains one two-byte protocol name.
const handshake_h3_ext = encode_extension(ext_alpn, [u8(0), 3, 2, u8(`h`), u8(`3`)])!
const handshake_h2_ext = encode_extension(ext_alpn, [u8(0), 3, 2, u8(`h`), u8(`2`)])!

// Keep the parsed message paired with the exact bytes used for the transcript.
struct HandshakeFixture {
	message HandshakeMessage
	framed  []u8
}

fn parse_test_message(framed []u8, expected HandshakeType) !HandshakeFixture {
	message, consumed := parse_handshake_message(framed)!
	if message.typ != expected || consumed != framed.len {
		return error('expected exactly one ${expected} message')
	}
	return HandshakeFixture{
		message: message
		framed:  framed
	}
}

fn handshake_test_pem_to_der(pem string) []u8 {
	body :=
		pem.replace('-----BEGIN CERTIFICATE-----', '').replace('-----END CERTIFICATE-----', '').replace('\n', '').trim_space()
	return base64.decode(body)
}

// fake_server_sign_certificate_verify signs `signed_content` with the test
// RSA private key using real RSA-PSS/SHA-256 -- simulating what a real TLS
// 1.3 server does to produce CertificateVerify. Directly uses mbedTLS's C
// API rather than mocking a signature, since net.mbedtls's own verify-only
// wrappers have no RSA-PSS signing counterpart (only ECDSA signing exists
// today, via crypto.ecdsa -- see tls13_certificate.v's
// encode_certificate_verify, added in Phase 13 for server support; RSA-PSS
// signing remains unimplemented there for the exact reason this fake
// server can't just call it). Mirrors net.mbedtls/
// x509_standalone_signature_test.v's own sign_rsa_pss_for_test, duplicated
// rather than shared since it lives in a different module's test file.
fn fake_server_sign_certificate_verify(signed_content []u8) ![]u8 {
	hash := sha256.sum256(signed_content)

	mut ctr_drbg := C.mbedtls_ctr_drbg_context{}
	mut entropy := C.mbedtls_entropy_context{}
	C.mbedtls_ctr_drbg_init(&ctr_drbg)
	C.mbedtls_entropy_init(&entropy)
	defer {
		C.mbedtls_ctr_drbg_free(&ctr_drbg)
		C.mbedtls_entropy_free(&entropy)
	}
	seed_ret := C.mbedtls_ctr_drbg_seed(&ctr_drbg, C.mbedtls_entropy_func, &entropy, 0, 0)
	if seed_ret != 0 {
		return error('test: failed to seed RNG, mbedtls ret: ${seed_ret}')
	}

	mut pk := C.mbedtls_pk_context{}
	C.mbedtls_pk_init(&pk)
	defer {
		C.mbedtls_pk_free(&pk)
	}
	unsafe {
		parse_ret := C.mbedtls_pk_parse_key(&pk, handshake_test_key_pem.str, handshake_test_key_pem.len + 1, 0, 0, C.mbedtls_ctr_drbg_random, &ctr_drbg)
		if parse_ret != 0 {
			return error('test: failed to parse RSA private key, mbedtls ret: ${parse_ret}')
		}
	}
	// pk_type 6 = MBEDTLS_PK_RSASSA_PSS, md_alg 9 = MBEDTLS_MD_SHA256 --
	// the same numeric values net.mbedtls/x509_standalone.c.v's
	// verify_rsa_pss_signature uses on the verify side (pk.h/md.h,
	// confirmed there, not re-derived here).
	mut sig := []u8{len: 600}
	mut sig_len := uint(0)
	ret := C.mbedtls_pk_sign_ext(6, &pk, 9, hash.data, uint(hash.len), sig.data, uint(sig.len), &sig_len, C.mbedtls_ctr_drbg_random, &ctr_drbg)
	if ret != 0 {
		return error('test: mbedtls_pk_sign_ext failed, mbedtls ret: ${ret}')
	}
	return sig[..int(sig_len)].clone()
}

// extract_client_hello_key_exchange hand-parses a built ClientHello (there
// is no production ClientHello parser -- a client never needs to parse its
// own message, see tls13_client_hello_test.v's test_build_client_hello_structure
// for the same pattern) far enough to pull out the key_share
// extension's key_exchange bytes, which this file's fake server needs to
// derive a shared secret with.
fn extract_client_hello_key_exchange(client_hello_framed []u8) ![]u8 {
	return extract_client_hello_key_exchange_for_group(client_hello_framed, named_group_secp256r1)
}

fn extract_client_hello_key_exchange_for_group(client_hello_framed []u8, group u16) ![]u8 {
	msg, _ := parse_handshake_message(client_hello_framed)!
	body := msg.body
	mut cursor := 2 + 32 // legacy_version + random
	session_id_len := int(body[cursor])
	cursor += 1 + session_id_len
	cipher_suites_len := int((u32(body[cursor]) << 8) | u32(body[cursor + 1]))
	cursor += 2 + cipher_suites_len
	compression_len := int(body[cursor])
	cursor += 1 + compression_len
	extensions_len := int((u32(body[cursor]) << 8) | u32(body[cursor + 1]))
	cursor += 2
	extensions := parse_extension_list(body[cursor..cursor + extensions_len])!
	ks_ext := find_extension(extensions, ext_key_share) or {
		return error('test: ClientHello missing key_share')
	}
	// Client's key_share extension_data is client_shares<4..2^16-1>: a
	// 2-byte list length, then exactly one KeyShareEntry (group(2) +
	// key_exchange_len(2) + key_exchange), since v1 sends exactly one.
	offered := u16((u32(ks_ext.data[2]) << 8) | u32(ks_ext.data[3]))
	if offered != group {
		return error('test: unexpected client key_share group 0x${offered:04x}')
	}
	key_exchange_len := int((u32(ks_ext.data[4]) << 8) | u32(ks_ext.data[5]))
	return ks_ext.data[6..6 + key_exchange_len]
}

// build_fake_server_hello builds a TLS 1.3 ServerHello with the selected cipher suite
// and a secp256r1 key share. The client also needs to reject suites it did not offer.
fn build_fake_server_hello(server_random []u8, key_exchange []u8, cipher_suite u16) ![]u8 {
	return build_fake_server_hello_with(server_random, named_group_secp256r1, key_exchange,
		cipher_suite)
}

// build_fake_server_hello_for_group builds a TLS_AES_128_GCM_SHA256 ServerHello
// whose key share uses `group`.
fn build_fake_server_hello_for_group(server_random []u8, group u16, key_exchange []u8) ![]u8 {
	return build_fake_server_hello_with(server_random, group, key_exchange, cipher_suite_tls_aes_128_gcm_sha256)
}

fn build_fake_server_hello_with(server_random []u8, group u16, key_exchange []u8, cipher_suite u16) ![]u8 {
	mut ks_entry := []u8{cap: 4 + key_exchange.len}
	ks_entry << u8(group >> 8)
	ks_entry << u8(group)
	ks_entry << u8(key_exchange.len >> 8)
	ks_entry << u8(key_exchange.len)
	ks_entry << key_exchange
	ks_ext := encode_extension(ext_key_share, ks_entry)!

	extensions_len := handshake_versions_ext.len + ks_ext.len
	mut body := []u8{cap: 2 + server_random.len + 4 + 2 + extensions_len}
	body << u8(0x03)
	body << u8(0x03)
	body << server_random
	body << u8(0) // legacy_session_id_echo length = 0
	body << u8(cipher_suite >> 8)
	body << u8(cipher_suite)
	body << u8(0) // legacy_compression_method
	body << u8(extensions_len >> 8)
	body << u8(extensions_len)
	body << handshake_versions_ext
	body << ks_ext
	return encode_handshake_message(.server_hello, body)!
}

// fake_server_ephemeral wraps the shared fake server key as a client
// secp256r1 ephemeral key for hand-built handshake states.
fn fake_server_ephemeral() EphemeralKey {
	return EphemeralKey{
		group:         named_group_secp256r1
		ecdsa_private: test_server.key
	}
}

fn build_fake_encrypted_extensions(server_transport_params QuicTransportParameters) ![]u8 {
	return build_fake_encrypted_extensions_with_alpn(server_transport_params, handshake_h3_ext)
}

// build_fake_encrypted_extensions_with_alpn combines a complete ALPN extension
// with the transport parameters for this handshake.
fn build_fake_encrypted_extensions_with_alpn(server_transport_params QuicTransportParameters, alpn_ext []u8) ![]u8 {
	encoded_tp := encode_transport_parameters(server_transport_params)!
	tp_ext := encode_extension(ext_quic_transport_parameters, encoded_tp)!

	extensions_len := alpn_ext.len + tp_ext.len
	mut body := []u8{cap: 2 + extensions_len}
	body << u8(extensions_len >> 8)
	body << u8(extensions_len)
	body << alpn_ext
	body << tp_ext
	return encode_handshake_message(.encrypted_extensions, body)!
}

// Build one CertificateEntry directly in the message body.
fn build_fake_certificate(request_context []u8, extensions []u8) ![]u8 {
	cert_der := handshake_test_cert_der
	entry_len := 3 + cert_der.len + 2 + extensions.len
	mut body := []u8{cap: 4 + request_context.len + entry_len}
	body << u8(request_context.len)
	body << request_context
	body << u8(entry_len >> 16)
	body << u8(entry_len >> 8)
	body << u8(entry_len)
	body << u8(cert_der.len >> 16)
	body << u8(cert_der.len >> 8)
	body << u8(cert_der.len)
	body << cert_der
	body << u8(extensions.len >> 8)
	body << u8(extensions.len)
	body << extensions
	return encode_handshake_message(.certificate, body)!
}

fn build_fake_certificate_verify(algorithm u16, signature []u8) ![]u8 {
	mut body := []u8{cap: 4 + signature.len}
	body << u8(algorithm >> 8)
	body << u8(algorithm)
	body << u8(signature.len >> 8)
	body << u8(signature.len)
	body << signature
	return encode_handshake_message(.certificate_verify, body)!
}

// The suite owns this key. Fixtures that never perform key agreement
// borrow it to initialize the required ECDHE field and must not free it.
struct TestServerHello {
	hello        HandshakeFixture
	key          ecdsa.PrivateKey
	public_bytes []u8
}

const test_server = make_test_server_hello()!

fn make_test_server_hello() !TestServerHello {
	server_pub, server_priv := ecdsa.generate_key(nid: .prime256v1)!
	defer {
		server_pub.free()
	}
	public_bytes := server_pub.uncompressed_bytes() or {
		server_priv.free()
		return err
	}
	hello := server_hello_for_key(public_bytes) or {
		server_priv.free()
		return err
	}
	return TestServerHello{ hello: hello, key: server_priv, public_bytes: public_bytes }
}

fn testsuite_end() {
	test_server.key.free()
}

fn server_hello_for_key(public_bytes []u8) !HandshakeFixture {
	framed := build_fake_server_hello(handshake_server_random, public_bytes,
		cipher_suite_tls_aes_128_gcm_sha256)!
	return parse_test_message(framed, .server_hello)
}

// Only the Finished exchange needs the server's independent key schedule.
fn derive_test_server_secrets(server_priv ecdsa.PrivateKey, client_hello []u8, ch_sh_hash []u8) !HandshakeSecrets {
	client_key_exchange := extract_client_hello_key_exchange(client_hello)!
	client_pub := ecdsa.PublicKey.from_uncompressed_bytes(client_key_exchange, nid: .prime256v1)!
	defer {
		client_pub.free()
	}
	shared_secret := server_priv.derive_shared_secret(client_pub)!
	early_secret := derive_early_secret()!
	return derive_handshake_secrets(early_secret, shared_secret, ch_sh_hash)
}

// client_original_dcid is the fixed test value used throughout this
// file's fake-server flow for the client's own original
// destination_connection_id (the DCID the client chose for its very first
// Initial packet) -- distinct from server_initial_scid (the SERVER's own
// source connection ID) and from ClientHandshakeParams' own
// initial_source_connection_id transport parameter (the CLIENT's SCID).
// None of these three IDs are the same concept; reusing similar-looking
// dummy byte values for them in earlier tests is exactly the kind of thing
// that makes it easy to conflate what they each authenticate, so this one
// gets a visibly distinct value.
const client_original_dcid = [u8(0xde), 0xad, 0xbe, 0xef]
const handshake_client_scid = [u8(1), 2, 3, 4]
const zero_length_scid = []u8{}
const handshake_server_scid = [u8(0xaa), 0xbb, 0xcc, 0xdd]
const handshake_test_extensions = parse_test_message(build_fake_encrypted_extensions(QuicTransportParameters{
	initial_source_connection_id:       handshake_server_scid
	original_destination_connection_id: client_original_dcid
})!, .encrypted_extensions)!

const client_random_11 = []u8{len: 32, init: 0x11}

fn start_with_server_hello(client_random []u8, hello HandshakeFixture) !(&Tls13ClientHandshake, []u8) {
	mut h, client_hello := Tls13ClientHandshake.start(ClientHandshakeParams{
		random:               client_random
		server_name:          'example.com'
		transport_parameters: QuicTransportParameters{
			initial_source_connection_id: handshake_client_scid
		}
		ca_bundle_pem:        handshake_test_cert_pem
		alpn_protocols:       ['h3']
	})!

	h.process_server_hello(hello.message, hello.framed) or {
		h.free()
		return err
	}

	return h, client_hello
}

fn process_test_extensions(mut h Tls13ClientHandshake) ! {
	ee := handshake_test_extensions
	h.process_encrypted_extensions(ee.message, ee.framed, handshake_server_scid, client_original_dcid, none)!
	assert h.state() == .wait_certificate
	alpn := h.negotiated_alpn() or { return error('missing ALPN') }
	scid := h.peer_transport_parameters.initial_source_connection_id or { return error('missing initial SCID') }
	dcid := h.peer_transport_parameters.original_destination_connection_id or { return error('missing original DCID') }
	assert alpn == 'h3'
	assert scid == handshake_server_scid
	assert dcid == client_original_dcid
}

// Bypass trust validation for the self-signed fixture, keeping the same
// transcript checkpoint as a successfully processed Certificate.
fn install_test_certificate(mut h Tls13ClientHandshake) ! {
	assert h.state() == .wait_certificate
	real_chain := mbedtls.build_certificate_chain([handshake_test_cert_der])!
	h.accumulate(handshake_test_certificate.framed)
	h.verified_chain = &VerifiedCertificateChain{
		chain: real_chain
	}
	h.certificate_transcript_hash = h.transcript_hash()
	h.state = .wait_certificate_verify
}

fn concat_bytes(a []u8, b []u8) []u8 {
	mut out := []u8{cap: a.len + b.len}
	out << a
	out << b
	return out
}

// A processing error is fatal. Give each rejection its own state and
// nonempty transcript.
fn encrypted_extensions_fixture() Tls13ClientHandshake {
	return Tls13ClientHandshake{
		ephemeral:      fake_server_ephemeral()
		state:          .wait_encrypted_extensions
		transcript:     test_server.hello.framed.clone()
		alpn_protocols: ['h3']
	}
}

fn test_process_encrypted_extensions_rejects_invalid_alpn_and_missing_quic_transport_parameters() {
	params := QuicTransportParameters{
		initial_source_connection_id:       handshake_server_scid
		original_destination_connection_id: client_original_dcid
	}
	// RFC 9001 §8.1 requires no_application_protocol for both an
	// unoffered protocol and a missing ALPN extension (#27680).
	for alpn in [handshake_h2_ext, []u8{}] {
		mut h := encrypted_extensions_fixture()
		before := h.transcript_hash()
		framed := build_fake_encrypted_extensions_with_alpn(params, alpn)!
		msg, _ := parse_handshake_message(framed)!
		h.process_encrypted_extensions(msg, framed, handshake_server_scid, client_original_dcid, none) or {
			expected := if alpn.len == 0 { 'alpn' } else { 'h2' }
			assert err.msg().contains(expected), err.msg()
			assert err.code() == int(tls_alert_to_quic_error(.no_application_protocol))
			assert h.state() == .wait_encrypted_extensions
			assert h.negotiated_alpn() == none
			assert h.transcript_hash() == before
			continue
		}
		assert false, 'accepted invalid ALPN extension ${alpn}'
	}

	// With valid ALPN but no transport parameters, RFC 9001 §8.2
	// requires missing_extension (QUIC error 0x016d, #27680).
	mut body := []u8{cap: 2 + handshake_h3_ext.len}
	body << u8(handshake_h3_ext.len >> 8)
	body << u8(handshake_h3_ext.len)
	body << handshake_h3_ext
	mut h := encrypted_extensions_fixture()
	before := h.transcript_hash()
	ee_framed := encode_handshake_message(.encrypted_extensions, body)!
	ee_msg, _ := parse_handshake_message(ee_framed)!
	h.process_encrypted_extensions(ee_msg, ee_framed, handshake_server_scid, client_original_dcid, none) or {
		assert err.msg().contains('quic_transport_parameters')
		assert err.code() == int(tls_alert_to_quic_error(.missing_extension))
		assert h.state() == .wait_encrypted_extensions
		assert h.transcript_hash() == before
		return
	}
	assert false, 'expected an error for EncryptedExtensions missing the quic_transport_parameters extension'
}

fn assert_connection_id_parameter_rejected(params QuicTransportParameters, name string) ! {
	mut h := encrypted_extensions_fixture()
	scid := params.initial_source_connection_id or { return error('missing initial SCID') }
	ee := parse_test_message(build_fake_encrypted_extensions(params)!, .encrypted_extensions)!
	before := h.transcript_hash()
	h.process_encrypted_extensions(ee.message, ee.framed, scid, client_original_dcid, none) or {
		assert err.msg().contains(name), err.msg()
		if scid.len == 0 {
			assert err.msg().contains('zero-length'), err.msg()
		}
		assert err.code() == int(quic_error_transport_parameter)
		assert h.state() == .wait_encrypted_extensions
		assert h.transcript_hash() == before
		return
	}
	assert false, 'accepted invalid ${name}'
}

fn test_process_encrypted_extensions_rejects_invalid_connection_id_parameters() {
	// Only the handshake can compare these fields with the server's
	// zero-length packet header SCID. Each is valid in isolation (#27680).
	assert_connection_id_parameter_rejected(QuicTransportParameters{
		initial_source_connection_id:       zero_length_scid
		original_destination_connection_id: client_original_dcid
		stateless_reset_token:              []u8{len: 16, init: 0xAB}
	}, 'stateless_reset_token')!
	assert_connection_id_parameter_rejected(QuicTransportParameters{
		initial_source_connection_id:       zero_length_scid
		original_destination_connection_id: client_original_dcid
		preferred_address:                  PreferredAddress{
			connection_id:         [u8(1), 2, 3, 4]
			stateless_reset_token: []u8{len: 16, init: 0xCD}
		}
	}, 'preferred_address')!

	// RFC 9000 §7.3 requires the original DCID to match the client's first
	// Initial and forbids a Retry SCID when the client received no Retry.
	assert_connection_id_parameter_rejected(QuicTransportParameters{
		initial_source_connection_id:       handshake_server_scid
		original_destination_connection_id: []u8{len: 4, init: 0xff}
	}, 'original_destination_connection_id')!
	assert_connection_id_parameter_rejected(QuicTransportParameters{
		initial_source_connection_id:       handshake_server_scid
		original_destination_connection_id: client_original_dcid
		retry_source_connection_id:         []u8{len: 4, init: 9}
	}, 'retry_source_connection_id')!
}

// Install a verified chain directly to exercise CertificateVerify and Finished
// with real RSA-PSS and HMAC. The rejection tests cover the self-signed
// certificate's trust failure. Compare the client's application secrets and
// Finished with values derived independently on the server side.
fn test_handshake_certificate_verify_and_finished_with_real_cryptography() {
	server_pub, server_priv := ecdsa.generate_key(nid: .prime256v1)!
	defer {
		server_pub.free()
		server_priv.free()
	}
	server_hello := server_hello_for_key(server_pub.uncompressed_bytes()!)!
	mut h, client_hello := start_with_server_hello(client_random_11, server_hello)!
	defer {
		h.free()
	}
	mut server_transcript := concat_bytes(client_hello, server_hello.framed)
	server_secrets := derive_test_server_secrets(server_priv, client_hello, sha256.sum256(server_transcript))!

	process_test_extensions(mut h)!
	server_transcript << handshake_test_extensions.framed
	server_transcript << handshake_test_certificate.framed
	server_transcript_hash := sha256.sum256(server_transcript)
	install_test_certificate(mut h)!
	assert h.certificate_transcript_hash == server_transcript_hash

	signed_content := certificate_verify_signed_content(.server, server_transcript_hash)
	sig := fake_server_sign_certificate_verify(signed_content)!
	cv_framed := build_fake_certificate_verify(sig_scheme_rsa_pss_rsae_sha256, sig)!
	cv_msg, _ := parse_handshake_message(cv_framed)!
	h.process_certificate_verify(cv_msg, cv_framed)!
	assert h.state() == .wait_finished

	server_transcript << cv_framed
	cv_transcript_hash := sha256.sum256(server_transcript)
	server_verify_data := compute_finished_verify_data(server_secrets.server_secret, cv_transcript_hash)!
	// Exercise rejection at the actual CertificateVerify checkpoint before
	// checking the valid Finished against the same, unchanged transcript.
	mut corrupted := server_verify_data.clone()
	corrupted[corrupted.len - 1] ^= 1
	check_bad_finished(mut h, corrupted)!

	server_finished_framed := encode_handshake_message(.finished, server_verify_data)!
	finished_msg, _ := parse_handshake_message(server_finished_framed)!
	client_finished_framed, app_secrets := h.process_finished(finished_msg, server_finished_framed)!
	assert h.state() == .connected

	// Client Finished and application secrets both use the transcript
	// through the server's Finished.
	server_transcript << server_finished_framed
	pre_client_finished_hash := sha256.sum256(server_transcript)
	client_finished := parse_test_message(client_finished_framed, .finished)!
	ok := verify_finished(server_secrets.client_secret, pre_client_finished_hash, client_finished.message.body)!
	assert ok
	server_transcript << client_finished.framed
	assert h.transcript == server_transcript
	server_app := derive_application_secrets(server_secrets.handshake_secret, pre_client_finished_hash)!
	assert app_secrets == server_app
	assert app_secrets.master_secret.len == 32
	assert app_secrets.client_secret.len == 32
	assert app_secrets.server_secret.len == 32
}

// test_process_certificate_verify_rejects_unoffered_algorithm is a
// regression test for a Codex finding (vlang/v#27680
// pullrequestreview-4806500473): parse_certificate_verify's "algorithm not
// offered" error used to be a plain error() (code 0), so
// process_certificate_verify's caller always remapped it to the generic
// decode_error alert regardless -- same class of gap as the
// process_server_hello/process_encrypted_extensions fixes already in this
// file, just for a third message type.
fn test_process_certificate_verify_rejects_unoffered_algorithm() {
	mut h := encrypted_extensions_fixture()
	process_test_extensions(mut h)!
	install_test_certificate(mut h)!
	defer {
		// The fixture borrows the suite's key and owns only this chain.
		h.verified_chain.free()
	}

	// rsa_pkcs1_sha256 (0x0401) -- a real SignatureScheme, just not one v1
	// offers in signature_algorithms (only ecdsa_secp256r1_sha256/
	// rsa_pss_rsae_sha256/384/512 are offered there).
	cv_framed := build_fake_certificate_verify(0x0401, [u8(1), 2, 3])!
	cv_msg, _ := parse_handshake_message(cv_framed)!
	h.process_certificate_verify(cv_msg, cv_framed) or {
		assert err.msg().contains('not offered')
		assert err.code() == int(tls_alert_to_quic_error(.illegal_parameter))
		assert h.state() == .wait_certificate_verify
		assert h.transcript_hash() == h.certificate_transcript_hash
		return
	}
	assert false, 'expected an error for a CertificateVerify algorithm not in signature_algorithms'
}

fn assert_server_hello_rejected(mut h Tls13ClientHandshake, framed []u8, alert TlsAlert, expected string) ! {
	hello := parse_test_message(framed, .server_hello)!
	before := h.transcript_hash()
	h.process_server_hello(hello.message, hello.framed) or {
		assert err.msg().contains(expected), err.msg()
		assert err.code() == int(tls_alert_to_quic_error(alert))
		assert h.state() == .wait_server_hello
		assert h.transcript_hash() == before
		return
	}
	assert false, 'expected ServerHello processing to fail with ${alert}'
}

fn test_process_server_hello_rejects_unoffered_cipher_suite_and_second_hello_retry_request() {
	client_random := []u8{len: 32, init: 0x55}
	client_hello := build_client_hello(ClientHelloParams{
		random:               client_random
		server_name:          'example.com'
		ecdhe_public_key:     test_server.public_bytes
		transport_parameters: QuicTransportParameters{
			initial_source_connection_id: handshake_client_scid
		}
		alpn_protocols:       ['h3']
	})!
	mut h := Tls13ClientHandshake{
		ephemeral:  fake_server_ephemeral()
		state:      .wait_server_hello
		transcript: client_hello.clone()
	}
	client_key_exchange := extract_client_hello_key_exchange(client_hello)!

	server_random := []u8{len: 32, init: 0x66}
	// TLS_AES_256_GCM_SHA384 was never offered.
	bad_sh_framed := build_fake_server_hello(server_random, client_key_exchange, 0x1302)!
	assert_server_hello_rejected(mut h, bad_sh_framed, .illegal_parameter, 'cipher_suite')!

	// RFC 8446 §4.1.4 requires unexpected_message on a second HelloRetryRequest.
	mut retry := Tls13ClientHandshake{
		ephemeral:               fake_server_ephemeral()
		state:                   .wait_server_hello
		transcript:              client_hello.clone()
		got_hello_retry_request: true
	}
	hrr_framed := build_fake_hello_retry_request()!
	assert_server_hello_rejected(mut retry, hrr_framed, .unexpected_message, 'second HelloRetryRequest')!
}

// A ServerHello that repeats an extension reaches the caller of process_server_hello with the
// illegal_parameter code the parser gave it, not the decode_error that a plain failure gets.
fn test_process_server_hello_keeps_the_code_of_a_repeated_extension() {
	mut body := [u8(0x03), 0x03]
	body << []u8{len: 32, init: 0x66}
	body << [u8(0)]
	body << [u8(cipher_suite_tls_aes_128_gcm_sha256 >> 8), u8(cipher_suite_tls_aes_128_gcm_sha256)]
	body << u8(0)
	body << [u8(0), 8, 0xff, 0x01, 0, 0, 0xff, 0x01, 0, 0]
	framed := encode_handshake_message(.server_hello, body)!
	mut h := Tls13ClientHandshake{
		ephemeral:  fake_server_ephemeral()
		state:      .wait_server_hello
		transcript: []u8{len: 4, init: 0x01}
	}
	assert_server_hello_rejected(mut h, framed, .illegal_parameter, 'duplicate')!
}

// The same for EncryptedExtensions: the parser's illegal_parameter is not remapped to decode_error.
fn test_process_encrypted_extensions_keeps_the_code_of_a_repeated_extension() {
	mut h := encrypted_extensions_fixture()
	before := h.transcript_hash()
	body := [u8(0), 8, 0xff, 0x01, 0, 0, 0xff, 0x01, 0, 0]
	framed := encode_handshake_message(.encrypted_extensions, body)!
	msg, _ := parse_handshake_message(framed)!
	h.process_encrypted_extensions(msg, framed, handshake_server_scid, client_original_dcid, none) or {
		assert err.msg().contains('duplicate'), err.msg()
		assert err.code() == int(tls_alert_to_quic_error(.illegal_parameter)), '${err.code()}'
		assert h.state() == .wait_encrypted_extensions
		assert h.transcript_hash() == before
		return
	}
	assert false, 'expected a repeated extension in EncryptedExtensions to fail'
}

fn build_fake_hello_retry_request() ![]u8 {
	ks_data := [u8(named_group_secp256r1 >> 8), u8(named_group_secp256r1)]
	ks_ext := encode_extension(ext_key_share, ks_data)!

	extensions_len := handshake_versions_ext.len + ks_ext.len
	mut body := []u8{cap: 2 + hello_retry_request_random.len + 4 + 2 + extensions_len}
	body << u8(0x03)
	body << u8(0x03)
	body << hello_retry_request_random[..]
	body << u8(0)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256 >> 8)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256)
	body << u8(0)
	body << u8(extensions_len >> 8)
	body << u8(extensions_len)
	body << handshake_versions_ext
	body << ks_ext
	return encode_handshake_message(.server_hello, body)!
}

fn assert_certificate_rejected(base &Tls13ClientHandshake, fixture HandshakeFixture, alert TlsAlert, expected string) {
	// Each fatal rejection needs its own transcript and handshake state.
	mut h := Tls13ClientHandshake{
		ephemeral:     fake_server_ephemeral()
		state:         base.state()
		transcript:    base.transcript.clone()
		ca_bundle_pem: handshake_test_cert_pem
		server_name:   'example.com'
	}
	before := h.transcript_hash()
	h.process_certificate_or_request(fixture.message, fixture.framed) or {
		assert err.msg().contains(expected), err.msg()
		assert err.code() == int(tls_alert_to_quic_error(alert))
		assert h.state() == .wait_certificate
		assert h.transcript_hash() == before
		return
	}
	assert false, 'expected certificate processing to fail with ${alert}'
}

fn test_process_certificate_or_request_rejects_client_auth_and_invalid_server_certificates() {
	mut h := encrypted_extensions_fixture()
	process_test_extensions(mut h)!

	request := parse_test_message(encode_handshake_message(.certificate_request, []u8{len: 1})!, .certificate_request)!
	assert_certificate_rejected(h, request, .handshake_failure, 'does not support')

	// RFC 8446 §4.4.2 requires an empty context for server authentication.
	nonempty_context := parse_test_message(build_fake_certificate([u8(0xab)], []u8{})!, .certificate)!
	assert_certificate_rejected(h, nonempty_context, .illegal_parameter, 'certificate_request_context')

	// supported_versions (43) is illegal in a CertificateEntry. Preserve
	// the parser's unsupported_extension alert instead of mapping it to decode_error (#27680).
	illegal_extension := parse_test_message(build_fake_certificate([]u8{}, [u8(0), 43, 0, 1, 0x03])!, .certificate)!
	assert_certificate_rejected(h, illegal_extension, .unsupported_extension, 'did not offer')

	// The well-formed self-signed certificate reaches chain verification.
	assert_certificate_rejected(h, handshake_test_certificate, .bad_certificate, 'verification failed')
}

fn test_process_finished_rejects_bad_verify_data() {
	mut h := encrypted_extensions_fixture()
	// The full handshake test covers ECDHE. Use a fixed shared secret here
	// and corrupt exactly one bit of the expected server Finished.
	shared_secret := []u8{len: 32, init: 0x77}
	h.handshake_secrets = derive_handshake_secrets(derive_early_secret()!, shared_secret, h.transcript_hash())!
	process_test_extensions(mut h)!
	h.state = .wait_finished
	mut verify_data := compute_finished_verify_data(h.handshake_secrets.server_secret, h.transcript_hash())!
	verify_data[0] ^= 1
	check_bad_finished(mut h, verify_data)!
}

fn check_bad_finished(mut h Tls13ClientHandshake, bad_verify_data []u8) ! {
	before := h.transcript_hash()
	bad_finished_framed := encode_handshake_message(.finished, bad_verify_data)!
	finished_msg, _ := parse_handshake_message(bad_finished_framed)!
	h.process_finished(finished_msg, bad_finished_framed) or {
		assert err.msg().contains('verify_data')
		assert err.code() == int(tls_alert_to_quic_error(.decrypt_error))
		assert h.state() == .wait_finished
		assert h.transcript_hash() == before
		assert h.application_secrets == ApplicationSecrets{}
		return
	}
	assert false, 'expected a bad Finished verify_data to be rejected'
}

// test_free_is_idempotent is a regression test for a /vreview finding:
// Tls13ClientHandshake.free() originally called h.ecdhe_private.free()
// unconditionally, with no guard against a second call. Unlike
// VerifiedCertificateChain.free() (which nulls its own pointer, so a
// second call safely no-ops), ecdsa.PrivateKey.free() has no such
// self-guard -- calling it twice on the same underlying EVP_PKEY is a
// real, empirically-confirmed crash (OpenSSL's EVP_PKEY_free aborts on a
// double-free), not merely a theoretical concern like some of this
// codebase's other double-free discussions. The fix added a `freed bool`
// guard; this test would have reliably reproduced the original bug as a
// process abort, not a clean test failure.
fn test_free_is_idempotent() {
	mut h, _ := Tls13ClientHandshake.start(ClientHandshakeParams{
		random:               client_random_11
		server_name:          'example.com'
		transport_parameters: QuicTransportParameters{
			initial_source_connection_id: handshake_client_scid
		}
		ca_bundle_pem:        ''
		alpn_protocols:       ['h3']
	})!
	h.free()
	h.free() // must not double-free
}

// test_application_secrets_and_handshake_secrets_return_independent_copies is
// a regression test for a /vreview finding: application_secrets() and
// handshake_secrets() returned h.application_secrets/h.handshake_secrets
// directly -- V's plain struct/array assignment shares []u8 backing storage
// rather than deep-copying it. HandshakeSecrets/ApplicationSecrets fields
// are `pub:` (read-only), so V's checker blocks the naive
// `snapshot.client_secret[0] = x` and even `mut arr := snapshot.client_secret`
// (it demands an explicit `.clone()`) -- but neither guard stops a caller
// reaching the same backing storage via `unsafe { arr.data }`, the same
// raw-pointer escape hatch this codebase's own OpenSSL/mbedTLS interop code
// already uses throughout net.quic. Mirrors crypto_stream_test.v's own
// test_crypto_stream_reassembler_data_returns_independent_copy for the same
// bug class.
fn test_application_secrets_and_handshake_secrets_return_independent_copies() {
	h := Tls13ClientHandshake{
		ephemeral:           fake_server_ephemeral()
		state:               .connected
		handshake_secrets:   HandshakeSecrets{
			handshake_secret: [u8(1), 2, 3]
			client_secret:    [u8(4), 5, 6]
			server_secret:    [u8(7), 8, 9]
		}
		application_secrets: ApplicationSecrets{
			master_secret: [u8(10), 11, 12]
			client_secret: [u8(13), 14, 15]
			server_secret: [u8(16), 17, 18]
		}
	}

	hs_snapshot := h.handshake_secrets()
	as_snapshot := h.application_secrets()
	unsafe {
		mut hs_handshake_secret := &u8(hs_snapshot.handshake_secret.data)
		hs_handshake_secret[0] = 0xff
		mut hs_client_secret := &u8(hs_snapshot.client_secret.data)
		hs_client_secret[0] = 0xff
		mut hs_server_secret := &u8(hs_snapshot.server_secret.data)
		hs_server_secret[0] = 0xff

		mut as_master_secret := &u8(as_snapshot.master_secret.data)
		as_master_secret[0] = 0xff
		mut as_client_secret := &u8(as_snapshot.client_secret.data)
		as_client_secret[0] = 0xff
		mut as_server_secret := &u8(as_snapshot.server_secret.data)
		as_server_secret[0] = 0xff
	}
	assert h.handshake_secrets.handshake_secret[0] == 1
	assert h.handshake_secrets.client_secret[0] == 4
	assert h.handshake_secrets.server_secret[0] == 7
	assert h.application_secrets.master_secret[0] == 10
	assert h.application_secrets.client_secret[0] == 13
	assert h.application_secrets.server_secret[0] == 16
}

fn test_x25519_client_hello_and_server_hello_agree() ! {
	params := ClientHandshakeParams{
		random:               []u8{len: 32, init: 0x11}
		server_name:          'example.com'
		transport_parameters: QuicTransportParameters{
			initial_source_connection_id: []u8{len: 8}
		}
		ca_bundle_pem:        ''
		alpn_protocols:       ['h3']
		group:                named_group_x25519
	}
	mut h, client_hello := Tls13ClientHandshake.start(params)!
	defer {
		h.free()
	}
	client_public := extract_client_hello_key_exchange_for_group(client_hello, named_group_x25519)!

	mut server_key := x25519.PrivateKey.new()!
	defer {
		unsafe {
			server_key.free()
		}
	}
	server_public := server_key.public_key()!
	server_public_bytes := server_public.bytes()!
	server_hello := build_fake_server_hello_for_group([]u8{len: 32, init: 0x22},
		named_group_x25519, server_public_bytes)!
	sh_msg, _ := parse_handshake_message(server_hello)!
	secrets := h.process_server_hello(sh_msg, server_hello)!

	shared := server_key.x25519(client_public)!
	mut transcript := client_hello.clone()
	transcript << server_hello
	expected := derive_handshake_secrets(derive_early_secret()!, shared, sha256.sum256(transcript))!
	assert secrets.handshake_secret == expected.handshake_secret
	assert secrets.client_secret == expected.client_secret
	assert secrets.server_secret == expected.server_secret
}

// build_fake_hello_retry_request_with builds an HRR selecting `group` and
// carrying `cookie` (RFC 8446 §4.1.4), the shape a retry-aware server sends.
fn build_fake_hello_retry_request_with(group ?u16, cookie []u8) ![]u8 {
	mut body := []u8{}
	body << u8(0x03)
	body << u8(0x03)
	body << hello_retry_request_random[..].clone()
	body << u8(0) // legacy_session_id_echo
	body << u8(cipher_suite_tls_aes_128_gcm_sha256 >> 8)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256)
	body << u8(0) // legacy_compression_method
	mut ext := []u8{}
	mut sv := []u8{}
	sv << u8(tls_version_1_3 >> 8)
	sv << u8(tls_version_1_3)
	ext << encode_extension(ext_supported_versions, sv)!
	mut ks := []u8{}
	if g := group {
		ks << u8(g >> 8)
		ks << u8(g)
		ext << encode_extension(ext_key_share, ks)!
	}
	mut ck := []u8{}
	if cookie.len > 0 {
		ck << u8(cookie.len >> 8)
		ck << u8(cookie.len)
		ck << cookie
		ext << encode_extension(ext_cookie, ck)!
	}
	body << u8(ext.len >> 8)
	body << u8(ext.len)
	body << ext
	return encode_handshake_message(.server_hello, body)!
}

fn test_client_completes_hello_retry_with_cookie_and_new_group() ! {
	params := ClientHandshakeParams{
		random:               []u8{len: 32, init: 0x11}
		server_name:          'example.com'
		transport_parameters: QuicTransportParameters{
			initial_source_connection_id: []u8{len: 8}
		}
		ca_bundle_pem:        ''
		alpn_protocols:       ['h3']
		group:                named_group_x25519
		supported_groups:     [named_group_x25519, named_group_secp256r1]
	}
	mut h, client_hello1 := Tls13ClientHandshake.start(params)!
	defer {
		h.free()
	}

	// The server asks for P-256 and sets a cookie.
	hrr := build_fake_hello_retry_request_with(named_group_secp256r1, 'retry-cookie'.bytes())!
	hrr_msg, _ := parse_handshake_message(hrr)!
	retry := h.process_server_hello_or_retry(hrr_msg, hrr)!
	client_hello2 := match retry {
		ClientHelloRetry { retry.client_hello }
		else { panic('expected ClientHello2') }
	}
	ch2_msg, _ := parse_handshake_message(client_hello2)!
	// ClientHello2 keeps ClientHello1's random (RFC 8446 §4.1.4).
	assert ch2_msg.body[2..34] == []u8{len: 32, init: 0x11}

	client_public := extract_client_hello_key_exchange_for_group(client_hello2, named_group_secp256r1)!
	server_public, server_private := ecdsa.generate_key(nid: .prime256v1)!
	defer {
		server_public.free()
		server_private.free()
	}
	server_public_bytes := server_public.uncompressed_bytes()!
	server_hello := build_fake_server_hello_for_group([]u8{len: 32, init: 0x22},
		named_group_secp256r1, server_public_bytes)!
	sh_msg, _ := parse_handshake_message(server_hello)!
	reply := h.process_server_hello_or_retry(sh_msg, server_hello)!
	secrets := match reply {
		HandshakeSecrets { reply }
		else { panic('expected HandshakeSecrets') }
	}

	client_public_key := ecdsa.PublicKey.from_uncompressed_bytes(client_public,
		nid: .prime256v1
	)!
	defer {
		client_public_key.free()
	}
	mut server_priv := server_private
	shared := server_priv.derive_shared_secret(client_public_key)!
	mut transcript := synthetic_client_hello1_hash(client_hello1)
	transcript << hrr
	transcript << client_hello2
	transcript << server_hello
	expected := derive_handshake_secrets(derive_early_secret()!, shared, sha256.sum256(transcript))!
	assert secrets.handshake_secret == expected.handshake_secret
	assert secrets.client_secret == expected.client_secret
	assert secrets.server_secret == expected.server_secret
}

// A cookie-only HelloRetryRequest changes nothing about the client's key
// share (RFC 8446 §4.1.4: ClientHello2 keeps key_share unless the HRR
// selected a group).
fn test_cookie_only_hello_retry_keeps_the_key_share() ! {
	params := ClientHandshakeParams{
		random:               []u8{len: 32, init: 0x11}
		server_name:          'example.com'
		transport_parameters: QuicTransportParameters{
			initial_source_connection_id: []u8{len: 8}
		}
		ca_bundle_pem:        ''
		alpn_protocols:       ['h3']
		group:                named_group_x25519
	}
	mut h, client_hello1 := Tls13ClientHandshake.start(params)!
	defer {
		h.free()
	}
	first_key := extract_client_hello_key_exchange_for_group(client_hello1, named_group_x25519)!
	hrr := build_fake_hello_retry_request_with(none, 'cookie-only'.bytes())!
	hrr_msg, _ := parse_handshake_message(hrr)!
	retry := h.process_server_hello_or_retry(hrr_msg, hrr)!
	client_hello2 := match retry {
		ClientHelloRetry { retry.client_hello }
		else { panic('expected ClientHello2') }
	}
	second_key := extract_client_hello_key_exchange_for_group(client_hello2, named_group_x25519)!
	assert second_key == first_key
}

// Client server_name rows: one normalisation (RFC 6066 §3: the HostName has no trailing dot and
// "Literal IPv4 and IPv6 addresses are not permitted") feeds both the ClientHello extension and
// the name the certificate is verified against.

fn sni_params(name string, group u16) ClientHandshakeParams {
	return ClientHandshakeParams{
		random:               []u8{len: 32, init: 0x11}
		server_name:          name
		transport_parameters: QuicTransportParameters{
			initial_source_connection_id: []u8{len: 8}
		}
		ca_bundle_pem:        ''
		alpn_protocols:       ['h3']
		group:                group
	}
}

// sent_server_name returns the host_name a ClientHello carries, or none when it has no
// server_name extension.
fn sent_server_name(hello []u8) !string {
	msg, _ := parse_handshake_message(hello)!
	parsed := parse_client_hello(msg.body)!
	ext := find_extension(parsed.extensions, ext_server_name) or { return '' }
	// ServerNameList length(2), NameType(1), name length(2), name.
	return ext.data[5..].bytestr()
}

// name_row_error returns '' when `name` gives the expected extension and verification name,
// and a description of the difference otherwise.
fn name_row_error(name string, want_sent string, want_verify string) !string {
	mut h, hello := Tls13ClientHandshake.start(sni_params(name, named_group_x25519))!
	defer {
		h.free()
	}
	got_sent := sent_server_name(hello)!
	if got_sent != want_sent {
		return '"${name}": extension "${got_sent}", want "${want_sent}"'
	}
	if h.server_name != want_verify {
		return '"${name}": verification name "${h.server_name}", want "${want_verify}"'
	}
	return ''
}

fn check_name_rows(rows map[string][]string) ! {
	mut wrong := []string{}
	for name, want in rows {
		msg := name_row_error(name, want[0], want[1])!
		if msg != '' {
			wrong << msg
		}
	}
	assert wrong.len == 0, wrong.join('; ')
}

fn test_client_server_name_keeps_a_plain_name() ! {
	check_name_rows({
		'example.com':     ['example.com', 'example.com']
		'1.2.3':           ['1.2.3', '1.2.3']
		'a]':              ['a]', 'a]']
		'[abc':            ['[abc', '[abc']
		// A name with a colon that is not an IPv6 address is still a name: host:port, a
		// colon with a non-hex character, a single colon, whitespace round an address.
		'example.com:443': ['example.com:443', 'example.com:443']
		'abc:443':         ['abc:443', 'abc:443']
		' 1.2.3.4':        [' 1.2.3.4', ' 1.2.3.4']
		'1.2.3.256':       ['1.2.3.256', '1.2.3.256']
		'1.2.3.4.5':       ['1.2.3.4.5', '1.2.3.4.5']
		'fe80::1%':        ['fe80::1%', 'fe80::1%']
		'g::1':            ['g::1', 'g::1']
		'1::g':            ['1::g', '1::g']
		'1:g:1':           ['1:g:1', '1:g:1']
		'1.2.3.4%eth0':    ['1.2.3.4%eth0', '1.2.3.4%eth0']
		'1..2.3':          ['1..2.3', '1..2.3']
		'0001.2.3.4':      ['0001.2.3.4', '0001.2.3.4']
		'1.2.3.4a':        ['1.2.3.4a', '1.2.3.4a']
	})!
}

fn test_client_server_name_strips_exactly_one_trailing_dot_for_both_uses() ! {
	long_label := 'a'.repeat(63)
	check_name_rows({
		'example.com.':   ['example.com', 'example.com']
		'example.com..':  ['example.com.', 'example.com.']
		'localhost.':     ['localhost', 'localhost']
		'${long_label}.': [long_label, long_label]
	})!
}

fn test_client_server_name_omits_the_extension_for_an_ip_literal_and_still_verifies_the_address() ! {
	check_name_rows({
		'127.0.0.1':       ['', '127.0.0.1']
		'::1':             ['', '::1']
		'1.2.3.4.':        ['', '1.2.3.4']
		'::ffff:1.2.3.4':  ['', '::ffff:1.2.3.4']
		'fe80::1%eth0':    ['', 'fe80::1%eth0']
		'2001:DB8::1':     ['', '2001:DB8::1']
		'255.255.255.255': ['', '255.255.255.255']
	})!
}

fn test_client_server_name_drops_the_brackets_of_an_ipv6_literal() ! {
	check_name_rows({
		'[::1]':           ['', '::1']
		'[fe80::1]':       ['', 'fe80::1']
		'[::1].':          ['', '::1']
		'[example.com]':   ['example.com', 'example.com']
		'[example.com].':  ['example.com', 'example.com']
		'[example.com.]':  ['example.com', 'example.com']
		'[example.com.].': ['example.com', 'example.com']
	})!
}

// One dot outside the brackets and one inside are each removed, and a dot is never removed twice
// from either place.
fn test_client_server_name_strips_one_dot_outside_and_one_inside_the_brackets() ! {
	check_name_rows({
		'[example.com..]': ['example.com.', 'example.com.']
		'[example.com]..': ['[example.com].', '[example.com].']
		'x..':             ['x.', 'x.']
		'a].':             ['a]', 'a]']
		'[a.':             ['[a', '[a']
	})!
}

fn test_client_server_name_refuses_a_name_with_nothing_left() ! {
	for name in ['', '.', '[]', '[.]', '[].', '[.].'] {
		Tls13ClientHandshake.start(sni_params(name, named_group_x25519)) or { continue }
		assert false, 'start accepted the name "${name}"'
	}
}

fn test_client_server_name_retry_hello_uses_the_same_normalised_name() ! {
	mut wrong := []string{}
	for row in [['example.com.', 'example.com'], ['127.0.0.1', ''], ['[::1]', '']] {
		mut h, _ := Tls13ClientHandshake.start(sni_params(row[0], named_group_x25519))!
		hrr := build_fake_hello_retry_request_with(none, 'cookie-only'.bytes())!
		hrr_msg, _ := parse_handshake_message(hrr)!
		retry := h.process_server_hello_or_retry(hrr_msg, hrr)!
		hello2 := match retry {
			ClientHelloRetry { retry.client_hello }
			else { panic('expected ClientHello2') }
		}
		got := sent_server_name(hello2)!
		if got != row[1] {
			wrong << '"${row[0]}": retry extension ${got}, want ${row[1]}'
		}
		h.free()
	}
	assert wrong.len == 0, wrong.join('; ')
}
