// vtest build: present_openssl?
module quic

import crypto.ecdsa
import crypto.sha256
import encoding.base64
import net.mbedtls
import crypto.x25519

// A compact real P-256 leaf/root chain used to exercise certificate-signature
// selection. The leaf is ECDSA-with-SHA256 signed by the root; the root is
// terminal and self-issued, so RFC 8446 permits treating it as the trust
// anchor. These tests stop before client-side CertificateVerify processing,
// so their independently generated signing key does not need to match this
// chain; accept_test.v covers a fully matching end-to-end identity.
const server_handshake_test_leaf_cert_der_base64 = 'MIIBITCBxwIJAPszZeh+2b2QMAoGCCqGSM49BAMCMBsxGTAXBgNVBAMMEFYtUVVJQy10ZXN0LXJvb3QwIBcNMjYwOTA4MDcyNjQ2WhgPMjEyNjA4MTUwNzI2NDZaMBQxEjAQBgNVBAMMCWxvY2FsaG9zdDBZMBMGByqGSM49AgEGCCqGSM49AwEHA0IABPxSk5CETDEek0LCNgKYasy38K0QOL3d3u8oTqH92OABcJA2MkOiaWnuzaqUT0vBEHZD9gUPp+KvYvahkKN31REwCgYIKoZIzj0EAwIDSQAwRgIhAKXsIUeaaJ9RZ51sVA73vFB6CkvMQHwhHJ3QbzERvmV6AiEA5ru++hbk4HbJbVs/pnZ3H7OZXP/WBlHx0j8pKJ4Hjpg='
const server_handshake_test_root_cert_der_base64 = 'MIIBJjCBzgIJAN+uQ78XPk1wMAoGCCqGSM49BAMCMBsxGTAXBgNVBAMMEFYtUVVJQy10ZXN0LXJvb3QwIBcNMjYwOTA4MDcyNjI3WhgPMjEyNjA4MTUwNzI2MjdaMBsxGTAXBgNVBAMMEFYtUVVJQy10ZXN0LXJvb3QwWTATBgcqhkjOPQIBBggqhkjOPQMBBwNCAASlxkqBRtZT4ny1AEo2YVfJ1K+ut2UGcV302R9oOEi3GE57ZHPYS2M/gvhxgp2mlvDCG5Ri4SZC8HDQWJZcpeYeMAoGCCqGSM49BAMCA0cAMEQCIGH7kvcAlEu3bIl6o5oJ5CICOPgETS9JEwGQpcYTe/QUAiBTd51W5yceV7CiBsTCx9hiLk/GJbTHJaE54D46q3RlVg=='

// server_handshake_test_client_params builds a valid, deterministic
// ClientHandshakeParams -- the exact same shape a real client would send,
// reused across every test in this file so each one only varies what it's
// actually testing.
fn server_handshake_test_client_params() ClientHandshakeParams {
	return ClientHandshakeParams{
		random:               []u8{len: 32, init: 0x11}
		server_name:          'example.com'
		transport_parameters: QuicTransportParameters{
			initial_source_connection_id: []u8{len: 8, init: 0xaa}
		}
		ca_bundle_pem:        ''
		alpn_protocols:       ['h3']
	}
}

// server_handshake_test_server_params builds a valid, deterministic
// ServerHandshakeParams. `signing_key` is generated fresh per call (cheap,
// P-256) rather than shared, so tests never accidentally depend on
// call-ordering.
fn server_handshake_test_server_params() !ServerHandshakeParams {
	public_key, signing_key := ecdsa.generate_key()!
	// The mbedTLS keys own C memory that the GC does not track: the caller frees
	// signing_key.
	public_key.free()
	return ServerHandshakeParams{
		transport_parameters:     QuicTransportParameters{
			initial_source_connection_id:       []u8{len: 8, init: 0xbb}
			original_destination_connection_id: []u8{len: 8, init: 0xaa}
		}
		supported_alpn_protocols: ['h3']
		certificate_chain:        [
			CertificateEntry{
				cert_data: base64.decode(server_handshake_test_leaf_cert_der_base64)
			},
			CertificateEntry{
				cert_data: base64.decode(server_handshake_test_root_cert_der_base64)
			},
		]
		signing_key:              signing_key
		server_hello_random:      []u8{len: 32, init: 0x22}
	}
}

// build_test_client_hello_body constructs a minimal but structurally valid
// ClientHello message BODY directly from this module's own low-level
// extension encoders (encode_supported_versions_extension,
// encode_key_share_extension, ...), with a caller-controlled
// transport_parameters -- unlike build_client_hello, this deliberately
// bypasses that function's own role-restriction checks (it refuses to
// encode a client-illegal transport parameter at all), so a test can
// construct the wire bytes a hand-crafted malicious or buggy client would
// send. encode_transport_parameters itself enforces no role restriction
// (that's the RECEIVING side's job, per its own doc comment) -- which is
// exactly what makes this possible.
fn build_test_client_hello_body(transport_parameters QuicTransportParameters) ![]u8 {
	return build_test_client_hello_body_with_group_extensions(transport_parameters, encode_supported_groups_extension()!, encode_key_share_extension(named_group_secp256r1, []u8{len: 65, init: 0x04})!)
}

fn build_test_client_hello_body_with_group_extensions(transport_parameters QuicTransportParameters, supported_groups_extension []u8, key_share_extension []u8) ![]u8 {
	return build_test_client_hello_body_with_extensions(transport_parameters, supported_groups_extension, key_share_extension, []u8{})
}

fn build_test_client_hello_body_with_extra_extensions(transport_parameters QuicTransportParameters, extra_extensions []u8) ![]u8 {
	return build_test_client_hello_body_with_extensions(transport_parameters, encode_supported_groups_extension()!, encode_key_share_extension(named_group_secp256r1, []u8{len: 65, init: 0x04})!, extra_extensions)
}

fn build_test_client_hello_body_with_extensions(transport_parameters QuicTransportParameters, supported_groups_extension []u8, key_share_extension []u8, extra_extensions []u8) ![]u8 {
	mut body := []u8{}
	body << u8(0x03)
	body << u8(0x03)
	body << []u8{len: 32}
	body << u8(0) // empty legacy_session_id
	body << u8(0)
	body << u8(2)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256 >> 8)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256)
	body << u8(1)
	body << u8(0)

	mut extensions := []u8{}
	extensions << encode_supported_versions_extension()!
	extensions << supported_groups_extension
	extensions << encode_signature_algorithms_extension()!
	extensions << encode_alpn_extension(['h3'])!
	extensions << key_share_extension
	extensions << encode_quic_transport_parameters_extension(transport_parameters)!
	extensions << extra_extensions

	body << u8(extensions.len >> 8)
	body << u8(extensions.len)
	body << extensions
	return body
}

fn server_handshake_test_signature_schemes_extension(typ u16, schemes []u16) ![]u8 {
	mut data := []u8{cap: 2 + schemes.len * 2}
	data << u8(schemes.len * 2 >> 8)
	data << u8(schemes.len * 2)
	for scheme in schemes {
		data << u8(scheme >> 8)
		data << u8(scheme)
	}
	return encode_extension(typ, data)
}

// server_handshake_test_valid_client_hello builds a ClientHello with a real
// P-256 key share but leaves extension 50 under test control. The shared
// low-level builder always includes signature_algorithms and does not include
// signature_algorithms_cert by default, which also makes the fallback case
// directly testable.
fn server_handshake_test_valid_client_hello(extra_extensions []u8) ![]u8 {
	client_public, client_private := ecdsa.generate_key(nid: .prime256v1)!
	defer {
		client_public.free()
		client_private.free()
	}
	key_exchange := client_public.uncompressed_bytes()!
	body := build_test_client_hello_body_with_extensions(QuicTransportParameters{
		initial_source_connection_id: []u8{len: 8}
	}, encode_supported_groups_extension()!, encode_key_share_extension(named_group_secp256r1, key_exchange)!, extra_extensions)!
	return encode_handshake_message(.client_hello, body)!
}

fn test_server_handshake_honors_signature_algorithms_cert_for_the_chain() {
	// signature_algorithms still offers ECDSA P-256 for CertificateVerify, but
	// extension 50 deliberately narrows certificate signatures to RSA-PKCS1.
	// The configured leaf is ECDSA-with-SHA256 and must therefore be rejected.
	cert_offer := server_handshake_test_signature_schemes_extension(ext_signature_algorithms_cert, [
		sig_scheme_rsa_pkcs1_sha256,
	])!
	client_hello := server_handshake_test_valid_client_hello(cert_offer)!
	msg, _ := parse_handshake_message(client_hello)!
	server_params := server_handshake_test_server_params()!
	defer {
		server_params.signing_key.free()
	}
	Tls13ServerHandshake.respond_to_client_hello(msg, client_hello, server_params) or {
		assert err.code() == int(tls_alert_to_quic_error(.handshake_failure))
		assert err.msg().contains('signature_algorithms_cert')
		assert err.msg().contains('0x0403')
		return
	}
	assert false, 'expected a certificate chain excluded by signature_algorithms_cert to be rejected'
}

fn test_server_handshake_rejects_malformed_signature_algorithms_cert() {
	// Its declared one-byte vector is invalid because SignatureScheme values
	// are exactly two bytes.
	malformed_cert_offer := encode_extension(ext_signature_algorithms_cert, [u8(0), 1, 4])!
	client_hello := server_handshake_test_valid_client_hello(malformed_cert_offer)!
	msg, _ := parse_handshake_message(client_hello)!
	server_params := server_handshake_test_server_params()!
	defer {
		server_params.signing_key.free()
	}
	Tls13ServerHandshake.respond_to_client_hello(msg, client_hello, server_params) or {
		assert err.code() == int(tls_alert_to_quic_error(.decode_error))
		assert err.msg().contains('signature_algorithms_cert')
		return
	}
	assert false, 'expected malformed signature_algorithms_cert to be rejected'
}

fn test_certificate_signature_selection_handles_an_omitted_root() {
	leaf_only := [CertificateEntry{
		cert_data: base64.decode(server_handshake_test_leaf_cert_der_base64)
	}]
	validate_certificate_chain_signature_algorithms(leaf_only, [
		sig_scheme_ecdsa_secp256r1_sha256,
	], 'signature_algorithms_cert')!
	validate_certificate_chain_signature_algorithms(leaf_only, [
		sig_scheme_rsa_pkcs1_sha256,
	], 'signature_algorithms_cert') or {
		assert err.msg().contains('0x0403')
		return
	}
	assert false, 'expected the omitted-root chain to require a compatible ECDSA digest scheme'
}

fn test_certificate_signature_selection_rejects_nonstandard_pss_parameters() {
	base := mbedtls.CertificateSignatureInfo{
		signature_public_key_type: mbedtls_pk_rsassa_pss
		signature_digest_type:     mbedtls_md_sha256
		signature_pss_mgf1_digest: mbedtls_md_sha256
		signature_pss_salt_len:    32
		issuer_public_key_type:    mbedtls_pk_rsa
		issuer_known:              true
	}
	assert certificate_signature_scheme(base)! == sig_scheme_rsa_pss_rsae_sha256
	certificate_signature_scheme(mbedtls.CertificateSignatureInfo{
		...base
		signature_pss_mgf1_digest: mbedtls_md_sha384
	}) or {
		assert err.msg().contains('MGF1 digest')
		certificate_signature_scheme(mbedtls.CertificateSignatureInfo{
			...base
			signature_pss_salt_len: 20
		}) or {
			assert err.msg().contains('salt length')
			return
		}
	}
	assert false, 'expected non-standard RSA-PSS certificate parameters to be rejected'
}

fn test_server_handshake_falls_back_to_signature_algorithms_for_the_chain() {
	client_hello := server_handshake_test_valid_client_hello([]u8{})!
	msg, _ := parse_handshake_message(client_hello)!
	server_params := server_handshake_test_server_params()!
	defer {
		server_params.signing_key.free()
	}
	mut handshake, flight := Tls13ServerHandshake.respond_to_client_hello(msg, client_hello, server_params)!
	defer {
		handshake.free()
	}
	assert flight.handshake_messages.len > 0
}

// test_server_handshake_negotiates_x25519 proves the server's X25519 path:
// it selects the group the client actually offered, and the handshake
// secrets it derives match an independent client-side computation
// (client private key x server public key) over the same transcript.
// A real self-signed P-256 certificate and its matching key, plus a second
// unrelated P-256 key for the mismatch test.
const credentials_test_cert_pem = '-----BEGIN CERTIFICATE-----\nMIIBfjCCASOgAwIBAgIUTFXyT3fRuxZfEnHKrQG/rLiEQlIwCgYIKoZIzj0EAwIw\nFDESMBAGA1UEAwwJbG9jYWxob3N0MB4XDTI2MTIxNjEyMDQwNVoXDTM2MTIxMzEy\nMDQwNVowFDESMBAGA1UEAwwJbG9jYWxob3N0MFkwEwYHKoZIzj0CAQYIKoZIzj0D\nAQcDQgAEtkJYhE+gp5YMdKypWBL3FybTcMGwYwPkGNkyDsh2P6fvL+ft+ExyOKQf\nGFv9w/U14riScJBDH3P8zRUJP2QYfaNTMFEwHQYDVR0OBBYEFFY6lbKx5X0d4h1o\nxTkG1YVmHyOUMB8GA1UdIwQYMBaAFFY6lbKx5X0d4h1oxTkG1YVmHyOUMA8GA1Ud\nEwEB/wQFMAMBAf8wCgYIKoZIzj0EAwIDSQAwRgIhAJDwVxrNrBSpd0Iy/Kvp7SxI\nnSul4Rnu5/BlFSsPdIA0AiEA6ok+9p6cdB5bdEbsA53WPlGeAKhjcjOBvbwt0ggT\nczo=\n-----END CERTIFICATE-----\n'

const credentials_test_key_pem = '-----BEGIN PRIVATE KEY-----\nMIGHAgEAMBMGByqGSM49AgEGCCqGSM49AwEHBG0wawIBAQQglXNQmO9qG7hceJYL\ngofc0lqsmO+7kvPQvjvdrrWQeWyhRANCAAS2QliET6Cnlgx0rKlYEvcXJtNwwbBj\nA+QY2TIOyHY/p+8v5+34THI4pB8YW/3D9TXiuJJwkEMfc/zNFQk/ZBh9\n-----END PRIVATE KEY-----\n'

const credentials_test_other_key_pem = '-----BEGIN PRIVATE KEY-----\nMIGHAgEAMBMGByqGSM49AgEGCCqGSM49AwEHBG0wawIBAQQg4n7Z4/sXMCzzrJwx\nErZw8LSnTKa3tcENWO4zpA6mV06hRANCAAQmzdxtziXwA+BLw35Ww6dcKQsJK+Zb\nt+3RUmkkLctlPBmknLAE4J6S+jpBE0xvf4iOC5P4nEx92P6PNYsmQFzc\n-----END PRIVATE KEY-----\n'

// test_supported_groups_extension builds a supported_groups extension for an
// arbitrary group list (the production encoder offers secp256r1 only).
fn build_test_supported_groups_extension(groups []u16) ![]u8 {
	mut list := []u8{}
	for group in groups {
		list << u8(group >> 8)
		list << u8(group)
	}
	mut data := []u8{}
	data << u8(list.len >> 8)
	data << u8(list.len)
	data << list
	return encode_extension(ext_supported_groups, data)
}

fn test_server_handshake_retries_when_supported_group_has_no_key_share() {
	// The client supports x25519 but its key_share is for secp384r1, which
	// this server does not implement: it must ask for x25519 via HRR.
	body := build_test_client_hello_body_with_group_extensions(QuicTransportParameters{
		initial_source_connection_id: []u8{len: 8}
	}, build_test_supported_groups_extension([named_group_x25519, u16(0x0018)])!, encode_key_share_extension(u16(0x0018),
		[]u8{len: 97, init: 0x04})!)!
	framed := encode_handshake_message(.client_hello, body)!
	msg := HandshakeMessage{
		typ:  .client_hello
		body: body
	}
	params := server_handshake_test_server_params()!
	defer {
		params.signing_key.free()
	}
	mut h, reply := Tls13ServerHandshake.start(msg, framed, params)!
	defer {
		h.free()
	}
	hrr := match reply {
		HelloRetryRequestFlight { reply }
		else { panic('expected HelloRetryRequest') }
	}
	hrr_msg, _ := parse_handshake_message(hrr.hello_retry_request)!
	parsed := parse_server_hello(hrr_msg.body)!
	assert parsed is ParsedHelloRetryRequest
	if parsed is ParsedHelloRetryRequest {
		assert parsed.selected_group? == named_group_x25519
	}
}

fn test_server_handshake_completes_after_hello_retry() {
	mut client_key := x25519.PrivateKey.new()!
	defer {
		unsafe {
			client_key.free()
		}
	}
	client_public := client_key.public_key()!
	client_public_bytes := client_public.bytes()!

	first_body := build_test_client_hello_body_with_group_extensions(QuicTransportParameters{
		initial_source_connection_id: []u8{len: 8}
	}, build_test_supported_groups_extension([named_group_x25519, u16(0x0018)])!, encode_key_share_extension(u16(0x0018),
		[]u8{len: 97, init: 0x04})!)!
	first_framed := encode_handshake_message(.client_hello, first_body)!
	params := server_handshake_test_server_params()!
	defer {
		params.signing_key.free()
	}
	mut h, reply := Tls13ServerHandshake.start(HandshakeMessage{ typ: .client_hello, body: first_body },
		first_framed, params)!
	hrr := match reply {
		HelloRetryRequestFlight { reply }
		else { panic('expected HelloRetryRequest') }
	}

	second_body := build_test_client_hello_body_with_group_extensions(QuicTransportParameters{
		initial_source_connection_id: []u8{len: 8}
	}, build_test_supported_groups_extension([named_group_x25519, u16(0x0018)])!, encode_key_share_extension(named_group_x25519,
		client_public_bytes)!)!
	second_framed := encode_handshake_message(.client_hello, second_body)!
	mut h2, flight := h.process_client_hello2(HandshakeMessage{
		typ:  .client_hello
		body: second_body
	}, second_framed, params)!
	defer {
		h.free()
		h2.free()
	}

	sh_msg, _ := parse_handshake_message(flight.server_hello)!
	parsed := parse_server_hello(sh_msg.body)!
	if parsed is ParsedServerHello {
		assert parsed.key_share_group == named_group_x25519
		shared := client_key.x25519(parsed.key_share_key_exchange)!
		mut transcript := synthetic_client_hello1_hash(first_framed)
		transcript << hrr.hello_retry_request
		transcript << second_framed
		transcript << flight.server_hello
		expected := derive_handshake_secrets(derive_early_secret()!, shared, sha256.sum256(transcript))!
		assert expected.client_secret == flight.handshake_secrets.client_secret
		assert expected.server_secret == flight.handshake_secrets.server_secret
	} else {
		assert false, 'expected a real ServerHello after HelloRetryRequest'
	}
}

fn test_server_handshake_rejects_client_hello2_that_changes_other_extensions() {
	first_body := build_test_client_hello_body_with_group_extensions(QuicTransportParameters{
		initial_source_connection_id: []u8{len: 8}
	}, build_test_supported_groups_extension([named_group_x25519, u16(0x0018)])!, encode_key_share_extension(u16(0x0018),
		[]u8{len: 97, init: 0x04})!)!
	first_framed := encode_handshake_message(.client_hello, first_body)!
	params := server_handshake_test_server_params()!
	defer {
		params.signing_key.free()
	}
	mut h, _ := Tls13ServerHandshake.start(HandshakeMessage{ typ: .client_hello, body: first_body },
		first_framed, params)!
	defer {
		h.free()
	}
	// The second ClientHello narrows supported_groups, which RFC 8446
	// §4.1.4 does not allow.
	second_body := build_test_client_hello_body_with_group_extensions(QuicTransportParameters{
		initial_source_connection_id: []u8{len: 8}
	}, build_test_supported_groups_extension([named_group_x25519])!, encode_key_share_extension(named_group_x25519,
		[]u8{len: 32, init: 0x05})!)!
	second_framed := encode_handshake_message(.client_hello, second_body)!
	h.process_client_hello2(HandshakeMessage{
		typ:  .client_hello
		body: second_body
	}, second_framed, params) or {
		assert err.msg().contains('differs from the first')
		return
	}
	assert false, 'expected a changed extension to be rejected'
}

fn test_load_server_credentials_from_pem() {
	mut creds := load_server_credentials(credentials_test_cert_pem, credentials_test_key_pem)!
	defer {
		creds.free()
	}
	assert creds.certificate_chain.len == 1
	// The loader already proved the key matches the leaf; an independent
	// signature round trip confirms the returned key is the usable one.
	challenge := 'independent check'.bytes()
	signature := creds.signing_key.sign(challenge, hash_config: .with_recommended_hash)!
	leaf := mbedtls.build_certificate_chain([creds.certificate_chain[0].cert_data])!
	defer {
		mbedtls.free_certificate_chain(leaf)
	}
	mbedtls.verify_ecdsa_signature(mbedtls.get_leaf_public_key(leaf), .sha256,
		sha256.sum256(challenge), signature)!
}

fn test_load_server_credentials_rejects_mismatched_key() {
	load_server_credentials(credentials_test_cert_pem, credentials_test_other_key_pem) or {
		assert err.msg().contains('does not match')
		return
	}
	assert false, 'expected a cert/key mismatch to be rejected'
}

fn test_server_handshake_negotiates_x25519() {
	mut client_key := x25519.PrivateKey.new()!
	defer {
		unsafe {
			client_key.free()
		}
	}
	client_public := client_key.public_key()!
	client_public_bytes := client_public.bytes()!

	mut groups := []u8{}
	groups << u8(named_group_x25519 >> 8)
	groups << u8(named_group_x25519)
	mut groups_data := []u8{}
	groups_data << u8(groups.len >> 8)
	groups_data << u8(groups.len)
	groups_data << groups
	supported_groups_ext := encode_extension(ext_supported_groups, groups_data)!
	key_share_ext := encode_key_share_extension(named_group_x25519, client_public_bytes)!

	body := build_test_client_hello_body_with_group_extensions(QuicTransportParameters{
		initial_source_connection_id: []u8{len: 8}
	}, supported_groups_ext, key_share_ext)!
	framed := encode_handshake_message(.client_hello, body)!
	msg := HandshakeMessage{
		typ:  .client_hello
		body: body
	}

	server_params := server_handshake_test_server_params()!
	defer {
		server_params.signing_key.free()
	}
	mut server_h, flight := Tls13ServerHandshake.respond_to_client_hello(msg, framed, server_params)!
	defer {
		server_h.free()
	}

	sh_msg, _ := parse_handshake_message(flight.server_hello)!
	parsed := parse_server_hello(sh_msg.body)!
	if parsed is ParsedServerHello {
		assert parsed.key_share_group == named_group_x25519
		expected_shared := client_key.x25519(parsed.key_share_key_exchange)!
		early_secret := derive_early_secret()!
		mut transcript := framed.clone()
		transcript << flight.server_hello
		expected := derive_handshake_secrets(early_secret, expected_shared, sha256.sum256(transcript))!
		assert expected.handshake_secret == flight.handshake_secrets.handshake_secret
		assert expected.client_secret == flight.handshake_secrets.client_secret
		assert expected.server_secret == flight.handshake_secrets.server_secret
	} else {
		assert false, 'expected a real ServerHello, got HelloRetryRequest'
	}
}

fn test_server_handshake_rejects_malformed_server_name_extension() {
	malformed_server_name := encode_extension(ext_server_name, []u8{})!
	body := build_test_client_hello_body_with_extra_extensions(QuicTransportParameters{
		initial_source_connection_id: []u8{len: 8}
	}, malformed_server_name)!
	msg := HandshakeMessage{
		typ:  .client_hello
		body: body
	}
	framed := encode_handshake_message(.client_hello, body)!
	server_params := server_handshake_test_server_params()!
	defer {
		server_params.signing_key.free()
	}
	Tls13ServerHandshake.respond_to_client_hello(msg, framed, server_params) or {
		assert err.code() == int(tls_alert_to_quic_error(.decode_error))
		assert err.msg().contains('server_name')
		return
	}
	assert false, 'expected malformed server_name to be rejected'
}

// test_server_handshake_full_flow_agrees_with_real_client is the primary
// integration test: a REAL Tls13ClientHandshake and a REAL
// Tls13ServerHandshake run against each other, each independently written
// against the RFC text (never against each other), with fresh ECDHE
// keypairs on both sides -- not fixed RFC 8448 vectors. This is a strictly
// stronger cross-check than either side's own vector-based tests: it
// proves the two independently-implemented roles actually agree on wire
// bytes and derived secrets when talking to EACH OTHER, not just that each
// one matches a canned expected value in isolation.
//
// Certificate/CertificateVerify chain verification is NOT exercised here:
// this test deliberately focuses on the key schedule and stops before calling
// the client's process_certificate/process_certificate_verify methods. The
// real EC fixture above keeps the server parameters valid; accept_test.v
// covers the complete client-side chain and signature verification path.
// What IS proven below: real ECDH agreement, Handshake secret agreement,
// EncryptedExtensions/ALPN/transport-parameter cross-validation via the
// client's own real process_encrypted_extensions, and both directions'
// Finished messages verifying via each side's own independently-tested
// verify_finished/build_finished.
fn test_server_handshake_full_flow_agrees_with_real_client() {
	mut client_h, client_hello := Tls13ClientHandshake.start(server_handshake_test_client_params())!
	defer {
		client_h.free()
	}
	ch_msg, ch_consumed := parse_handshake_message(client_hello)!
	assert ch_consumed == client_hello.len

	server_params := server_handshake_test_server_params()!
	defer {
		server_params.signing_key.free()
	}
	mut server_h, flight := Tls13ServerHandshake.respond_to_client_hello(ch_msg, client_hello, server_params)!
	defer {
		server_h.free()
	}
	assert server_h.state() == .wait_finished
	assert flight.negotiated_alpn == 'h3'

	// Cross-check #1: the client's own real process_server_hello, given
	// the server's real ServerHello, derives the EXACT SAME Handshake
	// secrets the server itself computed -- proving the ECDH + key
	// schedule genuinely agree between two independent implementations of
	// each role, not just that each one is internally consistent.
	sh_msg, sh_consumed := parse_handshake_message(flight.server_hello)!
	assert sh_consumed == flight.server_hello.len
	client_handshake_secrets := client_h.process_server_hello(sh_msg, flight.server_hello)!
	assert client_handshake_secrets.handshake_secret == flight.handshake_secrets.handshake_secret
	assert client_handshake_secrets.client_secret == flight.handshake_secrets.client_secret
	assert client_handshake_secrets.server_secret == flight.handshake_secrets.server_secret
	assert client_h.state() == .wait_encrypted_extensions

	// Split the flight's Handshake-level messages back into their 4
	// individually-framed pieces (EncryptedExtensions, Certificate,
	// CertificateVerify, Finished) -- a real caller would already have
	// these as separate CRYPTO-stream reads; this test reconstructs that
	// split from the concatenated flight the same way it was built.
	ee_msg, ee_consumed := parse_handshake_message(flight.handshake_messages)!
	ee_framed := flight.handshake_messages[..ee_consumed]
	rest_after_ee := flight.handshake_messages[ee_consumed..]

	cert_msg, cert_consumed := parse_handshake_message(rest_after_ee)!
	cert_framed := rest_after_ee[..cert_consumed]
	rest_after_cert := rest_after_ee[cert_consumed..]

	cv_msg, cv_consumed := parse_handshake_message(rest_after_cert)!
	cv_framed := rest_after_cert[..cv_consumed]
	rest_after_cv := rest_after_cert[cv_consumed..]

	fin_msg, fin_consumed := parse_handshake_message(rest_after_cv)!
	assert fin_consumed == rest_after_cv.len // Finished is the last message in the flight
	assert ee_msg.typ == .encrypted_extensions
	assert cert_msg.typ == .certificate
	assert cv_msg.typ == .certificate_verify
	assert fin_msg.typ == .finished

	// Cross-check #2: the client's own real process_encrypted_extensions
	// accepts the server's real EncryptedExtensions -- ALPN selection and
	// every RFC 9000 §7.3 connection-ID/transport-parameter cross-check
	// included. peer_initial_scid/original_dcid are this test's server/
	// client transport parameters' own values, matching what a real
	// caller would have observed on the wire (the packet header SCID/DCID)
	// rather than trusted blindly from the transport parameters alone.
	client_h.process_encrypted_extensions(ee_msg, ee_framed, []u8{len: 8, init: 0xbb}, []u8{len: 8, init: 0xaa}, none)!
	assert client_h.negotiated_alpn()? == 'h3'
	assert client_h.state() == .wait_certificate

	// Cross-check #3: the client's own real, RFC-8448-vector-tested
	// verify_finished accepts the server's real build_finished output --
	// proving the two independently-written Finished implementations
	// genuinely agree, not just that each one accepts its own output.
	mut transcript_before_finished := []u8{}
	transcript_before_finished << client_hello
	transcript_before_finished << flight.server_hello
	transcript_before_finished << ee_framed
	transcript_before_finished << cert_framed
	transcript_before_finished << cv_framed
	ok := verify_finished(flight.handshake_secrets.server_secret, sha256.sum256(transcript_before_finished), fin_msg.body)!
	assert ok

	// Cross-check #4: a real client Finished, built via build_finished
	// (the same function under test on the server's own side, applied to
	// the CLIENT's secret this time), is accepted by the server's own
	// process_finished -- closing the loop on both directions.
	client_finished := build_finished(flight.handshake_secrets.client_secret, sha256.sum256(server_h.transcript))!
	cf_msg, cf_consumed := parse_handshake_message(client_finished)!
	assert cf_consumed == client_finished.len
	server_h.process_finished(cf_msg, client_finished)!
	assert server_h.state() == .connected
}

fn test_server_handshake_process_finished_rejects_tampered_verify_data() {
	mut client_h, client_hello := Tls13ClientHandshake.start(server_handshake_test_client_params())!
	defer {
		client_h.free()
	}
	ch_msg, _ := parse_handshake_message(client_hello)!
	server_params := server_handshake_test_server_params()!
	defer {
		server_params.signing_key.free()
	}
	mut server_h, flight := Tls13ServerHandshake.respond_to_client_hello(ch_msg, client_hello, server_params)!
	defer {
		server_h.free()
	}

	mut tampered := build_finished(flight.handshake_secrets.client_secret, sha256.sum256(server_h.transcript))!
	tampered[tampered.len - 1] ^= 0xff
	cf_msg, _ := parse_handshake_message(tampered)!
	server_h.process_finished(cf_msg, tampered) or {
		assert err.msg().contains('does not match')
		assert server_h.state() == .wait_finished // must NOT have advanced
		return
	}
	assert false, 'expected an error for a tampered client Finished'
}

fn test_server_handshake_rejects_unoffered_cipher_suite() {
	body := build_test_client_hello_body(QuicTransportParameters{
		initial_source_connection_id: []u8{len: 8}
	})!
	// build_test_client_hello_body always offers TLS_AES_128_GCM_SHA256 at
	// this fixed offset (legacy_version(2) + random(32) +
	// legacy_session_id_len(1) + cipher_suites_len(2) = 37) -- splice in a
	// different suite value to exercise the rejection.
	mut bad_body := body.clone()
	bad_body[37] = 0x13
	bad_body[38] = 0x02 // TLS_AES_256_GCM_SHA384, never offered/supported here
	bad_msg := HandshakeMessage{
		typ:  .client_hello
		body: bad_body
	}
	bad_framed := encode_handshake_message(.client_hello, bad_body)!
	server_params := server_handshake_test_server_params()!
	defer {
		server_params.signing_key.free()
	}
	Tls13ServerHandshake.respond_to_client_hello(bad_msg, bad_framed, server_params) or {
		assert err.msg().contains('TLS_AES_128_GCM_SHA256')
		return
	}
	assert false, 'expected an error for a ClientHello offering no supported cipher suite'
}

fn test_server_handshake_rejects_key_share_absent_from_supported_groups() {
	supported_groups := encode_extension(ext_supported_groups, [u8(0), 2, 0, 0x1d])!
	key_share := encode_key_share_extension(named_group_secp256r1, []u8{len: 65, init: 0x04})!
	body := build_test_client_hello_body_with_group_extensions(QuicTransportParameters{
		initial_source_connection_id: []u8{len: 8}
	}, supported_groups, key_share)!
	msg := HandshakeMessage{
		typ:  .client_hello
		body: body
	}
	framed := encode_handshake_message(.client_hello, body)!
	server_params := server_handshake_test_server_params()!
	defer {
		server_params.signing_key.free()
	}
	Tls13ServerHandshake.respond_to_client_hello(msg, framed, server_params) or {
		assert err.code() == int(tls_alert_to_quic_error(.illegal_parameter))
		assert err.msg().contains('absent from supported_groups')
		return
	}
	assert false, 'expected an error for an undeclared key-share group'
}

fn test_server_handshake_rejects_duplicate_key_share_groups() {
	key := []u8{len: 65, init: 0x04}
	mut entry := []u8{cap: 4 + key.len}
	entry << u8(named_group_secp256r1 >> 8)
	entry << u8(named_group_secp256r1)
	entry << u8(key.len >> 8)
	entry << u8(key.len)
	entry << key
	list_len := entry.len * 2
	mut key_share_data := [u8(list_len >> 8), u8(list_len)]
	key_share_data << entry
	key_share_data << entry
	key_share := encode_extension(ext_key_share, key_share_data)!
	body := build_test_client_hello_body_with_group_extensions(QuicTransportParameters{
		initial_source_connection_id: []u8{len: 8}
	}, encode_supported_groups_extension()!, key_share)!
	msg := HandshakeMessage{
		typ:  .client_hello
		body: body
	}
	framed := encode_handshake_message(.client_hello, body)!
	server_params := server_handshake_test_server_params()!
	defer {
		server_params.signing_key.free()
	}
	Tls13ServerHandshake.respond_to_client_hello(msg, framed, server_params) or {
		assert err.code() == int(tls_alert_to_quic_error(.illegal_parameter)), '${err.code()}: ${err.msg()}'
		assert err.msg().contains('duplicate group')
		return
	}
	assert false, 'expected an error for duplicate key-share groups'
}

fn test_server_handshake_rejects_alpn_mismatch() {
	client_hello := build_client_hello(
		random:               []u8{len: 32}
		server_name:          'example.com'
		ecdhe_public_key:     []u8{len: 65, init: 0x04}
		transport_parameters: QuicTransportParameters{
			initial_source_connection_id: []u8{len: 8}
		}
		alpn_protocols:       ['h2'] // this server (below) only supports 'h3'
	)!
	msg, _ := parse_handshake_message(client_hello)!
	server_params := server_handshake_test_server_params()!
	defer {
		server_params.signing_key.free()
	}
	Tls13ServerHandshake.respond_to_client_hello(msg, client_hello, server_params) or {
		assert err.msg().contains('no ALPN protocol in common')
		return
	}
	assert false, 'expected an error for no ALPN protocol in common'
}

fn test_server_handshake_rejects_server_only_transport_parameter_from_client() {
	body := build_test_client_hello_body(QuicTransportParameters{
		initial_source_connection_id: []u8{len: 8}
		stateless_reset_token:        []u8{len: 16, init: 0x01} // client MUST NOT send this
	})!
	msg := HandshakeMessage{
		typ:  .client_hello
		body: body
	}
	framed := encode_handshake_message(.client_hello, body)!
	server_params := server_handshake_test_server_params()!
	defer {
		server_params.signing_key.free()
	}
	Tls13ServerHandshake.respond_to_client_hello(msg, framed, server_params) or {
		assert err.msg().contains('stateless_reset_token')
		assert err.code() == int(quic_error_transport_parameter)
		return
	}
	assert false, 'expected an error for a client-sent, server-only stateless_reset_token'
}

fn test_server_handshake_propagates_nonempty_session_id_error_code() {
	// A regression test that respond_to_client_hello's error wrapper
	// (`if err.code() != 0 { return err }`) actually preserves
	// parse_client_hello's own PROTOCOL_VIOLATION code for this case,
	// rather than remapping it to the generic decode_error alert -- the
	// exact class of wrapper bug process_server_hello/process_encrypted_
	// extensions's own doc comments warn against getting wrong.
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
	body << u8(0)
	body << u8(0)
	msg := HandshakeMessage{
		typ:  .client_hello
		body: body
	}
	framed := encode_handshake_message(.client_hello, body)!
	server_params := server_handshake_test_server_params()!
	defer {
		server_params.signing_key.free()
	}
	Tls13ServerHandshake.respond_to_client_hello(msg, framed, server_params) or {
		assert err.code() == int(quic_error_protocol_violation)
		return
	}
	assert false, 'expected an error for a non-empty legacy_session_id'
}
