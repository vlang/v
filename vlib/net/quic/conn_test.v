module quic

import crypto.ecdsa
import crypto.sha256
import encoding.base64
import net.mbedtls
import time

// Duplicated locally (rather than referenced from any other _test.v file)
// deliberately, per this module's own established convention -- each
// _test.v file is its own independent compilation unit (confirmed the hard
// way: a first draft of this file tried to call tls13_handshake_test.v's
// helpers directly and failed with "unknown function" -- test files do NOT
// share symbols with each other, only with the module's non-test .v
// files). Same real self-signed test cert + matching RSA private key used
// throughout this module's test suite -- see tls13_certificate_chain_test.v
// and tls13_handshake_test.v's own identical notes for provenance.
const conn_test_cert_pem = '-----BEGIN CERTIFICATE-----\nMIIEOTCCAyECFG64Q2g46jZb3kRbDOJWX/BwjSp6MA0GCSqGSIb3DQEBCwUAMEUx\nCzAJBgNVBAYTAkFVMRMwEQYDVQQIDApTb21lLVN0YXRlMSEwHwYDVQQKDBhJbnRl\ncm5ldCBXaWRnaXRzIFB0eSBMdGQwIBcNMjMwODAyMTcyOTQyWhgPMjA1MDEyMTcx\nNzI5NDJaMGsxCzAJBgNVBAYTAlVTMRMwEQYDVQQIDApDYWxpZm9ybmlhMRQwEgYD\nVQQHDAtMb3MgQW5nZWxlczEdMBsGA1UECgwUQ2F0YWx5c3QgRGV2ZWxvcG1lbnQx\nEjAQBgNVBAMMCWxvY2FsaG9zdDCCAiIwDQYJKoZIhvcNAQEBBQADggIPADCCAgoC\nggIBALqAI4fqUi+QBVWcsXglouLdOML5+w0+1hSR1KdO0Q5XPdQAs/yYWJ+KUkDw\nG++rfy9DUPq7FNRBVurXQkcAtn6gXdllGUSjwUiDo/N4mMOyS/2sufBuaeww7jVi\nrppH+zwP1tUnjRd6khl6bi1Ian9VSzr3Iy9CkXIg1GU4CPXkOydLeoQfepXxWoK1\nOUNwT3VKC/stAfY3j/NIIeiJYkyuRGFCkxn/BUjN+AsXiTugRcYKEFHdIPkOuCXp\nYbhf+lLsczpxCs3rdZG9b/N6mEDCzXTmeHkmsjdPTf+1k5DZZvKzVBBrgdxCgBb7\n5RwjF5v9WmnIc33wWgfJC6FaUzj9NYxYUbPHD+jTz0rJB/jj4u/xJlM/e5NRmXdW\n70pOMKXtWjRSolLOFIPKLY1qs3KMTAZxKKWPDDF7WlMJxMRt7nnnks5yw43Nog4C\njDLk1ZgETnPpLgo3jbmJdIv+OHKTJrBlVvDq7VTyixCoS5G8KoOmyQJhaXG6NwE2\niVhH5JIKgzgCfetfDsnjxqJ/qtrFXPa8FF2TsomD0NK/GZmIcs+9OeVB75Jn5uhF\nfLHScpiTbuu5w3P/LI/MqihLRB6RRNnRzPH8fIg5bYC9b770ta/8GcFRuYE8t+UR\nGtqXJoIKixbDlqV54kal8FQzYzhETf9+NM6Kb/lKEfG/pslvAgMBAAEwDQYJKoZI\nhvcNAQELBQADggEBALI3uNiNO0QE1brA3QYFK+d9ZroB72NrJ0UNkzYHDg2Fc6xg\n4aVVfaxY08+TmKc0JlMOW+pUxeCW/+UBSngdQiR9EE9xm0k0XIrAsy9RXxRvEtPu\nM1VI2h7ayp1Y2BrnQinevTSgtqLRyS1VbOFRl1FiyVvinw2I0KsDdAMNevAPXcOa\nQ8pUgUq6f56DkhocQaj+hxD/uV8HryNxuoSXnPhvfTN3z4YRGzsaWevJ9EYJliOM\n+XugcqfFJ+W7/QCEcAHCL+Bw6OydG5NFORr3p57PXjjcL/uKmxPBrWg2Bz6uT4uR\nMhj0zttiFHLAt9jGfyk6W57UNUja1e1ggftJJhs=\n-----END CERTIFICATE-----\n'

const conn_test_key_pem = '-----BEGIN RSA PRIVATE KEY-----\nMIIJKQIBAAKCAgEAuoAjh+pSL5AFVZyxeCWi4t04wvn7DT7WFJHUp07RDlc91ACz\n/JhYn4pSQPAb76t/L0NQ+rsU1EFW6tdCRwC2fqBd2WUZRKPBSIOj83iYw7JL/ay5\n8G5p7DDuNWKumkf7PA/W1SeNF3qSGXpuLUhqf1VLOvcjL0KRciDUZTgI9eQ7J0t6\nhB96lfFagrU5Q3BPdUoL+y0B9jeP80gh6IliTK5EYUKTGf8FSM34CxeJO6BFxgoQ\nUd0g+Q64JelhuF/6UuxzOnEKzet1kb1v83qYQMLNdOZ4eSayN09N/7WTkNlm8rNU\nEGuB3EKAFvvlHCMXm/1aachzffBaB8kLoVpTOP01jFhRs8cP6NPPSskH+OPi7/Em\nUz97k1GZd1bvSk4wpe1aNFKiUs4Ug8otjWqzcoxMBnEopY8MMXtaUwnExG3ueeeS\nznLDjc2iDgKMMuTVmAROc+kuCjeNuYl0i/44cpMmsGVW8OrtVPKLEKhLkbwqg6bJ\nAmFpcbo3ATaJWEfkkgqDOAJ9618OyePGon+q2sVc9rwUXZOyiYPQ0r8ZmYhyz705\n5UHvkmfm6EV8sdJymJNu67nDc/8sj8yqKEtEHpFE2dHM8fx8iDltgL1vvvS1r/wZ\nwVG5gTy35REa2pcmggqLFsOWpXniRqXwVDNjOERN/340zopv+UoR8b+myW8CAwEA\nAQKCAgEAkcoffF0JOBMOiHlAJhrNtSiX+ZruzNDlCxlgshUjyWEbfQG7sWbqSHUZ\njZflTrqyZqDpyca7Jp2ZM2Vocxa0klIMayfj08trCaOWY3pPeROE4d3HUJMPjEpH\nvEXTFdnVJIOBPgl3+vWfBfm17QIh9j4X3BVbVNNl3WCaiDGAl699Kl+Pe38cFeCh\nD3JZPEWsZ5SlvwjU8sNGbThjAWN8C1NjMuCXG4hGej5Ae3M/nPPR91jgnw4Me4Ut\nIL3K3RVyGqaqAPJjLsu0kWQUArJAGMfvUkXjwVklkaUV5SHtJBs+pdTXjyprTmJR\nvSXWWON5zkAEEJNY7QcZaeKYi96PFLUFI+ciEdnXn74CfSKhgZCBo+OyFZjDWW5R\nNmgAbZTN2RW0z+V54Lg36JfJrmiGs8TN06KwNjFo+iOJCdQnoUSIhTlmMfVbXPah\ntRfQvwqtfqVS9W/jkiGq9yDDqyXx093R/QTM/XqDlWJ2iOJFppOJefGFCWF6Fwll\nVT9povTAGQmXFiAxwFZxWtbFa0i8fP5QG80X6l/gRklSd6ZXAVvcLkaFGqxunDAe\nrYC2jBwHWRpVmbxw880SWRzlAsJXc7M8PQnBTlyX1mFZNnwAJgqplz0BQHQhQh4V\nqNfisUm9smtda+Hr9GBBUxs09ulery3I0lQjsArVxPqPVgUbFPECggEBANqLA5fH\n2LupOBoFH/fK5jixyGdSB8eJvU+XuS8RBBexnzTQApmDHiU7Axa/cKvxAfUgwBpU\n6OIsL6Lq6wowVInBgo7GraACwspGMIP8Z7+A8qDgSWIcpXP21Ny2RW+nukdH8ZnV\nTFtiFxLYU9GRfzSUcqvE0miKfMGP/S9Cqbew00K6CQ2xurLTR2AchfUQZJJIg7eF\nRBoftthXLQ+s1JoiLJX2gqCliFy32RMAUP+pKvKVJmVQh8bxEkoEzTV2eY7eTxsH\nJDH5hD66EZ5bW/nVAMruJ3iKjy3WvjDbnddNAz9IFKrd1RMP9dgSEKuSv/HhqwPe\n1q9Wm6LWZo8BlYcCggEBANp3M14QMcMxRlZE0TiSopi1CaE8OG0C9apToS1dol2s\n4lCsWHVPIC516LMPGU0bmCdtwJey1mgXQEKVxCWHkVhhoCKT/tN53o5qkptrhrXL\npbqmRfoMXI7LwJU+Vqi5fwSPGrSR/IzHwCUL7pHTbYN7wT5rr2rcC84XYSX31TFm\nNfMnbDuUk33ycAo07Vqts5A5FN+xViEUMFSDmfA2XmOAV77awz0l/3n3qOg9lQYe\nU4Av2nT19lGELirLInkB1ndLirWAcLaCBXKOLW4bzpNm9Bt8aiziVzcUzlJlLa+1\nnb/7//xzKi0eM/BhyJfhsmOz5B8AQ6Ca/keDk8M7JtkCggEARl8DDinE6VCpBv/l\ndlX4YgMlQ9fPN3pr4ig58iTpi3Ofj1L3s1TcLSLecMG+Vy9o8PTVxuTWhJWz1SMO\nAh7j6ePM1Yq2N9MLxDRrxOROyASOnCz8lEIjKL8vdc6fdz+sJO3OpzleuAJS6beM\n7euK6XRvpE3hbtZBK9bgsQonOkYPEOp0pds4AgM0dYdZvzrDF7OP7lVUQ5E4wFr5\n4JVHdEZS0wsoru/+g9STaqHscxaXBLvwPCl9Pxs7R2haZ7+5jr6Y/FwFVK5C3ivu\nJm7GpCDpe27KeO8tAZancXYWUlCzHfpo5Ug/Jz85a5UNlyHO+uUuuzVTLeyWew3M\nwnnBGwKCAQEAqGTBP3wUH3TX1p9s9cJxemvxZEra44woeIXF8wX9pV8hgzWVabb4\nA1f3ai31Pq5KdfnvPf8nrUxex/RRIOyCaDG4EW8qOS/zEKutHgef6nly4ZBQ2BC3\nN4pug5ttiNiSw5za5NyyYoGF5ghweA8UlwjJR6gRqri6kL0MsQt7VXyHkUmN787y\ncV5yZiut2PuTMVQOdu5miVDagAqAmdwOnXvMJtzRKU0kw4rWs0zklbbCfkhkh0sf\n9m2AeJPjmoqEGags3wKF3ugR8t8MvZbJgG0XNCiOXtKIj3iGIJTExm+jjNxd0OWk\nWOqy9lMpH4lky91ZtVuqxR0za0RMnWv24QKCAQBe8l0w9AYVNGDLv1jyPcbsncty\nNYI81yqe2mL+TC00sMCeil7C7WCP7kRklY01rH5q5gJ9Q1UV+bOj2fQdXDmQ5Bgo\n41jseh44gkbuXAeWcSDrDkJCrfvlNqFobTmUb8cdb9aQlHYfOJ31367LJspiw2SY\nmCbnLQ5sMnyBiMkcn0GfBV6IAkZVN73DPa8a1m/0Qrrv1GmBJFVbuZd9d/hAWpHa\nekhXPq0Sta+RNDfBR3aI5lAmVA17qRGiubQYJ+Ldq0aRJ40fGE51ctoSU/5RMcmh\n6+Qro+jSC94L46xMFp+1J5atgB1p/jVzTT/Ws7SLyotYUSL8zU7tcLiycQXs\n-----END RSA PRIVATE KEY-----\n'

fn conn_test_pem_to_der(pem string) []u8 {
	body :=
		pem.replace('-----BEGIN CERTIFICATE-----', '').replace('-----END CERTIFICATE-----', '').replace('\n', '').trim_space()
	return base64.decode(body)
}

// conn_test_sign_certificate_verify signs `signed_content` with the test RSA
// private key using real RSA-PSS/SHA-256 -- see tls13_handshake_test.v's
// fake_server_sign_certificate_verify (duplicated, not shared -- see this
// file's top-of-file note) for the full rationale.
fn conn_test_sign_certificate_verify(signed_content []u8) ![]u8 {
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
		parse_ret := C.mbedtls_pk_parse_key(&pk, conn_test_key_pem.str, conn_test_key_pem.len + 1, 0, 0, C.mbedtls_ctr_drbg_random, &ctr_drbg)
		if parse_ret != 0 {
			return error('test: failed to parse RSA private key, mbedtls ret: ${parse_ret}')
		}
	}
	// pk_type 6 = MBEDTLS_PK_RSASSA_PSS, md_alg 9 = MBEDTLS_MD_SHA256.
	mut sig := []u8{len: 600}
	mut sig_len := uint(0)
	ret := C.mbedtls_pk_sign_ext(6, &pk, 9, hash.data, uint(hash.len), sig.data, uint(sig.len), &sig_len, C.mbedtls_ctr_drbg_random, &ctr_drbg)
	if ret != 0 {
		return error('test: mbedtls_pk_sign_ext failed, mbedtls ret: ${ret}')
	}
	return sig[..int(sig_len)].clone()
}

// conn_test_extract_client_hello_key_exchange hand-parses a built
// ClientHello far enough to pull out the key_share extension's
// key_exchange bytes -- see tls13_handshake_test.v's identically-named
// helper for the full rationale (duplicated, not shared).
fn conn_test_extract_client_hello_key_exchange(client_hello_framed []u8) ![]u8 {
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
	group := u16((u32(ks_ext.data[2]) << 8) | u32(ks_ext.data[3]))
	if group != named_group_secp256r1 {
		return error('test: unexpected client key_share group 0x${group:04x}')
	}
	key_exchange_len := int((u32(ks_ext.data[4]) << 8) | u32(ks_ext.data[5]))
	return ks_ext.data[6..6 + key_exchange_len].clone()
}

// conn_test_build_fake_server_hello builds a real ServerHello (RFC 8446
// §4.1.3) offering exactly what build_client_hello sent
// (TLS_AES_128_GCM_SHA256, secp256r1) -- see tls13_handshake_test.v's
// build_fake_server_hello for the full rationale (duplicated, not shared).
fn conn_test_build_fake_server_hello(server_random []u8, key_exchange []u8) ![]u8 {
	mut body := []u8{}
	body << u8(0x03)
	body << u8(0x03)
	body << server_random
	body << u8(0) // legacy_session_id_echo length = 0
	body << u8(cipher_suite_tls_aes_128_gcm_sha256 >> 8)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256)
	body << u8(0) // legacy_compression_method

	mut sv_data := []u8{}
	sv_data << u8(tls_version_1_3 >> 8)
	sv_data << u8(tls_version_1_3)
	sv_ext := encode_extension(ext_supported_versions, sv_data)!

	mut ks_entry := []u8{}
	ks_entry << u8(named_group_secp256r1 >> 8)
	ks_entry << u8(named_group_secp256r1)
	ks_entry << u8(key_exchange.len >> 8)
	ks_entry << u8(key_exchange.len)
	ks_entry << key_exchange
	ks_ext := encode_extension(ext_key_share, ks_entry)!

	mut extensions := []u8{}
	extensions << sv_ext
	extensions << ks_ext
	body << u8(extensions.len >> 8)
	body << u8(extensions.len)
	body << extensions

	return encode_handshake_message(.server_hello, body)!
}

// conn_test_build_fake_encrypted_extensions builds a real EncryptedExtensions
// offering ALPN 'h3' and the given transport parameters -- see
// tls13_handshake_test.v's build_fake_encrypted_extensions_with_alpn for the
// full rationale (duplicated, not shared; the ALPN-parametrized variant
// isn't needed here so only the 'h3' shape is kept).
fn conn_test_build_fake_encrypted_extensions(server_transport_params QuicTransportParameters) ![]u8 {
	encoded_tp := encode_transport_parameters(server_transport_params)!
	tp_ext := encode_extension(ext_quic_transport_parameters, encoded_tp)!

	name_bytes := 'h3'.bytes()
	mut alpn_list := []u8{}
	alpn_list << u8(name_bytes.len)
	alpn_list << name_bytes
	mut alpn_data := []u8{}
	alpn_data << u8(alpn_list.len >> 8)
	alpn_data << u8(alpn_list.len)
	alpn_data << alpn_list
	alpn_ext := encode_extension(ext_alpn, alpn_data)!

	mut extensions := []u8{}
	extensions << alpn_ext
	extensions << tp_ext
	mut body := []u8{}
	body << u8(extensions.len >> 8)
	body << u8(extensions.len)
	body << extensions
	return encode_handshake_message(.encrypted_extensions, body)!
}

// conn_test_build_fake_certificate builds a real Certificate message
// carrying one DER-encoded certificate with no per-entry extensions -- see
// tls13_handshake_test.v's build_fake_certificate (duplicated, not shared).
fn conn_test_build_fake_certificate(cert_der []u8) ![]u8 {
	mut entry := []u8{}
	entry << u8(cert_der.len >> 16)
	entry << u8(cert_der.len >> 8)
	entry << u8(cert_der.len)
	entry << cert_der
	entry << u8(0) // per-CertificateEntry extensions length = 0
	entry << u8(0)

	mut body := []u8{}
	body << u8(0) // certificate_request_context length = 0
	body << u8(entry.len >> 16)
	body << u8(entry.len >> 8)
	body << u8(entry.len)
	body << entry
	return encode_handshake_message(.certificate, body)!
}

fn conn_test_build_fake_certificate_verify(algorithm u16, signature []u8) ![]u8 {
	mut body := []u8{}
	body << u8(algorithm >> 8)
	body << u8(algorithm)
	body << u8(signature.len >> 8)
	body << u8(signature.len)
	body << signature
	return encode_handshake_message(.certificate_verify, body)!
}

fn conn_test_concat_bytes(a []u8, b []u8) []u8 {
	mut out := []u8{cap: a.len + b.len}
	out << a
	out << b
	return out
}

// generous_transport_params is a reusable QuicTransportParameters value
// with every flow-control/stream-count limit set high enough that Phase 9b
// stream/flow-control tests aren't ALSO incidentally testing "what happens
// at limit zero" (drive_to_established's own default -- an empty
// QuicTransportParameters{} -- deliberately leaves every limit at zero,
// which is what Phase 9a's own capstone test needed since it never opens a
// stream at all). Tests that specifically want to probe a limit (e.g.
// MAX_STREAMS blocking) start from this and override just the one field
// they care about.
fn generous_transport_params() QuicTransportParameters {
	return QuicTransportParameters{
		initial_max_data:                    1_000_000
		initial_max_stream_data_bidi_local:  100_000
		initial_max_stream_data_bidi_remote: 100_000
		initial_max_stream_data_uni:         100_000
		initial_max_streams_bidi:            10
		initial_max_streams_uni:             10
	}
}

// build_fake_long_header_packet builds one long-header (Initial/Handshake)
// datagram as if from a fake server: encodes the header, appends the
// packet number, and protects it with `keys` (the same-direction keys the
// client independently derived -- QuicPacketProtectionKeys is a plain AEAD
// key/iv/hp bundle, not client/server-typed, so the identical struct value
// works for both the client's decrypt and this fake server's encrypt).
// No RFC 9000 §14.1 1200-byte padding is applied -- that requirement is on
// the CLIENT's first flight only (anti-amplification), never the server's.
fn build_fake_long_header_packet(typ LongPacketType, dcid []u8, scid []u8, pn u64, payload []u8, keys QuicPacketProtectionKeys) !QuicDatagram {
	pn_length := 2
	h := QuicLongHeader{
		typ:     typ
		version: quic_v1
		dcid:    dcid
		scid:    scid
		token:   []u8{}
		length:  u64(pn_length) + u64(payload.len) + aead_tag_len
	}
	mut header := encode_long_header(h, 0, u8(pn_length - 1))!
	header << [u8(pn >> 8), u8(pn)]
	protected := protect_packet(header, .long, pn, pn_length, payload, keys)!
	return QuicDatagram{
		bytes: protected
	}
}

// build_fake_one_rtt_packet mirrors build_fake_long_header_packet for a
// fake server's short-header (1-RTT) datagram.
fn build_fake_one_rtt_packet(dcid []u8, pn u64, payload []u8, keys QuicPacketProtectionKeys, key_phase bool) !QuicDatagram {
	pn_length := 2
	header_prefix := encode_short_header(dcid, false, 0, key_phase, u8(pn_length - 1))!
	mut header := header_prefix.clone()
	header << [u8(pn >> 8), u8(pn)]
	protected := protect_packet(header, .short, pn, pn_length, payload, keys)!
	return QuicDatagram{
		bytes: protected
	}
}

// conn_test_next_app_pn is a 1-RTT packet number the fake server has not used yet. The
// client discards a repeated packet number as a duplicate (RFC 9000 §12.3).
fn conn_test_next_app_pn(c &QuicConn) u64 {
	largest := c.pn_spaces.application_data.largest_received or { return 0 }
	return largest + 1
}

// conn_test_decrypt_one_rtt decrypts and frame-parses a 1-RTT datagram
// USING A SINGLE, KNOWN generation of keys passed by the caller -- suitable
// for tests inspecting what the CLIENT itself just sent. c.app_write_keys
// DOES advance generations now (RFC 9001 §6.2: this endpoint follows a
// peer-initiated key update, via sync_write_keys_to_peer_update), so a
// caller testing anything AFTER a key-update exchange must pass the
// CURRENT c.app_write_keys at the point of decryption, not an earlier
// snapshot. NOT a substitute for conn.v's own process_one_rtt_packet
// (which must handle key-phase resolution via KeyUpdateState); this is a
// test-only, single-generation-only decrypt used purely to verify what
// conn.v's outgoing path built.
fn conn_test_decrypt_one_rtt(datagram []u8, dcid_len int, keys QuicPacketProtectionKeys) ![]QuicFrame {
	mut packet := datagram.clone()
	_, offset := parse_short_header(datagram, dcid_len)!
	pn_length := unprotect_header(mut packet, offset, keys.hp, .short)!
	mut truncated := u64(0)
	for i in 0 .. pn_length {
		truncated = (truncated << 8) | u64(packet[offset + i])
	}
	full_pn := decode_packet_number(truncated, pn_length, none)!
	header := packet[..offset + pn_length].clone()
	// unsafe, not .clone(): mirrors conn.v's process_one_rtt_packet's own
	// identical slice -- read-only pass into decrypt_packet_payload, no
	// mutation of `packet` happens after this point.
	ciphertext := unsafe { packet[offset + pn_length..] }
	payload := decrypt_packet_payload(keys, full_pn, header, ciphertext)!
	return parse_frames(payload)!
}

// drive_to_established is the shared Phase 9a/9b test fixture: dials a real
// QuicConn and drives it, against a fake in-memory server, all the way
// through RFC 9001 §4.1.2's "confirmed" checkpoint -- see
// test_full_handshake_reaches_confirmed_over_fake_transport's own (fuller)
// doc comment below for why Certificate/CertificateVerify go through
// c.handshake's direct API rather than the wire. `own_params`/`peer_params`
// let callers control flow-control/stream-count limits on either side;
// drive_to_established forces `peer_params`' two connection-ID identity
// fields (initial_source_connection_id/original_destination_connection_id)
// regardless of what the caller passed, since those MUST match this
// specific handshake's actual IDs or EncryptedExtensions processing itself
// would (correctly) fail RFC 9000 §7.3's anti-tampering check.
fn drive_to_established(own_params QuicTransportParameters, peer_params QuicTransportParameters) !(&QuicConn, []u8, u64) {
	mut now := u64(1000)
	mut c, initial_dg := dial(DialParams{
		server_name:          'example.com'
		ca_bundle_pem:        conn_test_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: own_params
	}, now)!
	assert initial_dg.bytes.len >= min_initial_datagram_size

	server_initial_scid := [u8(0xaa), 0xbb, 0xcc, 0xdd]

	// --- Fake server: ECDHE key exchange against the real ClientHello dial() built ---
	server_pub, server_priv := ecdsa.generate_key(nid: .prime256v1)!
	defer {
		server_pub.free()
		unsafe { server_priv.free() }
	}
	server_ecdhe_public_bytes := server_pub.uncompressed_bytes()!
	server_random := []u8{len: 32, init: 0x22}
	client_key_exchange := conn_test_extract_client_hello_key_exchange(c.client_hello)!
	client_pub := ecdsa.PublicKey.from_uncompressed_bytes(client_key_exchange, nid: .prime256v1)!
	defer {
		client_pub.free()
	}
	server_shared_secret := server_priv.derive_shared_secret(client_pub)!
	server_hello_framed := conn_test_build_fake_server_hello(server_random, server_ecdhe_public_bytes)!

	early_secret := derive_early_secret()!
	ch_sh_hash := sha256.sum256(conn_test_concat_bytes(c.client_hello, server_hello_framed))
	server_handshake_secrets := derive_handshake_secrets(early_secret, server_shared_secret, ch_sh_hash)!

	// --- Deliver ServerHello as a real, protected Initial packet ---
	sh_payload := encode_crypto_frame(0, server_hello_framed)!
	sh_datagram := build_fake_long_header_packet(.initial, c.scid, server_initial_scid, 0, sh_payload, c.initial_keys_server)!
	result1 := c.poll(sh_datagram.bytes, now)!
	assert result1.events.len == 0
	assert c.handshake.state() == .wait_encrypted_extensions
	now += 10

	// --- Deliver EncryptedExtensions as a real, protected Handshake packet ---
	hs_keys_server := c.handshake_keys_server or { panic('unreachable: just asserted != none') }
	mut ee_params := peer_params
	ee_params.initial_source_connection_id = server_initial_scid
	ee_params.original_destination_connection_id = c.original_dcid
	ee_framed := conn_test_build_fake_encrypted_extensions(ee_params)!
	ee_payload := encode_crypto_frame(0, ee_framed)!
	ee_datagram := build_fake_long_header_packet(.handshake, c.scid, server_initial_scid, 0, ee_payload, hs_keys_server)!
	result2 := c.poll(ee_datagram.bytes, now)!
	assert result2.events.len == 0
	assert c.handshake.state() == .wait_certificate
	now += 10

	// --- Certificate + CertificateVerify: direct API, not over the wire (see doc comment below) ---
	server_der := conn_test_pem_to_der(conn_test_cert_pem)
	cert_framed := conn_test_build_fake_certificate(server_der)!
	cert_msg, _ := parse_handshake_message(cert_framed)!
	c.handshake.process_certificate_or_request(cert_msg, cert_framed) or {
		// Expected: this repo's test cert is self-signed, so trust
		// validation fails -- matches tls13_handshake_test.v's own
		// documented, accepted limitation. The transcript is still
		// correctly updated by this call despite the error.
	}
	real_chain := mbedtls.build_certificate_chain([server_der])!
	unsafe {
		c.handshake.verified_chain = &VerifiedCertificateChain{
			chain: real_chain
		}
	}
	c.handshake.certificate_transcript_hash = c.handshake.transcript_hash()
	c.handshake.state = .wait_certificate_verify

	signed_content := certificate_verify_signed_content(.server, c.handshake.certificate_transcript_hash)
	sig := conn_test_sign_certificate_verify(signed_content)!
	cv_framed := conn_test_build_fake_certificate_verify(sig_scheme_rsa_pss_rsae_sha256, sig)!
	cv_msg, _ := parse_handshake_message(cv_framed)!
	c.handshake.process_certificate_verify(cv_msg, cv_framed)!
	assert c.handshake.state() == .wait_finished

	// --- Deliver Finished as a real, protected Handshake packet ---
	finished_verify_data := compute_finished_verify_data(server_handshake_secrets.server_secret, c.handshake.transcript_hash())!
	finished_framed := encode_handshake_message(.finished, finished_verify_data)!
	finished_payload := encode_crypto_frame(u64(ee_framed.len), finished_framed)!
	finished_datagram := build_fake_long_header_packet(.handshake, c.scid, server_initial_scid, 1, finished_payload, hs_keys_server)!
	result3 := c.poll(finished_datagram.bytes, now)!
	assert result3.events.len == 0
	assert c.handshake.state() == .connected
	now += 10

	// --- Fake server: deliver HANDSHAKE_DONE over a real 1-RTT packet ---
	read_keys := c.app_read_keys or { panic('unreachable: just asserted != none') }
	server_app_keys := read_keys.current_keys
	// RFC 9001 §5.4.2: header protection sampling needs at least 4 bytes of
	// packet number plus a 16-byte sample after it -- a bare 1-byte
	// HANDSHAKE_DONE frame's resulting packet is 1 byte too short for that,
	// so pad with a few PADDING frames (0x00, RFC 9000 §19.1 -- legal
	// anywhere, silently ignored).
	mut hs_done_payload := [u8(frame_type_handshake_done)]
	hs_done_payload << [u8(0), 0, 0, 0]
	hs_done_datagram := build_fake_one_rtt_packet(c.scid, 0, hs_done_payload, server_app_keys, false)!
	result4 := c.poll(hs_done_datagram.bytes, now)!
	assert result4.events.any(it.kind == .handshake_confirmed)
	assert c.state() == .established
	now += 10

	return c, server_initial_scid, now
}

// test_dial_produces_a_valid_padded_initial_datagram checks dial()'s own
// contract in isolation, independent of the much larger fake-transport
// tests below: a freshly dialed connection is .handshaking, and its first
// outgoing datagram meets RFC 9000 §14.1's 1200-byte floor (the same
// property initial_exchange_test.v already proves for build_client_hello +
// manual packet construction -- this test proves dial()'s OWN composition
// of that same pipeline produces the same result).
fn test_dial_produces_a_valid_padded_initial_datagram() {
	mut c, dg := dial(DialParams{
		server_name:          'example.com'
		ca_bundle_pem:        conn_test_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: QuicTransportParameters{}
	}, u64(0))!
	defer {
		c.handshake.free()
	}
	assert dg.bytes.len >= min_initial_datagram_size
	assert c.state() == .handshaking
	assert c.role() == .client
}

// test_full_handshake_reaches_confirmed_over_fake_transport is Phase 9a's
// capstone integration test: drives a REAL QuicConn from dial() through the
// full RFC 9001 §4.1.2 "confirmed" checkpoint against a fake, in-memory
// server -- real ECDHE, real QUIC packet protection, real CRYPTO framing,
// real key derivation/promotion/discard at every level. This is the first
// test anywhere in the project to exercise conn.v's own composition logic
// (no prior phase had a QuicConn to test); the underlying TLS message
// semantics (extension validation, signature verification, transcript
// hashing) are already exhaustively covered by tls13_handshake_test.v and
// are NOT re-proven here.
//
// Certificate/CertificateVerify are deliberately NOT sent over the fake
// wire: this repo has no CA-flagged test certificate (documented,
// long-standing limitation -- see tls13_handshake_test.v's own note), so a
// real Certificate message routed through conn.v's normal poll() path
// would fail trust validation and conn.v would (correctly) treat that as a
// fatal protocol violation, closing the connection. Instead, following
// tls13_handshake_test.v's OWN established pattern for testing past this
// gap, Certificate/CertificateVerify are processed by calling
// c.handshake's methods DIRECTLY (white-box, same-module access -- conn.v
// itself has no other side effects for these two dispatch arms beyond
// c.handshake's own state, so nothing about conn.v's own wiring is skipped
// by this shortcut). ServerHello, EncryptedExtensions, Finished, and
// HANDSHAKE_DONE all go through the REAL wire path (dial()/poll()), since
// those four are exactly where conn.v's own key-derivation/promotion/
// discard and event-reporting logic lives.
fn test_full_handshake_reaches_confirmed_over_fake_transport() {
	mut c, _, _ := drive_to_established(QuicTransportParameters{}, QuicTransportParameters{})!
	defer {
		c.handshake.free()
	}
	assert c.handshake_completion_is_complete()
	assert c.app_write_keys != none
	assert c.app_read_keys != none
	assert c.initial_keys_discarded
	assert c.handshake_keys_discarded
}

// handshake_completion_is_complete is a tiny same-module accessor so tests
// can assert RFC 9001 §4.1.2's "complete" checkpoint without reaching into
// HandshakeCompletionState's own mut fields directly.
fn (c &QuicConn) handshake_completion_is_complete() bool {
	return c.handshake_completion.is_complete()
}

// -------------------------------------------------------------------------
// Phase 9b: steady-state 1-RTT tests
// -------------------------------------------------------------------------

// test_stream_write_read_round_trip_over_fake_transport covers
// open_stream/write_stream's OUTGOING path (verified by decrypting the
// datagram conn.v itself built, using the same fake-server technique as
// drive_to_established) and read_stream's INCOMING path (fed a real,
// protected STREAM frame from the fake server).
fn test_stream_write_read_round_trip_over_fake_transport() {
	mut c, server_initial_scid, mut now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}

	stream_id := c.open_stream(true)!
	assert stream_id == 0 // first client-initiated bidi stream id, RFC 9000 §2.1

	c.write_stream(stream_id, 'hello from client'.bytes(), true)!
	result := c.poll(none, now)!
	assert result.outgoing.len > 0
	now += 10

	write_keys := c.app_write_keys or { panic('unreachable: established asserts this') }
	frames := conn_test_decrypt_one_rtt(result.outgoing[0].bytes, server_initial_scid.len, write_keys)!
	mut found_stream_frame := false
	for f in frames {
		if f is StreamFrame {
			assert f.stream_id == stream_id
			assert f.offset == 0
			assert f.data == 'hello from client'.bytes()
			assert f.fin
			found_stream_frame = true
		}
	}
	assert found_stream_frame

	// --- Fake server replies with STREAM data on the same bidi stream ---
	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_app_keys := read_keys.current_keys
	reply_frame := encode_stream_frame(stream_id, 0, 'hello from server'.bytes(), true, true)!
	reply_datagram := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), reply_frame, server_app_keys, false)!
	result2 := c.poll(reply_datagram.bytes, now)!
	assert result2.events.len == 0, result2.events.str()

	got := c.read_stream(stream_id)!
	assert got == 'hello from server'.bytes()
	// A second read before any new data arrives returns nothing new.
	assert c.read_stream(stream_id)!.len == 0
}

// test_open_stream_respects_peer_max_streams_and_streams_blocked drives
// open_stream() into RFC 9000 §4.6's peer-imposed limit (advertised as 0
// bidi streams here), confirms it errors and queues STREAMS_BLOCKED (RFC
// 9000 §19.14) rather than silently failing, then confirms a MAX_STREAMS
// frame from the peer unblocks it.
fn test_open_stream_respects_peer_max_streams_and_streams_blocked() {
	own_params := generous_transport_params()
	mut restrictive_peer_params := generous_transport_params()
	restrictive_peer_params.initial_max_streams_bidi = 0
	mut c, server_initial_scid, mut now :=
		drive_to_established(own_params, restrictive_peer_params)!
	defer {
		c.handshake.free()
	}

	c.open_stream(true) or { assert err.msg().contains('STREAM_LIMIT') }

	result := c.poll(none, now)!
	assert result.outgoing.len > 0
	now += 10
	write_keys := c.app_write_keys or { panic('unreachable: established asserts this') }
	frames := conn_test_decrypt_one_rtt(result.outgoing[0].bytes, server_initial_scid.len, write_keys)!
	mut found_blocked := false
	for f in frames {
		if f is StreamsBlockedFrame {
			assert f.direction == .bidirectional
			assert f.maximum_streams == 0
			found_blocked = true
		}
	}
	assert found_blocked

	// --- Fake server raises the limit via MAX_STREAMS ---
	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_app_keys := read_keys.current_keys
	max_streams_frame := encode_max_streams_frame(.bidirectional, 5)!
	incoming := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), max_streams_frame, server_app_keys, false)!
	result2 := c.poll(incoming.bytes, now)!
	assert result2.events.len == 0

	stream_id := c.open_stream(true)!
	assert stream_id == 0
}

// test_close_sends_connection_close_and_transitions_to_closing covers the
// public close() API's deferred-send contract (see close()'s own doc
// comment): nothing happens until the next poll() call, which then builds
// and sends a real, protected CONNECTION_CLOSE and transitions to .closing.
fn test_close_sends_connection_close_and_transitions_to_closing() {
	mut c, server_initial_scid, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}

	c.close(42, 'bye')
	assert c.state() == .established // deferred -- nothing happens synchronously

	result := c.poll(none, now)!
	assert c.state() == .closing
	assert result.outgoing.len > 0

	write_keys := c.app_write_keys or { panic('unreachable: established asserts this') }
	frames := conn_test_decrypt_one_rtt(result.outgoing[0].bytes, server_initial_scid.len, write_keys)!
	mut found_close := false
	for f in frames {
		if f is ConnectionCloseFrame {
			assert f.error_code == 42
			assert f.is_application_error
			assert f.reason == 'bye'
			found_close = true
		}
	}
	assert found_close
}

// test_close_before_one_rtt_keys_downgrades_to_transport_connection_close
// covers RFC 9000 §10.2.3: a CONNECTION_CLOSE of application-error type
// (0x1d) MUST be replaced by the transport-error type (0x1c) -- with the
// Reason Phrase field cleared -- when it has to be sent in an Initial or
// Handshake packet, since those levels aren't fully authenticated/protected
// yet and could expose application state to an observer. close() always
// marks its request as application-level (is_application_error: true,
// carrying the caller's real reason string) with no way for the caller to
// know which packet level will actually carry it -- reproduced here by
// calling close() in the window between EncryptedExtensions and Finished,
// where only Handshake keys are available (app_write_keys is still none).
fn test_close_before_one_rtt_keys_downgrades_to_transport_connection_close() {
	mut now := u64(1000)
	mut c, initial_dg := dial(DialParams{
		server_name:          'example.com'
		ca_bundle_pem:        conn_test_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: QuicTransportParameters{}
	}, now)!
	defer {
		c.handshake.free()
	}
	assert initial_dg.bytes.len >= min_initial_datagram_size

	server_initial_scid := [u8(0xaa), 0xbb, 0xcc, 0xdd]

	server_pub, server_priv := ecdsa.generate_key(nid: .prime256v1)!
	defer {
		server_pub.free()
		unsafe { server_priv.free() }
	}
	server_ecdhe_public_bytes := server_pub.uncompressed_bytes()!
	server_random := []u8{len: 32, init: 0x22}
	client_key_exchange := conn_test_extract_client_hello_key_exchange(c.client_hello)!
	client_pub := ecdsa.PublicKey.from_uncompressed_bytes(client_key_exchange, nid: .prime256v1)!
	defer {
		client_pub.free()
	}
	_ := server_priv.derive_shared_secret(client_pub)!
	server_hello_framed := conn_test_build_fake_server_hello(server_random, server_ecdhe_public_bytes)!

	sh_payload := encode_crypto_frame(0, server_hello_framed)!
	sh_datagram := build_fake_long_header_packet(.initial, c.scid, server_initial_scid, 0, sh_payload, c.initial_keys_server)!
	result1 := c.poll(sh_datagram.bytes, now)!
	assert result1.events.len == 0
	now += 10

	hs_keys_server := c.handshake_keys_server or { panic('unreachable: just asserted != none') }
	mut ee_params := QuicTransportParameters{}
	ee_params.initial_source_connection_id = server_initial_scid
	ee_params.original_destination_connection_id = c.original_dcid
	ee_framed := conn_test_build_fake_encrypted_extensions(ee_params)!
	ee_payload := encode_crypto_frame(0, ee_framed)!
	ee_datagram := build_fake_long_header_packet(.handshake, c.scid, server_initial_scid, 0, ee_payload, hs_keys_server)!
	result2 := c.poll(ee_datagram.bytes, now)!
	assert result2.events.len == 0
	assert c.handshake.state() == .wait_certificate
	assert c.app_write_keys == none // still pre-1-RTT -- the window this bug lives in

	now += 10

	c.close(99, 'application-level reason that must not leak')
	poll_result := c.poll(none, now)!
	assert c.state() == .closing
	assert poll_result.outgoing.len > 0

	sent := c.sent_close_payload or {
		panic('unreachable: close_with_error always sets this on success')
	}

	frame, _ := parse_frame(sent)!
	close_frame := frame as ConnectionCloseFrame
	assert !close_frame.is_application_error
	assert close_frame.reason == ''
}

// test_non_ack_eliciting_packet_does_not_elicit_an_ack covers RFC 9000
// §13.2.1: "An endpoint MUST NOT send a non-ack-eliciting packet in
// response to a non-ack-eliciting packet, even if there are packet gaps
// that precede the received packet. This avoids an infinite feedback loop
// of acknowledgments, which could prevent the connection from ever
// becoming idle." process_one_rtt_packet/process_initial_or_handshake add
// EVERY successfully-processed packet's number to the space's
// `_received` set regardless of whether any of its frames were
// ack-eliciting, and drain_outgoing unconditionally sends an ACK-only
// packet (itself non-ack-eliciting) whenever that map is non-empty -- so a
// peer's own ACK-only packet (ACK is explicitly non-ack-eliciting, RFC
// 9000 Table 3) triggers an ACK-only reply, which is exactly the
// "non-ack-eliciting in response to non-ack-eliciting" case the RFC
// prohibits.
fn test_non_ack_eliciting_packet_does_not_elicit_an_ack() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}

	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_app_keys := read_keys.current_keys
	ack_only_payload := encode_ack_frame([AckRange{
		smallest: 0
		largest:  0
	}], 0, none)!
	incoming := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), ack_only_payload, server_app_keys, false)!
	result := c.poll(incoming.bytes, now)!
	assert result.outgoing.len == 0
}

// test_handle_ack_frame_uses_peer_advertised_ack_delay_exponent covers RFC
// 9002's on_ack_received contract (its own doc comment: "ack_delay_exponent
// is the PEER's own ack_delay_exponent transport parameter") -- conn.v's
// handle_ack_frame passed the bare frame.v default_ack_delay_exponent
// constant (3) instead of c.handshake.peer_transport_parameters.
// ack_delay_exponent, so any peer advertising a non-default value (legal up
// to 20 per RFC 9000 §18.2) had every one of its ACK Delay fields
// misinterpreted, corrupting the smoothed_rtt/rttvar the PTO timer is built
// from. Verified by comparing the actual post-second-sample smoothed_rtt
// against the value the CORRECT exponent (12, set on this test's own peer
// transport parameters) predicts -- a wrong exponent (the buggy default, 3)
// predicts a measurably different value (raw wire ack_delay=5 scales to
// ~20.48ms under exponent 12 vs ~0.04ms under exponent 3, a >2ms difference
// in the resulting smoothed_rtt, easily distinguishable from floating-point-
// style rounding noise).
fn test_handle_ack_frame_uses_peer_advertised_ack_delay_exponent() {
	mut peer_params := generous_transport_params()
	peer_params.ack_delay_exponent = 12
	mut c, _, now := drive_to_established(generous_transport_params(), peer_params)!
	defer {
		c.handshake.free()
	}

	// First RTT sample -- seeds has_sample; RttEstimator.update's
	// first-sample path ignores ack_delay entirely regardless of exponent,
	// so this step is identical either way.
	c.loss_detection.on_packet_sent(.application_data, 100, 50, true, true, now)
	first_ack := AckFrame{
		largest_acknowledged: 100
		ack_delay:            0
		ranges:               [AckRange{
			smallest: 100
			largest:  100
		}]
	}
	c.handle_ack_frame(.application_data, first_ack, now + 10_000_000)
	assert c.loss_detection.rtt.smoothed_rtt == time.Duration(10_000_000)

	// Second sample: raw wire ack_delay=5. min_rtt stays 10ms (130ms isn't
	// smaller). adjusted_rtt = latest_rtt(130ms) - effective_ack_delay,
	// where effective_ack_delay = scaled_ack_delay_micros(5, exponent) in
	// nanoseconds, clamped to max_ack_delay (25ms default, not reached by
	// either candidate exponent here).
	c.loss_detection.on_packet_sent(.application_data, 101, 50, true, true, now + 20_000_000)
	second_ack := AckFrame{
		largest_acknowledged: 101
		ack_delay:            5
		ranges:               [AckRange{
			smallest: 101
			largest:  101
		}]
	}
	c.handle_ack_frame(.application_data, second_ack, now + 20_000_000 + 130_000_000)

	// scaled_ack_delay_micros(5, 12) == 5 << 12 == 20480 us == 20_480_000 ns
	adjusted_rtt_correct := time.Duration(130_000_000 - 20_480_000)
	expected_smoothed_rtt := (time.Duration(10_000_000) * 7 + adjusted_rtt_correct) / 8
	assert c.loss_detection.rtt.smoothed_rtt == expected_smoothed_rtt

	// scaled_ack_delay_micros(5, 3) (the buggy always-default value) ==
	// 5 << 3 == 40 us == 40_000 ns -- confirm the actual result does NOT
	// match what the bug would have produced, not just that it matches the
	// correct value (guards against both computations coincidentally
	// landing on the same number).
	adjusted_rtt_wrong_default := time.Duration(130_000_000 - 40_000)
	smoothed_rtt_if_bug_present := (time.Duration(10_000_000) * 7 + adjusted_rtt_wrong_default) / 8
	assert c.loss_detection.rtt.smoothed_rtt != smoothed_rtt_if_bug_present
}

// test_client_follows_server_initiated_key_update covers RFC 9001 §6.2:
// "If a packet is successfully processed using the next key and IV, then
// the peer has initiated a key update. The endpoint MUST update its send
// keys to the corresponding key phase in response... Sending keys MUST be
// updated before sending an acknowledgment for the packet that was
// received with updated keys." key_update.v's KeyUpdateState only ever
// tracked the READ direction; c.app_write_keys was set once at handshake
// completion and never advanced, so this client's own sends -- including
// the ACK for the very packet that triggers a server-initiated update --
// stayed on generation 0 forever, which RFC 9001 §6.2's last paragraph
// permits the SERVER to treat as a fatal KEY_UPDATE_ERROR.
fn test_client_follows_server_initiated_key_update() {
	mut c, server_initial_scid, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}

	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_gen0_secret := read_keys.current_secret
	server_gen0_hp := read_keys.current_keys.hp

	// Simulate the SERVER initiating a key update: derive its next-generation
	// secret/keys via RFC 9001 §6.1's own derivation and send a packet using
	// them with the toggled Key Phase bit.
	server_gen1_secret := derive_updated_secret(server_gen0_secret)!
	server_gen1_keys := derive_updated_packet_protection_keys(server_gen1_secret, server_gen0_hp)!

	mut ping_payload := [u8(frame_type_ping)]
	ping_payload << [u8(0), 0, 0, 0]
	incoming := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), ping_payload, server_gen1_keys, true)!
	result := c.poll(incoming.bytes, now)!
	assert result.events.len == 0

	// RFC 9001 §6.2: the client's OWN send generation MUST have followed.
	assert c.app_write_generation == 1

	// The auto-ACK drain_outgoing queues for this ack-eliciting PING (same
	// poll() call) MUST be protected with the NEW (generation-1) write
	// keys -- exactly the "sending keys MUST be updated before sending an
	// acknowledgment" requirement. Decrypting it with the stale
	// generation-0 keys, or the correct generation-1 keys fetched fresh
	// from c.app_write_keys, distinguishes the two.
	assert result.outgoing.len > 0
	write_keys := c.app_write_keys or { panic('unreachable: established asserts this') }
	frames := conn_test_decrypt_one_rtt(result.outgoing[0].bytes, server_initial_scid.len, write_keys)!
	mut found_ack := false
	for f in frames {
		if f is AckFrame {
			found_ack = true
		}
	}
	assert found_ack
}

// test_peer_connection_close_enters_draining covers the receive side of
// RFC 9000 §10.2.2: a CONNECTION_CLOSE from the peer transitions this
// connection straight to .draining (never .closing -- draining requires no
// close of our own to be sent) and reports a connection_closed event.
fn test_peer_connection_close_enters_draining() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}

	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_app_keys := read_keys.current_keys
	cc_frame := encode_connection_close_frame(false, 7, 0, 'server done')!
	incoming := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), cc_frame, server_app_keys, false)!
	result := c.poll(incoming.bytes, now)!
	assert c.state() == .draining
	assert result.events.any(it.kind == .connection_closed)

	// Maintainer "Local AI Review" finding (2026-08-14): closing_deadline
	// being set (previous assertion block, enter_draining) is not enough on
	// its own -- compute_next_timeout() must also surface it, or a
	// caller-driven event loop with no other active timer (no idle timeout
	// configured here, no loss-detection PTO armed after a clean reply)
	// never learns it needs to call process_timeouts() again, and the
	// connection would sit in .draining forever despite the deadline being
	// correctly recorded.
	assert result.next_timeout != none

	// RFC 9000 §10.2.2: draining MUST be bounded (same period as closing,
	// recommended 3x PTO) -- a peer-initiated close is the MOST common
	// real-world close path, so process_timeouts() must eventually retire
	// this connection to .closed, not leave it draining forever. `now`
	// throughout this module is a time.sys_mono_now()-sourced nanosecond
	// instant (see IdleTimeoutState.last_reset's own doc comment), so
	// "far future" must be nanosecond-scale too -- 10 real seconds safely
	// exceeds even a first-sample PTO (default smoothed_rtt=333ms) x3.
	far_future := now + 10_000_000_000
	timeout_result := c.process_timeouts(far_future)!
	assert c.state() == .closed
	assert timeout_result.events.any(it.kind == .connection_closed)
}

// test_closing_deadline_not_extended_by_peer_close_while_already_closing
// covers RFC 9000 §10.2.2's "same end time" rule: "An endpoint MAY enter
// the draining state from the closing state if it receives a
// CONNECTION_CLOSE frame... the endpoint uses the same end time but
// ceases transmission." enter_draining unconditionally recomputed
// closing_deadline from the `now` at the moment of the closing->draining
// transition -- if that transition happens meaningfully later than the
// original close_with_error call (this endpoint sent its own close, THEN
// received the peer's close some time afterward, while still within the
// original closing period), the recomputed deadline is now+3xPTO from the
// LATER time, extending the period instead of preserving it. Self-found
// while auditing §10.2 for the conformance matrix -- process_datagram only
// special-cases .draining (not .closing) before dispatching frames, so a
// peer CONNECTION_CLOSE arriving while already .closing is a real,
// reachable path, not a theoretical one.
fn test_closing_deadline_not_extended_by_peer_close_while_already_closing() {
	mut c, _, now0 :=
		drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}

	c.close(1, 'bye')
	result1 := c.poll(none, now0)!
	assert c.state() == .closing
	assert result1.outgoing.len > 0
	original_deadline := c.closing_deadline or {
		panic('unreachable: close_with_error always sets this')
	}

	// Advance `now` by a small amount, still well within the original
	// closing period (3x PTO, at minimum hundreds of ms with default
	// smoothed_rtt) -- large enough to prove recomputation would actually
	// change the deadline, small enough the ORIGINAL deadline hasn't
	// elapsed yet.
	now1 := now0 + 50_000_000 // 50ms, nanosecond-scale per this module's convention
	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_app_keys := read_keys.current_keys
	cc_frame := encode_connection_close_frame(false, 7, 0, 'server done too')!
	incoming := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), cc_frame, server_app_keys, false)!
	c.poll(incoming.bytes, now1)!
	assert c.state() == .draining

	preserved_deadline := c.closing_deadline or {
		panic('unreachable: enter_draining always sets this')
	}

	assert preserved_deadline == original_deadline
}

// test_idle_timeout_mechanism_fires_after_configured_window is a sanity
// regression test for the idle-timeout mechanism itself, written while
// verifying a maintainer "Local AI Review" finding on PR #28083
// (2026-08-14). It also caught a genuine self-inflicted bug: an earlier
// attempt at this fix "corrected" idle_timeout_deadline() to route its
// already-real, nanosecond-scale `time.Duration` through `.milliseconds()`
// before combining with `now` -- but `now` is nanosecond-scale throughout
// this module (time.sys_mono_now()-sourced; see loss_detection_test.v's
// own RTT-sample assertions, e.g. `ld.rtt.latest_rtt == 1000 *
// time.nanosecond`, for independent confirmation), so that "fix" shrank the
// real timeout to a tiny millisecond COUNT and made the deadline arrive
// almost immediately instead of after the configured window. The ORIGINAL
// code (a bare `u64(timeout)`, no conversion) was correct all along; this
// test's own first draft (using tiny `now` deltas modeled on the wrong,
// millisecond assumption) could not have caught that mistake either, since
// small deltas pass trivially regardless of which formula is used.
fn test_idle_timeout_mechanism_fires_after_configured_window() {
	mut own_params := generous_transport_params()
	own_params.max_idle_timeout = 5000 // milliseconds, per RFC 9000 §18.2's wire format
	mut peer_params := generous_transport_params()
	peer_params.max_idle_timeout = 5000
	mut c, _, mut now := drive_to_established(own_params, peer_params)!
	defer {
		c.handshake.free()
	}

	// Genuinely idle (nothing received or sent since establishment) and
	// well past the real 5-second (5_000_000_000ns) window -- must close.
	now += 6_000_000_000
	final_result := c.process_timeouts(now)!
	assert c.state() == .closed
	assert final_result.events.any(it.kind == .connection_closed)
}

// test_process_one_rtt_packet_resets_idle_timer_on_receive is a regression
// test for a maintainer "Local AI Review" finding on PR #28083 (2026-08-14,
// a different LLM than the closing_deadline round): conn.v never called
// IdleTimeoutState.note_packet_received at all -- only note_packet_sent was
// wired in (build_initial_packet/build_handshake_packet/
// build_one_rtt_packet). An otherwise active connection that only RECEIVES
// data (never itself initiates a send) would incorrectly idle-timeout at
// the original deadline. Verifying this surfaced a second, deeper bug:
// note_packet_received itself had RFC 9000 §10.1's rule backwards --
// gating the RECEIVE-side restart on ack-eliciting, when the RFC's
// ack-eliciting condition applies only to the SEND side; receive restarts
// unconditionally on ANY successfully processed packet (fixed in
// idle_timeout.v, which also dropped the now-unnecessary is_ack_eliciting
// parameter).
//
// White-box (same-module), calling process_one_rtt_packet directly rather
// than through poll(): this module's own drain_outgoing unconditionally
// ACKs every received 1-RTT packet in the SAME poll() call
// (a non-empty `app_received` gates an outgoing ACK with no ack-eliciting
// check), and building that ACK packet calls note_packet_sent -- so a
// poll()-driven test can never isolate "receive alone resets the timer"
// from "the auto-generated ACK response resets it," the same masking shape
// already seen once this session (a stale PTO masking the closing_deadline
// gap). Calling process_one_rtt_packet directly, before drain_outgoing ever
// runs, is the only way to observe the receive-side effect in isolation.
fn test_process_one_rtt_packet_resets_idle_timer_on_receive() {
	mut c, _, mut now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}

	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_app_keys := read_keys.current_keys
	stream_frame := encode_stream_frame(1, 0, 'keepalive'.bytes(), false, false)!
	incoming := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), stream_frame, server_app_keys, false)!

	now += 4000
	mut result := PollResult{}
	c.process_one_rtt_packet(incoming.bytes, now, mut result)!
	last_reset := c.idle_timeout.last_reset or { u64(0) }
	assert last_reset == now
}

// test_handshake_done_rejected_when_role_is_server is a regression test for
// a maintainer "Local AI Review" finding on PR #28083 (2026-08-14): RFC
// 9000 §19.20 -- "A HANDSHAKE_DONE frame can only be sent by the server...
// A server MUST treat receipt of a HANDSHAKE_DONE frame as a connection
// error of type PROTOCOL_VIOLATION" -- was never checked;
// dispatch_one_rtt_frame's HandshakeDoneFrame arm unconditionally advanced
// handshake state regardless of role.
//
// White-box (same-module), forcing `c.role = .server`: this codebase only
// ever constructs clients in v1 (dial() hardcodes role: .client, no server
// constructor exists), so this exact path is currently unreachable through
// any real call path -- forcing the role is the only way to exercise it.
// Still worth fixing now rather than deferring to Phase 13: stream.v's own
// QuicRole doc comment and PROGRESS.md both state the role field exists
// specifically so Phases 1-9's dispatch code needs no rework when server
// support lands, and this is a one-line, zero-risk guard matching an
// explicit RFC MUST.
fn test_handshake_done_rejected_when_role_is_server() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	c.role = .server

	mut result := PollResult{}
	c.dispatch_one_rtt_frame(HandshakeDoneFrame{}, now, mut result) or {
		assert err.msg().contains('PROTOCOL_VIOLATION')
		return
	}
	assert false, 'expected dispatch_one_rtt_frame to reject HANDSHAKE_DONE when role is server'
}

// test_discarded_initial_keys_reject_further_packets is a regression test
// for a reviewer finding on PR #28083: process_initial_or_handshake used
// c.initial_keys_server/c.handshake_keys_server to decrypt without checking
// c.initial_keys_discarded/c.handshake_keys_discarded first. discard_initial_
// keys/discard_handshake_keys (RFC 9001 §4.9) only reset per-space
// bookkeeping -- they never clear the key material itself -- so a stale,
// replayed, or attacker-injected packet in a discarded space was still
// successfully decrypted and its frames dispatched after the RFC-required
// discard point. RFC 9001 §4.9: "once an endpoint has discarded its
// Initial/Handshake keys, it MUST discard all packets it receives in that
// space." Observable via c.initial_received staying empty: discard
// resets it to a fresh map, and only a successfully-processed packet in
// that space would repopulate it.
fn test_discarded_initial_keys_reject_further_packets() {
	mut c, server_initial_scid, mut now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	assert c.initial_keys_discarded

	// A bare PING frame (RFC 9000 §19.2, legal in the Initial space, always
	// a harmless no-op) so the ONLY thing that can explain a difference in
	// c.initial_received is whether the discard check runs -- a CRYPTO
	// frame with arbitrary content would ALSO get rejected by the TLS layer
	// post-handshake for an unrelated reason (unexpected message), giving a
	// false pass/fail signal.
	// RFC 9001 §5.4.2: header protection sampling needs at least 4 bytes of
	// packet number plus a 16-byte sample after it -- a bare 1-byte PING
	// frame's resulting packet is a few bytes too short, so pad with
	// PADDING frames (0x00, RFC 9000 §19.1 -- legal anywhere).
	mut ping_payload := [u8(frame_type_ping)]
	ping_payload << [u8(0), 0, 0, 0]
	stale_datagram := build_fake_long_header_packet(.initial, c.scid, server_initial_scid, 5, ping_payload, c.initial_keys_server)!
	result := c.poll(stale_datagram.bytes, now)!
	assert result.events.len == 0
	assert c.initial_received.is_empty()
}

// test_discarded_handshake_keys_reject_further_packets is the Handshake-space
// sibling of test_discarded_initial_keys_reject_further_packets above -- same
// finding, same RFC 9001 §4.9 requirement, same gap in
// process_initial_or_handshake's .handshake branch.
fn test_discarded_handshake_keys_reject_further_packets() {
	mut c, server_initial_scid, mut now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	assert c.handshake_keys_discarded
	hs_keys_server := c.handshake_keys_server or {
		panic('unreachable: discard does not clear this')
	}

	// RFC 9001 §5.4.2: header protection sampling needs at least 4 bytes of
	// packet number plus a 16-byte sample after it -- a bare 1-byte PING
	// frame's resulting packet is a few bytes too short, so pad with
	// PADDING frames (0x00, RFC 9000 §19.1 -- legal anywhere).
	mut ping_payload := [u8(frame_type_ping)]
	ping_payload << [u8(0), 0, 0, 0]
	stale_datagram := build_fake_long_header_packet(.handshake, c.scid, server_initial_scid, 5, ping_payload, hs_keys_server)!
	result := c.poll(stale_datagram.bytes, now)!
	assert result.events.len == 0
	assert c.handshake_received.is_empty()
}

// test_wrong_destination_cid_rejected_on_long_header is a regression test for
// a reviewer finding on PR #28083: process_initial_or_handshake accepts any
// authenticated server packet and updates c.dcid/c.peer_scid from its source
// CID without ever checking header.dcid == c.scid. Initial keys are publicly
// derivable (RFC 9001 §5.2, from the DCID alone), so an off-path attacker
// who observes (or guesses) the client's chosen DCID can forge a
// well-encrypted Initial packet addressed with an ARBITRARY (wrong)
// destination CID and have it accepted as if it were a legitimate reply,
// letting it redirect the client's subsequent packets to a CID of the
// attacker's choosing. Fed as the very FIRST incoming packet (mirroring
// drive_to_established's own first step) so a pre-fix acceptance is
// observable via c.peer_scid/c.dcid changing from empty.
fn test_wrong_destination_cid_rejected_on_long_header() {
	mut c, initial_dg := dial(DialParams{
		server_name:          'example.com'
		ca_bundle_pem:        conn_test_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: QuicTransportParameters{}
	}, u64(0))!
	defer {
		c.handshake.free()
	}
	assert initial_dg.bytes.len >= min_initial_datagram_size
	assert c.peer_scid.len == 0

	// A bare PING frame (harmless no-op) rather than a CRYPTO frame with
	// arbitrary content -- garbage handshake-message bytes would ALSO get
	// rejected by the TLS layer as an unexpected/malformed message,
	// producing a false pass/fail signal unrelated to the DCID check.
	wrong_dcid := [u8(0xde), 0xad, 0xbe, 0xef]
	attacker_scid := [u8(0x99), 0x99, 0x99, 0x99]
	mut forged_payload := [u8(frame_type_ping)]
	forged_payload << [u8(0), 0, 0, 0]
	forged_datagram := build_fake_long_header_packet(.initial, wrong_dcid, attacker_scid, 0, forged_payload, c.initial_keys_server)!
	result := c.poll(forged_datagram.bytes, u64(10))!
	assert result.events.len == 0
	assert c.peer_scid.len == 0
	assert c.handshake.state() == .wait_server_hello
}

// test_wrong_destination_cid_rejected_on_short_header is the 1-RTT sibling of
// test_wrong_destination_cid_rejected_on_long_header above -- same finding,
// same missing check, in process_one_rtt_packet's use of parse_short_header's
// discarded header return value (previously `_, offset := ...`).
fn test_wrong_destination_cid_rejected_on_short_header() {
	mut c, _, mut now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}

	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_app_keys := read_keys.current_keys
	// Short headers don't self-describe their DCID length (the receiver
	// supplies it from its own connection state, c.scid.len) -- unlike the
	// long-header test above, this MUST be the same length as c.scid or
	// the parse itself is corrupted (a length mismatch, not a content
	// mismatch), which would fail for an unrelated reason.
	wrong_dcid := []u8{len: c.scid.len, init: 0xde}
	stream_frame := encode_stream_frame(1, 0, 'forged'.bytes(), false, false)!
	forged_datagram := build_fake_one_rtt_packet(wrong_dcid, 0, stream_frame, server_app_keys, false)!
	result := c.poll(forged_datagram.bytes, now)!
	assert result.events.len == 0
	assert c.streams.len() == 0
}

// test_wrong_source_cid_rejected_after_peer_scid_established is a regression
// test SELF-FOUND while auditing RFC 9000 §7.2/§17.2.2.1 to build a proper
// conn.v conformance-matrix section (in direct response to a maintainer
// reviewer's separate DCID/discarded-key findings on PR #28083, plus the
// user's explicit feedback that /vreview kept missing this class of gap).
// RFC 9000 §7.2 (verbatim): "Once a client has received a valid Initial
// packet from the server, it MUST discard any subsequent packet it
// receives on that connection with a different Source Connection ID."
// process_initial_or_handshake only ever WRITES c.peer_scid on the first
// packet (`if c.peer_scid.len == 0 {...}`) -- it never checks a LATER
// packet's header.scid against the already-established c.peer_scid. Unlike
// the destination-CID finding, this is concretely exploitable: Initial
// packet protection keys are derived from the DCID ALONE (RFC 9001 §5.2),
// with no dependency on the real server's identity, so an attacker who
// observes the client's chosen DCID can forge a second, well-encrypted
// Initial packet claiming an ARBITRARY source CID and have its frames
// (e.g. injected CRYPTO data) processed as if from the already-established
// peer. (Handshake-space packets are NOT exploitable the same way --
// Handshake keys derive from the real ECDHE shared secret -- but the fix
// still covers both spaces uniformly, matching the RFC's own unscoped
// "any subsequent packet... on that connection" wording and this file's
// established practice of implementing the full MUST rather than only the
// practically-exploitable subset.)
fn test_wrong_source_cid_rejected_after_peer_scid_established() {
	mut c, initial_dg := dial(DialParams{
		server_name:          'example.com'
		ca_bundle_pem:        conn_test_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: QuicTransportParameters{}
	}, u64(0))!
	defer {
		c.handshake.free()
	}
	assert initial_dg.bytes.len >= min_initial_datagram_size

	real_server_scid := [u8(0xaa), 0xbb, 0xcc, 0xdd]
	server_pub, server_priv := ecdsa.generate_key(nid: .prime256v1)!
	defer {
		server_pub.free()
		unsafe { server_priv.free() }
	}
	server_ecdhe_public_bytes := server_pub.uncompressed_bytes()!
	server_random := []u8{len: 32, init: 0x22}
	client_key_exchange := conn_test_extract_client_hello_key_exchange(c.client_hello)!
	client_pub := ecdsa.PublicKey.from_uncompressed_bytes(client_key_exchange, nid: .prime256v1)!
	defer {
		client_pub.free()
	}
	_ := server_priv.derive_shared_secret(client_pub)!
	server_hello_framed := conn_test_build_fake_server_hello(server_random, server_ecdhe_public_bytes)!
	sh_payload := encode_crypto_frame(0, server_hello_framed)!
	sh_datagram := build_fake_long_header_packet(.initial, c.scid, real_server_scid, 0, sh_payload, c.initial_keys_server)!
	result1 := c.poll(sh_datagram.bytes, u64(10))!
	assert result1.events.len == 0
	assert c.peer_scid == real_server_scid
	assert !c.initial_keys_discarded

	// Forged SECOND Initial packet: correct dcid (=c.scid, so it passes the
	// separate destination-CID check), but a DIFFERENT scid than the one
	// just established above.
	forged_scid := [u8(0x99), 0x99, 0x99, 0x99]
	mut forged_payload := [u8(frame_type_ping)]
	forged_payload << [u8(0), 0, 0, 0]
	forged_datagram := build_fake_long_header_packet(.initial, c.scid, forged_scid, 1, forged_payload, c.initial_keys_server)!
	result2 := c.poll(forged_datagram.bytes, u64(20))!
	assert result2.events.len == 0
	assert c.peer_scid == real_server_scid
	// pn_spaces.initial's largest_received is the direct signal: it stays at 0
	// (the first legit packet) if the forged pn=1 packet was correctly
	// rejected, or advances to 1 if it was wrongly processed.
	largest_received := c.pn_spaces.initial.largest_received or { u64(999) }
	assert largest_received == 0
}

// test_compute_next_timeout_includes_closing_deadline is a regression test
// for a maintainer "Local AI Review" finding on PR #28083 (2026-08-14):
// closing_deadline being set (by enter_draining/close_with_error) is not
// enough on its own -- compute_next_timeout() must also surface it in its
// merged deadline, or a caller-driven event loop with no other active timer
// (no idle timeout configured, nothing currently in flight) never learns it
// needs to call process_timeouts() again, leaving the connection stuck in
// .closing/.draining forever despite the deadline being correctly recorded.
// Same-module (white-box) test, deliberately isolating this from
// loss-detection/idle-timeout noise: a fixture driven through the full
// fake-transport flow always has SOME packet outstanding (the fixture never
// constructs ACK frames back to the client), which happens to keep a PTO
// timer armed and masks this exact gap -- acknowledge the client's Initial
// so nothing is in flight, reproducing the precise "nothing else armed"
// scenario the finding describes.
fn test_compute_next_timeout_includes_closing_deadline() {
	mut c, _ := dial(DialParams{
		server_name:          'example.com'
		ca_bundle_pem:        conn_test_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: QuicTransportParameters{}
	}, u64(0))!
	defer {
		c.handshake.free()
	}
	anti_deadlock_test_ack(mut c, .initial)
	// Before the server validates the address the anti-deadlock PTO stays
	// armed (RFC 9002 §6.2.2.1); a Handshake ACK ends that.
	c.handshake_ack_received = true
	assert c.idle_timeout_deadline() == none
	assert c.compute_next_timeout() == none

	c.enter_draining(u64(500))
	assert c.compute_next_timeout() != none
}

// test_write_stream_on_auto_created_sibling_stream_is_not_stuck is a
// regression test for a bug found during /vreview: QuicStreamSet.
// get_or_create (stream.v) auto-creates every LOWER-numbered same-category
// stream when the peer references a higher one directly (RFC 9000 §2.1 --
// "before a stream is created, all streams of the same type with
// lower-numbered stream IDs MUST be created"), but handle_stream_frame/
// handle_reset_stream_frame only called ensure_stream_windows for the named
// frame.stream_id, never for those auto-created siblings. write_stream() on
// such a sibling queued data that drain_pending_stream_writes could never
// send (its `c.stream_send_windows[stream_id] or { continue }` lookup
// always missed), silently and permanently -- no error, no event, just a
// write that never reaches the wire.
fn test_write_stream_on_auto_created_sibling_stream_is_not_stuck() {
	mut c, server_initial_scid, mut now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}

	// Server-initiated bidi stream ids are 1, 5, 9, ... (base 1, step 4).
	// Referencing id=9 directly auto-creates siblings 1 and 5 with NO
	// flow-control windows under the pre-fix code.
	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_app_keys := read_keys.current_keys
	stream_frame := encode_stream_frame(9, 0, 'from server on stream 9'.bytes(), true, true)!
	incoming := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), stream_frame, server_app_keys, false)!
	result1 := c.poll(incoming.bytes, now)!
	// Stream 9 was named directly by this frame, so it fires
	// peer_stream_opened (Phase 12a) -- but its auto-created siblings 1/5
	// were never themselves named by any frame, so they must NOT.
	assert result1.events.len == 1, result1.events.str()
	assert result1.events[0].kind == .peer_stream_opened
	assert result1.events[0].stream_id? == u64(9)
	now += 10

	// Stream 1 (an auto-created sibling, never itself named in any frame)
	// is a real bidi stream from the client's perspective -- writing to it
	// must eventually reach the wire, not silently vanish.
	c.write_stream(1, 'sibling data'.bytes(), true)!
	result2 := c.poll(none, now)!
	write_keys := c.app_write_keys or { panic('unreachable: established asserts this') }
	mut found_sibling_stream_frame := false
	for dg in result2.outgoing {
		frames := conn_test_decrypt_one_rtt(dg.bytes, server_initial_scid.len, write_keys)!
		for f in frames {
			if f is StreamFrame {
				if f.stream_id == 1 {
					assert f.data == 'sibling data'.bytes()
					assert f.fin
					found_sibling_stream_frame = true
				}
			}
		}
	}
	assert found_sibling_stream_frame
}

// -----------------------------------------------------------------------
// Phase 12a: negotiated_alpn(), peer_stream_opened, stream_recv_status()
// -----------------------------------------------------------------------

// test_negotiated_alpn_is_none_before_established_and_selected_value_after
// checks negotiated_alpn()'s own two-state contract directly: none before
// EncryptedExtensions is processed (a freshly dialed connection, still
// .handshaking), the actual selected value once .established.
// drive_to_established's fake server hardcodes selecting "h3" from the
// offered ["h3"] list (conn_test_build_fake_encrypted_extensions), so the
// post-established value asserted here is exactly what a real Phase 12
// caller would check to confirm h3 was actually negotiated.
fn test_negotiated_alpn_is_none_before_established_and_selected_value_after() {
	mut fresh, _ := dial(DialParams{
		server_name:          'example.com'
		ca_bundle_pem:        conn_test_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: QuicTransportParameters{}
	}, u64(0))!
	defer {
		fresh.handshake.free()
	}
	assert fresh.state() == .handshaking
	assert fresh.negotiated_alpn() == none

	mut c, _, _ := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	assert c.negotiated_alpn()? == 'h3'
}

// test_peer_stream_opened_never_fires_for_a_locally_opened_stream is the
// regression case for the bug this project's own /vreview process caught
// while first writing note_peer_stream_discovered: get_or_create's fast
// path (`if existing := s.streams[raw_id] { return existing }`) returns
// early for ANY already-known ID with no re-check of who initiated it, so
// naively firing the event after every successful get_or_create call wrongly
// reported a peer's ORDINARY REPLY on a stream this endpoint itself opened
// as a newly "peer-opened" stream. The fix (checking
// StreamId.is_locally_initiated before ever firing) is what this test
// pins down.
fn test_peer_stream_opened_never_fires_for_a_locally_opened_stream() {
	mut c, server_initial_scid, mut now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	stream_id := c.open_stream(true)!
	c.write_stream(stream_id, 'hello from client'.bytes(), true)!
	opened := c.poll(none, now)!
	assert opened.events.len == 0, opened.events.str()
	now += 10

	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_app_keys := read_keys.current_keys
	reply_frame := encode_stream_frame(stream_id, 0, 'hello from server'.bytes(), true, true)!
	reply_datagram := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), reply_frame, server_app_keys, false)!
	replied := c.poll(reply_datagram.bytes, now)!
	assert replied.events.len == 0, replied.events.str()
	_ = server_initial_scid
}

// test_peer_stream_opened_survives_reordering_past_an_auto_created_filler
// is the standout regression case this sub-phase's plan specifically calls
// for: get_or_create auto-creates every LOWER-numbered same-category
// stream as an empty filler when a higher one is referenced directly (RFC
// 9000 §2.1). If discovery were keyed off "was this ID newly inserted into
// c.streams" instead of "was this ID directly named by a frame," a stream
// arriving out of order (ordinary over UDP -- e.g. a QPACK decoder stream
// reaching this client before its encoder stream) would have its lower ID
// silently pre-created as a filler by the HIGHER stream's frame, and its
// own later, real STREAM frame would then hit get_or_create's fast
// already-exists path and never be announced at all.
fn test_peer_stream_opened_survives_reordering_past_an_auto_created_filler() {
	mut c, _, mut now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_app_keys := read_keys.current_keys

	// Server-initiated bidi ids are 1, 5, 9, ...; referencing 9 first
	// silently auto-creates fillers for 1 and 5 with no frame ever having
	// named them directly.
	high_frame := encode_stream_frame(9, 0, 'high'.bytes(), true, true)!
	high_datagram := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), high_frame, server_app_keys, false)!
	high_result := c.poll(high_datagram.bytes, now)!
	assert high_result.events.len == 1, high_result.events.str()
	assert high_result.events[0].stream_id? == u64(9)
	now += 10

	// Stream 1 (an auto-created filler above) now gets its OWN, real frame
	// -- must still be announced, exactly once, not silently skipped
	// because it already technically existed in c.streams.
	low_frame := encode_stream_frame(1, 0, 'low'.bytes(), true, true)!
	low_datagram := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), low_frame, server_app_keys, false)!
	low_result := c.poll(low_datagram.bytes, now)!
	assert low_result.events.len == 1, low_result.events.str()
	assert low_result.events[0].kind == .peer_stream_opened
	assert low_result.events[0].stream_id? == u64(1)
}

// test_peer_stream_opened_fires_from_a_bare_reset_stream_frame confirms
// discovery isn't STREAM-frame-specific: a RESET_STREAM can legitimately be
// the very first frame this connection ever sees for a given stream ID
// (RFC 9000 §3.2's Receive Stream State Machine allows Recv -> Reset Recvd
// directly), and handle_reset_stream_frame must announce it exactly like
// handle_stream_frame does.
fn test_peer_stream_opened_fires_from_a_bare_reset_stream_frame() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_app_keys := read_keys.current_keys

	reset_frame := encode_reset_stream_frame(1, 42, 0)!
	reset_datagram := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), reset_frame, server_app_keys, false)!
	result := c.poll(reset_datagram.bytes, now)!
	assert result.events.len == 1, result.events.str()
	assert result.events[0].kind == .peer_stream_opened
	assert result.events[0].stream_id? == u64(1)
}

// test_stream_recv_status_reports_all_three_terminal_states drives one
// stream through open (a non-FIN STREAM frame) -> fin_received (a later
// FIN-carrying STREAM frame) and a second, independent stream through
// open -> reset_received (a bare RESET_STREAM), and confirms
// stream_recv_status returns none for a stream ID this connection has
// never seen and for a locally-initiated UNI stream (send-only on this
// endpoint -- has_recv() is false).
fn test_stream_recv_status_reports_all_three_terminal_states() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	assert c.stream_recv_status(1) == none // never seen at all

	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_app_keys := read_keys.current_keys

	// Stream 1: open (a non-FIN STREAM frame -- data arrived, no terminal
	// condition yet) -> fin_received via a later FIN-carrying STREAM frame.
	mid_frame := encode_stream_frame(1, 0, 'partial'.bytes(), false, true)!
	mid_datagram := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), mid_frame, server_app_keys, false)!
	c.poll(mid_datagram.bytes, now)!
	open_status := c.stream_recv_status(1) or { panic('expected a status for a known stream') }
	assert open_status.state == .open
	assert open_status.reset_error == none

	fin_frame := encode_stream_frame(1, u64('partial'.len), 'complete'.bytes(), true, true)!
	fin_datagram := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), fin_frame, server_app_keys, false)!
	c.poll(fin_datagram.bytes, now)!
	fin_status := c.stream_recv_status(1) or { panic('expected a status for a known stream') }
	assert fin_status.state == .fin_received
	assert fin_status.reset_error == none

	// Stream 5: open -> reset_received via a bare RESET_STREAM, no prior
	// STREAM frame at all.
	reset_frame := encode_reset_stream_frame(5, 99, 0)!
	reset_datagram := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), reset_frame, server_app_keys, false)!
	c.poll(reset_datagram.bytes, now)!
	reset_status := c.stream_recv_status(5) or { panic('expected a status for a known stream') }
	assert reset_status.state == .reset_received
	assert reset_status.reset_error? == u64(99)

	// A locally-opened UNI stream has no receive side on this endpoint.
	uni_id := c.open_stream(false)!
	assert c.stream_recv_status(uni_id) == none
}

// ack_test_ping is a PING padded with PADDING so the packet carries the
// 4 bytes the header-protection sample assumes (RFC 9001 §5.4.2).
const ack_test_ping = [u8(frame_type_ping), 0, 0, 0, 0]

fn ack_test_in_flight_bytes(st LossDetectionSpaceState) u64 {
	mut total := u64(0)
	for _, info in st.sent_packets {
		if info.in_flight {
			total += info.sent_bytes
		}
	}
	return total
}

// ack_test_sent_ack returns the ACK frame in a 1-RTT datagram the client sent.
fn ack_test_sent_ack(c &QuicConn, datagram QuicDatagram) !AckFrame {
	keys := c.app_write_keys or { return error('no 1-RTT write keys') }
	for frame in conn_test_decrypt_one_rtt(datagram.bytes, c.dcid.len, keys)! {
		if frame is AckFrame {
			return frame
		}
	}
	return error('no ACK frame in the datagram')
}

// ack_test_largest_sent_pn is the packet number of the last 1-RTT packet the
// client sent.
fn ack_test_largest_sent_pn(c &QuicConn) u64 {
	mut largest := u64(0)
	for pn, _ in c.loss_detection.application_data.sent_packets {
		if pn > largest {
			largest = pn
		}
	}
	return largest
}

// RFC 9002 §6.4: "The sender MUST discard all recovery state associated with
// those packets and MUST remove them from the count of bytes in flight."
// Appendix A.11 also resets pto_count.
fn test_discarding_initial_keys_removes_their_bytes_in_flight() {
	mut c, _ := dial(DialParams{
		server_name:          'example.com'
		ca_bundle_pem:        conn_test_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: QuicTransportParameters{}
	}, u64(0))!
	defer {
		c.handshake.free()
	}
	assert c.congestion_control.bytes_in_flight > 0, 'the ClientHello is in flight'
	c.loss_detection.pto_count = 2
	c.discard_initial_keys(u64(0))
	assert c.congestion_control.bytes_in_flight == 0
	assert c.loss_detection.initial.sent_packets.len == 0
	assert c.loss_detection.pto_count == 0
}

// After the handshake both long-header spaces are discarded, so only 1-RTT
// packets may still count toward bytes in flight. The fake server never
// acknowledges the client's Initial or Handshake packets, which is exactly
// the case RFC 9002 §6.4 covers.
fn test_established_connection_counts_only_one_rtt_packets_in_flight() {
	mut c, _, _ := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	assert c.initial_keys_discarded && c.handshake_keys_discarded
	assert c.loss_detection.handshake.sent_packets.len == 0
	assert c.congestion_control.bytes_in_flight == ack_test_in_flight_bytes(c.loss_detection.application_data)
}

// RFC 9002 §6.3: "Clients that receive a Retry packet reset congestion
// control and loss recovery state, including resetting any pending timers."
// The first ClientHello must stop counting toward bytes in flight; only the
// resent one may.
fn test_retry_resets_congestion_and_loss_recovery_state() {
	mut c, _ := dial(DialParams{
		server_name:          'example.com'
		ca_bundle_pem:        conn_test_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: QuicTransportParameters{}
	}, u64(0))!
	defer {
		c.handshake.free()
	}
	c.loss_detection.pto_count = 1
	mut retry := [u8(0xf0), 0, 0, 0, 1, u8(c.scid.len)]
	retry << c.scid
	retry << [u8(4), 0x51, 0x52, 0x53, 0x54]
	retry << [u8(0x70), 0x71, 0x72, 0x73]
	retry << compute_retry_integrity_tag(c.original_dcid, retry)!
	result := c.poll(retry, u64(10))!
	assert c.retry_accepted
	assert result.outgoing.len == 1, 'the ClientHello is resent'
	assert c.loss_detection.initial.sent_packets.len == 1
	assert c.congestion_control.bytes_in_flight == ack_test_in_flight_bytes(c.loss_detection.initial)
	assert c.loss_detection.pto_count == 0
	// RFC 9000 §17.2.5.3: "A client MUST NOT reset the packet number for any
	// packet number space after processing a Retry packet."
	assert 1 in c.loss_detection.initial.sent_packets, 'the resent ClientHello reused packet number 0'
}

// RFC 9000 §13.2.3-13.2.4: an ACK range keeps appearing in ACK frames until
// the peer acknowledges a packet that carried it; then packets at or below
// that ACK's Largest Acknowledged stop being acknowledged.
fn test_ack_ranges_are_kept_until_the_ack_carrying_them_is_acknowledged() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	keys := read_keys.current_keys
	// Stream packets first, so the client's own packet numbers run ahead of
	// the server's and a carrier's packet number differs from the Largest
	// Acknowledged it carried.
	stream_id := c.open_stream(true)!
	for _ in 0 .. 3 {
		c.write_stream(stream_id, 'x'.bytes(), false)!
		c.poll(none, now)!
	}
	// The fixture's HANDSHAKE_DONE was packet 0, so these are 1 and 2.
	assert conn_test_next_app_pn(c) == 1
	r1 := c.poll(build_fake_one_rtt_packet(c.scid, 1, ack_test_ping, keys, false)!.bytes,
		now)!
	assert r1.outgoing.len == 1
	first_carrier := ack_test_largest_sent_pn(c)
	r2 := c.poll(build_fake_one_rtt_packet(c.scid, 2, ack_test_ping, keys, false)!.bytes,
		now)!
	assert r2.outgoing.len == 1
	second_carrier := ack_test_largest_sent_pn(c)
	assert first_carrier != 1 && second_carrier != 2, 'carrier packet numbers must differ from what they acknowledge'
	second := ack_test_sent_ack(c, r2.outgoing[0])!
	assert second.ranges == [AckRange{
		smallest: 0
		largest:  2
	}], 'packets 0 and 1 must still be acknowledged: no ACK carrying them was acknowledged'

	// One peer ACK acknowledges both carriers, of ACK [0, 1] and ACK [0, 2];
	// the larger Largest Acknowledged, 2, is what may be forgotten. It covers the
	// stream packets too, so none of them is lost and sent again.
	mut payload := encode_ack_frame([AckRange{
		smallest: 0
		largest:  second_carrier
	}], 0, none)!
	payload << ack_test_ping
	r3 := c.poll(build_fake_one_rtt_packet(c.scid, 3, payload, keys, false)!.bytes, now)!
	assert r3.outgoing.len == 1
	third := ack_test_sent_ack(c, r3.outgoing[0])!
	assert third.ranges == [AckRange{
		smallest: 3
		largest:  3
	}], 'packets up to 2 were acknowledged in an acknowledged ACK'

	// Packet 1 is now below the floor, so a late copy is a duplicate.
	late := c.poll(build_fake_one_rtt_packet(c.scid, 1, ack_test_ping, keys, false)!.bytes,
		now)!
	assert late.outgoing.len == 0, 'a packet at or below the floor was processed'
}

// RFC 9000 §12.3: "A receiver MUST discard a newly unprotected packet unless
// it is certain that it has not processed another packet with the same
// packet number from the same packet number space." A replayed 1-RTT packet
// must not be processed again; here that shows as no second ACK.
fn test_duplicate_one_rtt_packet_is_discarded() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	datagram := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), ack_test_ping,
		read_keys.current_keys, false)!
	first := c.poll(datagram.bytes, now)!
	assert first.outgoing.len == 1
	reset_at := c.idle_timeout.last_reset
	replay := c.poll(datagram.bytes, now + 1_000_000)!
	assert replay.outgoing.len == 0, 'a duplicate packet was processed again'
	assert !c.app_ack_eliciting_pending
	// RFC 9000 §10.1 restarts the idle timer only for a packet processed
	// successfully; a discarded duplicate must not keep the connection alive.
	assert c.idle_timeout.last_reset == reset_at, 'a duplicate restarted the idle timer'
}

// The long-header sibling of test_duplicate_one_rtt_packet_is_discarded: a
// replayed Initial packet is discarded too (RFC 9000 §12.3).
fn test_duplicate_initial_packet_is_discarded() {
	mut c, _ := dial(DialParams{
		server_name:          'example.com'
		ca_bundle_pem:        conn_test_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: QuicTransportParameters{}
	}, u64(0))!
	defer {
		c.handshake.free()
	}
	datagram := build_fake_long_header_packet(.initial, c.scid, [u8(0xaa), 0xbb, 0xcc, 0xdd],
		0, ack_test_ping, c.initial_keys_server)!
	first := c.poll(datagram.bytes, u64(10))!
	assert first.outgoing.len == 1, 'the PING is acknowledged'
	replay := c.poll(datagram.bytes, u64(20))!
	assert replay.outgoing.len == 0, 'a duplicate Initial packet was processed again'
	assert c.idle_timeout.last_reset? == 10, 'a duplicate restarted the idle timer'
}

// The Handshake-space sibling of test_duplicate_initial_packet_is_discarded:
// a ServerHello installs real Handshake keys, then a replayed Handshake
// packet must not be processed twice (RFC 9000 §12.3).
fn test_duplicate_handshake_packet_is_discarded() {
	mut c, _ := dial(DialParams{
		server_name:          'example.com'
		ca_bundle_pem:        conn_test_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: QuicTransportParameters{}
	}, u64(0))!
	defer {
		c.handshake.free()
	}
	server_scid := [u8(0xaa), 0xbb, 0xcc, 0xdd]
	server_pub, server_priv := ecdsa.generate_key(nid: .prime256v1)!
	defer {
		server_pub.free()
		unsafe { server_priv.free() }
	}
	server_hello := conn_test_build_fake_server_hello([]u8{len: 32, init: 0x22},
		server_pub.uncompressed_bytes()!)!
	sh_datagram := build_fake_long_header_packet(.initial, c.scid, server_scid, 0, encode_crypto_frame(0,
		server_hello)!, c.initial_keys_server)!
	c.poll(sh_datagram.bytes, u64(10))!
	hs_keys := c.handshake_keys_server or { panic('the ServerHello installs Handshake keys') }

	datagram := build_fake_long_header_packet(.handshake, c.scid, server_scid, 0, ack_test_ping,
		hs_keys)!
	first := c.poll(datagram.bytes, u64(20))!
	assert first.outgoing.len == 1, 'the PING is acknowledged'
	replay := c.poll(datagram.bytes, u64(30))!
	assert replay.outgoing.len == 0, 'a duplicate Handshake packet was processed again'
	assert c.idle_timeout.last_reset? == 20, 'a duplicate restarted the idle timer'
}

// --- NEW_CONNECTION_ID / RETIRE_CONNECTION_ID / PATH_* / NEW_TOKEN (client role) ---
// Frames are built from raw bytes so these tests do not depend on the
// encoders under test.

fn cid_test_varint(v u64) []u8 {
	return encode_varint(v) or { panic(err) }
}

fn cid_test_new_connection_id(seq u64, retire_prior_to u64, cid []u8, token []u8) []u8 {
	mut b := cid_test_varint(0x18)
	b << cid_test_varint(seq)
	b << cid_test_varint(retire_prior_to)
	b << u8(cid.len)
	b << cid
	b << token
	return b
}

fn cid_test_token(seed u8) []u8 {
	return []u8{len: 16, init: u8(index) ^ seed}
}

// cid_test_send delivers `payload` (one or more frames) to `c` in a 1-RTT
// packet from the fake server.
// cid_test_send delivers `payload` in the next unused 1-RTT packet number;
// a reused one would be discarded as a duplicate (RFC 9000 §12.3).
fn cid_test_send(mut c QuicConn, payload []u8, now u64) !PollResult {
	keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	dg := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), payload, keys.current_keys,
		false)!
	return c.poll(dg.bytes, now)!
}

fn cid_test_close_code(result PollResult) ?u64 {
	for ev in result.events {
		if ev.kind == .connection_closed {
			return ev.error_code
		}
	}
	return none
}

// cid_test_sent_frames decrypts everything the client sent in `result`.
fn cid_test_sent_frames(mut c QuicConn, result PollResult) ![]QuicFrame {
	keys := c.app_write_keys or { panic('unreachable: established asserts this') }
	mut frames := []QuicFrame{}
	for dg in result.outgoing {
		frames << conn_test_decrypt_one_rtt(dg.bytes, c.dcid.len, keys)!
	}
	return frames
}

// A server offering an extra connection ID right after the handshake is
// routine (RFC 9000 §5.1.1); it must not close the connection.
fn test_new_connection_id_from_server_is_accepted() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	old_dcid := c.dcid.clone()
	result := cid_test_send(mut c, cid_test_new_connection_id(1, 0, [u8(9), 9, 9, 9, 9, 9, 9, 9],
		cid_test_token(1)), now)!
	assert cid_test_close_code(result) == none, result.events.str()
	assert c.state == .established
	assert c.dcid == old_dcid
}

// RFC 9000 §19.15: an increased Retire Prior To retires the connection ID in
// use, so the client switches to the new one and sends RETIRE_CONNECTION_ID.
fn test_new_connection_id_retire_prior_to_switches_dcid_and_retires_old() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	new_cid := [u8(7), 7, 7, 7, 7, 7, 7, 7]
	result := cid_test_send(mut c, cid_test_new_connection_id(1, 1, new_cid, cid_test_token(2)),
		now)!
	assert cid_test_close_code(result) == none, result.events.str()
	assert c.dcid == new_cid
	frames := cid_test_sent_frames(mut c, result)!
	assert frames.any(it is RetireConnectionIdFrame
		&& (it as RetireConnectionIdFrame).sequence_number == 0), frames.str()
}

// RFC 9000 §5.1.1: more active connection IDs than this endpoint's
// active_connection_id_limit (default 2, counting the one in use) is
// CONNECTION_ID_LIMIT_ERROR (0x09).
fn test_new_connection_id_over_limit_is_connection_id_limit_error() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	mut payload := cid_test_new_connection_id(1, 0, [u8(1), 1, 1, 1], cid_test_token(3))
	payload << cid_test_new_connection_id(2, 0, [u8(2), 2, 2, 2], cid_test_token(4))
	result := cid_test_send(mut c, payload, now)!
	assert cid_test_close_code(result)? == 0x09
}

// The limit is the one this endpoint advertised, not the default of 2: with 4
// advertised, four active connection IDs are fine and a fifth is not.
fn test_new_connection_id_honours_advertised_limit_above_default() {
	mut own := generous_transport_params()
	own.active_connection_id_limit = 4
	mut c, _, now := drive_to_established(own, generous_transport_params())!
	defer {
		c.handshake.free()
	}
	mut payload := cid_test_new_connection_id(1, 0, [u8(1), 1, 1, 1], cid_test_token(3))
	payload << cid_test_new_connection_id(2, 0, [u8(2), 2, 2, 2], cid_test_token(4))
	payload << cid_test_new_connection_id(3, 0, [u8(3), 3, 3, 3], cid_test_token(5))
	r1 := cid_test_send(mut c, payload, now)!
	assert cid_test_close_code(r1) == none, 'four active connection IDs are within a limit of 4'
	assert c.peer_cids.len == 4
	r2 := cid_test_send(mut c, cid_test_new_connection_id(4, 0, [u8(4), 4, 4, 4],
		cid_test_token(6)), now)!
	assert cid_test_close_code(r2)? == 0x09
}

// The same sequence number naming a different connection ID is a
// PROTOCOL_VIOLATION; an identical repeat is a retransmission and is fine.
fn test_new_connection_id_sequence_reuse_and_retransmission() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	first := cid_test_new_connection_id(1, 0, [u8(5), 5, 5, 5], cid_test_token(5))
	r1 := cid_test_send(mut c, first, now)!
	r2 := cid_test_send(mut c, first, now)!
	assert cid_test_close_code(r1) == none
	assert cid_test_close_code(r2) == none, 'identical retransmission must be accepted'
	r3 := cid_test_send(mut c, cid_test_new_connection_id(1, 0, [u8(6), 6, 6, 6], cid_test_token(5)),
		now)!
	assert cid_test_close_code(r3)? == 0x0a
}

// The same sequence and connection ID with a different stateless reset token
// is not a retransmission either (RFC 9000 §19.15).
fn test_new_connection_id_same_sequence_different_token_is_protocol_violation() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	cid := [u8(5), 5, 5, 5]
	r1 := cid_test_send(mut c, cid_test_new_connection_id(1, 0, cid, cid_test_token(5)), now)!
	assert cid_test_close_code(r1) == none
	r2 := cid_test_send(mut c, cid_test_new_connection_id(1, 0, cid, cid_test_token(6)), now)!
	assert cid_test_close_code(r2)? == 0x0a
}

// A known connection ID repeated under a new sequence number is refused
// (RFC 9000 §19.15).
fn test_new_connection_id_known_cid_under_new_sequence_is_protocol_violation() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	cid := [u8(5), 5, 5, 5]
	r1 := cid_test_send(mut c, cid_test_new_connection_id(1, 0, cid, cid_test_token(5)), now)!
	assert cid_test_close_code(r1) == none
	r2 := cid_test_send(mut c, cid_test_new_connection_id(2, 0, cid, cid_test_token(6)), now)!
	assert cid_test_close_code(r2)? == 0x0a
}

// A repeat of a known sequence, connection ID and token that raises Retire
// Prior To is not just a retransmission: the increase still applies (RFC 9000
// §5.1.2, §19.15), so sequence 0 is retired and the DCID moves to sequence 1.
// Found by maintainer review on vlang/v#31596.
fn test_repeated_sequence_with_increased_retire_prior_to_retires_old_ids() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	a := [u8(0xa1), 0xa1, 0xa1, 0xa1]
	r1 := cid_test_send(mut c, cid_test_new_connection_id(1, 0, a, cid_test_token(0x31)),
		now)!
	assert cid_test_close_code(r1) == none, r1.events.str()
	r2 := cid_test_send(mut c, cid_test_new_connection_id(1, 1, a, cid_test_token(0x31)),
		now)!
	assert cid_test_close_code(r2) == none, r2.events.str()
	assert c.largest_retire_prior_to == 1
	assert c.dcid == a, 'still sending to the retired sequence 0'
	frames := cid_test_sent_frames(mut c, r2)!
	assert frames.any(it is RetireConnectionIdFrame
		&& (it as RetireConnectionIdFrame).sequence_number == 0), 'no RETIRE_CONNECTION_ID(0) in ${frames}'
}

// RFC 9000 §19.15: a connection ID whose sequence number is below a
// previously received Retire Prior To is retired straight away.
fn test_new_connection_id_below_retire_prior_to_is_retired_immediately() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	current := [u8(8), 8, 8, 8, 8, 8]
	cid_test_send(mut c, cid_test_new_connection_id(2, 2, current, cid_test_token(6)), now)!
	result := cid_test_send(mut c, cid_test_new_connection_id(1, 0, [u8(4), 4, 4, 4], cid_test_token(7)),
		now)!
	assert cid_test_close_code(result) == none, result.events.str()
	assert c.dcid == current
	assert 1 !in c.peer_cids, 'an already-retired connection ID was added'
	frames := cid_test_sent_frames(mut c, result)!
	assert frames.any(it is RetireConnectionIdFrame
		&& (it as RetireConnectionIdFrame).sequence_number == 1), frames.str()
}

// RFC 9000 §8.2.2: a PATH_CHALLENGE MUST be answered with a PATH_RESPONSE
// carrying the same 8 bytes; an unsolicited PATH_RESPONSE is ignored.
fn test_path_challenge_is_answered_and_path_response_ignored() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	data := [u8(1), 2, 3, 4, 5, 6, 7, 8]
	mut payload := cid_test_varint(0x1a)
	payload << data
	result := cid_test_send(mut c, payload, now)!
	assert cid_test_close_code(result) == none, result.events.str()
	frames := cid_test_sent_frames(mut c, result)!
	assert frames.any(it is PathResponseFrame && (it as PathResponseFrame).data == data), frames.str()

	mut unsolicited := cid_test_varint(0x1b)
	unsolicited << data
	r2 := cid_test_send(mut c, unsolicited, now)!
	assert cid_test_close_code(r2) == none
	assert c.state == .established
}

// RFC 9000 §19.16: this endpoint only ever issued connection ID sequence 0
// (and it is the DCID of the carrying packet), so any RETIRE_CONNECTION_ID
// from the peer is a PROTOCOL_VIOLATION.
fn test_retire_connection_id_from_peer_is_protocol_violation() {
	for seq in [u64(0), 5] {
		mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
		mut payload := cid_test_varint(0x19)
		payload << cid_test_varint(seq)
		result := cid_test_send(mut c, payload, now)!
		c.handshake.free()
		assert cid_test_close_code(result)? == 0x0a, 'sequence ${seq}'
	}
}

// RFC 9000 §19.7: a client may ignore NEW_TOKEN, but an empty token is a
// FRAME_ENCODING_ERROR.
fn test_new_token_is_ignored_and_empty_token_rejected() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	mut payload := cid_test_varint(0x07)
	payload << cid_test_varint(4)
	payload << [u8(1), 2, 3, 4]
	result := cid_test_send(mut c, payload, now)!
	assert cid_test_close_code(result) == none, result.events.str()
	assert c.state == .established

	mut empty := cid_test_varint(0x07)
	empty << cid_test_varint(0)
	r2 := cid_test_send(mut c, empty, now)!
	assert cid_test_close_code(r2)? == 0x07
}

// After switching to a connection ID that came with its own stateless reset
// token, a stateless reset carrying that token must be recognized.
fn test_stateless_reset_token_of_new_dcid_is_recognized() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	token := cid_test_token(9)
	cid_test_send(mut c, cid_test_new_connection_id(1, 1, [u8(3), 3, 3, 3, 3, 3, 3, 3], token),
		now)!
	mut reset := [u8(0x40)]
	reset << []u8{len: 30, init: u8(index * 13 + 1)}
	reset << token
	result := c.poll(reset, now)!
	assert result.events.any(it.kind == .connection_closed), 'stateless reset with the new token was not recognized'
	assert c.state == .draining
}

// A peer that keeps rotating connection IDs must not grow this connection's
// stateless reset tokens: a retired connection ID's token is dropped (RFC 9000
// §10.3.1 only checks tokens of active connection IDs). The peer acknowledges
// each RETIRE_CONNECTION_ID, as a real one does: retirements it leaves
// unacknowledged are limited (test_unacknowledged_retirements_are_limited).
fn test_connection_id_rotation_does_not_accumulate_reset_tokens() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	for i in 1 .. 40 {
		cid := []u8{len: 8, init: u8(i)}
		result := cid_test_send(mut c, cid_test_new_connection_id(u64(i), u64(i), cid, cid_test_token(u8(i))),
			now)!
		assert cid_test_close_code(result) == none, 'rotation ${i}: ${result.events}'
		assert c.dcid == cid
		pn := ack_test_largest_sent_pn(c)
		resend_test_ack(mut c, .application_data, pn, pn, now)
	}
	assert c.stateless_reset.known_tokens.len <= 2, 'kept ${c.stateless_reset.known_tokens.len} tokens after 39 rotations'
	assert c.peer_cids.len == 1
}

fn cid_test_params_with_preferred_address(cid []u8, token []u8) QuicTransportParameters {
	mut p := generous_transport_params()
	p.preferred_address = PreferredAddress{
		connection_id:         cid
		stateless_reset_token: token
	}
	return p
}

// RFC 9000 §5.1.1: the server's preferred_address connection ID has sequence
// number 1 and counts toward active_connection_id_limit, so with the default
// limit of 2 a NEW_CONNECTION_ID sequence 2 is one too many.
fn test_preferred_address_cid_counts_toward_limit() {
	peer := cid_test_params_with_preferred_address([u8(0xaa), 0xaa, 0xaa, 0xaa], cid_test_token(0x10))
	mut c, _, now := drive_to_established(generous_transport_params(), peer)!
	defer {
		c.handshake.free()
	}
	result := cid_test_send(mut c, cid_test_new_connection_id(2, 0, [u8(2), 2, 2, 2], cid_test_token(0x11)),
		now)!
	assert (cid_test_close_code(result) or { u64(0) }) == 0x09
}

// RFC 9000 §19.15: Retire Prior To above 1 retires the preferred_address
// connection ID (sequence 1) too.
fn test_retire_prior_to_retires_preferred_address_cid() {
	peer := cid_test_params_with_preferred_address([u8(0xbb), 0xbb, 0xbb, 0xbb], cid_test_token(0x12))
	mut own := generous_transport_params()
	own.active_connection_id_limit = 4
	mut c, _, now := drive_to_established(own, peer)!
	defer {
		c.handshake.free()
	}
	next := [u8(3), 3, 3, 3]
	result := cid_test_send(mut c, cid_test_new_connection_id(2, 2, next, cid_test_token(0x13)),
		now)!
	assert cid_test_close_code(result) == none, result.events.str()
	assert c.dcid == next
	frames := cid_test_sent_frames(mut c, result)!
	for seq in [u64(0), 1] {
		assert frames.any(it is RetireConnectionIdFrame
			&& (it as RetireConnectionIdFrame).sequence_number == seq), 'no RETIRE_CONNECTION_ID(${seq}) in ${frames}'
	}
	// A later NEW_CONNECTION_ID must not bring the retired preferred_address
	// connection ID back: the seeding runs once.
	later := cid_test_send(mut c, cid_test_new_connection_id(3, 2, [u8(4), 4, 4, 4], cid_test_token(0x14)),
		now)!
	assert cid_test_close_code(later) == none, later.events.str()
	assert 1 !in c.peer_cids, 'the retired preferred_address connection ID came back'
}

// A zero-length preferred_address connection ID is not recorded as sequence 1.
fn test_zero_length_preferred_address_cid_is_not_tracked() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	c.handshake.peer_transport_parameters.preferred_address = PreferredAddress{
		connection_id:         []u8{}
		stateless_reset_token: cid_test_token(0x15)
	}
	result := cid_test_send(mut c, cid_test_new_connection_id(2, 0, [u8(6), 6, 6, 6], cid_test_token(0x16)),
		now)!
	assert cid_test_close_code(result) == none, result.events.str()
	assert 1 !in c.peer_cids, 'a zero-length preferred_address connection ID was tracked'
}

// RFC 9000 §8.2.2: a datagram carrying PATH_RESPONSE MUST be expanded to at
// least 1200 bytes, and a queued response is sent exactly once.
fn test_path_response_datagram_is_padded_and_sent_once() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	data := [u8(8), 7, 6, 5, 4, 3, 2, 1]
	mut payload := cid_test_varint(0x1a)
	payload << data
	result := cid_test_send(mut c, payload, now)!
	keys := c.app_write_keys or { panic('unreachable') }
	mut found := false
	for dg in result.outgoing {
		frames := conn_test_decrypt_one_rtt(dg.bytes, c.dcid.len, keys)!
		if frames.any(it is PathResponseFrame) {
			found = true
			assert dg.bytes.len >= 1200, 'PATH_RESPONSE datagram is only ${dg.bytes.len} bytes'
		}
	}
	assert found
	ping := cid_test_send(mut c, [u8(frame_type_ping), 0, 0, 0, 0], now)!
	again := cid_test_sent_frames(mut c, ping)!
	assert !again.any(it is PathResponseFrame), 'PATH_RESPONSE sent twice'
}

// RFC 9000 §19.15: with the active set full, an increased Retire Prior To
// retires first and only then adds, so it stays within the limit; the new
// DCID is the lowest remaining one.
fn test_retire_prior_to_retires_before_counting_toward_limit() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	one := [u8(1), 1, 1, 1]
	cid_test_send(mut c, cid_test_new_connection_id(1, 0, one, cid_test_token(0x20)), now)!
	result := cid_test_send(mut c, cid_test_new_connection_id(2, 1, [u8(2), 2, 2, 2], cid_test_token(0x21)),
		now)!
	assert cid_test_close_code(result) == none, result.events.str()
	assert c.dcid == one
	frames := cid_test_sent_frames(mut c, result)!
	assert frames.any(it is RetireConnectionIdFrame
		&& (it as RetireConnectionIdFrame).sequence_number == 0), frames.str()
	ping := cid_test_send(mut c, [u8(frame_type_ping), 0, 0, 0, 0], now)!
	again := cid_test_sent_frames(mut c, ping)!
	assert !again.any(it is RetireConnectionIdFrame), 'RETIRE_CONNECTION_ID sent twice'
}

// RFC 9000 §19.15: NEW_CONNECTION_ID while sending with a zero-length DCID is
// PROTOCOL_VIOLATION.
fn test_new_connection_id_with_zero_length_dcid_is_protocol_violation() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	c.dcid = []u8{}
	mut result := PollResult{}
	c.dispatch_one_rtt_frame(NewConnectionIdFrame{
		sequence_number:       1
		connection_id:         [u8(1), 2, 3, 4]
		stateless_reset_token: cid_test_token(0x30)
	}, now, mut result) or {
		assert err.code() == 0x0a, err.msg()
		return
	}
	assert false, 'expected PROTOCOL_VIOLATION'
}

// RFC 9001 §5.4.2: every packet needs at least 4 bytes of packet number plus
// payload for the header protection sample. With a 1-byte packet number
// (the peer has acked recent packets) a lone 2-byte RETIRE_CONNECTION_ID
// must still be sendable.
fn test_tiny_control_packet_with_short_packet_number_is_sendable() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	c.pn_spaces.application_data.largest_acked_by_peer = c.pn_spaces.application_data.next_send_pn
	result := cid_test_send(mut c, cid_test_new_connection_id(1, 1, [u8(7), 7, 7, 7, 7, 7, 7, 7], cid_test_token(0x40)), now) or {
		assert false, 'poll failed: ${err}'
		return
	}
	frames := cid_test_sent_frames(mut c, result)!
	assert frames.any(it is RetireConnectionIdFrame), frames.str()
}

// RFC 9000 §19.7: "Servers MUST treat receipt of a NEW_TOKEN frame as a
// connection error of type PROTOCOL_VIOLATION."
fn test_new_token_rejected_when_role_is_server() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	c.role = .server
	mut result := PollResult{}
	c.dispatch_one_rtt_frame(NewTokenFrame{
		token: [u8(1), 2, 3]
	}, now, mut result) or {
		assert err.code() == 0x0a, err.msg()
		return
	}
	assert false, 'expected PROTOCOL_VIOLATION'
}

// retire_test_seqs returns the sequence numbers of the RETIRE_CONNECTION_ID
// frames the client sent in `result`, in order.
fn retire_test_seqs(mut c QuicConn, result PollResult) ![]u64 {
	mut seqs := []u64{}
	for f in cid_test_sent_frames(mut c, result)! {
		if f is RetireConnectionIdFrame {
			seqs << f.sequence_number
		}
	}
	return seqs
}

// retire_test_ack delivers a peer ACK of the client's packets
// `smallest`..`largest`.
fn retire_test_ack(mut c QuicConn, smallest u64, largest u64, now u64) !PollResult {
	return cid_test_send(mut c, encode_ack_frame([
		AckRange{
			smallest: smallest
			largest:  largest
		},
	], 0, none)!, now)!
}

// retire_test_retire_sequence_zero has the peer raise Retire Prior To to 1
// with a PATH_CHALLENGE in the same packet, so the client sends
// RETIRE_CONNECTION_ID(0) and a PATH_RESPONSE together. It returns the
// packet number that carried them.
fn retire_test_retire_sequence_zero(mut c QuicConn, now u64) !u64 {
	mut payload := cid_test_new_connection_id(1, 1, [u8(0xb1), 0xb1, 0xb1, 0xb1], cid_test_token(0x51))
	payload << cid_test_varint(0x1a)
	payload << [u8(1), 2, 3, 4, 5, 6, 7, 8]
	result := cid_test_send(mut c, payload, now)!
	assert cid_test_close_code(result) == none, result.events.str()
	assert retire_test_seqs(mut c, result)! == [u64(0)]
	assert cid_test_sent_frames(mut c, result)!.any(it is PathResponseFrame)
	return ack_test_largest_sent_pn(c)
}

// RFC 9000 §13.3: "Information about the connection IDs retired by a
// RETIRE_CONNECTION_ID frame is sent in a new RETIRE_CONNECTION_ID frame if
// the packet containing it is lost", while PATH_RESPONSE is never resent.
// Here the loss is found by packet threshold (RFC 9002 §6.1.1) when the peer
// acknowledges three later packets. Found by maintainer review on
// vlang/v#31596.
fn test_lost_retire_connection_id_is_resent_until_acknowledged() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	carrier := retire_test_retire_sequence_zero(mut c, now)!
	// Three ACK-only packets from the client, after the carrier.
	for _ in 0 .. 3 {
		cid_test_send(mut c, ack_test_ping, now)!
	}
	after := ack_test_largest_sent_pn(c)
	assert after >= carrier + 3
	lost := retire_test_ack(mut c, carrier + 1, after, now)!
	assert retire_test_seqs(mut c, lost)! == [u64(0)], 'the lost retirement was not sent again'
	assert !cid_test_sent_frames(mut c, lost)!.any(it is PathResponseFrame), 'PATH_RESPONSE was sent again'
	resend := ack_test_largest_sent_pn(c)
	assert resend > after

	// The copy is acknowledged: nothing more is sent for sequence 0, on the
	// next packet or after any timer.
	acked := retire_test_ack(mut c, resend, resend, now)!
	assert retire_test_seqs(mut c, acked)!.len == 0
	assert c.app_sent_frames.in_flight.len == 0, 'an acknowledged retirement is still tracked'
	assert u64(0) !in c.retiring, 'the acknowledged copy did not end the retirement'
	quiet := cid_test_send(mut c, ack_test_ping, now)!
	assert retire_test_seqs(mut c, quiet)!.len == 0
	timed := c.process_timeouts(now + 5 * u64(time.second))!
	assert retire_test_seqs(mut c, timed)!.len == 0
}

// Two retirements and two PATH_RESPONSEs owed at once go out in one packet,
// and that packet records exactly the two retired sequence numbers.
fn test_two_retirements_and_two_path_responses_share_one_packet() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	// Sequence 1 arrives below Retire Prior To 2, so sequences 0 and 1 are
	// both retired.
	mut payload := cid_test_new_connection_id(1, 0, [u8(0xc1), 0xc1, 0xc1, 0xc1], cid_test_token(0x61))
	payload << cid_test_new_connection_id(2, 2, [u8(0xc2), 0xc2, 0xc2, 0xc2], cid_test_token(0x62))
	for d in [u8(1), 2] {
		payload << cid_test_varint(0x1a)
		payload << []u8{len: 8, init: d}
	}
	result := cid_test_send(mut c, payload, now)!
	assert cid_test_close_code(result) == none, result.events.str()
	carrier := ack_test_largest_sent_pn(c)
	keys := c.app_write_keys or { panic('unreachable') }
	carrier_frames := conn_test_decrypt_one_rtt(result.outgoing.last().bytes, c.dcid.len,
		keys)!
	mut retired := []u64{}
	mut responses := 0
	for f in carrier_frames {
		if f is RetireConnectionIdFrame {
			retired << f.sequence_number
		} else if f is PathResponseFrame {
			responses++
		}
	}
	assert retired == [u64(0), 1], 'both retirements belong in the last datagram'
	assert responses == 2, 'one PATH_RESPONSE per PATH_CHALLENGE'
	assert retire_test_recorded(c, carrier)! == [u64(0), 1]
}

// retire_test_recorded returns the sequence numbers of the
// RETIRE_CONNECTION_ID frames recorded for 1-RTT packet `pn`.
fn retire_test_recorded(c &QuicConn, pn u64) ![]u64 {
	mut seqs := []u64{}
	for sent in c.app_sent_frames.in_flight[pn] or { return seqs } {
		for f in parse_frames(sent.bytes)! {
			if f is RetireConnectionIdFrame {
				seqs << f.sequence_number
			}
		}
	}
	return seqs
}

// An ACK or a loss in one packet number space leaves the frames of the same
// packet number in the other spaces alone.
fn test_sent_frames_are_tracked_per_space() {
	mut c, _, _ := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	for space in [QuicPacketNumberSpace.initial, .handshake, .application_data] {
		mut sent := c.sent_frames(space)
		sent.record(2, [&SentFrame{
			bytes: space.str().bytes()
		}])
	}
	for space in [QuicPacketNumberSpace.initial, .handshake, .application_data] {
		assert c.sent_frames(space).oldest_unacked().map(it.bytes.bytestr()) == [
			space.str(),
		]
	}
	c.sent_frames(.handshake).on_acked([SentPacketInfo{
		packet_number: 2
	}])
	assert c.sent_frames(.handshake).oldest_unacked().len == 0
	assert c.sent_frames(.initial).oldest_unacked().len == 1
	assert c.sent_frames(.application_data).oldest_unacked().len == 1
}

// A drain too large for one packet records under each packet number only the
// retirements that packet carries.
fn test_retire_cids_split_over_packets_are_recorded_per_packet() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	seqs := []u64{len: 600, init: u64(100 + index)}
	c.pending_retire_cids = seqs.clone()
	c.pending_path_responses = [[u8(1), 2, 3, 4, 5, 6, 7, 8]]
	before := c.pn_spaces.application_data.next_send_pn
	mut result := PollResult{}
	c.drain_pending_cid_and_path_frames(now, mut result)!
	sent := int(c.pn_spaces.application_data.next_send_pn - before)
	assert sent >= 2, 'the drain did not split'
	assert result.outgoing.len == sent
	mut fit := 0
	mut size := 0
	for seq in seqs {
		frame := encode_retire_connection_id_frame(seq)!
		if size > 0 && size + frame.len > max_control_frame_payload {
			break
		}
		size += frame.len
		fit++
	}
	first := retire_test_recorded(c, before)!
	assert first == seqs[..fit], 'the first packet recorded other retirements than it carries'
	mut all := []u64{}
	for i in 0 .. sent {
		all << retire_test_recorded(c, before + u64(i))!
	}
	assert all == seqs, 'the packets together did not record each retirement once'
}

// The same retirement lost by time threshold (RFC 9002 §6.1.2): one later
// packet is acknowledged, too few for packet threshold, and the loss timer
// declares the carrier lost.
fn test_retire_connection_id_lost_by_timer_is_resent() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	carrier := retire_test_retire_sequence_zero(mut c, now)!
	cid_test_send(mut c, ack_test_ping, now)!
	next := ack_test_largest_sent_pn(c)
	assert next > carrier
	early := retire_test_ack(mut c, next, next, now)!
	assert retire_test_seqs(mut c, early)!.len == 0, 'resent before it was lost'
	timed := c.process_timeouts(now + 2 * u64(time.second))!
	assert retire_test_seqs(mut c, timed)! == [u64(0)], 'the lost retirement was not sent again'
	assert !cid_test_sent_frames(mut c, timed)!.any(it is PathResponseFrame), 'PATH_RESPONSE was sent again'
}

// resend_test_crypto returns the CRYPTO frames in an Initial or Handshake
// datagram the client sent, decrypted with the client's own `keys`.
fn resend_test_crypto(datagram QuicDatagram, keys QuicPacketProtectionKeys) ![]CryptoFrame {
	mut found := []CryptoFrame{}
	for frame in resend_test_frames(datagram, keys)! {
		if frame is CryptoFrame {
			found << frame
		}
	}
	return found
}

// resend_test_frames returns every frame of such a datagram.
fn resend_test_frames(datagram QuicDatagram, keys QuicPacketProtectionKeys) ![]QuicFrame {
	mut packet := datagram.bytes.clone()
	_, offset := parse_long_header(datagram.bytes)!
	opened := unprotect_packet(mut packet, offset, .long, keys, none)!
	return parse_frames(opened.payload)!
}

fn resend_test_dial() !&QuicConn {
	mut c, _ := dial(DialParams{
		server_name:    'example.com'
		ca_bundle_pem:  conn_test_cert_pem
		alpn_protocols: ['h3']
	}, u64(1000))!
	return c
}

fn resend_test_ack(mut c QuicConn, space QuicPacketNumberSpace, smallest u64, largest u64, now u64) {
	c.handle_ack_frame(space, AckFrame{
		largest_acknowledged: largest
		ranges:               [AckRange{
			smallest: smallest
			largest:  largest
		}]
	}, now)
}

// resend_test_pings sends `n` packets that carry nothing to repair.
fn resend_test_pings(mut c QuicConn, space QuicPacketNumberSpace, n int, now u64) ! {
	for _ in 0 .. n {
		c.build_packet(space, ack_test_ping, true, now)!
	}
}

// resend_test_handshake gives `c` Handshake keys and has it send `data` as
// its Handshake CRYPTO stream, in packet 0.
fn resend_test_handshake(mut c QuicConn, data []u8, now u64) !QuicPacketProtectionKeys {
	keys := c.initial_keys_client
	c.handshake_keys_client = keys
	c.pending_handshake_crypto = data.clone()
	sent := c.poll(none, now)!
	assert resend_test_crypto(sent.outgoing[0], keys)![0].data == data
	return keys
}

// event_test_start returns a connection with one frame to repair in flight
// in `space`, its packet number, the frame as event_test_frames shows it, and
// the time.
fn event_test_start(space QuicPacketNumberSpace) !(&QuicConn, u64, string, u64) {
	if space == .application_data {
		mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
		pn := retire_test_retire_sequence_zero(mut c, now)!
		return c, pn, 'RETIRE 0', now
	}
	mut c := resend_test_dial()!
	if space == .initial {
		return c, u64(0), 'CRYPTO 0 ${c.client_hello.hex()}', u64(1000)
	}
	resend_test_handshake(mut c, 'fin'.bytes(), 1000)!
	return c, u64(0), 'CRYPTO 0 ${'fin'.bytes().hex()}', u64(1000)
}

// event_test_frames shows every frame sent in `result` but ACK and PADDING,
// each prefixed with the kind of packet that carried it unless `space` did.
fn event_test_frames(mut c QuicConn, space QuicPacketNumberSpace, result PollResult) ![]string {
	mut shown := []string{}
	for d in result.outgoing {
		mut sent_in := QuicPacketNumberSpace.application_data
		mut frames := []QuicFrame{}
		if d.bytes[0] & 0x80 == 0 {
			keys := c.app_write_keys or { return error('a 1-RTT packet without keys') }
			frames = conn_test_decrypt_one_rtt(d.bytes, c.dcid.len, keys)!
		} else {
			// Packet types of RFC 9000 §17.2: 0 is Initial, 2 is Handshake.
			sent_in = if (d.bytes[0] >> 4) & 3 == 0 {
				QuicPacketNumberSpace.initial
			} else {
				QuicPacketNumberSpace.handshake
			}
			frames = resend_test_frames(d, c.initial_keys_client)!
		}
		where := if sent_in == space { '' } else { '${sent_in}: ' }
		for f in frames {
			match f {
				CryptoFrame { shown << '${where}CRYPTO ${f.offset} ${f.data.hex()}' }
				RetireConnectionIdFrame { shown << '${where}RETIRE ${f.sequence_number}' }
				PingFrame { shown << '${where}PING' }
				PathResponseFrame { shown << '${where}PATH_RESPONSE' }
				StreamFrame {
					shown << '${where}STREAM ${f.stream_id} ${f.offset} ${f.data.bytestr()} ${f.fin}'
				}
				ResetStreamFrame {
					shown << '${where}RESET ${f.stream_id} ${f.error_code} ${f.final_size}'
				}
				MaxDataFrame { shown << '${where}MAX_DATA ${f.maximum_data}' }
				MaxStreamDataFrame {
					shown << '${where}MAX_STREAM_DATA ${f.stream_id} ${f.maximum_stream_data}'
				}
				StreamsBlockedFrame {
					shown << '${where}STREAMS_BLOCKED ${f.direction} ${f.maximum_streams}'
				}
				else {}
			}
		}
	}
	return shown
}

// event_test_probe is what a PTO probe of `space` sends.
fn event_test_probe(mut c QuicConn, space QuicPacketNumberSpace, now u64) ![]string {
	mut result := PollResult{}
	c.send_pto_probe(space, now, mut result)!
	return event_test_frames(mut c, space, result)!
}

// event_test_lose has `pn` declared lost by packet threshold, without sending.
fn event_test_lose(mut c QuicConn, space QuicPacketNumberSpace, pn u64, now u64) ! {
	resend_test_pings(mut c, space, 3, now)!
	resend_test_ack(mut c, space, pn + 1, pn + 3, now)
	assert c.sent_frames(space).in_flight.len == 0, '${space}: not declared lost'
	assert c.sent_frames(space).lost.len == 1, '${space}: not queued'
}

const event_test_spaces = [QuicPacketNumberSpace.initial, .handshake, .application_data]

// An acknowledged frame is forgotten: nothing is sent, a probe is a PING.
fn test_acknowledged_frame_is_not_sent_again_in_every_space() {
	for space in event_test_spaces {
		mut c, pn, _, now := event_test_start(space)!
		defer {
			c.handshake.free()
		}
		resend_test_ack(mut c, space, pn, pn, now)
		assert c.sent_frames(space).in_flight.len == 0, '${space}'
		polled := c.poll(none, now)!
		assert event_test_frames(mut c, space, polled)! == [], '${space}'
		assert event_test_probe(mut c, space, now)! == ['PING'], '${space}'
	}
}

// A frame lost by packet threshold (RFC 9002 §6.1.1) is sent again once.
fn test_frame_lost_by_ack_is_sent_again_once_in_every_space() {
	for space in event_test_spaces {
		mut c, pn, want, now := event_test_start(space)!
		defer {
			c.handshake.free()
		}
		event_test_lose(mut c, space, pn, now)!
		polled := c.poll(none, now)!
		assert event_test_frames(mut c, space, polled)! == [want], '${space}'
		again := c.poll(none, now)!
		assert event_test_frames(mut c, space, again)! == [], '${space}'
	}
}

// So is a frame lost by the loss timer (RFC 9002 §6.1.2), and not before it.
fn test_frame_lost_by_timer_is_sent_again_in_every_space() {
	for space in event_test_spaces {
		mut c, pn, want, now := event_test_start(space)!
		defer {
			c.handshake.free()
		}
		resend_test_pings(mut c, space, 1, now)!
		resend_test_ack(mut c, space, pn + 1, pn + 1, now + 1000)
		early := c.poll(none, now + 1000)!
		assert event_test_frames(mut c, space, early)! == [], '${space}'
		assert c.sent_frames(space).in_flight.len == 1, '${space}: lost before the timer'
		timed := c.process_timeouts(now + 2 * u64(time.second))!
		assert event_test_frames(mut c, space, timed)! == [want], '${space}'
	}
}

// A probe carries the frame each time, and once one copy is acknowledged the
// loss of the others sends nothing.
fn test_probe_copy_acknowledged_ends_the_frame_in_every_space() {
	for space in event_test_spaces {
		mut c, pn, want, now := event_test_start(space)!
		defer {
			c.handshake.free()
		}
		assert event_test_probe(mut c, space, now)! == [want], '${space}'
		assert event_test_probe(mut c, space, now)! == [want], '${space}'
		resend_test_pings(mut c, space, 3, now)!
		resend_test_ack(mut c, space, pn + 2, pn + 5, now)
		assert c.sent_frames(space).in_flight.len == 0, '${space}: not declared lost'
		polled := c.poll(none, now)!
		assert event_test_frames(mut c, space, polled)! == [], '${space}'
	}
}

// Discarding a space's keys forgets its frame, in flight or waiting to be
// sent again, and the space is not probed any more (RFC 9000 §13.3: CRYPTO
// data is not sent again once its keys are discarded).
fn test_key_discard_forgets_the_frame() {
	for space in [QuicPacketNumberSpace.initial, .handshake] {
		for lost in [false, true] {
			mut c, pn, _, now := event_test_start(space)!
			defer {
				c.handshake.free()
			}
			if lost {
				event_test_lose(mut c, space, pn, now)!
			}
			if space == .initial {
				c.discard_initial_keys(now)
			} else {
				c.discard_handshake_keys(now)
			}
			assert c.sent_frames(space).in_flight.len == 0, '${space} lost=${lost}'
			assert c.sent_frames(space).lost.len == 0, '${space} lost=${lost}'
			polled := c.poll(none, now)!
			assert event_test_frames(mut c, space, polled)! == [], '${space} lost=${lost}'
			assert event_test_probe(mut c, space, now)! == [], '${space} lost=${lost}'
		}
	}
}

// A draining connection sends nothing again (RFC 9000 §10.2.2).
fn test_draining_connection_sends_no_frame_again() {
	for space in event_test_spaces {
		mut c, pn, _, now := event_test_start(space)!
		defer {
			c.handshake.free()
		}
		event_test_lose(mut c, space, pn, now)!
		c.enter_draining(now)
		assert c.poll(none, now)!.outgoing.len == 0, '${space}'
		assert c.process_timeouts(now)!.outgoing.len == 0, '${space}'
	}
}

// A Retry sends the ClientHello once, whether the first one was in flight or
// already waiting to be sent again. A probe repeats the new one, and nothing
// once that is acknowledged.
fn test_retry_sends_the_client_hello_once() {
	for lost in [false, true] {
		mut c, pn, want, now := event_test_start(.initial)!
		defer {
			c.handshake.free()
		}
		if lost {
			event_test_lose(mut c, .initial, pn, now)!
		}
		mut retry := [u8(0xf0), 0, 0, 0, 1, u8(c.scid.len)]
		retry << c.scid
		retry << [u8(4), 0x51, 0x52, 0x53, 0x54]
		retry << [u8(0x70), 0x71, 0x72, 0x73]
		retry << compute_retry_integrity_tag(c.original_dcid, retry)!
		result := c.poll(retry, now)!
		assert c.retry_accepted
		assert event_test_frames(mut c, .initial, result)! == [want], 'lost=${lost}'
		assert c.poll(none, now)!.outgoing.len == 0, 'lost=${lost}: sent again without a loss'
		sent := c.last_sent_pn(.initial)
		assert event_test_probe(mut c, .initial, now)! == [want], 'lost=${lost}'
		resend_test_ack(mut c, .initial, sent, sent, now)
		assert event_test_probe(mut c, .initial, now)! == ['PING'], 'lost=${lost}'
	}
}

// Lost frames are sent before new data.
fn test_lost_frame_is_sent_before_new_stream_data() {
	mut c, pn, want, now := event_test_start(.application_data)!
	defer {
		c.handshake.free()
	}
	event_test_lose(mut c, .application_data, pn, now)!
	stream_id := c.open_stream(true)!
	c.write_stream(stream_id, 'new'.bytes(), true)!
	result := c.poll(none, now)!
	assert event_test_frames(mut c, .application_data, result)! == [want,
		'STREAM ${stream_id} 0 new true']
}

// RFC 9002 §6.2.4: the PTO probe carries the unacknowledged ClientHello, on
// every timeout: a server that never saw it cannot answer a PING.
fn test_pto_probe_resends_lost_client_hello() {
	mut c := resend_test_dial()!
	defer {
		c.handshake.free()
	}
	for round in 0 .. 3 {
		t := c.compute_next_timeout() or { panic('no timer in round ${round}') }
		result := c.process_timeouts(t)!
		assert result.outgoing.len == 1
		assert result.outgoing[0].bytes.len >= min_initial_datagram_size
		crypto := resend_test_crypto(result.outgoing[0], c.initial_keys_client)!
		assert crypto.len == 1, 'probe ${round} carries no ClientHello'
		assert crypto[0].offset == 0
		assert crypto[0].data == c.client_hello
	}
}

// RFC 9000 §13.3: CRYPTO data is sent again when its packet is declared
// lost, here by the packet threshold.
fn test_client_hello_lost_by_ack_is_sent_again_once() {
	mut c := resend_test_dial()!
	defer {
		c.handshake.free()
	}
	resend_test_pings(mut c, .initial, 3, 1000)!
	resend_test_ack(mut c, .initial, 1, 3, 1000)
	result := c.poll(none, 1000)!
	assert result.outgoing.len == 1, 'the lost ClientHello was not sent again'
	crypto := resend_test_crypto(result.outgoing[0], c.initial_keys_client)!
	assert crypto.len == 1
	assert crypto[0].offset == 0
	assert crypto[0].data == c.client_hello
	assert c.poll(none, 1000)!.outgoing.len == 0
	// The copy, packet 4, is lost too, and sent again.
	resend_test_pings(mut c, .initial, 3, 1000)!
	resend_test_ack(mut c, .initial, 5, 7, 1000)
	again := c.poll(none, 1000)!
	assert again.outgoing.len == 1
	assert resend_test_crypto(again.outgoing[0], c.initial_keys_client)![0].data == c.client_hello
	// Acknowledged, it is forgotten.
	resend_test_ack(mut c, .initial, 8, 8, 1000)
	assert c.sent_frames(.initial).in_flight.len == 0
}

// Handshake CRYPTO, by probe and by loss, keeps its offset and bytes.
fn test_handshake_crypto_is_sent_again() {
	mut c := resend_test_dial()!
	defer {
		c.handshake.free()
	}
	keys := resend_test_handshake(mut c, 'client-finished'.bytes(), 1000)!
	mut probe := PollResult{}
	c.send_pto_probe(.handshake, 1000, mut probe)!
	assert probe.outgoing.len == 1
	probed := resend_test_crypto(probe.outgoing[0], keys)!
	assert probed.len == 1
	assert probed[0].offset == 0
	assert probed[0].data == 'client-finished'.bytes()
	// Packets 0 and 1 carry it; 2 to 4 do not, and their ACK loses both.
	resend_test_pings(mut c, .handshake, 3, 1000)!
	resend_test_ack(mut c, .handshake, 2, 4, 1000)
	// Packet 1 is exactly three below 4, so it is lost by packet threshold.
	result := c.poll(none, 1000)!
	assert result.outgoing.len == 1
	crypto := resend_test_crypto(result.outgoing[0], keys)!
	assert crypto.len == 1
	assert crypto[0].offset == 0
	assert crypto[0].data == 'client-finished'.bytes()
	// The resend did not move the CRYPTO send offset.
	assert c.handshake_crypto_send_offset == u64('client-finished'.len)
}

// One lost frame larger than max_control_frame_payload goes out alone, with
// no empty packet before it.
fn test_large_lost_crypto_is_one_packet() {
	mut c := resend_test_dial()!
	defer {
		c.handshake.free()
	}
	data := []u8{len: max_control_frame_payload + 100, init: u8(index)}
	keys := resend_test_handshake(mut c, data, 1000)!
	resend_test_pings(mut c, .handshake, 3, 1000)!
	resend_test_ack(mut c, .handshake, 1, 3, 1000)
	result := c.poll(none, 1000)!
	assert result.outgoing.len == 1
	assert resend_test_crypto(result.outgoing[0], keys)![0].data == data
}

// The PTO probe repeats an unacknowledged RETIRE_CONNECTION_ID, and never
// the PATH_RESPONSE that shared its packet (RFC 9000 §13.3).
fn test_pto_probe_resends_retirement_but_not_path_response() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	retire_test_retire_sequence_zero(mut c, now)!
	mut probe := PollResult{}
	c.send_pto_probe(.application_data, now, mut probe)!
	assert probe.outgoing.len == 1
	assert retire_test_seqs(mut c, probe)! == [u64(0)]
	assert !cid_test_sent_frames(mut c, probe)!.any(it is PathResponseFrame)
}

// A lost batch larger than one packet goes out in several.
fn test_lost_frames_are_packed_into_packets() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	mut frames := []&SentFrame{}
	mut want := []u64{}
	for seq in u64(0x4000) .. u64(0x4000) + 300 {
		want << seq
		frames << &SentFrame{
			bytes: encode_retire_connection_id_frame(seq)!
		}
	}
	mut sent := c.sent_frames(.application_data)
	sent.record(900, frames)
	sent.on_lost([SentPacketInfo{
		packet_number: 900
	}])
	result := c.poll(none, now)!
	assert result.outgoing.len == 2
	for d in result.outgoing {
		assert d.bytes.len <= min_initial_datagram_size
	}
	assert retire_test_seqs(mut c, result)! == want
	assert c.sent_frames(.application_data).lost.len == 0
}

const stream_test_kinds = ['STREAM', 'RESET', 'MAX_DATA', 'MAX_STREAM_DATA', 'STREAMS_BLOCKED bidi',
	'STREAMS_BLOCKED uni']

// stream_test_start returns a connection with one frame of `kind` in flight,
// its packet number, the frame as event_test_frames shows it, its stream (0
// if it has none) and the time.
fn stream_test_start(kind string) !(&QuicConn, u64, string, u64, u64) {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	id := c.open_stream(true)!
	match kind {
		'STREAM' {
			c.write_stream(id, 'hello'.bytes(), true)!
		}
		'RESET' {
			c.handle_stop_sending_frame(StopSendingFrame{
				stream_id:  id
				error_code: 7
			})
		}
		'MAX_DATA' {
			stream_test_read(mut c.conn_recv_window)!
		}
		'MAX_STREAM_DATA' {
			stream_test_read(mut c.stream_recv_windows[id] or { return error('no window') })!
		}
		'STREAMS_BLOCKED bidi' {
			c.peer_max_streams_bidi = c.streams.next_local_bidi
			c.open_stream(true) or {}
		}
		else {
			c.peer_max_streams_uni = c.streams.next_local_uni
			c.open_stream(false) or {}
		}
	}

	shown := event_test_frames(mut c, .application_data, c.poll(none, now)!)!
	assert shown.len == 1, '${kind}: ${shown}'
	assert shown[0].starts_with(kind.all_before(' ')), '${kind}: ${shown}'
	return c, ack_test_largest_sent_pn(c), shown[0], id, now
}

// stream_test_read makes `window` due for a raise.
fn stream_test_read(mut window ReceiveWindow) ! {
	window.note_received(window.advertised)!
	window.note_read((window.advertised + 1) / 2)
}

// Every frame that carries stream data or a limit is sent again once when it
// is lost, by acknowledgment or by timer, spending no more credit, and a probe
// repeats it. An acknowledgment of either copy ends it.
fn test_stream_frames_are_sent_again_on_every_event() {
	for kind in stream_test_kinds {
		for event in ['acknowledged', 'lost by ACK', 'lost by timer', 'probe'] {
			mut c, pn, want, id, now := stream_test_start(kind)!
			defer {
				c.handshake.free()
			}
			name := '${kind} ${event}'
			credit := c.conn_send_window.available()
			mut sent := PollResult{}
			mut expected := [want]
			match event {
				'acknowledged' {
					resend_test_ack(mut c, .application_data, pn, pn, now)
					c.send_pto_probe(.application_data, now, mut sent)!
					expected = ['PING']
				}
				'lost by ACK' {
					event_test_lose(mut c, .application_data, pn, now)!
					sent = c.poll(none, now)!
				}
				'lost by timer' {
					resend_test_pings(mut c, .application_data, 1, now)!
					resend_test_ack(mut c, .application_data, pn + 1, pn + 1, now + 1000)
					assert event_test_frames(mut c, .application_data, c.poll(none, now + 1000)!)! == [], name
					sent = c.process_timeouts(now + 2 * u64(time.second))!
				}
				else {
					c.send_pto_probe(.application_data, now, mut sent)!
				}
			}

			assert event_test_frames(mut c, .application_data, sent)! == expected, name
			assert c.conn_send_window.available() == credit, name
			if kind == 'STREAM' {
				stream := c.streams.get(id) or { panic('no stream') }
				assert stream.send.offset == 5, name
			}
			last := ack_test_largest_sent_pn(c)
			resend_test_pings(mut c, .application_data, 3, now)!
			resend_test_ack(mut c, .application_data, last, last + 3, now)
			assert c.sent_frames(.application_data).in_flight.len == 0, name
			assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == [], name
		}
	}
}

// stream_test_makes_obsolete has `c` need the frame of `kind` no longer, and
// returns what it sends by that.
fn stream_test_makes_obsolete(mut c QuicConn, kind string, id u64, now u64) ![]string {
	match kind {
		'STREAM' {
			c.handle_stop_sending_frame(StopSendingFrame{
				stream_id:  id
				error_code: 7
			})
		}
		'MAX_DATA' {
			stream_test_read(mut c.conn_recv_window)!
		}
		'MAX_STREAM_DATA' {
			stream_test_read(mut c.stream_recv_windows[id] or { return error('no window') })!
		}
		'MAX_STREAM_DATA size known' {
			mut stream := c.streams.get(id) or { return error('no stream') }
			stream.recv.state = .size_known
		}
		'MAX_STREAM_DATA reset' {
			mut stream := c.streams.get(id) or { return error('no stream') }
			stream.recv.mark_reset_recvd(1, 0)!
		}
		'STREAMS_BLOCKED bidi' {
			c.peer_max_streams_bidi++
		}
		else {
			c.peer_max_streams_uni++
		}
	}

	return event_test_frames(mut c, .application_data, c.poll(none, now)!)!
}

// RFC 9000 §13.3: data of a reset stream, a limit that was raised since, a
// stream's limit once its size is known, and a blocked frame once the limit
// moved are not sent again, when lost or by a probe. What replaced the frame
// is, and only that.
fn test_obsolete_stream_frames_are_not_sent_again() {
	for kind in ['STREAM', 'MAX_DATA', 'MAX_STREAM_DATA', 'MAX_STREAM_DATA size known',
		'MAX_STREAM_DATA reset', 'STREAMS_BLOCKED bidi', 'STREAMS_BLOCKED uni'] {
		for event in ['lost', 'probe', 'queued'] {
			base := if kind.starts_with('MAX_STREAM') { 'MAX_STREAM_DATA' } else { kind }
			mut c, pn, old, id, now := stream_test_start(base)!
			defer {
				c.handshake.free()
			}
			name := '${kind} ${event}'
			if event == 'queued' {
				event_test_lose(mut c, .application_data, pn, now)!
				sent := stream_test_makes_obsolete(mut c, kind, id, now)!
				// A limit is sent before the raise that this poll is due.
				assert (old in sent) == (kind in ['MAX_DATA', 'MAX_STREAM_DATA']), name
				continue
			}
			replaced := stream_test_makes_obsolete(mut c, kind, id, now)!
			if event == 'probe' {
				want := if replaced.len > 0 { replaced } else { ['PING'] }
				assert event_test_probe(mut c, .application_data, now)! == want, name
				continue
			}
			last := ack_test_largest_sent_pn(c)
			resend_test_pings(mut c, .application_data, 3, now)!
			resend_test_ack(mut c, .application_data, last + 1, last + 3, now)
			assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == replaced, name
		}
	}
}

// A draining connection sends no stream frame again (RFC 9000 §10.2.2).
fn test_draining_connection_sends_no_stream_frame_again() {
	for kind in stream_test_kinds {
		mut c, pn, _, _, now := stream_test_start(kind)!
		defer {
			c.handshake.free()
		}
		event_test_lose(mut c, .application_data, pn, now)!
		c.enter_draining(now)
		assert c.poll(none, now)!.outgoing.len == 0, kind
		assert c.process_timeouts(now)!.outgoing.len == 0, kind
	}
}

// A frame lost before a key update is sent again under the new keys.
fn test_stream_frames_survive_a_key_update() {
	for kind in stream_test_kinds {
		mut c, pn, want, _, now := stream_test_start(kind)!
		defer {
			c.handshake.free()
		}
		event_test_lose(mut c, .application_data, pn, now)!
		server_keys := c.app_read_keys or { panic('no keys') }
		secret := derive_updated_secret(server_keys.current_secret)!
		keys := derive_updated_packet_protection_keys(secret, server_keys.current_keys.hp)!
		packet := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), ack_test_ping, keys, true)!
		result := c.poll(packet.bytes, now)!
		assert c.app_write_generation == 1, kind
		assert want in event_test_frames(mut c, .application_data, result)!, kind
	}
}

// A probe leaves out each obsolete frame of a packet that carries several.
fn test_probe_leaves_out_every_obsolete_frame_of_a_packet() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	mut ids := []u64{}
	for text in ['a', 'b', 'c'] {
		id := c.open_stream(true)!
		c.write_stream(id, text.bytes(), true)!
		ids << id
	}
	c.poll(none, now)!
	last := ack_test_largest_sent_pn(c)
	resend_test_pings(mut c, .application_data, 3, now)!
	resend_test_ack(mut c, .application_data, last + 1, last + 3, now)
	resent := c.poll(none, now)!
	assert resent.outgoing.len == 1
	shown := event_test_frames(mut c, .application_data, resent)!
	assert shown.len == 3, shown.str()
	for id in [ids[0], ids[2]] {
		c.handle_stop_sending_frame(StopSendingFrame{
			stream_id:  id
			error_code: 7
		})
	}
	assert event_test_probe(mut c, .application_data, now)! == ['STREAM ${ids[1]} 0 b true']
}

// Both directions can be blocked in one poll, and each is sent again.
fn test_both_streams_blocked_frames_are_sent_again() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	c.peer_max_streams_bidi = c.streams.next_local_bidi
	c.peer_max_streams_uni = c.streams.next_local_uni
	c.open_stream(true) or {}
	c.open_stream(false) or {}
	sent := event_test_frames(mut c, .application_data, c.poll(none, now)!)!
	assert sent.len == 2, sent.str()
	assert sent[0].contains('bidirectional') && sent[1].contains('unidirectional'), sent.str()
	last := ack_test_largest_sent_pn(c)
	resend_test_pings(mut c, .application_data, 3, now)!
	resend_test_ack(mut c, .application_data, last + 1, last + 3, now)
	assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == sent
}

// A locally opened unidirectional stream has no receive half: no
// MAX_STREAM_DATA is ever sent for it (the peer would answer with
// STREAM_STATE_ERROR), and the loss of a packet in flight beside it, or a probe,
// does not look at the receive half it lacks.
fn test_local_unidirectional_stream_gets_no_stream_limit() {
	for initial in [u64(0), 1000] {
		mut own := generous_transport_params()
		own.initial_max_stream_data_uni = initial
		mut c, _, now := drive_to_established(own, generous_transport_params())!
		defer {
			c.handshake.free()
		}
		id := c.open_stream(false)!
		c.write_stream(id, 'one way'.bytes(), true)!
		sent := event_test_frames(mut c, .application_data, c.poll(none, now)!)!
		assert sent == ['STREAM ${id} 0 one way true'], 'initial ${initial}: ${sent}'
		assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == [], 'initial ${initial}'
		pn := ack_test_largest_sent_pn(c)
		assert event_test_probe(mut c, .application_data, now)! == sent, 'initial ${initial}'
		resend_test_pings(mut c, .application_data, 3, now)!
		resend_test_ack(mut c, .application_data, pn + 2, pn + 4, now)
		// Packet pn, and the probe's copy, are lost: the stream data goes once more.
		assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == sent, 'initial ${initial}'
	}
}

// Whatever was sent for a local unidirectional stream, its loss and a probe
// leave the connection working.
fn test_local_unidirectional_stream_survives_loss_and_probe() {
	mut own := generous_transport_params()
	own.initial_max_stream_data_uni = 0
	mut c, _, now := drive_to_established(own, generous_transport_params())!
	defer {
		c.handshake.free()
	}
	id := c.open_stream(false)!
	c.write_stream(id, 'one way'.bytes(), true)!
	c.poll(none, now)!
	pn := ack_test_largest_sent_pn(c)
	assert event_test_probe(mut c, .application_data, now)!.len > 0
	resend_test_pings(mut c, .application_data, 3, now)!
	resend_test_ack(mut c, .application_data, pn + 2, pn + 4, now)
	c.poll(none, now)!
	assert c.state() == .established
}

// A queued write sends what both windows allow and no more; an empty write
// sends nothing without FIN and ends the stream with it.
fn test_queued_write_waits_for_both_windows() {
	for case in ['empty', 'stream window', 'connection window'] {
		mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
		defer {
			c.handshake.free()
		}
		id := c.open_stream(true)!
		mut data := 'twelve bytes'.bytes()
		match case {
			'empty' {
				data = []u8{}
			}
			'stream window' {
				mut w := c.stream_send_windows[id] or { panic('no window') }
				w.limit = w.consumed + 11
			}
			else {
				c.conn_send_window.limit = c.conn_send_window.consumed + 11
			}
		}
		c.write_stream(id, data, false)!
		want := if case == 'empty' { []string{} } else { ['STREAM ${id} 0 twelve byte false'] }
		assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == want, case
	}
	// An empty write with FIN is sent: it ends the stream.
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	id := c.open_stream(true)!
	c.write_stream(id, []u8{}, true)!
	assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == [
		'STREAM ${id} 0  true',
	]
}

// A PTO probe that cannot be built (RFC 9000 §12.3: packet numbers exhausted)
// closes the connection, and nothing else is sent after that in the same call.
fn test_failed_probe_closes_and_sends_nothing_more() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	id := c.open_stream(true)!
	c.write_stream(id, 'data'.bytes(), false)!
	c.poll(none, now)!
	c.write_stream(id, 'more'.bytes(), false)!
	c.pn_spaces.application_data.next_send_pn = max_packet_number + 1
	deadline := c.compute_next_timeout() or { panic('no timer armed') }
	result := c.process_timeouts(deadline)!
	assert c.state() == .closing, '${c.state()}'
	assert result.outgoing.len == 0
	assert id in c.pending_stream_write, 'a write was attempted after the close'
}

fn anti_deadlock_test_dial() !&QuicConn {
	mut c, _ := dial(DialParams{
		server_name:          'example.com'
		ca_bundle_pem:        conn_test_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: QuicTransportParameters{}
	}, u64(0))!
	return c
}

// anti_deadlock_test_ack acknowledges packet 0 of `space` at time 1000.
fn anti_deadlock_test_ack(mut c QuicConn, space QuicPacketNumberSpace) {
	c.handle_ack_frame(space, AckFrame{
		largest_acknowledged: 0
		ranges:               [AckRange{
			smallest: 0
			largest:  0
		}]
	}, u64(1000))
}

// RFC 9002 §6.2.2.1: until a Handshake packet is acknowledged or the
// handshake is confirmed, the client keeps the PTO timer armed with nothing
// in flight, and without Handshake keys it sends an Initial packet in a
// datagram of at least 1200 bytes.
fn test_client_arms_anti_deadlock_pto_with_nothing_in_flight() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	anti_deadlock_test_ack(mut c, .initial)
	assert c.congestion_control.bytes_in_flight == 0, 'the Initial packet is still in flight'
	deadline := c.compute_next_timeout() or {
		assert false, 'no timer is armed before the server validated the address'
		return
	}
	// The anti-deadlock PTO counts from the ACK, the timer's last reset.
	assert deadline == 1000 + u64(c.loss_detection.rtt.pto_period()), 'the timer does not count from the ACK'
	result := c.process_timeouts(deadline)!
	assert result.outgoing.len == 1, 'the anti-deadlock timer sent nothing'
	probe := result.outgoing[0].bytes
	assert probe[0] & 0xf0 == 0xc0, 'the anti-deadlock probe is not an Initial packet'
	assert probe.len >= 1200, 'the Initial probe datagram has ${probe.len} bytes'
}

// With Handshake keys the anti-deadlock probe is a Handshake packet, and the
// Handshake ACK of that probe validates the address and resets the PTO
// backoff (RFC 9002 §6.2.2.1 and Appendix A.7).
fn test_anti_deadlock_probe_is_handshake_packet_and_its_ack_resets_backoff() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	anti_deadlock_test_ack(mut c, .initial)
	c.handshake_keys_client = c.initial_keys_client
	c.initial_keys_discarded = true
	deadline := c.compute_next_timeout() or {
		assert false, 'no timer is armed before the server validated the address'
		return
	}
	result := c.process_timeouts(deadline)!
	assert result.outgoing.len == 1, 'the anti-deadlock timer sent no Handshake probe'
	assert result.outgoing[0].bytes[0] & 0xf0 == 0xe0, 'the anti-deadlock probe is not a Handshake packet'
	assert c.loss_detection.pto_count == 1
	// An Initial ACK of the same packet number is not a Handshake ACK.
	anti_deadlock_test_ack(mut c, .initial)
	still := c.unvalidated_probe_space() or {
		assert false, 'an Initial ACK validated the address'
		return
	}
	assert still == .handshake
	anti_deadlock_test_ack(mut c, .handshake)
	assert c.unvalidated_probe_space() == none, 'a Handshake ACK did not end the anti-deadlock timer'
	assert c.loss_detection.pto_count == 0, 'the Handshake ACK that validated the address did not reset the PTO backoff'
	// A repeat of that ACK covers nothing still in flight; validation stays.
	anti_deadlock_test_ack(mut c, .handshake)
	assert c.unvalidated_probe_space() == none, 'a repeated Handshake ACK undid the address validation'
}

// RFC 9002 Appendix A.11: dropping Initial keys resets the loss detection
// timer, so the anti-deadlock PTO counts from the discard. An ACK-only first
// Handshake packet is not in flight and resets nothing itself, but it is the
// packet that discards the Initial keys (RFC 9001 §4.9.1).
fn test_initial_key_discard_restarts_anti_deadlock_timer() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	anti_deadlock_test_ack(mut c, .initial)
	c.handshake_keys_client = c.initial_keys_client
	c.build_handshake_packet([]u8{len: 32}, false, u64(5000))!
	assert c.initial_keys_discarded, 'the first Handshake packet kept the Initial keys'
	deadline := c.compute_next_timeout() or {
		assert false, 'no timer is armed before the server validated the address'
		return
	}
	want := 5000 + u64(c.loss_detection.rtt.pto_period())
	assert deadline == want, 'the anti-deadlock timer counts from ${deadline - u64(c.loss_detection.rtt.pto_period())}, not from the key discard at 5000'
}

// RFC 9002 §6.3 resets the timers on a Retry, which discards the Initial
// space (Appendix A.11). In a poll the resent ClientHello resets the timer
// again right after, so this checks the discard itself.
fn test_retry_discard_restarts_loss_detection_timer() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	assert c.loss_detection.timer_set_at == 0
	mut retry := [u8(0xf0), 0, 0, 0, 1, u8(c.scid.len)]
	retry << c.scid
	retry << [u8(4), 0x51, 0x52, 0x53, 0x54]
	retry << [u8(0x70), 0x71, 0x72, 0x73]
	retry << compute_retry_integrity_tag(c.original_dcid, retry)!
	c.process_retry(retry, u64(10))!
	assert c.retry_accepted
	assert c.loss_detection.timer_set_at == 10, 'the Retry discard did not reset the timer at 10'
}

// Confirming the handshake discards the Handshake keys (RFC 9001 §4.9.2), and
// that discard resets the timer (RFC 9002 Appendix A.11).
fn test_handshake_key_discard_restarts_loss_detection_timer() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	assert c.loss_detection.timer_set_at == 0
	mut result := PollResult{}
	c.on_handshake_confirmed(u64(7000), mut result)
	assert c.handshake_keys_discarded
	assert c.loss_detection.timer_set_at == 7000, 'the Handshake key discard did not reset the timer at 7000'
}

// RFC 9002 Appendix A.7: an acknowledgment resets the PTO backoff only once
// the peer has validated the client's address.
fn test_initial_ack_keeps_pto_backoff_before_address_validation() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	c.loss_detection.pto_count = 2
	anti_deadlock_test_ack(mut c, .initial)
	assert c.loss_detection.pto_count == 2, 'an Initial ACK reset the PTO backoff'
}

// RFC 9002 Appendix A.8: the probe space is Handshake once Handshake keys
// exist, and a server never arms the anti-deadlock timer.
fn test_unvalidated_probe_space_follows_role_and_keys() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	assert c.unvalidated_probe_space()? == .initial
	// A server never waits for its own address to be validated.
	c.role = .server
	assert c.unvalidated_probe_space() == none, 'a server armed the anti-deadlock timer'
	c.role = .client
	c.handshake_keys_client = c.initial_keys_client
	assert c.unvalidated_probe_space()? == .handshake
}

// A confirmed handshake also ends it, with no Handshake ACK seen.
fn test_confirmed_handshake_ends_anti_deadlock_timer() {
	mut c, _, _ := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	assert c.handshake_completion.is_confirmed()
	c.handshake_ack_received = false
	assert c.unvalidated_probe_space() == none
}

// RFC 9002 §6.2.2.1 counts "an acknowledgment for any of its Handshake
// packets": a Handshake ACK that covers no packet this client sent does not
// validate the address.
fn test_handshake_ack_of_unsent_packet_keeps_anti_deadlock_timer() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	c.handshake_keys_client = c.initial_keys_client
	anti_deadlock_test_ack(mut c, .handshake)
	space := c.unvalidated_probe_space() or {
		assert false, 'an ACK of a packet never sent validated the address'
		return
	}
	assert space == .handshake
}

// HANDSHAKE_DONE lost, Handshake ACK received: the client has a 1-RTT
// packet in flight and an unconfirmed handshake. RFC 9002 Appendix A.8 gives
// that state no PTO timer; the timer must not fire again at once with a
// probe for a space that has nothing to probe.
fn test_one_rtt_only_in_flight_before_confirmation_does_not_spin_pto() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	c.handshake_ack_received = true
	c.loss_detection.discard_space(.initial, u64(0))
	c.loss_detection.on_packet_sent(.application_data, 0, 1200, true, true, 1000)
	if deadline := c.compute_next_timeout() {
		assert false, 'a timer is armed at ${deadline} with only 1-RTT packets in flight before confirmation'
	}
	result := c.process_timeouts(5000)!
	assert c.loss_detection.pto_count == 0, 'the PTO fired with no timer armed'
	assert result.outgoing.len == 0, 'a probe was sent with no timer armed'
	assert result.next_timeout == none, 'process_timeouts armed a timer'
}

// A closing or draining endpoint sends no probes (RFC 9000 §10.2), and
// process_timeouts runs loss detection only while handshaking or
// established, so the only deadline left is the end of that period.
fn test_draining_connection_returns_only_closing_deadline() {
	// Nothing in flight and no Handshake ACK yet: the anti-deadlock case.
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	anti_deadlock_test_ack(mut c, .initial)
	c.enter_draining(u64(2000))
	closing := c.closing_deadline or {
		assert false, 'draining set no closing deadline'
		return
	}
	got := c.compute_next_timeout() or {
		assert false, 'no deadline while draining'
		return
	}
	assert got == closing, 'draining with nothing in flight returned ${got}, not the closing deadline ${closing}'
	// The ClientHello still in flight: the ordinary PTO case.
	mut d := anti_deadlock_test_dial()!
	defer {
		d.handshake.free()
	}
	d.enter_draining(u64(2000))
	d_closing := d.closing_deadline or {
		assert false, 'draining set no closing deadline'
		return
	}
	d_got := d.compute_next_timeout() or {
		assert false, 'no deadline while draining'
		return
	}
	assert d_got == d_closing, 'draining with a packet in flight returned ${d_got}, not the closing deadline ${d_closing}'
	result := d.process_timeouts(d_got)!
	assert d.state == .closed, 'the deadline returned while draining did not end the connection'
	assert result.outgoing.len == 0
}

// An established connection with a 1-RTT packet in flight returns that
// packet's PTO deadline: the gate on loss detection keeps .established.
fn test_established_connection_returns_pto_deadline() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	c.loss_detection.discard_space(.initial, u64(0))
	c.handshake_completion.mark_own_finished_sent()
	c.handshake_completion.mark_peer_finished_verified()
	c.handshake_completion.mark_handshake_done_received()
	assert c.handshake_completion.is_confirmed()
	c.state = .established
	c.loss_detection.on_packet_sent(.application_data, 0, 1200, true, true, 1000)
	want, sp := c.loss_detection.next_timeout(true, c.effective_max_ack_delay(), none) or {
		assert false, 'no PTO for the 1-RTT packet'
		return
	}
	assert sp == .application_data
	got := c.compute_next_timeout() or {
		assert false, 'an established connection with a packet in flight returned no deadline'
		return
	}
	assert got == want, 'got ${got}, want the PTO deadline ${want}'
}

// A closed connection has nothing left to time out: no event, no deadline.
fn test_closed_connection_timeouts_report_nothing() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	c.own_max_idle_timeout_ms = 1000
	c.state = .closed
	result := c.process_timeouts(u64(1) << 40)!
	assert result.events.len == 0, 'a closed connection reported ${result.events.len} events'
	assert result.next_timeout == none
}

// The idle timeout closes the connection at its deadline, not before (RFC
// 9000 §10.1).
fn test_idle_timeout_waits_for_its_deadline() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	c.own_max_idle_timeout_ms = 1000
	// 1000 ms after the connection started at 0, in nanoseconds.
	deadline := u64(1_000_000_000)
	assert c.idle_timeout_deadline() or { 0 } == deadline
	result := c.process_timeouts(deadline - 1)!
	assert c.state == .handshaking, 'the idle timeout closed the connection before its deadline'
	assert !result.events.any(it.kind == .connection_closed)
}

// A closing connection becomes closed at its closing deadline, not before
// (RFC 9000 §10.2).
fn test_closing_connection_closes_at_its_deadline_and_not_before() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	mut r := PollResult{}
	c.close_with_error(quic_error_protocol_violation, 'test', false, u64(1000), mut r)
	assert c.state == .closing
	deadline := c.closing_deadline or {
		assert false, 'closing set no closing deadline'
		return
	}
	c.process_timeouts(deadline - 1)!
	assert c.state == .closing, 'the connection closed before its closing deadline'
	result := c.process_timeouts(deadline)!
	assert c.state == .closed, 'a closing connection did not close at its deadline'
	assert result.events.any(it.kind == .connection_closed)
}

// process_timeouts retires a connection by closing_deadline only while it is
// closing or draining. The field is set only on entering those states, so
// this test sets it by hand to check the state gate on its own.
fn test_closing_deadline_is_read_only_while_closing_or_draining() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	c.closing_deadline = u64(500)
	c.process_timeouts(u64(1000))!
	assert c.state == .handshaking, 'a handshaking connection was closed by a closing deadline'
}

// A probe that cannot be built closes the connection, and nothing else is
// sent in that call: a closing endpoint sends only CONNECTION_CLOSE (RFC
// 9000 §10.2.1).
fn test_failed_probe_closes_and_drains_nothing_more() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	deadline := c.compute_next_timeout() or {
		assert false, 'no PTO for the ClientHello'
		return
	}
	c.pn_spaces.initial.next_send_pn = max_packet_number + 1
	c.pending_initial_crypto = c.client_hello
	result := c.process_timeouts(deadline) or {
		assert false, 'process_timeouts failed after the probe failed: ${err}'
		return
	}
	assert c.state == .closing
	assert result.outgoing.len == 0
}

// process_timeouts hands back the next deadline to wait for.
fn test_process_timeouts_returns_the_next_deadline() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	result := c.process_timeouts(u64(1))!
	assert result.next_timeout != none, 'no next deadline with the ClientHello in flight'
}

fn mutation_test_retry(c &QuicConn, scid []u8, token []u8) ![]u8 {
	mut retry := [u8(0xf0), 0, 0, 0, 1, u8(c.scid.len)]
	retry << c.scid
	retry << u8(scid.len)
	retry << scid
	retry << token
	retry << compute_retry_integrity_tag(c.original_dcid, retry)!
	return retry
}

// RFC 9000 §17.2.5.2 and §7.2: a Retry switches the client to the server's
// new connection ID and token, and RFC 9001 §5.2 rederives the Initial keys
// from it. A second Retry is ignored.
fn test_retry_switches_to_the_new_connection_id_and_token() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	c.initial_received.insert(3)
	new_scid := [u8(0x51), 0x52, 0x53, 0x54]
	token := [u8(0x70), 0x71, 0x72, 0x73]
	c.process_retry(mutation_test_retry(c, new_scid, token)!, u64(10))!
	assert c.retry_accepted
	assert c.dcid == new_scid
	assert c.peer_scid == new_scid
	assert c.retry_scid or { []u8{} } == new_scid
	assert c.token == token
	secrets := derive_initial_secrets(new_scid)!
	assert c.initial_keys_client == derive_packet_protection_keys(secrets.client)!
	assert c.initial_keys_server == derive_packet_protection_keys(secrets.server)!
	assert c.initial_received.is_empty(), 'packets received before the Retry are still recorded'
	other_scid := [u8(0x61), 0x62, 0x63, 0x64]
	c.process_retry(mutation_test_retry(c, other_scid, token)!, u64(20))!
	assert c.dcid == new_scid, 'a second Retry was accepted'
}

// A Retry whose integrity tag does not verify is discarded (RFC 9000
// §17.2.5.2).
fn test_retry_with_a_bad_integrity_tag_is_ignored() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	old_dcid := c.dcid.clone()
	mut retry := mutation_test_retry(c, [u8(0x51), 0x52, 0x53, 0x54], [u8(0x70)])!
	retry[retry.len - 1] ^= 0xff
	c.process_retry(retry, u64(10))!
	assert !c.retry_accepted
	assert c.dcid == old_dcid
}

// HANDSHAKE_DONE confirms the handshake only together with the rest of RFC
// 9001 §4.1.2's condition; before this client's Finished is sent it does not.
fn test_handshake_done_before_own_finished_does_not_confirm() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	mut r := PollResult{}
	c.dispatch_one_rtt_frame(QuicFrame(HandshakeDoneFrame{}), u64(10), mut r)!
	assert !c.handshake_completion.is_confirmed()
	assert c.state == .handshaking
	assert !r.events.any(it.kind == .handshake_confirmed)
}

// A repeated HANDSHAKE_DONE does not discard the Handshake space again, so
// it leaves loss detection as it was.
fn test_repeated_handshake_done_leaves_loss_detection_alone() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	assert c.handshake_keys_discarded
	c.loss_detection.pto_count = 3
	before := c.loss_detection.timer_set_at
	mut r := PollResult{}
	c.dispatch_one_rtt_frame(QuicFrame(HandshakeDoneFrame{}), now + 1000, mut r)!
	assert c.loss_detection.pto_count == 3, 'a repeated HANDSHAKE_DONE reset pto_count'
	assert c.loss_detection.timer_set_at == before
}

// MAX_STREAMS raises the limit of its own direction only, and never lowers
// it (RFC 9000 §19.11).
fn test_max_streams_only_raises_its_own_direction() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	bidi := c.peer_max_streams_bidi
	uni := c.peer_max_streams_uni
	mut r := PollResult{}
	c.dispatch_one_rtt_frame(QuicFrame(MaxStreamsFrame{
		direction:       .unidirectional
		maximum_streams: uni + 5
	}), u64(10), mut r)!
	assert c.peer_max_streams_uni == uni + 5
	assert c.peer_max_streams_bidi == bidi, 'a unidirectional MAX_STREAMS changed the bidirectional limit'
	c.dispatch_one_rtt_frame(QuicFrame(MaxStreamsFrame{
		direction:       .unidirectional
		maximum_streams: uni + 2
	}), u64(10), mut r)!
	assert c.peer_max_streams_uni == uni + 5, 'a smaller unidirectional MAX_STREAMS lowered the limit'
	c.dispatch_one_rtt_frame(QuicFrame(MaxStreamsFrame{
		direction:       .bidirectional
		maximum_streams: bidi + 7
	}), u64(10), mut r)!
	c.dispatch_one_rtt_frame(QuicFrame(MaxStreamsFrame{
		direction:       .bidirectional
		maximum_streams: bidi + 1
	}), u64(10), mut r)!
	assert c.peer_max_streams_bidi == bidi + 7, 'a smaller bidirectional MAX_STREAMS lowered the limit'
	assert c.peer_max_streams_uni == uni + 5
}

// At most max_pending_path_responses PATH_RESPONSE echoes wait to be sent.
fn test_path_challenges_beyond_the_cap_are_dropped() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	mut r := PollResult{}
	for i in 0 .. max_pending_path_responses + 1 {
		c.dispatch_one_rtt_frame(QuicFrame(PathChallengeFrame{
			data: [u8(i), 0, 0, 0, 0, 0, 0, 0]
		}), u64(10), mut r)!
	}
	assert c.pending_path_responses.len == max_pending_path_responses
}

// RFC 9000 §13.2.4: an acknowledged packet that carried an ACK lets the
// receiver forget packets up to that ACK's Largest Acknowledged; with
// several, the largest of them counts, whatever order they were sent in.
fn test_acknowledged_acks_forget_through_their_largest() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	for pn in u64(0) .. 7 {
		c.initial_received.insert(pn)
	}
	c.pn_spaces.initial.next_send_pn = 3
	c.loss_detection.on_packet_sent(.initial, 1, 50, false, false, 100)
	c.loss_detection.note_ack_frame_sent(.initial, 1, 5)
	c.loss_detection.on_packet_sent(.initial, 2, 50, false, false, 200)
	c.loss_detection.note_ack_frame_sent(.initial, 2, 3)
	c.handle_ack_frame(.initial, AckFrame{
		largest_acknowledged: 2
		ranges:               [AckRange{
			smallest: 0
			largest:  2
		}]
	}, u64(1000))
	assert c.initial_received.floor or { 0 } == 5, 'forgot through ${c.initial_received.floor}, not 5'
	assert c.initial_received.ranges == [AckRange{
		smallest: 6
		largest:  6
	}]
}

// An ACK of packets that carried no ACK forgets nothing.
fn test_acknowledged_packets_without_an_ack_forget_nothing() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	c.initial_received.insert(0)
	c.handle_ack_frame(.initial, AckFrame{
		largest_acknowledged: 0
		ranges:               [AckRange{
			smallest: 0
			largest:  0
		}]
	}, u64(1000))
	assert c.initial_received.floor == none, 'an ACK of the ClientHello forgot received packets'
	assert c.initial_received.ranges == [AckRange{
		smallest: 0
		largest:  0
	}]
}

// Discarding the Initial keys drops the space's state (RFC 9001 §4.9.1, RFC
// 9002 §6.4): nothing more is sent in it.
fn test_discarding_initial_keys_drops_the_space_state() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	c.initial_received.insert(0)
	c.initial_ack_eliciting_pending = true
	c.pending_initial_crypto = c.client_hello
	c.discard_initial_keys(u64(10))
	assert c.pn_spaces.initial.next_send_pn == 0
	assert !c.initial_ack_eliciting_pending
	assert c.pending_initial_crypto == none
	mut r := PollResult{}
	c.drain_outgoing(u64(20), mut r)!
	assert r.outgoing.len == 0, 'an Initial packet was sent after the Initial keys were discarded'
}

// Discarding the Handshake keys drops the space's state (RFC 9001 §4.9.2,
// RFC 9002 §6.4): nothing more is sent in it.
fn test_discarding_handshake_keys_drops_the_space_state() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	c.handshake_keys_client = c.initial_keys_client
	c.pn_spaces.handshake.next_send_pn = 4
	c.handshake_received.insert(0)
	c.handshake_ack_eliciting_pending = true
	c.pending_handshake_crypto = [u8(1), 2, 3]
	c.discard_handshake_keys(u64(10))
	assert c.pn_spaces.handshake.next_send_pn == 0
	assert !c.handshake_ack_eliciting_pending
	assert c.pending_handshake_crypto == none
	mut r := PollResult{}
	c.drain_outgoing(u64(20), mut r)!
	assert r.outgoing.len == 0, 'a Handshake packet was sent after the Handshake keys were discarded'
}

// Discarded Handshake keys are no Handshake keys: the anti-deadlock probe
// goes back to Initial.
fn test_unvalidated_probe_space_skips_discarded_handshake_keys() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	c.handshake_keys_client = c.initial_keys_client
	assert c.unvalidated_probe_space()? == .handshake
	c.handshake_keys_discarded = true
	assert c.unvalidated_probe_space()? == .initial
}

// compute_next_timeout returns the earliest of the deadlines it merges.
fn test_next_timeout_is_the_earliest_deadline() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	// The ClientHello's PTO with the initial RTT of 333 ms: 333 + 4 * 166.5
	// ms, before the 60 s idle deadline.
	c.own_max_idle_timeout_ms = 60_000
	assert c.compute_next_timeout() or { 0 } == u64(999_000_000)
	// Draining: the closing deadline is three PTOs away, the 1 ms idle
	// deadline comes first.
	c.own_max_idle_timeout_ms = 1
	c.enter_draining(u64(0))
	assert c.compute_next_timeout() or { 0 } == u64(1_000_000)
}

// large_write_data is `n` bytes that differ along the write, so a chunk sent
// twice or out of place shows.
fn large_write_data(n int) []u8 {
	return []u8{len: n, init: u8(index % 251)}
}

// large_write_streams returns the STREAM frames `result` carries, checking
// that every datagram fits the smallest allowed maximum datagram size. It
// returns an error rather than asserting, so a failure names the test.
fn large_write_streams(mut c QuicConn, result PollResult) ![]StreamFrame {
	keys := c.app_write_keys or { return error('no 1-RTT keys') }
	mut streams := []StreamFrame{}
	for d in result.outgoing {
		if d.bytes.len > int(max_datagram_size) {
			return error('a ${d.bytes.len}-byte datagram')
		}
		for f in conn_test_decrypt_one_rtt(d.bytes, c.dcid.len, keys)! {
			if f is StreamFrame {
				streams << f
			}
		}
	}
	return streams
}

// large_write_join checks that `frames` continue `stream_id` from `offset`
// without gaps, with FIN on the last one only if `fin`, and returns their data.
// Like large_write_streams it returns an error rather than asserting.
fn large_write_join(frames []StreamFrame, stream_id u64, offset u64, fin bool) ![]u8 {
	mut data := []u8{}
	mut next := offset
	for i, f in frames {
		if f.stream_id != stream_id {
			return error('frame ${i} on stream ${f.stream_id}')
		}
		if f.offset != next {
			return error('frame ${i} at ${f.offset}, expected ${next}')
		}
		if f.fin != (fin && i == frames.len - 1) {
			return error('frame ${i} of ${frames.len}: fin ${f.fin}')
		}
		data << f.data
		next += u64(f.data.len)
	}
	return data
}

// RFC 9000 §14.2: without path MTU discovery a sender "SHOULD NOT send
// datagrams larger than the smallest allowed maximum datagram size". A large
// write goes out in chunks that each fit 1200 bytes and fill it to within the
// packet number's spare bytes, whatever the connection ID and offset lengths.
fn test_large_write_is_sent_in_datagrams_that_fit() {
	for dcid_len in [0, 8, 20] {
		// 64, 16384 and 1 << 30 are the first offsets with a 2-, 4- and 8-byte varint.
		for start in [u64(0), 64, 16384, u64(1) << 30] {
			mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
			defer {
				c.handshake.free()
			}
			c.dcid = []u8{len: dcid_len, init: 0xd0}
			id := c.open_stream(true)!
			mut stream := c.streams.get(id) or { panic('no stream') }
			stream.send.offset = start
			data := large_write_data(5000)
			c.write_stream(id, data, true)!
			result := c.poll(none, now)!
			frames := large_write_streams(mut c, result)!
			assert large_write_join(frames, id, start, true)! == data, 'dcid ${dcid_len} offset ${start}'
			// Every datagram but the last carries a full chunk.
			sizes := result.outgoing.filter(it.bytes.len > 100).map(it.bytes.len)
			assert sizes.len == frames.len
			for i, size in sizes[..sizes.len - 1] {
				assert size >= int(max_datagram_size) - pn_max_length, 'dcid ${dcid_len} offset ${start}: datagram ${i} has ${size} bytes'
			}
			assert c.pending_stream_write.len == 0
		}
	}
}

// A write larger than a send window sends what the window allows and keeps
// the rest queued, FIN included, until the window grows.
fn test_large_write_sends_what_the_windows_allow() {
	for window in ['stream', 'connection'] {
		mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
		defer {
			c.handshake.free()
		}
		id := c.open_stream(true)!
		mut w := c.stream_send_windows[id] or { panic('no window') }
		if window == 'stream' {
			w.limit = w.consumed + 3000
		} else {
			c.conn_send_window.limit = c.conn_send_window.consumed + 3000
		}
		data := large_write_data(5000)
		c.write_stream(id, data, true)!
		first := large_write_join(large_write_streams(mut c, c.poll(none, now)!)!, id,
			0, false)!
		assert first == data[..3000], window
		if window == 'stream' {
			w.limit += 5000
		} else {
			c.conn_send_window.limit += 5000
		}
		rest := large_write_join(large_write_streams(mut c, c.poll(none, now)!)!, id,
			3000, true)!
		assert rest == data[3000..], window
		assert c.pending_stream_write.len == 0
	}
}

// RFC 9002 §7: "An endpoint MUST NOT send a packet if it would cause
// bytes_in_flight ... to be larger than the congestion window". A large write
// stops at the window and goes on when it grows.
fn test_large_write_stops_at_the_congestion_window() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	id := c.open_stream(true)!
	data := large_write_data(5000)
	c.write_stream(id, data, true)!
	c.congestion_control.congestion_window = c.congestion_control.bytes_in_flight +
		2 * max_datagram_size + 100
	result := c.poll(none, now)!
	assert result.outgoing.len == 2
	first := large_write_join(large_write_streams(mut c, result)!, id, 0, false)!
	assert c.congestion_control.bytes_in_flight <= c.congestion_control.congestion_window
	c.congestion_control.congestion_window += 10 * max_datagram_size
	rest := large_write_join(large_write_streams(mut c, c.poll(none, now)!)!, id,
		u64(first.len), true)!
	mut all := first.clone()
	all << rest
	assert all == data
}

// large_write_fill_window leaves no room in the congestion window.
fn large_write_fill_window(mut c QuicConn) {
	c.congestion_control.congestion_window = c.congestion_control.bytes_in_flight
}

// Every ack-eliciting 1-RTT packet but a probe waits for room in the window:
// new stream data (FIN alone too), lost frames sent again, and each queued
// control frame. Nothing is dropped: all of it goes once the window grows.
fn test_every_application_packet_waits_for_the_congestion_window() {
	for kind in ['FIN', 'lost', 'RETIRE', 'PATH_RESPONSE', 'RESET', 'MAX_DATA', 'MAX_STREAM_DATA',
		'STREAMS_BLOCKED'] {
		mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
		defer {
			c.handshake.free()
		}
		id := c.open_stream(true)!
		mut want := ''
		match kind {
			'FIN' {
				c.write_stream(id, []u8{}, true)!
				want = 'STREAM ${id} 0  true'
			}
			'lost' {
				pn := retire_test_retire_sequence_zero(mut c, now)!
				event_test_lose(mut c, .application_data, pn, now)!
				want = 'RETIRE 0'
			}
			'RETIRE' {
				c.pending_retire_cids << 5
				want = 'RETIRE 5'
			}
			'PATH_RESPONSE' {
				c.pending_path_responses << [u8(1), 2, 3, 4, 5, 6, 7, 8]
				want = 'PATH_RESPONSE'
			}
			'RESET' {
				c.handle_stop_sending_frame(StopSendingFrame{
					stream_id:  id
					error_code: 7
				})
				want = 'RESET ${id} 7 0'
			}
			'MAX_DATA' {
				stream_test_read(mut c.conn_recv_window)!
				want = 'MAX_DATA ${c.conn_recv_window.next_advertised_limit()}'
			}
			'MAX_STREAM_DATA' {
				mut rw := c.stream_recv_windows[id] or { panic('no window') }
				stream_test_read(mut rw)!
				want = 'MAX_STREAM_DATA ${id} ${rw.next_advertised_limit()}'
			}
			else {
				c.peer_max_streams_bidi = c.streams.next_local_bidi
				c.open_stream(true) or {}
				want = 'STREAMS_BLOCKED bidirectional ${c.peer_max_streams_bidi}'
			}
		}
		large_write_fill_window(mut c)
		assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == [], kind
		c.congestion_control.congestion_window += 10 * max_datagram_size
		assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == [
			want,
		], kind
	}
}

// Lost frames held back by the window are sent in the order they were lost.
fn test_lost_frames_held_by_the_window_keep_their_order() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	id := c.open_stream(true)!
	mut first := u64(0)
	for i in 0 .. 3 {
		c.write_stream(id, large_write_data(900), false)!
		c.poll(none, now)!
		if i == 0 {
			first = ack_test_largest_sent_pn(c)
		}
	}
	resend_test_pings(mut c, .application_data, 3, now)!
	resend_test_ack(mut c, .application_data, first + 3, first + 5, now)
	assert c.sent_frames(.application_data).lost.len == 3
	c.congestion_control.congestion_window = c.congestion_control.bytes_in_flight +
		max_datagram_size + 100
	one := large_write_streams(mut c, c.poll(none, now)!)!
	assert one.map(it.offset) == [u64(0)]
	c.congestion_control.congestion_window += 10 * max_datagram_size
	rest := large_write_streams(mut c, c.poll(none, now)!)!
	assert rest.map(it.offset) == [u64(900), 1800]
}

// A packet sent exactly up to the congestion window goes; one byte more waits.
fn test_congestion_window_boundary() {
	for spare in [0, -1] {
		mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
		defer {
			c.handshake.free()
		}
		id := c.open_stream(true)!
		c.write_stream(id, []u8{}, true)!
		datagram := c.one_rtt_datagram_bound(encode_stream_frame(id, 0, []u8{}, true, true)!.len)
		c.congestion_control.congestion_window = c.congestion_control.bytes_in_flight +
			u64(datagram + spare)
		sent := event_test_frames(mut c, .application_data, c.poll(none, now)!)!
		assert sent == if spare == 0 { ['STREAM ${id} 0  true'] } else { []string{} }, 'spare ${spare}'
	}
}

// RFC 9000 §8.2.2: a datagram carrying PATH_RESPONSE is padded to 1200
// bytes, so it waits for room for all 1200, not just for its frames.
fn test_path_response_waits_for_room_for_its_padding() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	c.pending_path_responses << [u8(1), 2, 3, 4, 5, 6, 7, 8]
	c.congestion_control.congestion_window = c.congestion_control.bytes_in_flight + 600
	assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == []
	c.congestion_control.congestion_window += max_datagram_size
	assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == [
		'PATH_RESPONSE',
	]
}

// RETIRE_CONNECTION_ID frames that need three packets, with room for one:
// the later packets' frames are sent later, each once, in their order. Three
// packets, so that a packet in the middle is the one held back.
fn test_retire_frames_held_by_the_window_are_sent_later_in_order() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	// 100 to 1099 each take a 3-byte frame: 3000 bytes, three packets.
	all := []u64{len: 1000, init: u64(100 + index)}
	c.pending_retire_cids << all
	c.congestion_control.congestion_window = c.congestion_control.bytes_in_flight +
		max_datagram_size
	one := retire_test_seqs(mut c, c.poll(none, now)!)!
	assert one.len > 0 && one.len < all.len
	c.congestion_control.congestion_window += 10 * max_datagram_size
	rest := retire_test_seqs(mut c, c.poll(none, now)!)!
	mut sent := one.clone()
	sent << rest
	assert sent == all
}

// A write sent in full without FIN leaves nothing queued.
fn test_write_sent_in_full_is_not_kept() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	id := c.open_stream(true)!
	c.write_stream(id, large_write_data(3000), false)!
	frames := large_write_streams(mut c, c.poll(none, now)!)!
	assert large_write_join(frames, id, 0, false)! == large_write_data(3000)
	assert c.pending_stream_write.len == 0
}

// RFC 9002 §7: a packet sent on a PTO timer expiration may exceed the window.
fn test_probe_is_sent_with_a_full_congestion_window() {
	mut c, _, _, now := event_test_start(.application_data)!
	defer {
		c.handshake.free()
	}
	large_write_fill_window(mut c)
	assert event_test_probe(mut c, .application_data, now)! != []
}

// The same through poll: when the PTO timer fires with a full window, the probe
// is sent and new stream data queued since stays held in that poll.
fn test_pto_in_poll_sends_a_probe_with_a_full_congestion_window() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	id := c.open_stream(true)!
	c.write_stream(id, 'data'.bytes(), false)!
	c.poll(none, now)!
	c.write_stream(id, 'more'.bytes(), false)!
	large_write_fill_window(mut c)
	deadline := c.compute_next_timeout() or { panic('no timer armed') }
	shown := event_test_frames(mut c, .application_data, c.process_timeouts(deadline)!)!
	assert shown != [], 'no probe was sent'
	assert 'STREAM ${id} 4 more false' !in shown, shown.str()
	assert id in c.pending_stream_write
}

// Held RETIRE_CONNECTION_ID and PATH_RESPONSE frames go back in their order,
// each response with its own data, and are all sent once the window has room.
fn test_held_retires_and_path_responses_keep_their_order() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	responses := [[u8(1), 1, 1, 1, 1, 1, 1, 1], [u8(2), 2, 2, 2, 2, 2, 2, 2],
		[u8(3), 3, 3, 3, 3, 3, 3, 3]]
	c.pending_retire_cids << [u64(100), 101]
	c.pending_path_responses << responses
	large_write_fill_window(mut c)
	assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == []
	assert c.pending_retire_cids == [u64(100), 101]
	assert c.pending_path_responses == responses
	c.congestion_control.congestion_window += 10 * max_datagram_size
	shown := event_test_frames(mut c, .application_data, c.poll(none, now)!)!
	assert shown == ['RETIRE 100', 'RETIRE 101', 'PATH_RESPONSE', 'PATH_RESPONSE', 'PATH_RESPONSE']
	assert c.pending_retire_cids.len == 0 && c.pending_path_responses.len == 0
}

// retire_cap_start returns a connection whose peer has retired sequence 0
// with Retire Prior To 10, so sequence numbers below 10 are retired on sight;
// the RETIRE_CONNECTION_ID for 0 is in flight, in the packet whose number it
// returns, and the congestion window is then full, so nothing more is sent.
fn retire_cap_start() !(&QuicConn, u64, u64) {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	r := cid_test_send(mut c, cid_test_new_connection_id(10, 10, [u8(0xa0), 0xa0, 0xa0, 0xa0],
		cid_test_token(0x10)), now)!
	assert cid_test_close_code(r) == none
	assert retire_test_seqs(mut c, r)! == [u64(0)]
	pn := ack_test_largest_sent_pn(c)
	large_write_fill_window(mut c)
	return c, pn, now
}

// RFC 9000 §5.1.2: retirements not yet acknowledged are limited to twice this
// endpoint's active_connection_id_limit (2 by default); one more is a
// CONNECTION_ID_LIMIT_ERROR. A sequence number retired twice counts once.
fn test_unacknowledged_retirements_are_limited() {
	mut c, _, now := retire_cap_start()!
	defer {
		c.handshake.free()
	}
	for seq in [u64(1), 2, 2, 1, 3] {
		r := cid_test_send(mut c, cid_test_new_connection_id(seq, 0, [u8(seq), 1, 1, 1],
			cid_test_token(u8(seq))), now)!
		assert cid_test_close_code(r) == none, 'sequence ${seq}'
	}
	assert c.pending_retire_cids == [u64(1), 2, 3]
	assert c.retiring.len == 4
	r := cid_test_send(mut c, cid_test_new_connection_id(4, 0, [u8(4), 1, 1, 1], cid_test_token(4)),
		now)!
	assert cid_test_close_code(r)? == 0x09
}

// An acknowledged RETIRE_CONNECTION_ID ends its retirement: the room it took
// is free again.
fn test_acknowledged_retirement_frees_its_room() {
	mut c, pn, now := retire_cap_start()!
	defer {
		c.handshake.free()
	}
	assert c.retiring.len == 1
	resend_test_ack(mut c, .application_data, pn, pn, now)
	assert c.retiring.len == 0
	large_write_fill_window(mut c)
	for seq in [u64(1), 2, 3, 4] {
		r := cid_test_send(mut c, cid_test_new_connection_id(seq, 0, [u8(seq), 1, 1, 1],
			cid_test_token(u8(seq))), now)!
		assert cid_test_close_code(r) == none, 'sequence ${seq}'
	}
}

// Acknowledged 1-RTT packets end every retirement they carried, several per
// packet and several packets per ACK, and nothing else: a STREAM frame's id is
// a stream, not a sequence number.
fn test_acknowledged_packets_end_each_retirement_they_carried() {
	mut c, _, _ := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	c.retiring = {
		u64(4): true
		5:      true
		6:      true
		7:      true
		8:      true
	}
	c.app_sent_frames.in_flight[100] = [&SentFrame{
		kind: .stream
		id:   4
	}]
	c.app_sent_frames.in_flight[101] = [&SentFrame{
		kind: .retire_connection_id
		id:   5
	}, &SentFrame{
		kind: .retire_connection_id
		id:   6
	}]
	c.app_sent_frames.in_flight[102] = [&SentFrame{
		kind: .retire_connection_id
		id:   7
	}]
	c.forget_acked_retirements([SentPacketInfo{
		packet_number: 100
	}, SentPacketInfo{
		packet_number: 101
	}, SentPacketInfo{
		packet_number: 102
	}])
	mut left := c.retiring.keys()
	left.sort()
	assert left == [u64(4), 8]
}

// An ACK in the Handshake space acknowledges Handshake packets only: a 1-RTT
// packet with the same number still carries its retirement.
fn test_handshake_ack_does_not_end_a_retirement() {
	mut c, pn, _, now := event_test_start(.handshake)!
	defer {
		c.handshake.free()
	}
	c.retiring[5] = true
	c.app_sent_frames.in_flight[pn] = [&SentFrame{
		kind: .retire_connection_id
		id:   5
	}]
	resend_test_ack(mut c, .handshake, pn, pn, now)
	assert c.sent_frames(.handshake).in_flight.len == 0, 'not acknowledged'
	assert 5 in c.retiring
}

// The congestion window holds 1-RTT packets only: lost Initial and Handshake
// frames are sent again with the window full, a full packet's worth and the
// rest after it.
fn test_lost_handshake_frames_are_sent_with_a_full_congestion_window() {
	for space in [QuicPacketNumberSpace.initial, .handshake] {
		mut c, pn, want, now := event_test_start(space)!
		defer {
			c.handshake.free()
		}
		event_test_lose(mut c, space, pn, now)!
		// 999 one-byte PING frames: with the lost CRYPTO frame they need two packets.
		c.sent_frames(space).lost << &SentFrame{
			bytes: []u8{len: 999, init: 0x01}
		}
		large_write_fill_window(mut c)
		polled := c.poll(none, now)!
		assert polled.outgoing.len == 2, '${space}'
		frames := event_test_frames(mut c, space, polled)!
		assert frames[0] == want, '${space}'
		assert frames[1..].all(it == 'PING') && frames.len == 1000, '${space}'
	}
}

// A STREAMS_BLOCKED waiting for the congestion window is queued once per
// direction, though the peer's limit changed while it waited.
fn test_streams_blocked_is_queued_once_per_direction() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	large_write_fill_window(mut c)
	c.peer_max_streams_bidi = c.streams.next_local_bidi
	c.open_stream(true) or {}
	c.poll(none, now)!
	c.peer_max_streams_bidi++
	c.open_stream(true)!
	c.open_stream(true) or {}
	assert c.pending_streams_blocked == [StreamDirection.bidirectional]
}

// RFC 9000 §19.14: STREAMS_BLOCKED is reported once per limit value. After the
// frame is sent, another refused open_stream at the same limit queues nothing,
// in each direction.
fn test_streams_blocked_is_reported_once_per_limit_value() {
	for bidi in [true, false] {
		mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
		defer {
			c.handshake.free()
		}
		name := if bidi { 'bidi' } else { 'uni' }
		if bidi {
			c.peer_max_streams_bidi = c.streams.next_local_bidi
		} else {
			c.peer_max_streams_uni = c.streams.next_local_uni
		}
		c.open_stream(bidi) or {}
		first := event_test_frames(mut c, .application_data, c.poll(none, now)!)!
		assert first.len == 1 && first[0].starts_with('STREAMS_BLOCKED'), '${name}: ${first}'
		c.open_stream(bidi) or {}
		assert c.pending_streams_blocked.len == 0, '${name}: the same limit was reported again'
		assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == [], name
	}
}

// RFC 9000 §19.15: a Retire Prior To below the retirement point does not lower
// it, so a connection ID already retired that arrives again is not added back.
fn test_lower_retire_prior_to_does_not_lower_the_retirement_point() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	first_dcid := c.dcid.clone()
	r1 := cid_test_send(mut c, cid_test_new_connection_id(1, 1, []u8{len: 8, init: 1},
		cid_test_token(1)), now)!
	assert cid_test_close_code(r1) == none, r1.events.str()
	r2 := cid_test_send(mut c, cid_test_new_connection_id(2, 0, []u8{len: 8, init: 2},
		cid_test_token(2)), now)!
	assert cid_test_close_code(r2) == none, r2.events.str()
	assert c.largest_retire_prior_to == 1
	r3 := cid_test_send(mut c, cid_test_new_connection_id(0, 0, first_dcid, cid_test_token(3)),
		now)!
	assert cid_test_close_code(r3) == none, r3.events.str()
	assert 0 !in c.peer_cids
}

// RFC 9000 §5.1.2: the connection ID in use is replaced only when it is
// retired. One above the retirement point stays in use when a lower one
// arrives.
fn test_new_connection_id_keeps_the_id_in_use_above_the_retirement_point() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	cid3 := []u8{len: 8, init: 3}
	r1 := cid_test_send(mut c, cid_test_new_connection_id(3, 2, cid3, cid_test_token(3)), now)!
	assert cid_test_close_code(r1) == none, r1.events.str()
	assert c.dcid == cid3
	r2 := cid_test_send(mut c, cid_test_new_connection_id(2, 2, []u8{len: 8, init: 2},
		cid_test_token(2)), now)!
	assert cid_test_close_code(r2) == none, r2.events.str()
	assert c.dcid == cid3
}

// RFC 9000 §19.15 rejects a repeated sequence number only when its token
// differs from one already received. The connection ID in use came with no
// token, so a NEW_CONNECTION_ID that repeats it with a token is accepted.
fn test_repeated_connection_id_without_a_token_accepts_one() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	assert c.dcid.hex() !in c.stateless_reset.known_tokens
	result := cid_test_send(mut c, cid_test_new_connection_id(0, 0, c.dcid.clone(), cid_test_token(5)),
		now)!
	assert cid_test_close_code(result) == none, result.events.str()
	assert c.state == .established
}

// A repeat that brings a token for the ID in use, which came with none, does not store it, so a
// later repeat with another token is accepted too (RFC 9000 §19.15 allows, not requires, a close).
fn test_repeated_connection_id_does_not_take_a_token_it_came_without() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	first := cid_test_send(mut c, cid_test_new_connection_id(0, 0, c.dcid.clone(), cid_test_token(5)),
		now)!
	assert cid_test_close_code(first) == none, first.events.str()
	assert c.dcid.hex() !in c.stateless_reset.known_tokens
	second := cid_test_send(mut c, cid_test_new_connection_id(0, 0, c.dcid.clone(), cid_test_token(6)),
		now)!
	assert cid_test_close_code(second) == none, second.events.str()
	assert c.state == .established
}

// Every queued RESET_STREAM that fits is sent in the same poll.
fn test_every_queued_reset_is_sent_in_one_poll() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	a := c.open_stream(true)!
	b := c.open_stream(true)!
	for id in [a, b] {
		c.handle_stop_sending_frame(StopSendingFrame{
			stream_id:  id
			error_code: 7
		})
	}
	mut shown := event_test_frames(mut c, .application_data, c.poll(none, now)!)!
	shown.sort()
	assert shown == ['RESET ${a} 7 0', 'RESET ${b} 7 0']
	assert c.pending_stream_reset.len == 0
}

// Every stream whose limit is due is raised in the same poll.
fn test_every_due_stream_limit_is_raised_in_one_poll() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	mut want := []string{}
	for _ in 0 .. 2 {
		id := c.open_stream(true)!
		mut rw := c.stream_recv_windows[id] or { panic('no window') }
		stream_test_read(mut rw)!
		want << 'MAX_STREAM_DATA ${id} ${rw.next_advertised_limit()}'
	}
	mut shown := event_test_frames(mut c, .application_data, c.poll(none, now)!)!
	shown.sort()
	want.sort()
	assert shown == want
}

// A lost MAX_STREAM_DATA is judged against the window of the stream it names:
// a raise for stream 4 is sent again while stream 0 keeps its first limit.
fn test_lost_max_stream_data_of_a_later_stream_is_sent_again() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	first := c.open_stream(true)!
	id := c.open_stream(true)!
	assert first == 0 && id == 4
	mut rw := c.stream_recv_windows[id] or { panic('no window') }
	stream_test_read(mut rw)!
	want := ['MAX_STREAM_DATA ${id} ${rw.next_advertised_limit()}']
	assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == want
	event_test_lose(mut c, .application_data, ack_test_largest_sent_pn(c), now)!
	assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == want
}

// A stream this endpoint only sends on has no receive half: a MAX_STREAM_DATA
// for it is obsolete, and is_obsolete never reads the missing half.
fn test_max_stream_data_for_a_send_only_stream_is_obsolete() {
	mut c, _, _ := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	id := c.open_stream(false)!
	window := c.stream_recv_windows[id] or { panic('no window') }
	assert c.is_obsolete(&SentFrame{
		kind:  .max_stream_data
		id:    id
		limit: window.advertised_limit()
	})
}
