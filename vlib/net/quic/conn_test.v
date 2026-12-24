module quic

import crypto.ecdsa
import crypto.sha256
import encoding.base64
import encoding.hex
import net.mbedtls
import time

const conn_server_scid = [u8(0xaa), 0xbb, 0xcc, 0xdd]
const conn_forged_scid = [u8(0x99), 0x99, 0x99, 0x99]
const conn_server_random = []u8{len: 32, init: 0x22}
const conn_retry_scid = [u8(0x51), 0x52, 0x53, 0x54]
const conn_retry_token = [u8(0x70), 0x71, 0x72, 0x73]
const conn_one_way_message = conn_bytes('one way')
const conn_client_message = conn_bytes('hello from client')
const conn_server_message = conn_bytes('hello from server')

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

// Only the immutable server messages are shared. Each handshake owns its
// certificate chain and signs its own transcript.
const conn_test_cert_der = conn_test_pem_to_der(conn_test_cert_pem)
const conn_test_cert_framed = conn_test_build_fake_certificate(conn_test_cert_der)!
const conn_test_versions_ext = encode_extension(ext_supported_versions, [
	u8(tls_version_1_3 >> 8),
	u8(tls_version_1_3),
])!
const conn_test_alpn_ext = encode_extension(ext_alpn, [u8(0), 3, 2, u8(`h`), u8(`3`)])!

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
	msg, consumed := parse_handshake_message(client_hello_framed)!
	assert msg.typ == .client_hello
	assert consumed == client_hello_framed.len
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
	return ks_ext.data[6..6 + key_exchange_len]
}

// conn_test_build_fake_server_hello builds a real ServerHello (RFC 8446
// §4.1.3) offering exactly what build_client_hello sent
// (TLS_AES_128_GCM_SHA256, secp256r1) -- see tls13_handshake_test.v's
// build_fake_server_hello for the full rationale (duplicated, not shared).
fn conn_test_build_fake_server_hello(server_random []u8, key_exchange []u8) ![]u8 {
	mut ks_entry := []u8{cap: 4 + key_exchange.len}
	ks_entry << u8(named_group_secp256r1 >> 8)
	ks_entry << u8(named_group_secp256r1)
	ks_entry << u8(key_exchange.len >> 8)
	ks_entry << u8(key_exchange.len)
	ks_entry << key_exchange
	ks_ext := encode_extension(ext_key_share, ks_entry)!

	extensions_len := conn_test_versions_ext.len + ks_ext.len
	mut body := []u8{cap: 2 + server_random.len + 4 + 2 + extensions_len}
	body << u8(0x03)
	body << u8(0x03)
	body << server_random
	body << u8(0) // legacy_session_id_echo length = 0
	body << u8(cipher_suite_tls_aes_128_gcm_sha256 >> 8)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256)
	body << u8(0) // legacy_compression_method
	body << u8(extensions_len >> 8)
	body << u8(extensions_len)
	body << conn_test_versions_ext
	body << ks_ext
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

	extensions_len := conn_test_alpn_ext.len + tp_ext.len
	mut body := []u8{cap: 2 + extensions_len}
	body << u8(extensions_len >> 8)
	body << u8(extensions_len)
	body << conn_test_alpn_ext
	body << tp_ext
	return encode_handshake_message(.encrypted_extensions, body)!
}

// conn_test_build_fake_certificate builds a real Certificate message
// carrying one DER-encoded certificate with no per-entry extensions -- see
// tls13_handshake_test.v's build_fake_certificate (duplicated, not shared).
fn conn_test_build_fake_certificate(cert_der []u8) ![]u8 {
	// One certificate with a three-byte length and a two-byte empty extensions list.
	entry_len := 3 + cert_der.len + 2
	mut body := []u8{cap: 4 + entry_len}
	body << u8(0) // certificate_request_context length = 0
	body << u8(entry_len >> 16)
	body << u8(entry_len >> 8)
	body << u8(entry_len)
	body << u8(cert_der.len >> 16)
	body << u8(cert_der.len >> 8)
	body << u8(cert_der.len)
	body << cert_der
	body << u8(0)
	body << u8(0)
	framed := encode_handshake_message(.certificate, body)!
	msg, consumed := parse_handshake_message(framed)!
	if consumed != framed.len || msg.typ != .certificate {
		return error('expected exactly one Certificate message')
	}
	parsed := parse_certificate(msg.body)!
	if parsed.certificate_list.len != 1 || parsed.certificate_list[0].cert_data != cert_der {
		return error('expected the test certificate')
	}
	return framed
}

fn conn_test_build_fake_certificate_verify(algorithm u16, signature []u8) ![]u8 {
	mut body := []u8{cap: 4 + signature.len}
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
	header << u8(pn >> 8)
	header << u8(pn)
	protected := protect_packet(header, .long, pn, pn_length, payload, keys)!
	return QuicDatagram{
		bytes: protected
	}
}

// build_fake_one_rtt_packet mirrors build_fake_long_header_packet for a
// fake server's short-header (1-RTT) datagram.
fn build_fake_one_rtt_packet(dcid []u8, pn u64, payload []u8, keys QuicPacketProtectionKeys, key_phase bool) !QuicDatagram {
	pn_length := 2
	mut header := encode_short_header(dcid, false, 0, key_phase, u8(pn_length - 1))!
	header << u8(pn >> 8)
	header << u8(pn)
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
	_, offset := parse_short_header(datagram, dcid_len)!
	return conn_test_decrypt_frames(datagram, offset, .short, keys)
}

// conn_test_decrypt_frames opens one test packet with a known key generation.
fn conn_test_decrypt_frames(datagram []u8, offset int, form HeaderForm, keys QuicPacketProtectionKeys) ![]QuicFrame {
	// Only the header changes. Include the sample needed to unmask it and
	// let unprotect_header report a truncated sample.
	sample_end := offset + pn_max_length + header_protection_sample_size
	end := if sample_end < datagram.len { sample_end } else { datagram.len }
	mut prefix := datagram[..end].clone()
	pn_length := unprotect_header(mut prefix, offset, keys.hp, form)!
	mut truncated := u64(0)
	for i in 0 .. pn_length {
		truncated = (truncated << 8) | u64(prefix[offset + i])
	}
	full_pn := decode_packet_number(truncated, pn_length, none)!
	header_end := offset + pn_length
	payload := decrypt_packet_payload(keys, full_pn, prefix[..header_end], datagram[header_end..])!
	return parse_frames(payload)!
}

// Reassemble one encryption level from the single-packet datagrams emitted
// by dial and poll during this handshake.
fn conn_test_client_crypto(outgoing []QuicDatagram, level LongPacketType, secret []u8) ![]u8 {
	keys := derive_packet_protection_keys(secret)!
	mut stream := new_crypto_stream_reassembler()
	for datagram in outgoing {
		if datagram.bytes[0] & 0x80 == 0 {
			continue
		}
		header, offset := parse_long_header(datagram.bytes)!
		if header.typ != level {
			continue
		}
		for frame in conn_test_decrypt_frames(datagram.bytes, offset, .long, keys)! {
			if frame is CryptoFrame {
				stream.add(frame.offset, frame.data)!
			}
		}
	}
	return stream.data()
}

fn check_client_finished(outgoing []QuicDatagram, client_secret []u8, transcript_hash []u8) ! {
	framed := conn_test_client_crypto(outgoing, .handshake, client_secret)!
	msg, consumed := parse_handshake_message(framed)!
	assert consumed == framed.len
	assert msg.typ == .finished
	assert verify_finished(client_secret, transcript_hash, msg.body)!
}

struct ConnTestServer {
	secrets       HandshakeSecrets
	keys          QuicPacketProtectionKeys
	crypto_offset u64
mut:
	transcript []u8
}

// Stop after EncryptedExtensions so the early-close test can exercise
// the interval before application keys are installed.
fn conn_test_start_server(mut c QuicConn, initial_dg QuicDatagram, peer_params QuicTransportParameters, now u64) !ConnTestServer {
	assert initial_dg.bytes.len >= min_initial_datagram_size

	initial, _ := parse_long_header(initial_dg.bytes)!
	assert initial.typ == .initial
	initial_secrets := derive_initial_secrets(initial.dcid)!
	client_hello := conn_test_client_crypto([initial_dg], .initial, initial_secrets.client)!
	initial_server_keys := derive_packet_protection_keys(initial_secrets.server)!

	// --- Fake server: ECDHE key exchange against the real ClientHello dial() built ---
	server_pub, server_priv := ecdsa.generate_key(nid: .prime256v1)!
	defer {
		server_pub.free()
		server_priv.free()
	}
	server_ecdhe_public_bytes := server_pub.uncompressed_bytes()!
	client_key_exchange := conn_test_extract_client_hello_key_exchange(client_hello)!
	client_pub := ecdsa.PublicKey.from_uncompressed_bytes(client_key_exchange, nid: .prime256v1)!
	defer {
		client_pub.free()
	}
	server_shared_secret := server_priv.derive_shared_secret(client_pub)!
	server_hello_framed := conn_test_build_fake_server_hello(conn_server_random, server_ecdhe_public_bytes)!

	early_secret := derive_early_secret()!
	mut server_transcript := conn_test_concat_bytes(client_hello, server_hello_framed)
	ch_sh_hash := sha256.sum256(server_transcript)
	server_handshake_secrets := derive_handshake_secrets(early_secret, server_shared_secret, ch_sh_hash)!

	// --- Deliver ServerHello as a real, protected Initial packet ---
	sh_payload := encode_crypto_frame(0, server_hello_framed)!
	sh_datagram := build_fake_long_header_packet(.initial, initial.scid, conn_server_scid, 0, sh_payload, initial_server_keys)!
	result1 := c.poll(sh_datagram.bytes, now)!
	assert result1.events.len == 0
	assert c.handshake.state() == .wait_encrypted_extensions

	// --- Deliver EncryptedExtensions as a real, protected Handshake packet ---
	hs_keys_server := derive_packet_protection_keys(server_handshake_secrets.server_secret)!
	mut ee_params := peer_params
	ee_params.initial_source_connection_id = conn_server_scid
	ee_params.original_destination_connection_id = initial.dcid
	ee_framed := conn_test_build_fake_encrypted_extensions(ee_params)!
	ee_payload := encode_crypto_frame(0, ee_framed)!
	ee_datagram := build_fake_long_header_packet(.handshake, initial.scid, conn_server_scid, 0, ee_payload, hs_keys_server)!
	result2 := c.poll(ee_datagram.bytes, now + 10)!
	assert result2.events.len == 0
	assert c.handshake.state() == .wait_certificate

	server_transcript << ee_framed
	return ConnTestServer{
		secrets:       server_handshake_secrets
		keys:          hs_keys_server
		crypto_offset: u64(ee_framed.len)
		transcript:    server_transcript
	}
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
	mut c, done, now := drive_to_handshake_done(own_params, peer_params)!
	confirmed := c.poll(done.bytes, now)!
	assert confirmed.events.any(it.kind == .handshake_confirmed)
	assert c.state() == .established
	return c, conn_server_scid, now + 10
}

// Stop with the client's Finished in flight so tests can capture its PTO
// before delivering the server's protected HANDSHAKE_DONE.
fn drive_to_handshake_done(own_params QuicTransportParameters, peer_params QuicTransportParameters) !(&QuicConn, QuicDatagram, u64) {
	mut now := u64(1000)
	mut c, initial_dg := dial(DialParams{
		server_name:          'example.com'
		ca_bundle_pem:        conn_test_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: own_params
	}, now)!
	mut server := conn_test_start_server(mut c, initial_dg, peer_params, now)!
	now += 20

	// Install the self-signed fixture after recording Certificate, as a
	// successful trust check would. Each connection owns its chain.
	real_chain := mbedtls.build_certificate_chain([conn_test_cert_der])!
	c.handshake.accumulate(conn_test_cert_framed)
	c.handshake.verified_chain = &VerifiedCertificateChain{
		chain: real_chain
	}
	c.handshake.certificate_transcript_hash = c.handshake.transcript_hash()
	c.handshake.state = .wait_certificate_verify

	server.transcript << conn_test_cert_framed
	signed_content := certificate_verify_signed_content(.server, sha256.sum256(server.transcript))
	sig := conn_test_sign_certificate_verify(signed_content)!
	cv_framed := conn_test_build_fake_certificate_verify(sig_scheme_rsa_pss_rsae_sha256, sig)!
	cv_msg, _ := parse_handshake_message(cv_framed)!
	c.handshake.process_certificate_verify(cv_msg, cv_framed)!
	assert c.handshake.state() == .wait_finished

	// --- Deliver Finished as a real, protected Handshake packet ---
	server.transcript << cv_framed
	finished_verify_data := compute_finished_verify_data(server.secrets.server_secret, sha256.sum256(server.transcript))!
	finished_framed := encode_handshake_message(.finished, finished_verify_data)!
	finished_payload := encode_crypto_frame(server.crypto_offset, finished_framed)!
	finished_datagram := build_fake_long_header_packet(.handshake, c.scid, conn_server_scid, 1, finished_payload, server.keys)!
	result3 := c.poll(finished_datagram.bytes, now)!
	assert result3.events.len == 0
	assert c.handshake.state() == .connected
	now += 10

	server.transcript << finished_framed
	server_finished_hash := sha256.sum256(server.transcript)
	check_client_finished(result3.outgoing, server.secrets.client_secret, server_finished_hash)!

	// --- Fake server: prepare HANDSHAKE_DONE over a real 1-RTT packet ---
	server_app := derive_application_secrets(server.secrets.handshake_secret, server_finished_hash)!
	server_app_keys := derive_packet_protection_keys(server_app.server_secret)!
	// RFC 9001 §5.4.2: header protection sampling needs at least 4 bytes of
	// packet number plus a 16-byte sample after it -- a bare 1-byte
	// HANDSHAKE_DONE frame's resulting packet is 1 byte too short for that,
	// so pad with a few PADDING frames (0x00, RFC 9000 §19.1 -- legal
	// anywhere, silently ignored).
	mut hs_done_payload := [u8(frame_type_handshake_done)]
	hs_done_payload << [u8(0), 0, 0, 0]
	hs_done_datagram := build_fake_one_rtt_packet(c.scid, 0, hs_done_payload, server_app_keys, false)!
	return c, hs_done_datagram, now
}

// Check the padded Initial datagram from dial itself (RFC 9000 §14.1).
fn test_dial_and_key_discard_recovery() {
	mut c, dg := dial(DialParams{
		server_name:          'example.com'
		ca_bundle_pem:        conn_test_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: QuicTransportParameters{}
	}, u64(0))!
	defer {
		c.free()
		assert c.handshake.freed
		c.free()
	}
	assert dg.bytes.len >= min_initial_datagram_size
	assert c.state() == .handshaking
	assert c.negotiated_alpn() == none
	assert c.role() == .client
	assert c.congestion_control.bytes_in_flight > 0, 'the ClientHello is in flight'

	// Key discard clears the packet number space and resets recovery
	// (RFC 9001 §4.9, RFC 9002 §6.4 and Appendix A.11).
	assert c.loss_detection.timer_set_at == 0
	c.handshake_keys_client = c.initial_keys_client

	c.loss_detection.pto_count = 2
	c.initial_received.insert(0)
	c.initial_ack_eliciting_pending = true
	c.pending_initial_crypto = c.client_hello
	assert c.sent_frames(.initial).in_flight.len == 1
	c.discard_initial_keys(u64(10))
	assert c.initial_keys_discarded
	assert c.congestion_control.bytes_in_flight == 0
	assert c.loss_detection.initial.sent_packets.len == 0
	assert c.loss_detection.pto_count == 0
	assert c.loss_detection.timer_set_at == 10
	assert c.initial_received.is_empty()
	assert c.pn_spaces.initial.next_send_pn == 0
	assert !c.initial_ack_eliciting_pending
	assert c.pending_initial_crypto == none
	mut r := PollResult{}
	c.drain_outgoing(u64(20), mut r)!
	assert r.outgoing.len == 0, 'an Initial packet was sent after the Initial keys were discarded'

	check_discarded_frames(mut c, .initial, 20)!

	// Confirm with Handshake CRYPTO still in flight and more queued.
	resend_test_handshake(mut c, event_test_finished, 30)!
	resend_test_pings(mut c, .handshake, 3, 30)!
	assert c.pn_spaces.handshake.next_send_pn == 4
	assert c.sent_frames(.handshake).in_flight.len == 1
	c.handshake_received.insert(0)
	c.handshake_ack_eliciting_pending = true
	c.pending_handshake_crypto = [u8(1), 2, 3]
	mut result := PollResult{}
	c.on_handshake_confirmed(u64(7000), mut result)
	assert c.handshake_keys_discarded
	assert c.loss_detection.timer_set_at == 7000, 'the Handshake key discard did not reset the timer at 7000'
	assert c.handshake_received.is_empty()
	assert c.pn_spaces.handshake.next_send_pn == 0
	assert !c.handshake_ack_eliciting_pending
	assert c.pending_handshake_crypto == none
	c.drain_outgoing(u64(7010), mut result)!
	assert result.outgoing.len == 0, 'a Handshake packet was sent after the Handshake keys were discarded'
	assert c.congestion_control.bytes_in_flight == 0
	check_discarded_frames(mut c, .handshake, 7010)!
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
// gap, the fixture records Certificate and installs its chain directly.
// The handshake verifies CertificateVerify against that chain. ServerHello,
// EncryptedExtensions, Finished, and
// HANDSHAKE_DONE all go through the REAL wire path (dial()/poll()), since
// those four are exactly where conn.v's own key-derivation/promotion/
// discard and event-reporting logic lives.
fn test_full_handshake_reaches_confirmed_over_fake_transport() {
	mut c, server_initial_scid, now := drive_to_established(QuicTransportParameters{}, QuicTransportParameters{})!
	defer {
		c.handshake.free()
	}
	assert c.handshake_completion_is_complete()
	assert c.negotiated_alpn()? == 'h3'
	assert c.app_write_keys != none
	assert c.app_read_keys != none
	assert c.initial_keys_discarded
	assert c.handshake_keys_discarded

	// The fake server never acknowledges the Initial or Handshake packets.
	// After confirmation only 1-RTT packets can count as in flight (RFC 9002 §6.4).
	assert c.loss_detection.initial.sent_packets.len == 0
	assert c.loss_detection.handshake.sent_packets.len == 0
	assert c.congestion_control.bytes_in_flight == ack_test_in_flight_bytes(c.loss_detection.application_data)

	// Confirmation ends anti-deadlock probing even without a Handshake ACK.
	assert c.handshake_completion.is_confirmed()
	assert !c.handshake_ack_received
	assert c.unvalidated_probe_space() == none

	check_discarded_packet_spaces(mut c, server_initial_scid, now)!

	// A repeated HANDSHAKE_DONE must leave probing disabled and preserve
	// loss detection without discarding the Handshake space again.
	c.loss_detection.pto_count = 3
	before := c.loss_detection.timer_set_at
	mut r := PollResult{}
	c.dispatch_one_rtt_frame(QuicFrame(HandshakeDoneFrame{}), now + 1000, mut r)!
	assert c.loss_detection.pto_count == 3, 'a repeated HANDSHAKE_DONE reset pto_count'
	assert c.loss_detection.timer_set_at == before
	assert c.unvalidated_probe_space() == none

	// Check NEW_TOKEN last because the empty token closes the connection.
	check_new_token_after_confirmation(mut c, now + 1000)!
}

// RFC 9000 §19.7 allows ignoring NEW_TOKEN but requires a FRAME_ENCODING_ERROR
// for an empty token.
fn check_new_token_after_confirmation(mut c QuicConn, now u64) ! {
	pn := conn_test_next_app_pn(c)
	valid := cid_test_send(mut c, [u8(0x07), 4, 1, 2, 3, 4], now)!
	assert cid_test_close_code(valid) == none, valid.events.str()
	assert c.state == .established
	assert conn_test_next_app_pn(c) == pn + 1

	empty := cid_test_send(mut c, [u8(0x07), 0], now)!
	assert (cid_test_close_code(empty) or { u64(0) }) == 0x07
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

// Check a client-initiated round trip over the fake transport, then track
// receive status on independent streams over the same connection.
fn check_stream_round_trip_and_receive_status(mut c QuicConn, dcid_len int, start u64) !u64 {
	mut now := start
	stream_id := c.open_stream(true)!
	assert stream_id == 0 // first client-initiated bidi stream id, RFC 9000 §2.1

	c.write_stream(stream_id, conn_client_message, true)!
	result := c.poll(none, now)!
	// Neither the local write nor the server's reply on this stream should
	// trigger peer_stream_opened.
	assert result.events.len == 0, result.events.str()
	assert result.outgoing.len > 0
	now += 10

	write_keys := c.app_write_keys or { panic('unreachable: established asserts this') }
	frames := conn_test_decrypt_one_rtt(result.outgoing[0].bytes, dcid_len, write_keys)!
	mut found_stream_frame := false
	for f in frames {
		if f is StreamFrame {
			assert f.stream_id == stream_id
			assert f.offset == 0
			assert f.data == conn_client_message
			assert f.fin
			found_stream_frame = true
		}
	}
	assert found_stream_frame

	// --- Fake server replies with STREAM data on the same bidi stream ---
	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_app_keys := read_keys.current_keys
	reply_frame := encode_stream_frame(stream_id, 0, conn_server_message, true, true)!
	reply_datagram := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), reply_frame, server_app_keys, false)!
	result2 := c.poll(reply_datagram.bytes, now)!
	assert result2.events.len == 0, result2.events.str()

	got := c.read_stream(stream_id)!
	assert got == conn_server_message
	// A second read before any new data arrives returns nothing new.
	assert c.read_stream(stream_id)!.len == 0

	now += 10
	check_stream_recv_status(mut c, now)!

	// Clear earlier frames so the probe can only repeat the send-only stream.
	resend_test_ack(mut c, .application_data, 0, ack_test_largest_sent_pn(c), now)
	assert c.app_sent_frames.in_flight.len == 0
	check_local_unidirectional_stream_recovery(mut c, now)!
	return now + 1
}

// test_stream_limits_block_opening_and_queued_writes drives
// open_stream() into RFC 9000 §4.6's peer-imposed limit (advertised as 0
// bidi streams here), confirms it errors and queues STREAMS_BLOCKED (RFC
// 9000 §19.14) rather than silently failing, then confirms a MAX_STREAMS
// frame from the peer unblocks it.
fn test_stream_limits_block_opening_and_queued_writes() {
	mut peer := generous_transport_params()
	peer.initial_max_streams_bidi = 0
	peer.initial_max_streams_uni = 0
	// The sixth stream sends "hello", leaving 23 bytes for two 12-byte writes.
	peer.initial_max_stream_data_bidi_remote = 11
	peer.initial_max_data = 5 + 23
	mut c, _, mut now := drive_to_established(generous_transport_params(), peer)!
	defer {
		c.handshake.free()
	}

	c.open_stream(true) or { assert err.msg().contains('STREAM_LIMIT') }
	blocked := c.poll(none, now)!
	assert event_test_frames(mut c, .application_data, blocked)! == ['STREAMS_BLOCKED bidirectional 0']
	resend_test_ack(mut c, .application_data, 0, ack_test_largest_sent_pn(c), now)

	// Use every newly granted bidirectional stream. The unidirectional
	// limit stays at zero.
	now += 10
	raised := cid_test_send(mut c, encode_max_streams_frame(.bidirectional, 5)!, now)!
	assert raised.events.len == 0
	for i in 0 .. 5 {
		id := c.open_stream(true)!
		assert id == u64(i * 4)
	}

	// Both directions report their current limits in one poll. Losing
	// that packet must cause both notices to be sent again.
	c.open_stream(true) or { assert err.msg().contains('STREAM_LIMIT') }
	c.open_stream(false) or { assert err.msg().contains('STREAM_LIMIT') }
	sent := event_test_frames(mut c, .application_data, c.poll(none, now)!)!
	assert sent == ['STREAMS_BLOCKED bidirectional 5', 'STREAMS_BLOCKED unidirectional 0']
	last := ack_test_largest_sent_pn(c)
	resend_test_pings(mut c, .application_data, 3, now)!
	resend_test_ack(mut c, .application_data, last + 1, last + 3, now)
	resent := c.poll(none, now)!
	assert event_test_frames(mut c, .application_data, resent)! == sent

	// Grant a sixth bidirectional stream before the queued probe. Only the
	// unidirectional notice remains relevant, and new data moves the deadline.
	original := resent.next_timeout or { panic('missing blocked stream PTO') }

	later := now + (original - now) / 2
	cid_test_send(mut c, encode_max_streams_frame(.bidirectional, 6)!, later)!
	stream, id := stream_test_send(mut c, 'STREAM', later)!
	assert id == 20
	deadline := c.compute_next_timeout() or { panic('missing stream PTO') }
	assert deadline > original
	stale := c.process_timeouts(original)!
	assert stale.outgoing.len == 0
	assert stale.next_timeout or { 0 } == deadline
	assert c.loss_detection.pto_count == 0

	due := c.process_timeouts(deadline)!
	assert event_test_frames(mut c, .application_data, due)! == [sent[1]]
	assert c.loss_detection.pto_count == 1
	backoff := due.next_timeout or { panic('missing backed-off PTO') }

	// Once both directions are unblocked, the stream data is oldest.
	opened := cid_test_send(mut c, encode_max_streams_frame(.unidirectional, 1)!, deadline + 1)!
	assert opened.next_timeout == due.next_timeout
	next := c.process_timeouts(backoff)!
	assert event_test_frames(mut c, .application_data, next)! == [stream]

	// Use the first two streams opened above after clearing the probe.
	cleared := stream_test_clear_probe(mut c, backoff)!
	assert c.conn_send_window.available() == 23
	check_queued_write_waits_for_both_windows(mut c, 0, 4, cleared)!

	// Exhausting send credit must not prevent receiving on the peer's
	// first stream. Only data beyond its reset final size is rejected.
	assert c.conn_send_window.available() == 0
	assert c.conn_recv_window.received == 0
	extra := encode_stream_frame(1, 8, conn_bytes('x'), false, true)!
	check_reset_final_size_conflict(mut c, 1, extra, cleared + 1)!
}

// close() defers sending until the next poll. A later PING must elicit
// the same close frame without moving the original closing deadline.
fn check_local_close(mut c QuicConn, dcid_len int, now u64) !u64 {
	c.close(42, 'bye')
	assert c.state() == .established // deferred -- nothing happens synchronously

	result := c.poll(none, now)!
	assert c.state() == .closing
	assert result.outgoing.len == 1
	assert c.sent_close_payload != none
	deadline := c.closing_deadline or { return error('missing closing deadline') }
	assert result.next_timeout or { 0 } == deadline

	write_keys := c.app_write_keys or { panic('unreachable: established asserts this') }
	frames := conn_test_decrypt_one_rtt(result.outgoing[0].bytes, dcid_len, write_keys)!
	first := single_close_frame(frames)!
	assert first.error_code == 42
	assert first.is_application_error
	assert first.reason == 'bye'

	// At 1-RTT the retransmission retains the application code and reason.
	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	ping := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), ack_test_ping, read_keys.current_keys, read_keys.current_phase_bit())!
	retry := c.poll(ping.bytes, now + 10)!
	assert c.state() == .closing
	assert retry.events.len == 0
	assert retry.outgoing.len == 1
	resent := conn_test_decrypt_one_rtt(retry.outgoing[0].bytes, dcid_len, write_keys)!
	assert single_close_frame(resent)! == first
	assert retry.next_timeout == result.next_timeout
	assert c.closing_deadline or { 0 } == deadline
	return deadline
}

fn initial_test_connection() !(&QuicConn, QuicPacketProtectionKeys, QuicPacketProtectionKeys, u64) {
	now := u64(1000)
	mut c, initial_dg := dial(DialParams{
		server_name:          'example.com'
		ca_bundle_pem:        conn_test_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: QuicTransportParameters{}
	}, now)!
	initial, _ := parse_long_header(initial_dg.bytes)!
	secrets := derive_initial_secrets(initial.dcid)!
	client_keys := derive_packet_protection_keys(secrets.client)!
	server_keys := derive_packet_protection_keys(secrets.server)!
	assert c.app_write_keys == none
	return c, client_keys, server_keys, now
}

fn check_close_event(result PollResult, expected_code u64, reason string) ! {
	assert result.events.len == 1
	assert result.events[0].kind == .connection_closed
	code := result.events[0].error_code or { return error('missing close error code') }
	assert code == expected_code
	assert result.events[0].reason == reason
}

// poll processes incoming packets before it acts on a deferred close.
// Only the peer's error should be reported when both arrive on the same poll.
fn check_pending_close_race(mut c QuicConn, level LongPacketType, server_keys QuicPacketProtectionKeys, pn u64, now u64) ! {
	assert c.app_write_keys == none
	c.close(99, 'local shutdown')
	assert c.pending_close != none
	assert c.state() == .handshaking
	peer_close := encode_connection_close_frame(false, 7, 0, 'peer shutdown')!
	packet := build_fake_long_header_packet(level, c.scid, conn_server_scid, pn, peer_close, server_keys)!
	result := c.poll(packet.bytes, now)!
	assert c.state() == .draining
	assert c.pending_close == none
	assert result.outgoing.len == 0
	check_close_event(result, 7, 'peer shutdown')!
}

// Idle expiry takes precedence over a local close queued since the last poll.
fn test_idle_timeout_discards_pending_close() {
	mut c, _ := dial(DialParams{
		server_name:          'example.com'
		ca_bundle_pem:        conn_test_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: QuicTransportParameters{
			max_idle_timeout: 1000
		}
	}, u64(0))!
	defer {
		c.handshake.free()
	}
	window := u64(1000 * time.millisecond)
	assert c.idle_timeout_deadline() or { 0 } == window

	// The Initial probe is due just before idle expiry (RFC 9000 §10.1).
	probe_time := window - 1
	early := c.process_timeouts(probe_time)!
	assert c.state() == .handshaking
	assert !early.events.any(it.kind == .connection_closed)
	assert early.outgoing.len == 1

	// Sending the probe restarts the idle timer.
	deadline := probe_time + window
	assert c.idle_timeout_deadline() or { 0 } == deadline
	before := c.poll(none, deadline - 1)!
	assert c.state() == .handshaking
	assert before.next_timeout or { 0 } == deadline
	c.close(99, 'local shutdown')
	assert c.pending_close != none

	expired := c.process_timeouts(deadline)!
	assert c.state() == .closed
	assert expired.outgoing.len == 0
	assert expired.next_timeout == none
	assert expired.events.len == 1
	assert expired.events[0].kind == .connection_closed
	assert expired.events[0].reason == 'idle timeout'
	assert expired.events[0].error_code == none
	assert c.pending_close == none
	assert c.closing_deadline == none
	assert c.compute_next_timeout() == none
}

// Even with Initial probes in flight, idle expiry must clear the cached
// close before the three-PTO closing period ends.
fn check_idle_timeout_discards_cached_close(mut c QuicConn, now u64) ! {
	assert c.congestion_control.bytes_in_flight > 0
	c.own_max_idle_timeout_ms = 1
	c.close(99, 'local shutdown')
	sent := c.poll(none, now)!
	assert c.state() == .closing
	assert c.sent_close_payload != none
	idle := sent.next_timeout or { panic('missing idle timeout') }
	closing := c.closing_deadline or { panic('missing closing deadline') }
	assert now < idle
	assert idle < closing
	assert c.idle_timeout_deadline() or { 0 } == idle

	expired := c.process_timeouts(idle)!
	assert c.state() == .closed
	assert expired.outgoing.len == 0
	assert expired.events.len == 1
	assert expired.events[0].reason == 'idle timeout'
	assert c.sent_close_payload == none
	assert c.closing_deadline == none
	assert c.compute_next_timeout() == none
}

fn test_process_timeouts_sends_pending_close_once_and_prioritizes_idle_expiry() {
	mut c, client_keys, _, now := initial_test_connection()!
	defer {
		c.handshake.free()
	}
	c.own_max_idle_timeout_ms = 60_000
	timeout := c.compute_next_timeout() or { panic('missing Initial timeout') }
	assert timeout > now
	c.close(99, 'local shutdown')
	result := c.process_timeouts(timeout)!
	assert c.state() == .closing
	check_close_event(result, 99, 'local shutdown')!
	frame := early_close_frame(result, .initial, client_keys)!
	assert !frame.is_application_error
	assert frame.reason == ''

	again := c.poll(none, timeout + 1)!
	assert again.outgoing.len == 0
	assert again.events.len == 0
	assert again.next_timeout == result.next_timeout

	// A late wakeup can pass both deadlines. The earlier closing deadline
	// schedules the wakeup, but process_timeouts checks idle expiry first.
	closing := c.closing_deadline or { panic('missing closing deadline') }
	idle := c.idle_timeout_deadline() or { panic('missing idle deadline') }
	assert closing < idle
	assert again.next_timeout or { 0 } == closing

	expired := c.process_timeouts(idle)!
	assert c.state() == .closed
	assert expired.events.len == 1
	assert expired.events[0].kind == .connection_closed
	assert expired.events[0].reason == 'idle timeout'
	assert expired.outgoing.len == 0
	assert expired.next_timeout == none
}

// RFC 9000 §10.2.3 requires a transport CONNECTION_CLOSE with an empty
// reason in Initial and Handshake packets. The local event still reports
// the application error and its reason.
fn check_early_close(mut c QuicConn, level LongPacketType, client_keys QuicPacketProtectionKeys, server_keys QuicPacketProtectionKeys, pn u64, now u64) ! {
	assert c.app_write_keys == none
	reason := 'application-level reason that must not leak'
	c.close(99, reason)
	result := c.poll(none, now)!
	assert c.state() == .closing
	check_close_event(result, 99, reason)!

	first := early_close_frame(result, level, client_keys)!
	assert !first.is_application_error
	assert first.reason == ''

	deadline := result.next_timeout or { return error('missing closing deadline') }
	check_repeated_close_ignored(mut c, now + 1, result.next_timeout)!

	// A PING while closing should elicit one copy of the same transport close.
	ping := build_fake_long_header_packet(level, c.scid, conn_server_scid, pn, ack_test_ping, server_keys)!
	retry := c.poll(ping.bytes, now + 10)!
	assert c.state() == .closing
	assert retry.events.len == 0
	resent := early_close_frame(retry, level, client_keys)!
	assert resent == first

	// A peer close stops retransmissions immediately, including for the
	// packet that moves the connection into draining.
	peer_close := encode_connection_close_frame(false, 7, 0, '')!
	reply := build_fake_long_header_packet(level, c.scid, conn_server_scid, pn + 1, peer_close, server_keys)!
	draining := c.poll(reply.bytes, now + 20)!
	assert c.state() == .draining
	assert draining.outgoing.len == 0
	assert draining.next_timeout == result.next_timeout
	check_repeated_close_ignored(mut c, now + 21, draining.next_timeout)!

	late_ping := build_fake_long_header_packet(level, c.scid, conn_server_scid, pn + 2, ack_test_ping, server_keys)!
	late := c.poll(late_ping.bytes, now + 30)!
	assert late.outgoing.len == 0
	assert late.next_timeout == result.next_timeout

	expired := c.process_timeouts(deadline)!
	assert c.state() == .closed
	assert expired.outgoing.len == 0
	assert expired.next_timeout == none
	check_repeated_close_ignored(mut c, deadline + 1, none)!
}

// A second close must not queue work, change the shutdown state or restart the timer.
fn check_repeated_close_ignored(mut c QuicConn, now u64, deadline ?u64) ! {
	state := c.state()
	c.close(42, 'second shutdown')
	assert c.state() == state
	assert c.pending_close == none
	result := c.poll(none, now)!
	assert c.state() == state
	assert result.events.len == 0
	assert result.outgoing.len == 0
	assert result.next_timeout == deadline
}

fn early_close_frame(result PollResult, level LongPacketType, keys QuicPacketProtectionKeys) !ConnectionCloseFrame {
	assert result.outgoing.len == 1
	packet := result.outgoing[0].bytes
	header, offset := parse_long_header(packet)!
	assert header.typ == level
	frames := conn_test_decrypt_frames(packet, offset, .long, keys)!
	return single_close_frame(frames)
}

fn single_close_frame(frames []QuicFrame) !ConnectionCloseFrame {
	mut close_frame := ?ConnectionCloseFrame(none)
	for frame in frames {
		if frame is ConnectionCloseFrame {
			assert close_frame == none
			close_frame = frame
		}
	}
	return close_frame or { return error('missing CONNECTION_CLOSE') }
}

// RFC 9000 §18.2 requires decoding ACK Delay with the peer's exponent.
// A wire value of 5 means 20.48 ms with exponent 12 and 0.04 ms with
// the default exponent of 3, yielding distinct smoothed RTTs.
fn check_peer_ack_delay_exponent(mut c QuicConn, now u64) {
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

// check_client_follows_server_initiated_key_update covers RFC 9001 §6.2:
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
fn check_client_follows_server_initiated_key_update(mut c QuicConn, dcid_len int, now u64) ! {
	// Queue lost frames so the same poll must send both the ACK and
	// retransmissions under the new keys.
	mut want := stream_test_lose_all(mut c, now, 0)!
	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_gen0_secret := read_keys.current_secret
	server_gen0_hp := read_keys.current_keys.hp

	// Simulate the SERVER initiating a key update: derive its next-generation
	// secret/keys via RFC 9001 §6.1's own derivation and send a packet using
	// them with the toggled Key Phase bit.
	server_gen1_secret := derive_updated_secret(server_gen0_secret)!
	server_gen1_keys := derive_updated_packet_protection_keys(server_gen1_secret, server_gen0_hp)!

	incoming := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), ack_test_ping, server_gen1_keys, true)!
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
	frames := conn_test_decrypt_one_rtt(result.outgoing[0].bytes, dcid_len, write_keys)!
	mut found_ack := false
	for f in frames {
		if f is AckFrame {
			found_ack = true
		}
	}
	assert found_ack

	mut resent := event_test_frames(mut c, .application_data, result)!
	want.sort()
	resent.sort()
	assert resent == want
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
	mut c, server_initial_scid, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}

	// Close and retransmit the close under the updated keys.
	check_client_follows_server_initiated_key_update(mut c, server_initial_scid.len, now)!
	deadline := check_local_close(mut c, server_initial_scid.len, now)!
	// Receive the peer close halfway through the original closing period, after the PING.
	halfway := now + (deadline - now) / 2
	assert halfway > now + 10
	check_peer_close(mut c, halfway, deadline, 'server done too')!
}

fn check_peer_close(mut c QuicConn, now u64, deadline u64, reason string) ! {
	read_keys := c.app_read_keys or { return error('missing 1-RTT read keys') }
	server_app_keys := read_keys.current_keys
	cc_frame := encode_connection_close_frame(false, 7, 0, reason)!
	incoming := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), cc_frame, server_app_keys, read_keys.current_phase_bit())!
	draining := c.poll(incoming.bytes, now)!
	assert c.state() == .draining
	assert c.sent_close_payload == none
	assert draining.outgoing.len == 0
	check_close_event(draining, 7, reason)!

	// The event loop must see the same deadline that the connection tracks.
	stored := c.closing_deadline or { return error('missing draining deadline') }
	advertised := draining.next_timeout or { return error('missing draining timeout') }
	assert stored == deadline
	assert advertised == deadline
	assert c.poll(none, now)!.outgoing.len == 0
	assert c.process_timeouts(now)!.outgoing.len == 0

	// A new packet during draining must neither elicit a close nor delay expiry.
	ping := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), ack_test_ping, server_app_keys, read_keys.current_phase_bit())!
	late := c.poll(ping.bytes, now + 1)!
	assert late.outgoing.len == 0
	assert late.events.len == 0
	assert late.next_timeout == draining.next_timeout
	before := c.process_timeouts(deadline - 1)!
	assert c.state() == .draining
	assert before.outgoing.len == 0
	assert before.events.len == 0
	assert before.next_timeout == draining.next_timeout

	expired := c.process_timeouts(deadline)!
	assert c.state() == .closed
	assert expired.outgoing.len == 0
	assert expired.events.len == 1
	assert expired.events[0].kind == .connection_closed
	assert expired.next_timeout == none
	assert c.closing_deadline == none
	assert c.compute_next_timeout() == none
}

// Regression for PR #28083. The wire timeout is in milliseconds, while
// packet timestamps and absolute deadlines are in nanoseconds.
fn test_peer_ack_delay_exponent_and_idle_timeout() {
	mut own_params := generous_transport_params()
	own_params.max_idle_timeout = 5000 // milliseconds, per RFC 9000 §18.2's wire format
	mut peer_params := generous_transport_params()
	peer_params.ack_delay_exponent = 12
	peer_params.max_idle_timeout = 5000
	mut c, _, mut now := drive_to_established(own_params, peer_params)!
	defer {
		c.handshake.free()
	}

	window := u64(5_000_000_000)
	original := c.idle_timeout_deadline() or { panic('missing initial idle deadline') }
	assert original == c.idle_timeout.last_reset? + window

	// Updating the RTT estimate alone must leave the idle deadline intact.
	check_peer_ack_delay_exponent(mut c, now)
	assert c.idle_timeout_deadline()? == original

	// Process the packet directly so an ACK sent by poll() cannot mask
	// a missing receive-side timer reset (RFC 9000 §10.1).
	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_app_keys := read_keys.current_keys
	stream_frame := encode_stream_frame(1, 0, conn_bytes('keepalive'), false, false)!
	incoming := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), stream_frame, server_app_keys, false)!

	now += 1_000_000_000
	mut result := PollResult{}
	c.process_one_rtt_packet(incoming.bytes, now, mut result)!
	assert c.idle_timeout.last_reset? == now
	deadline := c.idle_timeout_deadline() or { panic('missing updated idle deadline') }
	assert deadline == now + window
	assert deadline > original

	expired := c.process_timeouts(deadline)!
	assert c.state() == .closed
	assert expired.events.len == 1
	assert expired.events[0].kind == .connection_closed
	assert expired.events[0].reason == 'idle timeout'
	assert expired.outgoing.len == 0
	assert expired.next_timeout == none
}

// RFC 9000 §19.7 requires a server to reject NEW_TOKEN.
fn check_server_rejects_new_token(mut c QuicConn) {
	mut result := PollResult{}
	c.dispatch_one_rtt_frame(NewTokenFrame{
		token: [u8(1), 2, 3]
	}, u64(10), mut result) or {
		assert err.code() == 0x0a, err.msg()
		assert result.events.len == 0
		return
	}
	assert false, 'expected PROTOCOL_VIOLATION for NEW_TOKEN'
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
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	assert c.unvalidated_probe_space()? == .initial
	// A server never waits for its own address to be validated.
	c.role = .server
	assert c.unvalidated_probe_space() == none, 'a server armed the anti-deadlock timer'
	check_server_rejects_new_token(mut c)
	check_server_rejects_handshake_done(mut c)

	c.role = .client
	check_unvalidated_client_probe_space(mut c)?
}

fn check_server_rejects_handshake_done(mut c QuicConn) {
	mut result := PollResult{}
	c.dispatch_one_rtt_frame(HandshakeDoneFrame{}, u64(10), mut result) or {
		assert err.msg().contains('PROTOCOL_VIOLATION')
		assert !c.handshake_completion.handshake_done_received
		assert result.events.len == 0
		return
	}
	assert false, 'expected dispatch_one_rtt_frame to reject HANDSHAKE_DONE when role is server'
}

// RFC 9001 §4.9 requires dropping packets in both discarded spaces. The
// key material remains available after discard (PR #28083), so check that
// neither packet repopulates its space's receive history.
fn check_discarded_packet_spaces(mut c QuicConn, server_initial_scid []u8, now u64) ! {
	// Padded PINGs allow header protection sampling and avoid unrelated
	// TLS errors that could cause a CRYPTO frame to be rejected.
	stale_initial := build_fake_long_header_packet(.initial, c.scid, server_initial_scid, 5, ack_test_ping, c.initial_keys_server)!
	initial_result := c.poll(stale_initial.bytes, now)!
	assert initial_result.events.len == 0
	assert c.initial_received.is_empty()

	assert c.handshake_keys_discarded
	hs_keys_server := c.handshake_keys_server or {
		panic('unreachable: discard does not clear this')
	}

	stale_handshake := build_fake_long_header_packet(.handshake, c.scid, server_initial_scid, 6, ack_test_ping, hs_keys_server)!
	handshake_result := c.poll(stale_handshake.bytes, now)!
	assert handshake_result.events.len == 0
	assert c.handshake_received.is_empty()
}

// check_wrong_destination_cid_rejected_on_long_header is a regression test for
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
fn check_wrong_destination_cid_rejected_on_long_header(mut c QuicConn) ! {
	assert c.peer_scid.len == 0

	// A bare PING frame (harmless no-op) rather than a CRYPTO frame with
	// arbitrary content -- garbage handshake-message bytes would ALSO get
	// rejected by the TLS layer as an unexpected/malformed message,
	// producing a false pass/fail signal unrelated to the DCID check.
	wrong_dcid := [u8(0xde), 0xad, 0xbe, 0xef]
	forged_datagram := build_fake_long_header_packet(.initial, wrong_dcid, conn_forged_scid, 0, ack_test_ping, c.initial_keys_server)!
	result := c.poll(forged_datagram.bytes, u64(5))!
	assert result.events.len == 0
	assert c.peer_scid.len == 0
	assert c.handshake.state() == .wait_server_hello
}

// Use a fresh packet number so duplicate detection cannot mask a wrong DCID.
fn check_wrong_destination_cid_rejected_on_short_header(mut c QuicConn, pn u64, now u64) ! {
	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_app_keys := read_keys.current_keys
	// Short headers don't self-describe their DCID length (the receiver
	// supplies it from its own connection state, c.scid.len) -- unlike the
	// long-header test above, this MUST be the same length as c.scid or
	// the parse itself is corrupted (a length mismatch, not a content
	// mismatch), which would fail for an unrelated reason.
	wrong_dcid := []u8{len: c.scid.len, init: 0xde}
	stream_frame := encode_stream_frame(1, 0, conn_bytes('forged'), false, false)!
	forged_datagram := build_fake_one_rtt_packet(wrong_dcid, pn, stream_frame, server_app_keys, false)!
	result := c.poll(forged_datagram.bytes, now)!
	assert result.events.len == 0
	assert c.streams.len() == 0
}

// test_long_header_connection_ids_and_duplicate_packets is a regression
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
fn test_long_header_connection_ids_and_duplicate_packets() {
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

	check_wrong_destination_cid_rejected_on_long_header(mut c)!
	assert c.pn_spaces.initial.largest_received == none

	real_server_scid := conn_server_scid
	// This test uses the Handshake keys installed by the client. The fake
	// server only needs a valid key share, so use the uncompressed P-256 generator.
	server_ecdhe_public_bytes := hex.decode('04' +
		'6b17d1f2e12c4247f8bce6e563a440f277037d812deb33a0f4a13945d898c296' +
		'4fe342e2fe1a7f9b8ee7eb4a7c0f9e162bce33576b315ececbb6406837bf51f5')!
	client_key_exchange := conn_test_extract_client_hello_key_exchange(c.client_hello)!
	client_pub := ecdsa.PublicKey.from_uncompressed_bytes(client_key_exchange, nid: .prime256v1)!
	defer {
		client_pub.free()
	}
	server_hello_framed := conn_test_build_fake_server_hello(conn_server_random, server_ecdhe_public_bytes)!
	sh_payload := encode_crypto_frame(0, server_hello_framed)!
	sh_datagram := build_fake_long_header_packet(.initial, c.scid, real_server_scid, 0, sh_payload, c.initial_keys_server)!
	result1 := c.poll(sh_datagram.bytes, u64(10))!
	assert result1.events.len == 0
	assert c.peer_scid == real_server_scid
	assert !c.initial_keys_discarded

	// Forged SECOND Initial packet: correct dcid (=c.scid, so it passes the
	// separate destination-CID check), but a DIFFERENT scid than the one
	// just established above.
	forged_datagram := build_fake_long_header_packet(.initial, c.scid, conn_forged_scid, 1, ack_test_ping, c.initial_keys_server)!
	result2 := c.poll(forged_datagram.bytes, u64(20))!
	assert result2.events.len == 0
	assert c.peer_scid == real_server_scid
	// pn_spaces.initial's largest_received is the direct signal: it stays at 0
	// (the first legit packet) if the forged pn=1 packet was correctly
	// rejected, or advances to 1 if it was wrongly processed.
	largest_received := c.pn_spaces.initial.largest_received or { u64(999) }
	assert largest_received == 0

	// The rejected packet did not consume Initial packet number 1.
	initial := build_fake_long_header_packet(.initial, c.scid, real_server_scid, 1, ack_test_ping,
		c.initial_keys_server)!
	check_duplicate_ping(mut c, initial, 30)!
	assert c.pn_spaces.initial.largest_received? == 1

	// Handshake packet number 0 is independent of Initial packet number 0.
	hs_keys := c.handshake_keys_server or { panic('the ServerHello installs Handshake keys') }
	handshake := build_fake_long_header_packet(.handshake, c.scid, real_server_scid, 0,
		ack_test_ping, hs_keys)!
	check_duplicate_ping(mut c, handshake, 50)!

	// The replay left packet 1 available for a peer close before 1-RTT.
	check_pending_close_race(mut c, .handshake, hs_keys, 1, 70)!
}

// A duplicate packet must not elicit another ACK or restart the idle timer
// (RFC 9000 §12.3 and §10.1).
fn check_duplicate_ping(mut c QuicConn, datagram QuicDatagram, now u64) ! {
	first := c.poll(datagram.bytes, now)!
	assert first.outgoing.len == 1, 'the PING is acknowledged'
	replay := c.poll(datagram.bytes, now + 10)!
	assert replay.outgoing.len == 0, 'a duplicate packet was processed again'
	assert (c.idle_timeout.last_reset or { return error('missing idle timer') }) == now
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
	mut own := generous_transport_params()
	own.initial_max_stream_data_uni = 1000
	mut c, server_initial_scid, mut now := drive_to_established(own, generous_transport_params())!
	defer {
		c.handshake.free()
	}

	// A misaddressed packet must neither open stream 1 nor consume the
	// packet number of the correctly addressed packet opening stream 9.
	pn := conn_test_next_app_pn(c)
	check_wrong_destination_cid_rejected_on_short_header(mut c, pn, now)!
	assert conn_test_next_app_pn(c) == pn

	// Server-initiated bidi stream ids are 1, 5, 9, ... (base 1, step 4).
	// Referencing id=9 directly auto-creates siblings 1 and 5 with NO
	// flow-control windows under the pre-fix code.
	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_app_keys := read_keys.current_keys
	stream_frame := encode_stream_frame(9, 0, conn_bytes('from server on stream 9'), true, true)!
	incoming := build_fake_one_rtt_packet(c.scid, pn, stream_frame, server_app_keys, false)!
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
	sibling_data := conn_bytes('sibling data')
	c.write_stream(1, sibling_data, true)!
	result2 := c.poll(none, now)!
	write_keys := c.app_write_keys or { panic('unreachable: established asserts this') }
	mut found_sibling_stream_frame := false
	for dg in result2.outgoing {
		frames := conn_test_decrypt_one_rtt(dg.bytes, server_initial_scid.len, write_keys)!
		for f in frames {
			if f is StreamFrame {
				if f.stream_id == 1 {
					assert f.data == sibling_data
					assert f.fin
					found_sibling_stream_frame = true
				}
			}
		}
	}
	assert found_sibling_stream_frame

	// Stream 5 already exists, but only its first directly addressed frame
	// should announce it. Retransmitting that frame must not announce it again.
	low_frame := encode_stream_frame(5, 0, conn_bytes('low'), true, true)!
	opened := cid_test_send(mut c, low_frame, now + 10)!
	assert opened.events.len == 1, opened.events.str()
	assert opened.events[0].kind == .peer_stream_opened
	assert opened.events[0].stream_id? == u64(5)
	repeated := cid_test_send(mut c, low_frame, now + 20)!
	assert repeated.events.len == 0, repeated.events.str()
	assert c.state == .established

	now = check_stream_round_trip_and_receive_status(mut c, server_initial_scid.len, now + 30)!

	// Our FIN closed only the send side of stream 1. The peer can reset
	// the receive side, but a second reset cannot change its final size.
	conflict := encode_reset_stream_frame(1, 7, 9)!
	check_reset_final_size_conflict(mut c, 1, conflict, now)!
}

// -----------------------------------------------------------------------
// Phase 12a: stream_recv_status()
// -----------------------------------------------------------------------

fn check_stream_recv_status(mut c QuicConn, now u64) ! {
	// The sibling-stream check already opened server streams 1, 5 and 9.
	fin_id := u64(13)
	reset_id := u64(17)
	assert c.stream_recv_status(fin_id) == none
	assert c.stream_recv_status(reset_id) == none

	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	server_app_keys := read_keys.current_keys

	// Stream 13: open (a non-FIN STREAM frame -- data arrived, no terminal
	// condition yet) -> fin_received via a later FIN-carrying STREAM frame.
	mid_frame := encode_stream_frame(fin_id, 0, conn_bytes('partial'), false, true)!
	mid_datagram := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), mid_frame, server_app_keys, false)!
	c.poll(mid_datagram.bytes, now)!
	open_status := c.stream_recv_status(fin_id) or { panic('expected a status for a known stream') }
	assert open_status.state == .open
	assert open_status.reset_error == none

	fin_frame := encode_stream_frame(fin_id, u64('partial'.len), conn_bytes('complete'), true, true)!
	fin_datagram := build_fake_one_rtt_packet(c.scid, conn_test_next_app_pn(c), fin_frame, server_app_keys, false)!
	c.poll(fin_datagram.bytes, now)!
	fin_status := c.stream_recv_status(fin_id) or { panic('expected a status for a known stream') }
	assert fin_status.state == .fin_received
	assert fin_status.reset_error == none

	// Stream 17: open -> reset_received via a bare RESET_STREAM, no prior
	// STREAM frame at all.
	reset_frame := encode_reset_stream_frame(reset_id, 99, 0)!
	// RESET_STREAM must announce the stream even without a prior STREAM frame.
	reset := cid_test_send(mut c, reset_frame, now)!
	assert reset.events.len == 1, reset.events.str()
	assert reset.events[0].kind == .peer_stream_opened
	assert (reset.events[0].stream_id or { return error('missing stream ID') }) == reset_id
	reset_status := c.stream_recv_status(reset_id) or { panic('expected a status for a known stream') }
	assert reset_status.state == .reset_received
	assert (reset_status.reset_error or { return error('missing reset error') }) == u64(99)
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

// RFC 9000 §13.2.3-13.2.4: an ACK range keeps appearing in ACK frames until
// the peer acknowledges a packet that carried it; then packets at or below
// that ACK's Largest Acknowledged stop being acknowledged.
fn test_one_rtt_ack_ranges_duplicate_packets_and_cid_retransmission() {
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
	stream_data := conn_bytes('x')
	for _ in 0 .. 3 {
		c.write_stream(stream_id, stream_data, false)!
		c.poll(none, now)!
	}
	// The fixture's HANDSHAKE_DONE was packet 0, so these are 1 and 2.
	assert conn_test_next_app_pn(c) == 1
	// Retransmitting NEW_CONNECTION_ID in a new packet must be accepted
	// and acknowledged without adding the same ID twice.
	original := build_fake_one_rtt_packet(c.scid, 1, cid_test_original_frame, keys, false)!
	r1 := c.poll(original.bytes, now)!
	assert cid_test_close_code(r1) == none
	assert r1.outgoing.len == 1
	assert 1 in c.peer_cids
	first_carrier := ack_test_largest_sent_pn(c)
	r2 := cid_test_send(mut c, cid_test_original_frame, now)!
	assert cid_test_close_code(r2) == none, 'identical retransmission must be accepted'
	assert c.peer_cids.len == 2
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
	late := c.poll(original.bytes, now)!
	assert late.outgoing.len == 0, 'a packet at or below the floor was processed'

	third_carrier := ack_test_largest_sent_pn(c)
	assert third_carrier > second_carrier
	check_duplicate_one_rtt_packet(mut c, third_carrier, now)!

	// Forgetting the ACK range must not permit reusing sequence 1 for
	// a different connection ID (RFC 9000 §19.15).
	conflict := cid_test_new_connection_id(1, 0, []u8{len: 4, init: 6}, cid_test_token(5))
	rejected := cid_test_send(mut c, conflict, now + 1_000_001)!
	assert cid_test_close_code(rejected)? == 0x0a
}

// RFC 9000 §12.3 also requires dropping duplicates still in the ACK range.
fn check_duplicate_one_rtt_packet(mut c QuicConn, carrier u64, now u64) ! {
	// An ACK-only packet must not trigger a reply (RFC 9000 §13.2.1).
	// Its packet number still belongs in the next ACK triggered by a PING.
	ack_pn := conn_test_next_app_pn(c)
	ack_only := encode_ack_frame([AckRange{
		smallest: carrier
		largest:  carrier
	}], 0, none)!
	quiet := cid_test_send(mut c, ack_only, now)!
	assert quiet.outgoing.len == 0
	assert !c.app_ack_eliciting_pending

	read_keys := c.app_read_keys or { panic('unreachable: established asserts this') }
	ping_pn := conn_test_next_app_pn(c)
	assert ping_pn == ack_pn + 1
	datagram := build_fake_one_rtt_packet(c.scid, ping_pn, ack_test_ping, read_keys.current_keys, false)!
	first := c.poll(datagram.bytes, now)!
	assert first.outgoing.len == 1
	ack := ack_test_sent_ack(c, first.outgoing[0])!
	assert ack.ranges == [AckRange{
		smallest: ack_pn
		largest:  ping_pn
	}]

	reset_at := c.idle_timeout.last_reset
	replay := c.poll(datagram.bytes, now + 1_000_000)!
	assert replay.outgoing.len == 0, 'a duplicate packet was processed again'
	assert !c.app_ack_eliciting_pending
	// RFC 9000 §10.1 restarts the idle timer only for a packet processed
	// successfully; a discarded duplicate must not keep the connection alive.
	assert c.idle_timeout.last_reset == reset_at, 'a duplicate restarted the idle timer'
}

// --- NEW_CONNECTION_ID / RETIRE_CONNECTION_ID / PATH_* / NEW_TOKEN (client role) ---
// Frames are built from raw bytes so these tests do not depend on the
// encoders under test.

fn cid_test_append_varint(mut buf []u8, v u64) {
	if v <= 0x3f {
		buf << u8(v)
	} else {
		buf << (encode_varint(v) or { panic(err) })
	}
}

fn cid_test_new_connection_id(seq u64, retire_prior_to u64, cid []u8, token []u8) []u8 {
	// The fixtures normally use one-byte sequence numbers.
	mut b := []u8{cap: 4 + cid.len + token.len}
	b << u8(0x18)
	cid_test_append_varint(mut b, seq)
	cid_test_append_varint(mut b, retire_prior_to)
	b << u8(cid.len)
	b << cid
	b << token
	return b
}

const cid_test_path_challenge = [u8(0x1a), 1, 2, 3, 4, 5, 6, 7, 8]
const cid_test_original_id = [u8(5), 5, 5, 5]
const cid_test_original_frame = cid_test_new_connection_id(1, 0, cid_test_original_id, cid_test_token(5))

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

// cid_test_check_path_response checks the echo and padding on the same datagram.
fn cid_test_check_path_response(c &QuicConn, packets []QuicDatagram, expected []u8) ! {
	keys := c.app_write_keys or { return error('no application write keys') }
	mut responses := 0
	for packet in packets {
		for f in conn_test_decrypt_one_rtt(packet.bytes, c.dcid.len, keys)! {
			if f is PathResponseFrame {
				assert f.data == expected
				assert packet.bytes.len >= 1200
				responses++
			}
		}
	}
	assert responses == 1
}

// RFC 9000 §19.15: an increased Retire Prior To retires the connection ID in
// use, so the client switches to the new one and sends RETIRE_CONNECTION_ID.
fn test_retire_prior_to_switches_dcid_and_retires_late_ids() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	new_cid := []u8{len: 8, init: 7}
	token := cid_test_token(9)

	// An empty preferred_address ID must leave sequence 1 unused.
	c.handshake.peer_transport_parameters.preferred_address = PreferredAddress{
		connection_id:         []u8{}
		stateless_reset_token: cid_test_token(0x15)
	}
	offered := cid_test_send(mut c, cid_test_new_connection_id(2, 0, new_cid, token), now)!
	assert cid_test_close_code(offered) == none, offered.events.str()
	assert 1 !in c.peer_cids, 'a zero-length preferred_address connection ID was tracked'
	assert 2 in c.peer_cids
	assert c.dcid_sequence == 0

	// Repeat the offer with a higher Retire Prior To to switch to sequence 2.
	result := cid_test_send(mut c, cid_test_new_connection_id(2, 2, new_cid, token), now)!
	assert cid_test_close_code(result) == none, result.events.str()
	assert c.dcid == new_cid
	retire_test_check(c, result.outgoing, [u64(0)], 0)!

	// Sequence 1 arrives after the switch to 2, below Retire Prior To.
	retired := []u8{len: 4, init: 4}
	late := cid_test_send(mut c, cid_test_new_connection_id(1, 0, retired, cid_test_token(7)),
		now)!
	assert cid_test_close_code(late) == none, late.events.str()
	assert c.dcid == new_cid
	assert 1 !in c.peer_cids, 'an already-retired connection ID was added'
	retire_test_check(c, late.outgoing, [u64(1)], 0)!

	// The reset token supplied with the new destination ID is now active.
	mut reset := []u8{len: 30, cap: 31 + token.len, init: u8(index * 13 + 1)}
	reset.prepend(u8(0x40))
	reset << token
	closed := c.poll(reset, now)!
	assert closed.events.any(it.kind == .connection_closed), 'stateless reset with the new token was not recognized'
	assert c.state == .draining
}

// Changing only the stateless reset token of a known connection ID is
// a protocol violation, even on a retransmission (RFC 9000 §19.15).
fn check_conflicting_reset_token(mut c QuicConn, now u64) ! {
	assert c.dcid_sequence == 1
	spare := cid_test_new_connection_id(2, 1, cid_test_original_id, cid_test_token(5))
	accepted := cid_test_send(mut c, spare, now)!
	assert cid_test_close_code(accepted) == none
	assert 2 in c.peer_cids
	conflict := cid_test_new_connection_id(2, 1, cid_test_original_id, cid_test_token(6))
	rejected := cid_test_send(mut c, conflict, now)!
	assert (cid_test_close_code(rejected) or { u64(0) }) == 0x0a
}

// RFC 9000 §8.2.2: a PATH_CHALLENGE MUST be answered with a PATH_RESPONSE
// carrying the same 8 bytes; an unsolicited PATH_RESPONSE is ignored.
fn check_path_challenge_and_unsolicited_response(mut c QuicConn, now u64) ! {
	mut path_frame := [u8(0x1a), 1, 2, 3, 4, 5, 6, 7, 8]
	result := cid_test_send(mut c, path_frame, now)!
	assert cid_test_close_code(result) == none, result.events.str()
	cid_test_check_path_response(c, result.outgoing, path_frame[1..])!

	path_frame[0] = 0x1b // unsolicited PATH_RESPONSE
	r2 := cid_test_send(mut c, path_frame, now)!
	assert cid_test_close_code(r2) == none
	retire_test_check(c, r2.outgoing, []u64{}, 0)!
	assert c.state == .established

	// A second challenge must get its own padded echo exactly once.
	// The following PING must not trigger another copy.
	challenge := [u8(0x1a), 8, 7, 6, 5, 4, 3, 2, 1]
	reply := cid_test_send(mut c, challenge, now)!
	cid_test_check_path_response(c, reply.outgoing, challenge[1..])!
	ping := cid_test_send(mut c, ack_test_ping, now)!
	assert cid_test_close_code(ping) == none
	retire_test_check(c, ping.outgoing, []u64{}, 0)!
	assert c.state == .established
}

// RFC 9000 §19.16: this endpoint only ever issued connection ID sequence 0
// (and it is the DCID of the carrying packet), so any RETIRE_CONNECTION_ID
// from the peer is a PROTOCOL_VIOLATION.
fn check_invalid_peer_retirement(mut c QuicConn, seq u64, now u64) ! {
	assert c.state == .established
	result := cid_test_send(mut c, encode_retire_connection_id_frame(seq)!, now)!
	assert (cid_test_close_code(result) or { u64(0) }) == 0x0a, 'sequence ${seq}'
}

// A peer that keeps rotating connection IDs must not grow this connection's
// stateless reset tokens: a retired connection ID's token is dropped (RFC 9000
// §10.3.1 only checks tokens of active connection IDs). The peer acknowledges
// each RETIRE_CONNECTION_ID, as a real one does: retirements it leaves
// unacknowledged are limited (test_unacknowledged_retirements_are_limited).
fn test_connection_id_rotation_and_reuse_with_short_packet_numbers() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	// Force one-byte packet numbers. Even a two-byte RETIRE_CONNECTION_ID
	// must leave enough bytes for header protection sampling (RFC 9001 §5.4.2).
	c.pn_spaces.application_data.largest_acked_by_peer = c.pn_spaces.application_data.next_send_pn

	// All 39 sequence numbers fit in a one-byte varint. Reuse the same
	// NEW_CONNECTION_ID frame, retiring every earlier ID on each rotation.
	mut frame := []u8{len: 4 + 8 + 16}
	frame[0] = 0x18
	frame[3] = 8 // connection ID length
	for i in 1 .. 40 {
		frame[1] = u8(i) // sequence number
		frame[2] = u8(i) // retire prior to
		for j in 0 .. 8 {
			frame[4 + j] = u8(i)
		}
		for j in 0 .. 16 {
			frame[12 + j] = u8(j) ^ u8(i)
		}
		result := cid_test_send(mut c, frame, now)!
		assert cid_test_close_code(result) == none, 'rotation ${i}: ${result.events}'
		assert c.dcid == frame[4..12]
		retire_test_check(c, result.outgoing, [u64(i - 1)], 0)!
		assert c.dcid_sequence == u64(i)
		assert c.peer_cids.len == 1
		assert c.stateless_reset.known_tokens.len <= 2, 'too many tokens after rotation ${i}'
		pn := ack_test_largest_sent_pn(c)
		resend_test_ack(mut c, .application_data, pn, pn, now)
	}

	// Keep sequence 39 active and add a spare. Repeating that spare under
	// a different sequence number is a PROTOCOL_VIOLATION (RFC 9000 §19.15).
	spare := cid_test_new_connection_id(40, 39, cid_test_original_id, cid_test_token(40))
	accepted := cid_test_send(mut c, spare, now)!
	assert cid_test_close_code(accepted) == none
	assert 40 in c.peer_cids
	assert c.dcid_sequence == 39
	reused := cid_test_new_connection_id(41, 39, cid_test_original_id, cid_test_token(41))
	rejected := cid_test_send(mut c, reused, now)!
	assert cid_test_close_code(rejected)? == 0x0a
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
	additional := []u8{len: 4, init: 2}
	result := cid_test_send(mut c, cid_test_new_connection_id(2, 0, additional, cid_test_token(0x11)),
		now)!
	assert (cid_test_close_code(result) or { u64(0) }) == 0x09
}

// RFC 9000 §19.15: Retire Prior To above 1 retires the preferred_address
// connection ID (sequence 1) too.
fn test_preferred_address_retirement_and_advertised_cid_limit() {
	peer := cid_test_params_with_preferred_address([u8(0xbb), 0xbb, 0xbb, 0xbb], cid_test_token(0x12))
	mut own := generous_transport_params()
	own.active_connection_id_limit = 4
	mut c, _, now := drive_to_established(own, peer)!
	defer {
		c.handshake.free()
	}
	next := []u8{len: 4, init: 3}
	result := cid_test_send(mut c, cid_test_new_connection_id(2, 2, next, cid_test_token(0x13)),
		now)!
	assert cid_test_close_code(result) == none, result.events.str()
	assert c.dcid == next
	retire_test_check(c, result.outgoing, [u64(0), 1], 0)!
	assert c.peer_cids.len == 1

	// Fill the advertised limit of four in one packet. Only sequence 2 is
	// still active, and the preferred address must not be seeded again.
	mut payload := []u8{}
	for seq in 3 .. 6 {
		payload << cid_test_new_connection_id(u64(seq), 2, []u8{len: 4, init: u8(seq + 1)},
			cid_test_token(u8(0x11 + seq)))
	}
	later := cid_test_send(mut c, payload, now)!
	assert cid_test_close_code(later) == none, later.events.str()
	assert 1 !in c.peer_cids, 'the retired preferred_address connection ID came back'
	assert c.peer_cids.len == 4

	// A fifth active ID exceeds the limit.
	over := cid_test_send(mut c, cid_test_new_connection_id(6, 2, []u8{len: 4, init: 7},
		cid_test_token(0x17)), now)!
	assert cid_test_close_code(over)? == 0x09
}

// RFC 9000 §19.15: with the active set full, an increased Retire Prior To
// retires first and only then adds, so it stays within the limit; the new
// DCID is the lowest remaining one.
fn test_retire_prior_to_at_cid_limit_and_on_repeated_sequence() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	// Offering a spare ID fills the default limit without switching IDs.
	old_dcid := c.dcid.clone()
	one := []u8{len: 8, init: 9}
	accepted := cid_test_send(mut c, cid_test_new_connection_id(1, 0, one, cid_test_token(1)), now)!
	assert cid_test_close_code(accepted) == none, accepted.events.str()
	assert c.state == .established
	assert c.dcid == old_dcid
	assert c.peer_cids.len == 2

	two := []u8{len: 4, init: 2}
	token := cid_test_token(0x21)
	result := cid_test_send(mut c, cid_test_new_connection_id(2, 1, two, token), now)!
	assert cid_test_close_code(result) == none, result.events.str()
	assert c.largest_retire_prior_to == 1
	assert c.peer_cids.len == 2
	assert c.dcid == one
	retire_test_check(c, result.outgoing, [u64(0)], 0)!
	ping := cid_test_send(mut c, ack_test_ping, now)!
	retire_test_check(c, ping.outgoing, []u64{}, 0)!

	// Repeating sequence 2 with the same ID and token must still apply
	// the increased Retire Prior To (RFC 9000 §5.1.2, vlang/v#31596).
	repeated := cid_test_send(mut c, cid_test_new_connection_id(2, 2, two, token), now)!
	assert cid_test_close_code(repeated) == none, repeated.events.str()
	assert c.largest_retire_prior_to == 2
	assert c.peer_cids.len == 1
	assert c.dcid == two, 'still sending to the retired sequence 1'
	retire_test_check(c, repeated.outgoing, [u64(1)], 0)!

	// Sequence 2 is still active. In one packet, sequence 3 fills the default
	// limit and sequence 4 triggers CONNECTION_ID_LIMIT_ERROR (RFC 9000 §5.1.1).
	mut extra := cid_test_new_connection_id(3, 2, []u8{len: 4, init: 3}, cid_test_token(3))
	extra << cid_test_new_connection_id(4, 2, []u8{len: 4, init: 4}, cid_test_token(4))
	over_limit := cid_test_send(mut c, extra, now)!
	assert 3 in c.peer_cids
	assert cid_test_close_code(over_limit)? == 0x09
}

// RFC 9000 §19.15: NEW_CONNECTION_ID while sending with a zero-length DCID is
// PROTOCOL_VIOLATION.
fn check_new_connection_id_with_zero_length_dcid_is_protocol_violation(mut c QuicConn) ! {
	c.dcid = []u8{}
	mut result := PollResult{}
	c.dispatch_one_rtt_frame(NewConnectionIdFrame{
		sequence_number:       1
		connection_id:         [u8(1), 2, 3, 4]
		stateless_reset_token: cid_test_token(0x30)
	}, u64(10), mut result) or {
		assert err.code() == 0x0a, err.msg()
		assert c.dcid.len == 0
		assert !c.peer_cids_seeded
		assert c.peer_cids.len == 0
		assert c.pending_retire_cids.len == 0
		check_closing_deadline_after_protocol_violation(mut c, err.msg())!
		return
	}
	assert false, 'expected PROTOCOL_VIOLATION'
}

// retire_test_check checks retirements in wire order and counts PATH_RESPONSE
// frames while decrypting each datagram once.
fn retire_test_check(c &QuicConn, packets []QuicDatagram, expected []u64, expected_responses int) ! {
	keys := c.app_write_keys or { return error('no application write keys') }
	mut retired := 0
	mut responses := 0
	for packet in packets {
		for f in conn_test_decrypt_one_rtt(packet.bytes, c.dcid.len, keys)! {
			if f is RetireConnectionIdFrame {
				assert retired < expected.len, 'unexpected retirement ${f.sequence_number}'
				assert f.sequence_number == expected[retired], 'retirement ${retired}'
				retired++
			} else if f is PathResponseFrame {
				responses++
			}
		}
	}
	assert retired == expected.len
	assert responses == expected_responses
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

// retire_test_rotate replaces sequence seq with its successor and sends
// a PATH_CHALLENGE alongside it. Return the packet number for both replies.
fn retire_test_rotate(mut c QuicConn, seq u64, now u64) !u64 {
	cid := []u8{len: 4, init: u8(0xb1 + seq)}
	mut payload := cid_test_new_connection_id(seq + 1, seq + 1, cid, cid_test_token(u8(0x51 + seq)))
	payload << cid_test_path_challenge
	result := cid_test_send(mut c, payload, now)!
	assert cid_test_close_code(result) == none, result.events.str()
	retire_test_check(c, result.outgoing, [seq], 1)!
	return ack_test_largest_sent_pn(c)
}

// RFC 9000 §13.3: "Information about the connection IDs retired by a
// RETIRE_CONNECTION_ID frame is sent in a new RETIRE_CONNECTION_ID frame if
// the packet containing it is lost", while PATH_RESPONSE is never resent.
// Here the loss is found by packet threshold (RFC 9002 §6.1.1) when the peer
// acknowledges three later packets. Found by maintainer review on
// vlang/v#31596.
fn check_retirement_packet_threshold(mut c QuicConn, seq u64, now u64) ! {
	carrier := retire_test_rotate(mut c, seq, now)!
	// Three ACK-only packets from the client, after the carrier.
	for _ in 0 .. 3 {
		cid_test_send(mut c, ack_test_ping, now)!
	}
	after := ack_test_largest_sent_pn(c)
	assert after >= carrier + 3
	lost := retire_test_ack(mut c, carrier + 1, after, now)!
	retire_test_check(c, lost.outgoing, [seq], 0)!
	resend := ack_test_largest_sent_pn(c)
	assert resend > after

	// The copy is acknowledged: nothing more is sent for this ID, on the
	// next packet or after any timer.
	acked := retire_test_ack(mut c, resend, resend, now)!
	retire_test_check(c, acked.outgoing, []u64{}, 0)!
	assert c.app_sent_frames.in_flight.len == 0, 'an acknowledged retirement is still tracked'
	assert u64(0) !in c.retiring, 'the acknowledged copy did not end the retirement'
	quiet := cid_test_send(mut c, ack_test_ping, now)!
	retire_test_check(c, quiet.outgoing, []u64{}, 0)!
	later := now + 5 * u64(time.second)
	timed := c.process_timeouts(later)!
	retire_test_check(c, timed.outgoing, []u64{}, 0)!

	// A PTO probe must repeat only the new retirement, without the
	// acknowledged retirement or the accompanying PATH_RESPONSE.
	next := retire_test_rotate(mut c, seq + 1, later)!
	mut probe := PollResult{}
	c.send_pto_probe(.application_data, later, mut probe)!
	assert probe.outgoing.len == 1
	retire_test_check(c, probe.outgoing, [seq + 1], 0)!
	probe_pn := ack_test_largest_sent_pn(c)
	assert probe_pn > next
	assert retire_test_recorded(c, probe_pn)! == [seq + 1]

	// The peer issued this sequence number. We never issued it ourselves.
	assert c.dcid_sequence == seq + 2
	check_invalid_peer_retirement(mut c, seq + 2, later)!
}

fn test_path_responses_and_retirement_recovery() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}

	check_path_challenge_and_unsolicited_response(mut c, now)!
	ack_control_test_packets(mut c, now)

	check_single_retirement_packet(mut c, now)!
	ack_control_test_packets(mut c, now)

	check_lost_retirement_before_new_stream_data(mut c, now)!
	ack_control_test_packets(mut c, now)

	check_split_retirement_packets(mut c, now)!
	ack_control_test_packets(mut c, now)

	check_lost_retirement_packets(mut c, now)!

	// The peer cannot retire the destination ID of the carrying packet.
	check_invalid_peer_retirement(mut c, 0, now)!
}

fn ack_control_test_packets(mut c QuicConn, now u64) {
	resend_test_ack(mut c, .application_data, 0, ack_test_largest_sent_pn(c), now)
	assert c.app_sent_frames.in_flight.len == 0
	assert c.app_sent_frames.lost.len == 0
	assert c.pending_path_responses.len == 0
	assert c.pending_retire_cids.len == 0
}

// Two retirements and two PATH_RESPONSEs owed at once go out in one packet,
// and that packet records exactly the two retired sequence numbers.
fn check_single_retirement_packet(mut c QuicConn, now u64) ! {
	// Sequence 1 arrives below Retire Prior To 2, so sequences 0 and 1 are
	// both retired.
	mut payload := cid_test_new_connection_id(1, 0, []u8{len: 4, init: 0xc1}, cid_test_token(0x61))
	payload << cid_test_new_connection_id(2, 2, []u8{len: 4, init: 0xc2}, cid_test_token(0x62))
	for d in [u8(1), 2]! {
		payload << u8(0x1a)
		payload << []u8{len: 8, init: d}
	}
	result := cid_test_send(mut c, payload, now)!
	assert cid_test_close_code(result) == none, result.events.str()
	carrier := ack_test_largest_sent_pn(c)
	assert result.outgoing.len > 0
	retire_test_check(c, result.outgoing[result.outgoing.len - 1..], [u64(0), 1], 2)!
	assert retire_test_recorded(c, carrier)! == [u64(0), 1]
}

// Lose the retirement of the active ID from the single-packet check.
// Its retransmission must precede new stream data.
fn check_lost_retirement_before_new_stream_data(mut c QuicConn, now u64) ! {
	pn := retire_test_rotate(mut c, 2, now)!
	event_test_lose(mut c, .application_data, pn, now)!
	stream_id := c.open_stream(true)!
	c.write_stream(stream_id, conn_bytes('new'), true)!
	result := c.poll(none, now)!
	assert event_test_frames(mut c, .application_data, result)! == ['RETIRE 2',
		'STREAM ${stream_id} 0 new true']
}

// retire_test_recorded returns the sequence numbers of the
// RETIRE_CONNECTION_ID frames recorded for 1-RTT packet `pn`.
fn retire_test_recorded(c &QuicConn, pn u64) ![]u64 {
	frames := c.app_sent_frames.in_flight[pn] or { return []u64{} }
	mut seqs := []u64{cap: frames.len}
	for sent in frames {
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
fn check_sent_frames_are_tracked_per_space(mut c QuicConn) {
	pn := c.pn_spaces.initial.next_send_pn
	for space in event_test_spaces {
		mut sent := c.sent_frames(space)
		assert sent.in_flight.len == 0
		assert sent.lost.len == 0
		sent.record(pn, [&SentFrame{
			bytes: [u8(space)]
		}])
	}
	for space in event_test_spaces {
		frames := c.sent_frames(space).oldest_unacked()
		assert frames.len == 1
		assert frames[0].bytes == [u8(space)]
	}
	packet := [SentPacketInfo{
		packet_number: pn
	}]
	c.sent_frames(.handshake).on_acked(packet)
	assert c.sent_frames(.handshake).oldest_unacked().len == 0
	assert c.sent_frames(.initial).oldest_unacked().len == 1
	assert c.sent_frames(.application_data).oldest_unacked().len == 1

	c.sent_frames(.initial).on_lost(packet)
	assert c.sent_frames(.initial).oldest_unacked().len == 0
	assert c.sent_frames(.initial).take_lost().len == 1
	assert c.sent_frames(.handshake).take_lost().len == 0
	assert c.sent_frames(.application_data).take_lost().len == 0
	assert c.sent_frames(.application_data).oldest_unacked().len == 1
}

// A drain too large for one packet records under each packet number only the
// retirements that packet carries.
fn check_split_retirement_packets(mut c QuicConn, now u64) ! {
	seqs := []u64{len: 600, init: u64(100 + index)}
	c.pending_retire_cids = seqs.clone()
	c.pending_path_responses = [[u8(1), 2, 3, 4, 5, 6, 7, 8]]
	before := c.pn_spaces.application_data.next_send_pn
	mut result := PollResult{}
	c.drain_pending_cid_and_path_frames(now, mut result)!
	sent := int(c.pn_spaces.application_data.next_send_pn - before)
	// Each retirement has a one-byte type and a two-byte sequence number (100..699).
	// The trailing PATH_RESPONSE fits alongside the remaining retirements.
	fit := max_control_frame_payload / 3
	assert sent == 2
	assert result.outgoing.len == sent
	first := retire_test_recorded(c, before)!
	second := retire_test_recorded(c, before + 1)!
	assert first == seqs[..fit]
	assert second == seqs[fit..]
}

// Acknowledge just the packet after the retirement to arm time-threshold
// loss detection without reaching the packet threshold (RFC 9002 §6.1.2).
fn retire_test_arm_loss_timer(mut c QuicConn, seq u64, now u64) !(u64, u64, u64) {
	carrier := retire_test_rotate(mut c, seq, now)!
	cid_test_send(mut c, ack_test_ping, now)!
	next := ack_test_largest_sent_pn(c)
	assert next > carrier
	gap := retire_test_ack(mut c, next, next, now)!
	deadline := gap.next_timeout or { panic('missing loss deadline') }
	assert deadline > now
	assert c.loss_detection.application_data.loss_time == gap.next_timeout
	assert carrier in c.loss_detection.application_data.sent_packets
	retire_test_check(c, gap.outgoing, []u64{}, 0)!
	return carrier, next, deadline
}

fn test_retirement_loss_by_timer_and_packet_threshold() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	// Retire three successive IDs on one connection. A late ACK cancels
	// the first timer, then the second fires exactly at its deadline.
	cancelled := retire_test_cancel_loss_timer(mut c, now)!
	carrier, _, deadline := retire_test_arm_loss_timer(mut c, 1, cancelled + 1)!
	armed := c.loss_detection.timer_set_at
	early := c.process_timeouts(deadline - 1)!
	assert early.outgoing.len == 0
	assert early.next_timeout or { 0 } == deadline
	assert c.loss_detection.timer_set_at == armed
	assert carrier in c.loss_detection.application_data.sent_packets

	due := c.process_timeouts(deadline)!
	retire_test_check(c, due.outgoing, [u64(1)], 0)!
	assert carrier !in c.loss_detection.application_data.sent_packets
	assert c.loss_detection.pto_count == 0
	assert due.next_timeout or { 0 } > deadline

	duplicate := c.process_timeouts(deadline)!
	assert duplicate.outgoing.len == 0
	assert duplicate.next_timeout == due.next_timeout
	assert c.loss_detection.pto_count == 0

	// Acknowledge the retransmission before testing a delayed callback.
	later := deadline + 1
	retire_test_ack(mut c, 0, ack_test_largest_sent_pn(c), later)!
	_, _, last_deadline := retire_test_arm_loss_timer(mut c, 2, later)!
	delayed := later + 2 * u64(time.second)
	assert delayed > last_deadline
	timed := c.process_timeouts(delayed)!
	retire_test_check(c, timed.outgoing, [u64(2)], 0)!

	// Clear the delayed retransmission before retiring IDs 3 and 4.
	cleared := retire_test_ack(mut c, 0, ack_test_largest_sent_pn(c), delayed + 1)!
	assert cleared.next_timeout == none
	assert c.app_sent_frames.in_flight.len == 0
	assert c.loss_detection.pto_count == 0
	check_retirement_packet_threshold(mut c, 3, delayed + 2)!
}

// A reordered ACK can clear a time-threshold loss before its callback runs.
// The stale callback must neither resend the retirement nor fire a probe.
fn retire_test_cancel_loss_timer(mut c QuicConn, now u64) !u64 {
	carrier, next, deadline := retire_test_arm_loss_timer(mut c, 0, now)!

	// Cover earlier ACK-only packets too, so no other loss remains pending.
	acked := retire_test_ack(mut c, 0, next, deadline - 1)!
	assert c.loss_detection.application_data.loss_time == none
	assert carrier !in c.loss_detection.application_data.sent_packets
	assert c.state == .established
	reset := c.loss_detection.timer_set_at
	stale := c.process_timeouts(deadline)!
	assert stale.outgoing.len == 0
	assert stale.next_timeout == acked.next_timeout
	assert c.loss_detection.timer_set_at == reset
	assert c.loss_detection.pto_count == 0
	return deadline
}

// resend_test_crypto returns the CRYPTO frames in an Initial or Handshake
// datagram the client sent, decrypted with the client's own `keys`.
// build_test_hello_retry_request_with_cookie builds a cookie-only HRR
// (RFC 8446 §4.1.4), the shape that keeps the client's key share.
fn build_test_hello_retry_request_with_cookie(cookie []u8) ![]u8 {
	mut body := []u8{}
	body << u8(0x03)
	body << u8(0x03)
	body << hello_retry_request_random[..].clone()
	body << u8(0)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256 >> 8)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256)
	body << u8(0)
	mut ext := []u8{}
	mut sv := []u8{}
	sv << u8(tls_version_1_3 >> 8)
	sv << u8(tls_version_1_3)
	ext << encode_extension(ext_supported_versions, sv)!
	mut ck := []u8{}
	ck << u8(cookie.len >> 8)
	ck << u8(cookie.len)
	ck << cookie
	ext << encode_extension(ext_cookie, ck)!
	body << u8(ext.len >> 8)
	body << u8(ext.len)
	body << ext
	return encode_handshake_message(.server_hello, body)!
}

// After a HelloRetryRequest the client sends ClientHello2 on the Initial
// CRYPTO stream at the next offset, not at zero.
fn test_hello_retry_request_queues_client_hello2_at_the_next_crypto_offset() {
	mut c := resend_test_dial()!
	defer {
		c.handshake.free()
	}
	ch1_len := u64(c.client_hello.len)
	hrr := build_test_hello_retry_request_with_cookie('retry-cookie'.bytes())!
	hrr_msg, _ := parse_handshake_message(hrr)!
	c.dispatch_handshake_message(hrr_msg, hrr)!
	mut result := PollResult{}
	c.drain_outgoing(u64(1000), mut result)!
	assert result.outgoing.len == 1
	mut crypto := []CryptoFrame{}
	for frame in resend_test_frames(result.outgoing[0], c.initial_keys_client)! {
		if frame is CryptoFrame {
			crypto << frame
		}
	}
	assert crypto.len == 1
	assert crypto[0].offset == ch1_len
}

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
	_, offset := parse_long_header(datagram.bytes)!
	return conn_test_decrypt_frames(datagram.bytes, offset, .long, keys)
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
// its Handshake CRYPTO stream, reassembling whatever number of packets the
// bounded CRYPTO chunking produces.
fn resend_test_handshake(mut c QuicConn, data []u8, now u64) !QuicPacketProtectionKeys {
	keys := c.initial_keys_client
	c.handshake_keys_client = keys
	c.pending_handshake_crypto = data.clone()
	sent := c.poll(none, now)!
	mut reassembled := []u8{}
	for datagram in sent.outgoing {
		for frame in resend_test_crypto(datagram, keys)! {
			reassembled << frame.data
		}
	}
	assert reassembled == data
	return keys
}

// A Handshake CRYPTO message larger than one packet is split into bounded
// CRYPTO frames that keep consecutive offsets, and every piece is recorded
// for retransmission.
fn test_large_handshake_crypto_is_split_into_bounded_packets() {
	mut c := resend_test_dial()!
	defer {
		c.handshake.free()
	}
	keys := c.initial_keys_client
	c.handshake_keys_client = keys
	data := []u8{len: max_crypto_frame_data * 2 + 5, init: 0x5a}
	c.pending_handshake_crypto = data.clone()
	sent := c.poll(none, u64(1000))!
	assert sent.outgoing.len == 3
	mut reassembled := []u8{}
	for datagram in sent.outgoing {
		frames := resend_test_crypto(datagram, keys)!
		assert frames.len == 1
		// Independent of max_crypto_frame_data: the whole encoded frame
		// (type + up to 8-byte offset + 2-byte length) must fit the packet
		// payload bound.
		assert frames[0].data.len + 11 <= max_control_frame_payload
		assert frames[0].offset == u64(reassembled.len)
		reassembled << frames[0].data
	}
	assert reassembled == data
	assert c.handshake_crypto_send_offset == u64(data.len)
	assert c.pending_handshake_crypto == none
}

const event_test_finished = 'fin'.bytes()
const event_test_finished_frame = 'CRYPTO 0 ${event_test_finished.hex()}'

// event_test_start returns a connection with one frame in flight in `space`,
// its packet number and the time.
fn event_test_start(space QuicPacketNumberSpace) !(&QuicConn, u64, u64) {
	if space == .application_data {
		mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
		pn := retire_test_rotate(mut c, 0, now)!
		return c, pn, now
	}
	mut c := resend_test_dial()!
	if space == .handshake {
		resend_test_handshake(mut c, event_test_finished, 1000)!
	}
	return c, u64(0), u64(1000)
}

// event_test_expected_frame describes the original frame as event_test_frames shows it.
fn event_test_expected_frame(c &QuicConn, space QuicPacketNumberSpace) string {
	return match space {
		.initial { 'CRYPTO 0 ${c.client_hello.hex()}' }
		.handshake { event_test_finished_frame }
		.application_data { 'RETIRE 0' }
	}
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

const event_test_ping_only = ['PING']
const event_test_spaces = [QuicPacketNumberSpace.initial, .handshake, .application_data]

fn test_frame_retransmission_and_probe_ack_in_every_space() {
	for space in event_test_spaces {
		mut c, pn, now := event_test_start(space)!
		want := event_test_expected_frame(c, space)
		defer {
			c.handshake.free()
		}

		// Time threshold (RFC 9002 §6.1.2). A single later ACK arms the loss timer.
		resend_test_pings(mut c, space, 1, now)!
		resend_test_ack(mut c, space, pn + 1, pn + 1, now + 1000)
		early := c.poll(none, now + 1000)!
		assert event_test_frames(mut c, space, early)!.len == 0, '${space}'
		assert c.sent_frames(space).in_flight.len == 1, '${space}: lost before the timer'
		later := now + 2 * u64(time.second)
		timed := c.process_timeouts(later)!
		shown := event_test_frames(mut c, space, timed)!
		assert shown.len == 1, '${space}: ${shown}'
		assert shown[0] == want, '${space}'

		// Packet threshold (RFC 9002 §6.1.1). Lose the retransmission at
		// the same timestamp so the timer cannot account for this loss.
		retry_pn := pn + 2
		assert retry_pn in c.sent_frames(space).in_flight, '${space}'
		event_test_lose(mut c, space, retry_pn, later)!
		polled := c.poll(none, later)!
		resent := event_test_frames(mut c, space, polled)!
		assert resent.len == 1, '${space}: ${resent}'
		assert resent[0] == want, '${space}'
		again := c.poll(none, later)!
		assert event_test_frames(mut c, space, again)!.len == 0, '${space}'

		check_probe_copy_ack(mut c, space, want, later)!
		if space == .application_data {
			// With the retirement of sequence 0 acknowledged, add a spare
			// alongside sequence 1 and check its retransmission.
			check_conflicting_reset_token(mut c, later)!
		}
	}
}

// A probe carries the frame each time, and once one copy is acknowledged the
// loss of the others sends nothing.
fn check_probe_copy_ack(mut c QuicConn, space QuicPacketNumberSpace, want string, now u64) ! {
	pn := c.last_sent_pn(space)
	assert pn in c.sent_frames(space).in_flight, '${space}'
	for probe in 1 .. 3 {
		shown := event_test_probe(mut c, space, now)!
		assert shown.len == 1, '${space} probe ${probe}: ${shown}'
		assert shown[0] == want, '${space} probe ${probe}'
	}
	assert c.sent_frames(space).in_flight.len == 3, '${space}'
	resend_test_pings(mut c, space, 3, now)!
	resend_test_ack(mut c, space, pn + 2, pn + 5, now)
	assert c.sent_frames(space).in_flight.len == 0, '${space}: not declared lost'
	polled := c.poll(none, now)!
	assert event_test_frames(mut c, space, polled)!.len == 0, '${space}'
}

// Discarded CRYPTO must not be retransmitted or probed (RFC 9000 §13.3).
fn check_discarded_frames(mut c QuicConn, space QuicPacketNumberSpace, now u64) ! {
	assert c.sent_frames(space).in_flight.len == 0, '${space}'
	assert c.sent_frames(space).lost.len == 0, '${space}'
	polled := c.poll(none, now)!
	assert event_test_frames(mut c, space, polled)!.len == 0, '${space}'
	assert event_test_probe(mut c, space, now)!.len == 0, '${space}'
}

fn test_acknowledged_and_draining_frames_are_not_resent_in_every_space() {
	for space in event_test_spaces {
		mut c, pn, now := event_test_start(space)!
		defer {
			c.handshake.free()
		}

		// Once the original frame is acknowledged, a probe carries only a PING.
		resend_test_ack(mut c, space, pn, pn, now)
		assert c.sent_frames(space).in_flight.len == 0, '${space}'
		polled := c.poll(none, now)!
		assert event_test_frames(mut c, space, polled)!.len == 0, '${space}'
		assert event_test_probe(mut c, space, now)! == event_test_ping_only, '${space}'

		// Lose a fresh frame. Draining must suppress its retransmission
		// even though this frame was never acknowledged (RFC 9000 §10.2.2).
		if space == .application_data {
			// Queue the retirement and all stream frames for retransmission together.
			next := retire_test_rotate(mut c, 1, now)!
			assert retire_test_recorded(c, next)! == [u64(1)]
			stream_test_lose_all(mut c, now, 1)!

			// Without a local close, the peer close starts a fresh draining
			// period of three probe timeouts, even with retransmissions queued.
			deadline := now + 3 * u64(c.loss_detection.rtt.pto_period())
			check_peer_close(mut c, now, deadline, 'server done')!
			continue
		}
		offset := if space == .initial { c.client_hello.len } else { event_test_finished.len }
		c.send_frames(space, [&SentFrame{
			bytes: encode_crypto_frame(u64(offset), conn_bytes('more'))!
		}], now)!
		event_test_lose(mut c, space, c.last_sent_pn(space), now)!
		c.enter_draining(now)
		assert c.poll(none, now)!.outgoing.len == 0, '${space}'
		assert c.process_timeouts(now)!.outgoing.len == 0, '${space}'
	}
}

// A Retry sends the ClientHello once, whether the first one was in flight or
// already waiting to be sent again. A probe repeats the new one, and nothing
// once that is acknowledged.
fn test_retry_sends_the_client_hello_once() {
	loss_states := [false, true]!
	for lost in loss_states {
		mut c, pn, start := event_test_start(.initial)!
		want := event_test_expected_frame(c, .initial)
		defer {
			c.handshake.free()
		}
		if lost {
			event_test_lose(mut c, .initial, pn, start)!
		}
		c.loss_detection.pto_count = 1
		next_pn := c.pn_spaces.initial.next_send_pn
		now := start + 20
		result := if lost {
			retry := mutation_test_retry(c, conn_retry_scid, conn_retry_token)!
			c.poll(retry, now)!
		} else {
			check_first_valid_retry(mut c, start)!
			c.poll(none, now)!
		}
		assert c.retry_accepted
		// Retry resets recovery (RFC 9002 §6.3) but preserves packet numbering
		// (RFC 9000 §17.2.5.3). Only the resent ClientHello counts as in flight.
		assert result.outgoing.len == 1
		assert c.loss_detection.pto_count == 0
		assert c.loss_detection.initial.sent_packets.len == 1
		assert next_pn in c.loss_detection.initial.sent_packets
		assert c.congestion_control.bytes_in_flight == ack_test_in_flight_bytes(c.loss_detection.initial)

		retried := event_test_frames(mut c, .initial, result)!
		assert retried.len == 1, 'lost=${lost}: ${retried}'
		assert retried[0] == want, 'lost=${lost}'
		assert c.poll(none, now)!.outgoing.len == 0, 'lost=${lost}: sent again without a loss'
		sent := c.last_sent_pn(.initial)
		probe := event_test_probe(mut c, .initial, now)!
		assert probe.len == 1, 'lost=${lost}: ${probe}'
		assert probe[0] == want, 'lost=${lost}'
		resend_test_ack(mut c, .initial, sent, sent, now)
		assert event_test_probe(mut c, .initial, now)! == event_test_ping_only, 'lost=${lost}'
		check_idle_timeout_discards_cached_close(mut c, now + 1)!
	}
}

// RFC 9002 §6.2.4: the PTO probe carries the unacknowledged ClientHello, on
// every timeout: a server that never saw it cannot answer a PING.
fn test_client_hello_probes_back_off_until_retry() {
	mut c := resend_test_dial()!
	defer {
		c.handshake.free()
	}
	mut backoff := c.compute_next_timeout() or { panic('missing Initial PTO') }
	for round in 0 .. 3 {
		t := backoff
		result := c.process_timeouts(t)!
		assert result.outgoing.len == 1
		assert result.outgoing[0].bytes.len >= min_initial_datagram_size
		crypto := resend_test_crypto(result.outgoing[0], c.initial_keys_client)!
		assert crypto.len == 1, 'probe ${round} carries no ClientHello'
		assert crypto[0].offset == 0
		assert crypto[0].data == c.client_hello
		assert c.loss_detection.pto_count == round + 1
		backoff = result.next_timeout or { panic('missing backed-off PTO') }
		assert backoff > t
		assert c.compute_next_timeout() or { 0 } == backoff
	}

	// Retry resets recovery (RFC 9002 §6.3). The queued callback must
	// not probe the replacement Initial early.
	retry := mutation_test_retry(c, conn_retry_scid, conn_retry_token)!
	retried := c.poll(retry, backoff - 1)!
	assert c.retry_accepted
	assert retried.outgoing.len == 1
	assert c.loss_detection.pto_count == 0
	deadline := retried.next_timeout or { panic('missing post-Retry PTO') }
	assert deadline > backoff

	stale := c.process_timeouts(backoff)!
	assert stale.outgoing.len == 0
	assert stale.next_timeout == retried.next_timeout
	assert c.loss_detection.pto_count == 0

	check_post_retry_probe_failure(mut c, deadline)!
}

fn check_post_retry_probe_failure(mut c QuicConn, deadline u64) ! {
	early := c.process_timeouts(deadline - 1)!
	assert early.outgoing.len == 0
	assert early.next_timeout or { 0 } == deadline
	assert c.loss_detection.pto_count == 0

	due := c.process_timeouts(deadline)!
	assert due.outgoing.len == 1
	assert c.loss_detection.pto_count == 1
	header, _ := parse_long_header(due.outgoing[0].bytes)!
	assert header.dcid == conn_retry_scid
	assert header.token == conn_retry_token
	crypto := resend_test_crypto(due.outgoing[0], c.initial_keys_client)!
	assert crypto.len == 1
	assert crypto[0].data == c.client_hello
	next := due.next_timeout or { panic('missing backed-off PTO') }
	assert next > deadline

	// A second callback for the old deadline must not fire the new timer.
	stale := c.process_timeouts(deadline)!
	assert stale.outgoing.len == 0
	assert stale.next_timeout or { 0 } == next
	assert c.loss_detection.pto_count == 1
	assert c.state == .handshaking

	// Exhaust packet numbers before the backed-off probe. Its failure must
	// close the connection without sending queued crypto (RFC 9000 §10.2.1).
	c.pn_spaces.initial.next_send_pn = max_packet_number + 1
	c.pending_initial_crypto = c.client_hello
	result := c.process_timeouts(next) or {
		assert false, 'process_timeouts failed after the probe failed: ${err}'
		return
	}
	assert c.state == .closing
	assert result.outgoing.len == 0
}

// RFC 9000 §13.3: CRYPTO data is sent again when its packet is declared
// lost, here by the packet threshold.
fn test_initial_and_handshake_crypto_retransmission() {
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

	// Lose fresh Initial CRYPTO after the ClientHello was acknowledged.
	// Discarding the keys must cancel the queued retransmission.
	c.send_frames(.initial, [&SentFrame{
		bytes: encode_crypto_frame(u64(c.client_hello.len), conn_bytes('more'))!
	}], 1000)!
	assert c.sent_frames(.initial).in_flight.len == 1
	event_test_lose(mut c, .initial, c.last_sent_pn(.initial), 1000)!
	c.discard_initial_keys(1000)
	check_discarded_frames(mut c, .initial, 1000)!

	check_handshake_crypto_retransmission(mut c)!
	check_large_lost_crypto(mut c)!

	// Lose the large retransmission too, then discard the Handshake keys.
	assert c.sent_frames(.handshake).in_flight.len == 1
	event_test_lose(mut c, .handshake, c.last_sent_pn(.handshake), 1000)!
	c.discard_handshake_keys(1000)
	check_discarded_frames(mut c, .handshake, 1000)!
}

// Handshake CRYPTO, by probe and by loss, keeps its offset and bytes.
fn check_handshake_crypto_retransmission(mut c QuicConn) ! {
	finished := 'client-finished'.bytes()
	keys := resend_test_handshake(mut c, finished, 1000)!
	mut probe := PollResult{}
	c.send_pto_probe(.handshake, 1000, mut probe)!
	assert probe.outgoing.len == 1
	probed := resend_test_crypto(probe.outgoing[0], keys)!
	assert probed.len == 1
	assert probed[0].offset == 0
	assert probed[0].data == finished
	// Packets 0 and 1 carry it; 2 to 4 do not, and their ACK loses both.
	resend_test_pings(mut c, .handshake, 3, 1000)!
	resend_test_ack(mut c, .handshake, 2, 4, 1000)
	// Packet 1 is exactly three below 4, so it is lost by packet threshold.
	result := c.poll(none, 1000)!
	assert result.outgoing.len == 1
	crypto := resend_test_crypto(result.outgoing[0], keys)!
	assert crypto.len == 1
	assert crypto[0].offset == 0
	assert crypto[0].data == finished
	// The resend did not move the CRYPTO send offset.
	assert c.handshake_crypto_send_offset == u64(finished.len)
	resent := c.last_sent_pn(.handshake)
	resend_test_ack(mut c, .handshake, resent, resent, 1000)
	assert c.sent_frames(.handshake).in_flight.len == 0
}

// A lost CRYPTO chunk is sent again alone, at its original offset and size,
// with no empty packet before it. The pending Handshake CRYPTO stream is
// chunked, so each sent frame is already within max_control_frame_payload.
fn check_large_lost_crypto(mut c QuicConn) ! {
	data := []u8{len: max_control_frame_payload + 100, init: u8(index)}
	offset := c.handshake_crypto_send_offset
	keys := resend_test_handshake(mut c, data, 1000)!
	// The data goes out in two chunks; acknowledging the second and three
	// pings loses only the first by packet threshold.
	pn := c.last_sent_pn(.handshake)
	resend_test_pings(mut c, .handshake, 3, 1000)!
	resend_test_ack(mut c, .handshake, pn, pn + 3, 1000)
	result := c.poll(none, 1000)!
	assert result.outgoing.len == 1
	crypto := resend_test_crypto(result.outgoing[0], keys)!
	assert crypto.len == 1
	assert crypto[0].offset == offset
	assert crypto[0].data == data[..max_crypto_frame_data]
}

// A lost batch larger than one packet goes out in several.
fn check_lost_retirement_packets(mut c QuicConn, now u64) ! {
	count := 300
	mut frames := []&SentFrame{cap: count}
	mut want := []u64{cap: count}
	for seq in u64(0x4000) .. u64(0x4000) + u64(count) {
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
	retire_test_check(c, result.outgoing, want, 0)!
	assert c.sent_frames(.application_data).lost.len == 0
}

// Block bidirectional streams last since each send opens one.
const stream_test_kinds = ['STREAM', 'RESET', 'MAX_DATA', 'MAX_STREAM_DATA', 'STREAMS_BLOCKED uni',
	'STREAMS_BLOCKED bidi']

// stream_test_send opens a stream and returns the frame description and stream ID.
fn stream_test_send(mut c QuicConn, kind string, now u64) !(string, u64) {
	id := c.open_stream(true)!
	match kind {
		'STREAM' {
			c.write_stream(id, conn_bytes('hello'), true)!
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
	return shown[0], id
}

// Polling must not advertise zero limits or grant credit before the first read.
fn stream_test_small_receive_window(limit u64) !(&QuicConn, u64, u64) {
	mut own := generous_transport_params()
	own.initial_max_data = limit
	own.initial_max_stream_data_bidi_local = limit
	own.initial_max_stream_data_uni = limit
	mut c, _, now := drive_to_established(own, generous_transport_params())!
	id := c.open_stream(true)!
	assert c.poll(none, now)!.outgoing.len == 0
	assert c.poll(none, now + 1)!.outgoing.len == 0
	return c, id, now + 2
}

// Zero receive credit must not block sending or recovering data.
fn test_stream_probes_and_recovery_with_zero_receive_credit() {
	mut c, _, now := stream_test_small_receive_window(0)!
	defer {
		c.handshake.free()
	}
	// Start with the early ACK while the RTT estimator has no samples.
	backoff := check_early_partial_ack(mut c, now)!
	after_early := stream_test_clear_probe(mut c, backoff)!
	late := check_late_partial_ack(mut c, after_early)!
	after_late := stream_test_clear_probe(mut c, late)!
	resent := check_stream_loss_retransmission_supersedes_queued_probe(mut c, after_late)!
	after_loss := stream_test_clear_probe(mut c, resent)!
	sent := check_new_stream_data_postpones_queued_one_rtt_probe(mut c, after_loss)!
	after_data := stream_test_clear_probe(mut c, sent)!
	reset := check_stop_sending_supersedes_queued_stream_probe(mut c, after_data)!
	after_reset := stream_test_clear_probe(mut c, reset)!
	check_local_unidirectional_stream_recovery(mut c, after_reset)!
}

fn stream_test_clear_probe(mut c QuicConn, deadline u64) !u64 {
	now := deadline + 1000
	cleared := retire_test_ack(mut c, 0, ack_test_largest_sent_pn(c), now)!
	assert cleared.next_timeout == none
	assert c.congestion_control.bytes_in_flight == 0
	assert c.app_sent_frames.in_flight.len == 0
	assert c.loss_detection.pto_count == 0
	return now
}

// The latest ack-eliciting send sets the 1-RTT PTO, but the probe
// repeats the oldest outstanding stream data. An ACK alone leaves it armed.
fn check_new_stream_data_postpones_queued_one_rtt_probe(mut c QuicConn, now u64) !u64 {
	first, _ := stream_test_send(mut c, 'STREAM', now)!
	original := c.compute_next_timeout() or { panic('missing first stream PTO') }
	assert original > now + 2000
	second, _ := stream_test_send(mut c, 'STREAM', now + 1000)!
	assert second != first
	deadline := c.compute_next_timeout() or { panic('missing second stream PTO') }
	assert deadline == original + 1000

	reply := cid_test_send(mut c, ack_test_ping, now + 2000)!
	assert reply.outgoing.len == 1
	ack_test_sent_ack(c, reply.outgoing[0])!
	assert reply.next_timeout or { 0 } == deadline

	stale := c.process_timeouts(original)!
	assert stale.outgoing.len == 0
	assert stale.next_timeout == reply.next_timeout
	assert c.loss_detection.pto_count == 0

	due := c.process_timeouts(deadline)!
	assert event_test_frames(mut c, .application_data, due)! == [first]
	assert c.loss_detection.pto_count == 1
	return deadline
}

// Leave two different STREAM packets outstanding and capture their shared PTO.
fn stream_test_arm_two_streams(mut c QuicConn, now u64) !(u64, u64, string, u64) {
	first, _ := stream_test_send(mut c, 'STREAM', now)!
	first_pn := ack_test_largest_sent_pn(c)
	second, _ := stream_test_send(mut c, 'STREAM', now + 1000)!
	second_pn := ack_test_largest_sent_pn(c)
	assert second != first
	assert second_pn > first_pn
	original := c.compute_next_timeout() or { panic('missing stream PTO') }
	assert original > now + 1000
	return first_pn, second_pn, second, original
}

fn check_late_partial_ack(mut c QuicConn, now u64) !u64 {
	// A late ACK increases the RTT estimate and postpones the probe.
	// Only the second stream should remain in flight.
	first_pn, second_pn, second, original := stream_test_arm_two_streams(mut c, now)!
	acked := retire_test_ack(mut c, 0, first_pn, original - 1)!
	assert first_pn !in c.app_sent_frames.in_flight
	assert second_pn in c.app_sent_frames.in_flight
	deadline := acked.next_timeout or { panic('missing updated stream PTO') }
	assert deadline > original

	stale := c.process_timeouts(original)!
	assert stale.outgoing.len == 0
	assert stale.next_timeout == acked.next_timeout
	assert c.loss_detection.pto_count == 0

	due := c.process_timeouts(deadline)!
	assert event_test_frames(mut c, .application_data, due)! == [second]
	assert c.loss_detection.pto_count == 1
	return deadline
}

// A shorter RTT moves the PTO ahead of the queued callback. By the time
// that callback runs, the first probe has already started its backoff.
fn check_early_partial_ack(mut c QuicConn, now u64) !u64 {
	first_pn, _, second, original := stream_test_arm_two_streams(mut c, now)!
	received := now + (original - now) / 5
	acked := retire_test_ack(mut c, 0, first_pn, received)!
	deadline := acked.next_timeout or { panic('missing updated stream PTO') }
	assert received < deadline
	assert deadline < original

	due := c.process_timeouts(deadline)!
	assert event_test_frames(mut c, .application_data, due)! == [second]
	assert c.loss_detection.pto_count == 1
	backoff := due.next_timeout or { panic('missing backed-off PTO') }
	assert original < backoff

	stale := c.process_timeouts(original)!
	assert stale.outgoing.len == 0
	assert stale.next_timeout == due.next_timeout
	assert c.loss_detection.pto_count == 1

	repeated := c.process_timeouts(backoff)!
	assert event_test_frames(mut c, .application_data, repeated)! == [second]
	assert c.loss_detection.pto_count == 2
	return backoff
}

// An ACK gap replaces the queued PTO with a loss timer. Once the lost
// stream data is sent again, only the retransmission's PTO can probe it.
fn check_stream_loss_retransmission_supersedes_queued_probe(mut c QuicConn, now u64) !u64 {
	stream, _ := stream_test_send(mut c, 'STREAM', now)!
	carrier := ack_test_largest_sent_pn(c)
	resend_test_pings(mut c, .application_data, 1, now)!
	ping := ack_test_largest_sent_pn(c)
	assert ping == carrier + 1
	original := c.compute_next_timeout() or { panic('missing stream PTO') }

	received := now + (original - now) / 2
	gap := retire_test_ack(mut c, ping, ping, received)!
	assert gap.outgoing.len == 0
	loss := gap.next_timeout or { panic('missing stream loss deadline') }
	assert gap.next_timeout == c.loss_detection.application_data.loss_time
	assert received < loss
	assert loss < original

	resent := c.process_timeouts(loss)!
	assert event_test_frames(mut c, .application_data, resent)! == [stream]
	assert carrier !in c.app_sent_frames.in_flight
	assert c.loss_detection.pto_count == 0
	deadline := resent.next_timeout or { panic('missing retransmission PTO') }
	assert original < deadline

	stale := c.process_timeouts(original)!
	assert stale.outgoing.len == 0
	assert stale.next_timeout == resent.next_timeout
	assert c.loss_detection.pto_count == 0

	due := c.process_timeouts(deadline)!
	assert event_test_frames(mut c, .application_data, due)! == [stream]
	assert c.loss_detection.pto_count == 1
	return deadline
}

// Send one STREAM frame and let the first PTO repeat it in a second packet.
fn stream_test_send_probe(mut c QuicConn, now u64, queued_handshake_pto ?u64) !(u64, u64, u64, u64) {
	stream, _ := stream_test_send(mut c, 'STREAM', now)!
	original := ack_test_largest_sent_pn(c)
	first := c.compute_next_timeout() or { panic('missing stream PTO') }
	// A callback queued for the client's Finished must not probe new 1-RTT
	// data after HANDSHAKE_DONE discards the Handshake packet number space.
	if deadline := queued_handshake_pto {
		assert first > deadline
		stale := c.process_timeouts(deadline)!
		assert stale.outgoing.len == 0
		assert stale.next_timeout or { 0 } == first
		assert c.loss_detection.pto_count == 0
	}
	probe := c.process_timeouts(first)!
	assert event_test_frames(mut c, .application_data, probe)! == [stream]
	assert c.loss_detection.pto_count == 1
	probe_pn := ack_test_largest_sent_pn(c)
	assert probe_pn > original
	backoff := probe.next_timeout or { panic('missing backed-off PTO') }
	return original, probe_pn, first, backoff
}

fn test_handshake_done_stream_probe_backoff_and_packet_number_exhaustion() {
	mut c, done, now := drive_to_handshake_done(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	handshake_deadline := c.compute_next_timeout() or { panic('missing Handshake PTO') }
	assert handshake_deadline > now
	assert c.loss_detection.handshake.sent_packets.len > 0
	confirmed := c.poll(done.bytes, now)!
	assert confirmed.events.any(it.kind == .handshake_confirmed)
	assert c.state() == .established
	assert c.handshake_keys_discarded
	assert c.loss_detection.handshake.sent_packets.len == 0
	assert confirmed.next_timeout == none

	due := check_original_stream_ack(mut c, handshake_deadline)!

	// Acknowledge the outstanding probe and PING before testing a new stream.
	later := stream_test_clear_probe(mut c, due)!
	backoff := check_stream_probe_ack(mut c, later)!
	check_failed_stream_probe(mut c, backoff + 1)!
}

// A late ACK of the original packet delivers the stream data, but the
// probe carrying its copy is still in flight. The next PTO needs only a PING.
fn check_original_stream_ack(mut c QuicConn, handshake_deadline u64) !u64 {
	original, probe_pn, first, backoff := stream_test_send_probe(mut c, handshake_deadline - 1, handshake_deadline)!
	acked := retire_test_ack(mut c, 0, original, first + 1000)!
	assert probe_pn in c.loss_detection.application_data.sent_packets
	assert c.app_sent_frames.oldest_unacked().len == 0
	assert c.loss_detection.pto_count == 0
	deadline := acked.next_timeout or { panic('missing PTO for outstanding probe') }
	assert deadline > backoff

	stale := c.process_timeouts(backoff)!
	assert stale.outgoing.len == 0
	assert stale.next_timeout == acked.next_timeout
	assert c.loss_detection.pto_count == 0

	due := c.process_timeouts(deadline)!
	assert event_test_frames(mut c, .application_data, due)! == event_test_ping_only
	assert c.loss_detection.pto_count == 1
	return deadline
}

// A prompt ACK of the probe supplies a short RTT sample that declares
// the original packet lost. Its STREAM data has already been delivered.
fn check_stream_probe_ack(mut c QuicConn, now u64) !u64 {
	original, probe_pn, first, backoff := stream_test_send_probe(mut c, now, none)!
	assert original in c.loss_detection.application_data.sent_packets
	acked := retire_test_ack(mut c, probe_pn, probe_pn, first + 1000)!
	assert original !in c.loss_detection.application_data.sent_packets
	assert c.app_sent_frames.in_flight.len == 0
	assert c.congestion_control.bytes_in_flight == 0
	assert acked.outgoing.len == 0
	assert acked.next_timeout == none

	reset := c.loss_detection.timer_set_at
	stale := c.process_timeouts(backoff)!
	assert stale.outgoing.len == 0
	assert stale.next_timeout == none
	assert c.loss_detection.timer_set_at == reset
	assert c.state == .established
	return backoff
}

// A PTO probe that cannot be built (RFC 9000 §12.3: packet numbers exhausted)
// closes the connection, and nothing else is sent after that in the same call.
fn check_failed_stream_probe(mut c QuicConn, now u64) ! {
	id := c.open_stream(true)!
	c.write_stream(id, conn_bytes('data'), false)!
	sent := c.poll(none, now)!
	assert event_test_frames(mut c, .application_data, sent)! == ['STREAM ${id} 0 data false']
	c.write_stream(id, conn_bytes('more'), false)!
	c.pn_spaces.application_data.next_send_pn = max_packet_number + 1
	deadline := c.compute_next_timeout() or { panic('no timer armed') }
	result := c.process_timeouts(deadline)!
	assert c.state() == .closing, '${c.state()}'
	assert result.outgoing.len == 0
	assert id in c.pending_stream_write, 'a write was attempted after the close'
}

// STOP_SENDING replaces outstanding stream data with RESET_STREAM. The
// old data deadline must not trigger an early probe of the reset.
fn check_stop_sending_supersedes_queued_stream_probe(mut c QuicConn, now u64) !u64 {
	id := c.open_stream(true)!
	c.write_stream(id, conn_client_message, false)!
	sent := c.poll(none, now)!
	assert sent.outgoing.len == 1
	original := sent.next_timeout or { panic('missing stream PTO') }
	assert original > now

	stop := encode_stop_sending_frame(id, 7)!
	reply := cid_test_send(mut c, stop, now + (original - now) / 2)!
	reset := ['RESET ${id} 7 ${conn_client_message.len}']
	assert event_test_frames(mut c, .application_data, reply)! == reset
	deadline := reply.next_timeout or { panic('missing reset PTO') }
	assert deadline > original

	stale := c.process_timeouts(original)!
	assert stale.outgoing.len == 0
	assert stale.next_timeout == reply.next_timeout
	assert c.loss_detection.pto_count == 0

	due := c.process_timeouts(deadline)!
	assert event_test_frames(mut c, .application_data, due)! == reset
	assert c.loss_detection.pto_count == 1
	return deadline
}

fn test_one_byte_receive_window_and_connection_credit_enforcement() {
	mut c, id, now := stream_test_small_receive_window(1)!
	defer {
		c.handshake.free()
	}
	data := conn_bytes('x')
	reply := cid_test_send(mut c, encode_stream_frame(id, 0, data, false, true)!, now)!
	assert event_test_frames(mut c, .application_data, reply)!.len == 0
	assert c.read_stream(id)! == data
	raised := c.poll(none, now + 1)!
	assert event_test_frames(mut c, .application_data, raised)! == [
		'MAX_DATA 2',
		'MAX_STREAM_DATA ${id} 2',
	]
	idle := c.poll(none, now + 2)!
	assert idle.outgoing.len == 0
	assert idle.next_timeout == raised.next_timeout
	cid_test_send(mut c, encode_stream_frame(id, 1, data, false, true)!, now + 3)!
	assert c.read_stream(id)! == data
	next := c.poll(none, now + 4)!
	assert event_test_frames(mut c, .application_data, next)! == [
		'MAX_DATA 3',
		'MAX_STREAM_DATA ${id} 3',
	]

	// A peer-initiated stream has its own generous window. Its first
	// byte fills MAX_DATA 3, so only the connection blocks the next.
	cid_test_send(mut c, encode_stream_frame(1, 0, data, false, true)!, now + 5)!
	window := c.stream_recv_windows[1] or { panic('missing stream window') }
	assert window.advertised > 1
	check_stream_credit_rejection(mut c, 1, 1, 3, now + 6)!
}

// Both streams fill their windows in one packet. Each read contributes to
// connection credit, but only the stream that was read gains stream credit.
fn test_receive_credit_tracks_reads_independently_across_streams() {
	mut own := generous_transport_params()
	own.initial_max_data = 8
	own.initial_max_stream_data_bidi_remote = 4
	mut c, _, now := drive_to_established(own, generous_transport_params())!
	defer {
		c.handshake.free()
	}
	mut payload := encode_stream_frame(1, 0, conn_bytes('abcd'), false, true)!
	payload << encode_stream_frame(5, 0, conn_bytes('efgh'), false, true)!
	received := cid_test_send(mut c, payload, now)!
	assert event_test_frames(mut c, .application_data, received)!.len == 0

	assert c.read_stream(1)! == conn_bytes('abcd')
	first := c.poll(none, now + 1)!
	assert event_test_frames(mut c, .application_data, first)! == ['MAX_DATA 16', 'MAX_STREAM_DATA 1 8']

	assert c.read_stream(5)! == conn_bytes('efgh')
	second := c.poll(none, now + 2)!
	assert event_test_frames(mut c, .application_data, second)! == ['MAX_DATA 24', 'MAX_STREAM_DATA 5 8']

	// Reading one more byte on stream 1 leaves the connection below its threshold.
	cid_test_send(mut c, encode_stream_frame(1, 4, conn_bytes('i'), false, true)!, now + 3)!
	assert c.read_stream(1)! == conn_bytes('i')
	third := c.poll(none, now + 4)!
	assert event_test_frames(mut c, .application_data, third)! == ['MAX_STREAM_DATA 1 12']
	assert c.poll(none, now + 5)!.outgoing.len == 0

	// Stream 5 still has a limit of 8 even though stream 1 can receive 12
	// and the connection can receive 24. Fill its last four bytes.
	cid_test_send(mut c, encode_stream_frame(5, 4, conn_bytes('jklm'), false, true)!, now + 6)!
	check_stream_credit_rejection(mut c, 5, 8, 13, now + 7)!
}

// Each four-byte read on the server's first bidirectional stream raises
// the selected eight-byte window. Only the latest limit needs a probe.
fn test_receive_window_raise_supersedes_queued_probe_and_bounds_reset() {
	data := conn_bytes('abcd')
	for limit in ['MAX_DATA', 'MAX_STREAM_DATA 1'] {
		mut own := generous_transport_params()
		if limit == 'MAX_DATA' {
			own.initial_max_data = 8
		} else {
			own.initial_max_stream_data_bidi_remote = 8
		}
		mut c, _, now := drive_to_established(own, generous_transport_params())!
		defer {
			c.handshake.free()
		}
		cid_test_send(mut c, encode_stream_frame(1, 0, data, false, true)!, now)!
		assert c.read_stream(1)! == data
		first := c.poll(none, now)!
		assert event_test_frames(mut c, .application_data, first)! == ['${limit} 16']
		original := first.next_timeout or { panic('missing first limit PTO') }

		later := now + (original - now) / 2
		cid_test_send(mut c, encode_stream_frame(1, 4, data, false, true)!, later)!
		assert c.read_stream(1)! == data
		second := c.poll(none, later)!
		assert event_test_frames(mut c, .application_data, second)! == ['${limit} 24']
		deadline := second.next_timeout or { panic('missing updated limit PTO') }
		assert deadline > original

		stale := c.process_timeouts(original)!
		assert stale.outgoing.len == 0
		assert stale.next_timeout == second.next_timeout
		assert c.loss_detection.pto_count == 0

		due := c.process_timeouts(deadline)!
		assert event_test_frames(mut c, .application_data, due)! == ['${limit} 24']
		assert c.loss_detection.pto_count == 1

		// Stream 1 used eight bytes. Stream 5 can fill the remaining 16
		// connection bytes or its own unchanged eight-byte stream window.
		now_clear := stream_test_clear_probe(mut c, deadline)!
		size := if limit == 'MAX_DATA' { 16 } else { 8 }
		fill := encode_stream_frame(5, 0, []u8{len: size}, false, true)!
		cid_test_send(mut c, fill, now_clear)!
		assert c.state == .established
		assert c.conn_recv_window.received == u64(8 + size)

		// A reset one byte beyond the limit must not consume more credit.
		reset := encode_reset_stream_frame(5, 7, u64(size + 1))!
		result := cid_test_send(mut c, reset, now_clear + 1)!
		assert cid_test_close_code(result)? == 0x03
		assert c.conn_recv_window.received == u64(8 + size)
		window := c.stream_recv_windows[5] or { panic('missing stream window') }
		assert window.received == u64(size)
	}
}

// Reading the last bytes frees connection credit, but the peer already
// declared the stream's final size. Only MAX_DATA should be sent and probed.
fn test_receive_credit_after_final_size_and_reordered_stream_data() {
	mut own := generous_transport_params()
	own.initial_max_data = 8
	own.initial_max_stream_data_bidi_remote = 8
	mut c, _, mut now := drive_to_established(own, generous_transport_params())!
	defer {
		c.handshake.free()
	}
	data := conn_bytes('abcd')

	// Each peer stream gets its own eight-byte window. Connection credit
	// advances twice per stream and carries over from FIN to RESET_STREAM.
	for reset in [false, true] {
		id := if reset { u64(5) } else { u64(1) }
		first_limit := if reset { 32 } else { 16 }
		cid_test_send(mut c, encode_stream_frame(id, 0, data, false, true)!, now)!
		assert c.read_stream(id)! == data
		first := c.poll(none, now)!
		assert event_test_frames(mut c, .application_data, first)! == [
			'MAX_DATA ${first_limit}',
			'MAX_STREAM_DATA ${id} 16',
		]
		original := first.next_timeout or { panic('missing receive limit PTO') }

		later := now + (original - now) / 2
		mut payload := encode_stream_frame(id, 4, data, !reset, true)!
		if reset {
			payload << encode_reset_stream_frame(id, 7, 8)!
		}
		cid_test_send(mut c, payload, later)!
		assert c.read_stream(id)! == data
		raised := c.poll(none, later)!
		assert event_test_frames(mut c, .application_data, raised)! == ['MAX_DATA ${first_limit + 8}']
		deadline := raised.next_timeout or { panic('missing connection limit PTO') }
		assert deadline > original

		stale := c.process_timeouts(original)!
		assert stale.outgoing.len == 0
		assert stale.next_timeout == raised.next_timeout
		due := c.process_timeouts(deadline)!
		assert event_test_frames(mut c, .application_data, due)! == ['MAX_DATA ${first_limit + 8}']

		// Acknowledge the probe and all earlier packets before the next stream.
		now = deadline + 1
		resend_test_ack(mut c, .application_data, 0, ack_test_largest_sent_pn(c), now)
		assert c.app_sent_frames.in_flight.len == 0
		assert c.loss_detection.pto_count == 0
	}

	// The first two streams consumed 16 bytes and raised MAX_DATA to 40.
	assert c.conn_recv_window.received == 16
	now = check_out_of_order_fin(mut c, now)!

	// Start a new stream with no FIN and no outstanding credit updates.
	resend_test_ack(mut c, .application_data, 0, ack_test_largest_sent_pn(c), now)
	assert c.app_sent_frames.in_flight.len == 0
	assert c.conn_bytes_read == 24
	now = check_repeated_stream_tail_after_read(mut c, now)!

	// A late FIN cannot shorten the final size set by RESET_STREAM.
	// Run this last because the conflicting FIN closes the connection.
	assert c.conn_recv_window.received == 32
	short_fin := encode_stream_frame(17, 0, data, true, true)!
	check_reset_final_size_conflict(mut c, 17, short_fin, now)!
}

fn conn_bytes(text string) []u8 {
	// Frame encoding and stream writes copy these literal views. Assertions only read them.
	return unsafe { text.str.vbytes(text.len) }
}

// A reordered FIN fixes the stream limit even while there are gaps.
// Reading the contiguous prefix and then the rest frees connection credit.
fn check_out_of_order_fin(mut c QuicConn, now u64) !u64 {
	id := u64(9)
	cid_test_send(mut c, encode_stream_frame(id, 6, conn_bytes('gh'), true, true)!, now)!
	assert c.read_stream(id)!.len == 0
	cid_test_send(mut c, encode_stream_frame(id, 0, conn_bytes('abcd'), false, true)!, now + 1)!
	stream := c.streams.get(id) or { panic('missing peer stream') }
	assert stream.recv.state == .size_known
	assert c.read_stream(id)! == conn_bytes('abcd')
	prefix := c.poll(none, now + 2)!
	assert event_test_frames(mut c, .application_data, prefix)! == ['MAX_DATA 48']

	cid_test_send(mut c, encode_stream_frame(id, 4, conn_bytes('ef'), false, true)!, now + 3)!
	assert stream.recv.state == .data_recvd
	assert c.read_stream(id)! == conn_bytes('efgh')
	assert c.read_stream(id)!.len == 0
	complete := c.poll(none, now + 4)!
	assert event_test_frames(mut c, .application_data, complete)! == ['MAX_DATA 56']
	assert c.conn_recv_window.received == 24
	return now + 5
}

// Retransmissions behind a gap must not consume more reassembly slots
// or grant receive credit before the missing bytes arrive.
fn check_repeated_stream_tail_after_read(mut c QuicConn, now u64) !u64 {
	id := u64(13)
	cid_test_send(mut c, encode_stream_frame(id, 0, conn_bytes('abcd'), false, true)!, now)!
	assert c.read_stream(id)! == conn_bytes('abcd')
	prefix := c.poll(none, now + 1)!
	assert event_test_frames(mut c, .application_data, prefix)! == ['MAX_DATA 64',
		'MAX_STREAM_DATA ${id} 16']

	tail := encode_stream_frame(id, 6, conn_bytes('gh'), false, true)!
	payload := tail.repeat(max_stream_pending_fragments + 1)
	cid_test_send(mut c, payload, now + 2)!
	assert c.state == .established
	assert c.conn_recv_window.received == 32
	assert c.read_stream(id)!.len == 0
	assert c.poll(none, now + 3)!.outgoing.len == 0

	cid_test_send(mut c, encode_stream_frame(id, 4, conn_bytes('ef'), false, true)!, now + 4)!
	assert c.read_stream(id)! == conn_bytes('efgh')
	assert c.conn_bytes_read == 32
	raised := c.poll(none, now + 5)!
	assert event_test_frames(mut c, .application_data, raised)! == ['MAX_DATA 72',
		'MAX_STREAM_DATA ${id} 24']
	return now + 6
}

// RESET_STREAM accounts for the entire final size. Reordered data within
// that size is harmless, but neither more data nor a different final size is.
fn check_reset_final_size_conflict(mut c QuicConn, id u64, conflict []u8, now u64) ! {
	expected := c.conn_recv_window.received + 8
	cid_test_send(mut c, encode_reset_stream_frame(id, 7, 8)!, now)!
	cid_test_send(mut c, encode_stream_frame(id, 4, conn_bytes('efgh'), true, true)!, now + 1)!
	assert c.state == .established
	assert c.read_stream(id)!.len == 0
	assert c.conn_recv_window.received == expected

	result := cid_test_send(mut c, conflict, now + 2)!
	assert (cid_test_close_code(result) or { u64(0) }) == 0x06
	assert c.conn_recv_window.received == expected
	window := c.stream_recv_windows[id] or { panic('missing stream window') }
	assert window.received == 8
}

// One byte beyond either limit must leave both receive counters unchanged.
fn check_stream_credit_rejection(mut c QuicConn, id u64, offset u64, total u64, now u64) ! {
	assert c.state == .established
	assert c.conn_recv_window.received == total
	payload := encode_stream_frame(id, offset, conn_bytes('e'), false, true)!
	result := cid_test_send(mut c, payload, now)!
	assert (cid_test_close_code(result) or { u64(0) }) == 0x03
	window := c.stream_recv_windows[id] or { panic('missing stream window') }
	assert window.received == offset
	assert c.conn_recv_window.received == total
}

// stream_test_read makes `window` due for a raise.
fn stream_test_read(mut window ReceiveWindow) ! {
	window.note_received(window.advertised)!
	window.note_read((window.advertised + 1) / 2)
}

// Each event exhausts both stream limits. Allow one bidirectional stream
// per frame and use up a new unidirectional ID so STREAMS_BLOCKED reports
// a fresh limit in both directions.
fn stream_test_next_event(mut c QuicConn, count int) ! {
	c.peer_max_streams_bidi = c.streams.next_local_bidi + u64(count)
	c.peer_max_streams_uni = c.streams.next_local_uni + 1
	c.open_stream(false)!
}

// Every frame that carries stream data or a limit is sent again once when it
// is lost, by acknowledgment or by timer, spending no more credit, and a probe
// repeats it. An acknowledgment of either copy ends it.
fn test_stream_frame_retransmission_and_obsolescence() {
	events := ['acknowledged', 'lost by ACK', 'lost by timer', 'probe']!
	mut c, _, mut now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.handshake.free()
	}
	// Acknowledge the HANDSHAKE_DONE reply so its earlier loss deadline
	// cannot fire before the first stream packet's timer.
	resend_test_ack(mut c, .application_data, 0, ack_test_largest_sent_pn(c), now)
	// Finish recovery of each frame before sending the next on this connection.
	for i, event in events {
		if i > 0 {
			stream_test_next_event(mut c, stream_test_kinds.len)!
		}
		for kind in stream_test_kinds {
			want, id := stream_test_send(mut c, kind, now)!
			pn := ack_test_largest_sent_pn(c)
			assert c.app_sent_frames.in_flight.len == 1, '${kind} ${event}'
			credit := c.conn_send_window.available()
			mut sent := PollResult{}
			mut expected := want
			match event {
				'acknowledged' {
					resend_test_ack(mut c, .application_data, pn, pn, now)
					c.send_pto_probe(.application_data, now, mut sent)!
					expected = 'PING'
				}
				'lost by ACK' {
					event_test_lose(mut c, .application_data, pn, now)!
					sent = c.poll(none, now)!
				}
				'lost by timer' {
					resend_test_pings(mut c, .application_data, 1, now)!
					now += 1000
					resend_test_ack(mut c, .application_data, pn + 1, pn + 1, now)
					early := c.poll(none, now)!
					assert event_test_frames(mut c, .application_data, early)!.len == 0, '${kind} ${event}'
					assert pn in c.app_sent_frames.in_flight, '${kind}: lost before the timer'
					deadline := early.next_timeout or { panic('${kind}: no loss timer') }
					assert deadline > now, kind
					now = deadline
					sent = c.process_timeouts(now)!
					assert pn !in c.app_sent_frames.in_flight, '${kind}: timer did not declare loss'
				}
				else {
					c.send_pto_probe(.application_data, now, mut sent)!
				}
			}

			shown := event_test_frames(mut c, .application_data, sent)!
			assert shown.len == 1, '${kind} ${event}: ${shown}'
			assert shown[0] == expected, '${kind} ${event}'
			assert c.conn_send_window.available() == credit, '${kind} ${event}'
			if kind == 'STREAM' {
				stream := c.streams.get(id) or { panic('no stream') }
				assert stream.send.offset == 5, '${kind} ${event}'
			}
			last := ack_test_largest_sent_pn(c)
			resend_test_pings(mut c, .application_data, 3, now)!
			resend_test_ack(mut c, .application_data, last, last + 3, now)
			assert c.sent_frames(.application_data).in_flight.len == 0, '${kind} ${event}'
			assert event_test_frames(mut c, .application_data, c.poll(none, now)!)!.len == 0, '${kind} ${event}'
		}
	}
	check_obsolete_stream_frames_are_not_sent_again(mut c, now)!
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
fn check_obsolete_stream_frames_are_not_sent_again(mut c QuicConn, now u64) ! {
	kinds := ['STREAM', 'MAX_DATA', 'MAX_STREAM_DATA', 'MAX_STREAM_DATA size known',
		'MAX_STREAM_DATA reset', 'STREAMS_BLOCKED uni', 'STREAMS_BLOCKED bidi']!
	events := ['lost', 'probe', 'queued']!
	for event in events {
		stream_test_next_event(mut c, kinds.len)!
		for kind in kinds {
			base := if kind.starts_with('MAX_STREAM') { 'MAX_STREAM_DATA' } else { kind }
			old, id := stream_test_send(mut c, base, now)!
			pn := ack_test_largest_sent_pn(c)
			if event == 'queued' {
				event_test_lose(mut c, .application_data, pn, now)!
			}
			replaced := stream_test_makes_obsolete(mut c, kind, id, now)!
			match event {
				'queued' {
					// A limit is sent before the raise that this poll is due.
					assert (old in replaced) == (kind in ['MAX_DATA', 'MAX_STREAM_DATA']), '${kind} ${event}'
				}
				'probe' {
					want := if replaced.len > 0 { replaced } else { event_test_ping_only }
					assert event_test_probe(mut c, .application_data, now)! == want, '${kind} ${event}'
				}
				else {
					last := ack_test_largest_sent_pn(c)
					resend_test_pings(mut c, .application_data, 3, now)!
					resend_test_ack(mut c, .application_data, last + 1, last + 3, now)
					assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == replaced, '${kind} ${event}'
				}
			}
			// Clear this stream's packets before probing or declaring the next one lost.
			resend_test_ack(mut c, .application_data, pn, c.last_sent_pn(.application_data), now)
			assert c.app_sent_frames.in_flight.len == 0, '${kind} ${event}'
			assert c.app_sent_frames.lost.len == 0, '${kind} ${event}'
		}
	}
	check_probe_skips_obsolete_stream_frames(mut c, now)!
}

// Send each kind in its own packet, then declare all outstanding packets lost together.
fn stream_test_lose_all(mut c QuicConn, now u64, prior_packets int) ![]string {
	assert c.app_sent_frames.in_flight.len == prior_packets
	mut sent := []string{cap: stream_test_kinds.len}
	for kind in stream_test_kinds {
		shown, _ := stream_test_send(mut c, kind, now)!
		sent << shown
	}
	assert c.app_sent_frames.in_flight.len == prior_packets + sent.len
	last := ack_test_largest_sent_pn(c)
	resend_test_pings(mut c, .application_data, 3, now)!
	resend_test_ack(mut c, .application_data, last + 1, last + 3, now)
	assert c.app_sent_frames.in_flight.len == 0
	assert c.app_sent_frames.lost.len == prior_packets + sent.len
	return sent
}

// A probe leaves out each obsolete frame of a packet that carries several.
fn check_probe_skips_obsolete_stream_frames(mut c QuicConn, now u64) ! {
	texts := ['a', 'b', 'c']!
	c.peer_max_streams_bidi = c.streams.next_local_bidi + u64(texts.len)
	mut ids := [3]u64{}
	for i, text in texts {
		id := c.open_stream(true)!
		c.write_stream(id, conn_bytes(text), true)!
		ids[i] = id
	}
	c.poll(none, now)!
	last := ack_test_largest_sent_pn(c)
	resend_test_pings(mut c, .application_data, 3, now)!
	resend_test_ack(mut c, .application_data, last + 1, last + 3, now)
	resent := c.poll(none, now)!
	assert resent.outgoing.len == 1
	shown := event_test_frames(mut c, .application_data, resent)!
	assert shown.len == 3, shown.str()
	stopped := [ids[0], ids[2]]!
	for id in stopped {
		c.handle_stop_sending_frame(StopSendingFrame{
			stream_id:  id
			error_code: 7
		})
	}
	probe := event_test_probe(mut c, .application_data, now)!
	assert probe.len == 1, probe.str()
	assert probe[0] == 'STREAM ${ids[1]} 0 b true'
}

// A local unidirectional stream has no receive half. Even with a nonzero
// receive limit, sending MAX_STREAM_DATA would cause a STREAM_STATE_ERROR.
fn check_local_unidirectional_stream_recovery(mut c QuicConn, now u64) ! {
	id := c.open_stream(false)!
	assert c.stream_recv_status(id) == none
	c.write_stream(id, conn_one_way_message, true)!
	sent := event_test_frames(mut c, .application_data, c.poll(none, now)!)!
	assert sent == ['STREAM ${id} 0 one way true']
	assert event_test_frames(mut c, .application_data, c.poll(none, now)!)!.len == 0
	pn := ack_test_largest_sent_pn(c)
	assert event_test_probe(mut c, .application_data, now)! == sent

	// Losing both the original packet and the probe queues just one copy.
	resend_test_pings(mut c, .application_data, 3, now)!
	resend_test_ack(mut c, .application_data, pn + 2, pn + 4, now)
	assert c.app_sent_frames.lost.len == 1
	assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == sent
	assert c.state() == .established

	retransmitted := ack_test_largest_sent_pn(c)
	resend_test_ack(mut c, .application_data, retransmitted, retransmitted, now)
	assert event_test_probe(mut c, .application_data, now)! == event_test_ping_only
}

// A queued write sends what both windows allow and no more; the rest follows
// once the limit that held it is raised. An empty write sends nothing without
// FIN and ends the stream with it.
fn check_queued_write_waits_for_both_windows(mut c QuicConn, empty u64, id u64, now u64) ! {
	c.write_stream(empty, []u8{}, false)!
	assert event_test_frames(mut c, .application_data, c.poll(none, now)!)!.len == 0
	c.write_stream(empty, []u8{}, true)!
	assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == [
		'STREAM ${empty} 0  true',
	]

	c.write_stream(id, conn_bytes('twelve bytes'), false)!
	assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == [
		'STREAM ${id} 0 twelve byte false',
	]
	assert event_test_frames(mut c, .application_data, c.poll(none, now)!)!.len == 0
	mut window := c.stream_send_windows[id] or { panic('no window') }
	window.raise_limit(24)
	assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == [
		'STREAM ${id} 11 s false',
	]

	assert c.conn_send_window.available() == 11
	c.write_stream(id, conn_bytes('second write'), false)!
	assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == [
		'STREAM ${id} 12 second writ false',
	]
	assert event_test_frames(mut c, .application_data, c.poll(none, now)!)!.len == 0
	c.conn_send_window.raise_limit(5 + 24)
	assert event_test_frames(mut c, .application_data, c.poll(none, now)!)! == [
		'STREAM ${id} 23 e false',
	]
	assert event_test_frames(mut c, .application_data, c.poll(none, now)!)!.len == 0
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

// The Initial ACK supplies an RTT sample and starts the anti-deadlock
// timer. A callback queued for the original PTO must respect the new one.
fn test_initial_ack_postpones_queued_probe() {
	mut c, _, server_keys, now := initial_test_connection()!
	defer {
		c.handshake.free()
	}
	// The Initial PTO precedes the 60 s idle deadline.
	c.own_max_idle_timeout_ms = 60_000
	original := c.compute_next_timeout() or { panic('missing Initial PTO') }
	assert original == now + u64(999 * time.millisecond)
	ack := encode_ack_frame([AckRange{
		smallest: 0
		largest:  0
	}], 0, none)!
	packet := build_fake_long_header_packet(.initial, c.scid, conn_server_scid, 0, ack, server_keys)!
	ack_time := now + (original - now) / 2
	received := c.poll(packet.bytes, ack_time)!
	assert c.congestion_control.bytes_in_flight == 0
	postponed := received.next_timeout or { panic('missing anti-deadlock PTO') }
	assert postponed > original
	assert postponed == ack_time + u64(c.loss_detection.rtt.pto_period()), 'the timer does not count from the ACK'
	assert c.compute_next_timeout() or { 0 } == postponed

	stale := c.process_timeouts(original)!
	assert stale.outgoing.len == 0
	assert stale.next_timeout == received.next_timeout
	assert c.loss_detection.pto_count == 0

	early := c.process_timeouts(postponed - 1)!
	assert early.outgoing.len == 0
	assert c.loss_detection.pto_count == 0
	assert early.next_timeout or { 0 } == postponed

	// With nothing in flight and no Handshake keys, the anti-deadlock
	// probe must be an Initial datagram of at least 1200 bytes (RFC 9002 §6.2.2.1).
	due := c.process_timeouts(postponed)!
	assert due.outgoing.len == 1, 'the anti-deadlock timer sent nothing'
	assert c.loss_detection.pto_count == 1
	probe := due.outgoing[0].bytes
	assert probe[0] & 0xf0 == 0xc0, 'the anti-deadlock probe is not an Initial packet'
	assert probe.len >= 1200, 'the Initial probe datagram has ${probe.len} bytes'

	// The ACK used Initial packet 0. Have the peer close in packet 1
	// while the client still has a probe in flight.
	peer_close_time := postponed + 1
	c.own_max_idle_timeout_ms = 1
	check_pending_close_race(mut c, .initial, server_keys, 1, peer_close_time)!
	backoff := due.next_timeout or { panic('missing backed-off Initial PTO') }
	check_draining_deadlines(mut c, peer_close_time, backoff)!
}

// RFC 9002 Appendix A.11: dropping Initial keys resets the loss detection
// timer, so the anti-deadlock PTO counts from the discard. An ACK-only first
// Handshake packet is not in flight and resets nothing itself, but it is the
// packet that discards the Initial keys (RFC 9001 §4.9.1).
fn test_handshake_probe_after_initial_key_discard() {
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

	// Only a Handshake ACK validates the address and resets the backoff
	// (RFC 9002 §6.2.2.1 and Appendix A.7).
	result := c.process_timeouts(deadline)!
	assert result.outgoing.len == 1, 'the anti-deadlock timer sent no Handshake probe'
	assert result.outgoing[0].bytes[0] & 0xf0 == 0xe0, 'the anti-deadlock probe is not a Handshake packet'
	assert c.loss_detection.pto_count == 1
	// An Initial ACK of the same packet number is not a Handshake ACK.
	pn := c.last_sent_pn(.handshake)
	resend_test_ack(mut c, .initial, pn, pn, deadline + 1)
	still := c.unvalidated_probe_space() or {
		assert false, 'an Initial ACK validated the address'
		return
	}
	assert still == .handshake
	assert c.loss_detection.pto_count == 1
	resend_test_ack(mut c, .handshake, pn, pn, deadline + 2)
	assert c.unvalidated_probe_space() == none, 'a Handshake ACK did not end the anti-deadlock timer'
	assert c.loss_detection.pto_count == 0, 'the Handshake ACK that validated the address did not reset the PTO backoff'
	// A repeat of that ACK covers nothing still in flight; validation stays.
	resend_test_ack(mut c, .handshake, pn, pn, deadline + 3)
	assert c.unvalidated_probe_space() == none, 'a repeated Handshake ACK undid the address validation'

	assert c.handshake_ack_received
	assert c.congestion_control.bytes_in_flight == 0
	assert c.compute_next_timeout() == none
	check_one_rtt_pto_starts_at_handshake_confirmation(mut c, deadline + 4)!
}

// The first Handshake ACK discards the Initial keys while the ClientHello
// is still outstanding. Its old callback must not trigger a Handshake PING.
fn test_initial_key_discard_and_handshake_ack_supersede_queued_probes() {
	mut c, initial := dial(DialParams{
		server_name:          'example.com'
		ca_bundle_pem:        conn_test_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: QuicTransportParameters{}
	}, u64(0))!
	defer {
		c.handshake.free()
	}
	original := c.compute_next_timeout() or { panic('missing Initial PTO') }
	server := conn_test_start_server(mut c, initial, QuicTransportParameters{}, original / 2)!
	assert c.initial_keys_discarded
	assert c.loss_detection.initial.sent_packets.len == 0
	assert c.congestion_control.bytes_in_flight == 0
	deadline := c.compute_next_timeout() or { panic('missing Handshake PTO') }
	assert deadline > original

	stale := c.process_timeouts(original)!
	assert stale.outgoing.len == 0
	assert stale.next_timeout or { 0 } == deadline
	assert c.loss_detection.pto_count == 0

	due := c.process_timeouts(deadline)!
	assert due.outgoing.len == 1
	assert c.loss_detection.pto_count == 1
	client_keys := derive_packet_protection_keys(server.secrets.client_secret)!
	backoff := due.next_timeout or { panic('missing backed-off PTO') }

	mut packet := due.outgoing[0].bytes.clone()
	header, offset := parse_long_header(packet)!
	assert header.typ == .handshake
	probe := unprotect_packet(mut packet, offset, .long, client_keys, none)!
	assert parse_frames(probe.payload)!.any(it is PingFrame)

	// Acknowledging this probe must cancel the backed-off Handshake PTO.
	ack := encode_ack_frame([AckRange{
		smallest: probe.packet_number
		largest:  probe.packet_number
	}], 0, none)!
	reply := build_fake_long_header_packet(.handshake, c.scid, conn_server_scid, 1, ack, server.keys)!
	received := c.poll(reply.bytes, deadline + 1000)!
	assert c.handshake_ack_received
	assert received.next_timeout == none
	assert c.loss_detection.pto_count == 0

	reset := c.loss_detection.timer_set_at
	cancelled := c.process_timeouts(backoff)!
	assert cancelled.outgoing.len == 0
	assert cancelled.next_timeout == none
	assert c.loss_detection.timer_set_at == reset
	assert c.loss_detection.pto_count == 0

	// The server sent EncryptedExtensions in packet 0 and the ACK in packet 1.
	check_early_close(mut c, .handshake, client_keys, server.keys, 2, backoff + 1)!
}

fn test_initial_ack_recovery_and_packet_space_isolation() {
	mut c, client_keys, server_keys, now := initial_test_connection()!
	defer {
		c.handshake.free()
	}

	// The ClientHello carried no ACK. Acknowledging it before address validation
	// preserves both the PTO backoff and the received packets (RFC 9002 A.7).
	c.initial_received.insert(0)
	c.loss_detection.pto_count = 2
	resend_test_ack(mut c, .initial, 0, 0, now + 1000)
	assert c.loss_detection.pto_count == 2, 'an Initial ACK reset the PTO backoff'
	assert c.initial_received.floor == none, 'an ACK of the ClientHello forgot received packets'
	assert c.initial_received.ranges == [AckRange{
		smallest: 0
		largest:  0
	}]

	// When several ACKs are acknowledged together, forget through the
	// largest packet number they covered, regardless of order (RFC 9000 §13.2.4).
	for pn in u64(1) .. 7 {
		c.initial_received.insert(pn)
	}
	c.pn_spaces.initial.next_send_pn = 3
	c.loss_detection.on_packet_sent(.initial, 1, 50, false, false, now + 1100)
	c.loss_detection.note_ack_frame_sent(.initial, 1, 5)
	c.loss_detection.on_packet_sent(.initial, 2, 50, false, false, now + 1200)
	c.loss_detection.note_ack_frame_sent(.initial, 2, 3)
	c.handle_ack_frame(.initial, AckFrame{
		largest_acknowledged: 2
		ranges:               [AckRange{
			smallest: 0
			largest:  2
		}]
	}, now + 2000)
	assert c.loss_detection.pto_count == 2
	assert c.initial_received.floor or { 0 } == 5, 'forgot through ${c.initial_received.floor}, not 5'
	assert c.initial_received.ranges == [AckRange{
		smallest: 6
		largest:  6
	}]

	// With all Initial packets acknowledged, the three frame trackers are empty.
	check_sent_frames_are_tracked_per_space(mut c)

	// Only Initial keys are available. The peer's next packet after 6
	// should elicit a retransmission of the transport close.
	assert c.handshake_keys_client == none
	check_early_close(mut c, .initial, client_keys, server_keys, 7, now + 2001)!
}

// RFC 9002 Appendix A.8: the client probes in Handshake once it has Handshake keys.
fn check_unvalidated_client_probe_space(mut c QuicConn) ? {
	assert c.unvalidated_probe_space()? == .initial
	c.handshake_keys_client = c.initial_keys_client
	assert c.unvalidated_probe_space()? == .handshake

	// An ACK for an unsent Handshake packet cannot validate the address
	// (RFC 9002 §6.2.2.1).
	assert c.pn_spaces.handshake.next_send_pn == 0
	anti_deadlock_test_ack(mut c, .handshake)
	space := c.unvalidated_probe_space() or {
		assert false, 'an ACK of a packet never sent validated the address'
		return
	}
	assert space == .handshake

	// Discarded keys no longer qualify for a Handshake probe.
	c.handshake_keys_discarded = true
	assert c.unvalidated_probe_space()? == .initial

	// Once the Initial is acknowledged, only the anti-deadlock probe
	// remains eligible. Draining must suppress it (RFC 9000 §10.2).
	anti_deadlock_test_ack(mut c, .initial)
	assert c.congestion_control.bytes_in_flight == 0
	assert c.unvalidated_probe_space()? == .initial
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
}

// HANDSHAKE_DONE lost, Handshake ACK received: the client has a 1-RTT
// packet in flight and an unconfirmed handshake. RFC 9002 Appendix A.8 gives
// that state no PTO timer; the timer must not fire again at once with a
// probe for a space that has nothing to probe.
fn check_one_rtt_pto_starts_at_handshake_confirmation(mut c QuicConn, now u64) ! {
	c.handshake_completion.mark_peer_finished_verified()
	c.handshake_completion.mark_own_finished_sent()
	// Use the fixture keys to put one 1-RTT PING in flight before confirmation.
	c.app_write_keys = c.initial_keys_client
	resend_test_pings(mut c, .application_data, 1, now)!
	assert c.congestion_control.bytes_in_flight > 0
	if deadline := c.compute_next_timeout() {
		assert false, 'a timer is armed at ${deadline} with only 1-RTT packets in flight before confirmation'
	}
	reset := c.loss_detection.timer_set_at
	result := c.process_timeouts(now + 1)!
	assert c.loss_detection.timer_set_at == reset
	assert c.loss_detection.pto_count == 0, 'the PTO fired with no timer armed'
	assert result.outgoing.len == 0, 'a probe was sent with no timer armed'
	assert result.next_timeout == none, 'process_timeouts armed a timer'

	// Receiving HANDSHAKE_DONE arms the PTO for the same outstanding packet.
	mut confirmed := PollResult{}
	c.dispatch_one_rtt_frame(QuicFrame(HandshakeDoneFrame{}), now + 2, mut confirmed)!
	assert c.handshake_completion.is_confirmed()
	assert c.state == .established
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
	// The active connection must ignore an earlier shutdown timer.
	c.closing_deadline = now - 1
	assert c.compute_next_timeout() or { 0 } == want
	c.closing_deadline = none

	resend_test_ack(mut c, .application_data, 0, 0, now + 3)
	// Regression for PR #28083. With no other timer armed after the ACK,
	// the event loop depends on the draining deadline to wake up again.
	assert c.congestion_control.bytes_in_flight == 0
	assert c.idle_timeout_deadline() == none
	assert c.compute_next_timeout() == none
	c.enter_draining(now + 4)
	closing := c.closing_deadline or { panic('missing draining deadline') }
	assert c.compute_next_timeout() or { 0 } == closing
}

// A draining endpoint sends no probes (RFC 9000 §10.2). Only the idle
// and closing deadlines compete while draining.
fn check_draining_deadlines(mut c QuicConn, now u64, backoff u64) ! {
	assert c.congestion_control.bytes_in_flight > 0
	idle := now + u64(time.millisecond)
	assert c.compute_next_timeout() or { 0 } == idle

	// Restore the longer idle timeout. The earlier probe must stay suppressed.
	c.own_max_idle_timeout_ms = 60_000
	closing := c.closing_deadline or { panic('draining set no closing deadline') }
	assert idle < backoff
	assert backoff < closing
	assert c.compute_next_timeout() or { 0 } == closing
	result := c.process_timeouts(closing)!
	assert c.state == .closed, 'the deadline returned while draining did not end the connection'
	assert result.outgoing.len == 0
}

fn check_closing_deadline_after_protocol_violation(mut c QuicConn, reason string) ! {
	original := c.compute_next_timeout() or { panic('missing Initial timeout') }
	assert original > 1000
	// Inject a stale deadline to check that handshaking ignores it.
	c.closing_deadline = u64(500)
	assert c.compute_next_timeout() or { 0 } == original
	active := c.process_timeouts(u64(1000))!
	assert active.next_timeout or { 0 } > 1000
	assert c.state == .handshaking, 'a handshaking connection was closed by a closing deadline'

	// Entering closing replaces the stale deadline (RFC 9000 §10.2).
	mut r := PollResult{}
	c.close_with_error(quic_error_protocol_violation, reason, false, u64(1000), mut r)
	check_close_event(r, quic_error_protocol_violation, reason)!
	assert c.state == .closing
	deadline := c.closing_deadline or {
		assert false, 'closing set no closing deadline'
		return
	}
	assert deadline > 1000
	c.process_timeouts(deadline - 1)!
	assert c.state == .closing, 'the connection closed before its closing deadline'
	assert c.sent_close_payload != none
	result := c.process_timeouts(deadline)!
	assert c.state == .closed, 'a closing connection did not close at its deadline'
	assert c.sent_close_payload == none
	assert result.events.any(it.kind == .connection_closed)
	assert c.closing_deadline == none
	assert c.compute_next_timeout() == none

	// Even an expired idle timer must not report another close event.
	c.own_max_idle_timeout_ms = 1000
	late := c.process_timeouts(u64(1) << 40)!
	assert late.events.len == 0, 'a closed connection reported ${late.events.len} events'
	assert late.next_timeout == none
}

fn mutation_test_retry(c &QuicConn, scid []u8, token []u8) ![]u8 {
	header := [u8(0xf0), 0, 0, 0, 1, u8(c.scid.len)]
	mut retry := []u8{cap: header.len + c.scid.len + 1 + scid.len + token.len + retry_integrity_tag_len}
	retry << header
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
fn check_first_valid_retry(mut c QuicConn, start u64) ! {
	assert c.loss_detection.timer_set_at == start
	old_dcid := c.dcid.clone()
	mut bad_retry := mutation_test_retry(c, conn_retry_scid, [u8(0x70)])!
	bad_retry[bad_retry.len - 1] ^= 0xff
	c.process_retry(bad_retry, start + 5)!
	assert !c.retry_accepted
	assert c.dcid == old_dcid
	assert c.loss_detection.timer_set_at == start

	// Check the discard directly (RFC 9002 §6.3). A poll would reset the
	// timer again when resending the ClientHello.
	c.initial_received.insert(3)
	new_scid := conn_retry_scid
	token := conn_retry_token
	c.process_retry(mutation_test_retry(c, new_scid, token)!, start + 10)!
	assert c.retry_accepted
	assert c.loss_detection.timer_set_at == start + 10
	assert c.dcid == new_scid
	assert c.peer_scid == new_scid
	assert c.retry_scid or { []u8{} } == new_scid
	assert c.token == token
	secrets := derive_initial_secrets(new_scid)!
	assert c.initial_keys_client == derive_packet_protection_keys(secrets.client)!
	assert c.initial_keys_server == derive_packet_protection_keys(secrets.server)!
	assert c.initial_received.is_empty(), 'packets received before the Retry are still recorded'
	other_scid := [u8(0x61), 0x62, 0x63, 0x64]
	c.process_retry(mutation_test_retry(c, other_scid, token)!, start + 20)!
	assert c.dcid == new_scid, 'a second Retry was accepted'
}

fn test_client_one_rtt_control_frames_before_finished() {
	mut c := anti_deadlock_test_dial()!
	defer {
		c.handshake.free()
	}
	check_max_streams_only_raises_its_own_direction(mut c)!
	check_path_challenges_beyond_the_cap_are_dropped(mut c)!
	check_handshake_done_before_own_finished_does_not_confirm(mut c)!
	// Run the protocol violation last because it replaces the destination ID.
	check_new_connection_id_with_zero_length_dcid_is_protocol_violation(mut c)!
}

// HANDSHAKE_DONE confirms the handshake only together with the rest of RFC
// 9001 §4.1.2's condition; before this client's Finished is sent it does not.
fn check_handshake_done_before_own_finished_does_not_confirm(mut c QuicConn) ! {
	mut r := PollResult{}
	c.dispatch_one_rtt_frame(QuicFrame(HandshakeDoneFrame{}), u64(10), mut r)!
	assert !c.handshake_completion.is_confirmed()
	assert c.state == .handshaking
	assert !r.events.any(it.kind == .handshake_confirmed)
}

// MAX_STREAMS raises the limit of its own direction only, and never lowers
// it (RFC 9000 §19.11).
fn check_max_streams_only_raises_its_own_direction(mut c QuicConn) ! {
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
fn check_path_challenges_beyond_the_cap_are_dropped(mut c QuicConn) ! {
	mut r := PollResult{}
	for i in 0 .. max_pending_path_responses + 1 {
		c.dispatch_one_rtt_frame(QuicFrame(PathChallengeFrame{
			data: [u8(i), 0, 0, 0, 0, 0, 0, 0]
		}), u64(10), mut r)!
	}
	assert c.pending_path_responses.len == max_pending_path_responses
	// Overflow must not displace an earlier challenge.
	for i, response in c.pending_path_responses {
		assert response == [u8(i), 0, 0, 0, 0, 0, 0, 0]
	}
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
	mut streams := []StreamFrame{cap: result.outgoing.len}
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
	mut size := 0
	for f in frames {
		size += f.data.len
	}
	mut data := []u8{cap: size}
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

const conn_dcid_lengths = [0, 8, 20]!
const conn_stream_start_offsets = [u64(0), 64, 16384, u64(1) << 30]!

// RFC 9000 §14.2: without path MTU discovery a sender "SHOULD NOT send
// datagrams larger than the smallest allowed maximum datagram size". A large
// write goes out in chunks that each fit 1200 bytes and fill it to within the
// bytes reserved for packet number and connection ID growth.
fn test_large_write_is_sent_in_datagrams_that_fit() {
	for dcid_len in conn_dcid_lengths {
		// 64, 16384 and 1 << 30 are the first offsets with a 2-, 4- and 8-byte varint.
		for start in conn_stream_start_offsets {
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
			growth := if dcid_len == 0 { 0 } else { quic_v1_max_cid_len - dcid_len }
			for i, size in sizes[..sizes.len - 1] {
				assert size >= int(max_datagram_size) - pn_max_length - growth, 'dcid ${dcid_len} offset ${start}: datagram ${i} has ${size} bytes'
			}
			assert c.pending_stream_write.len == 0
		}
	}
}

const conn_flow_control_windows = ['stream', 'connection']!

// A write larger than a send window sends what the window allows and keeps
// the rest queued, FIN included, until the window grows.
fn test_large_write_sends_what_the_windows_allow() {
	for window in conn_flow_control_windows {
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

const conn_application_packet_kinds = ['FIN', 'lost', 'RETIRE', 'PATH_RESPONSE', 'RESET', 'MAX_DATA',
	'MAX_STREAM_DATA', 'STREAMS_BLOCKED']!

// Every ack-eliciting 1-RTT packet but a probe waits for room in the window:
// new stream data (FIN alone too), lost frames sent again, and each queued
// control frame. Nothing is dropped: all of it goes once the window grows.
fn test_every_application_packet_waits_for_the_congestion_window() {
	for kind in conn_application_packet_kinds {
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
				pn := retire_test_rotate(mut c, 0, now)!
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

const conn_congestion_window_margins = [0, -1]!

// A packet sent exactly up to the congestion window goes; one byte more waits.
fn test_congestion_window_boundary() {
	for spare in conn_congestion_window_margins {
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
	one := event_test_frames(mut c, .application_data, c.poll(none, now)!)!
	assert one.len > 0 && one.len < all.len
	c.congestion_control.congestion_window += 10 * max_datagram_size
	rest := event_test_frames(mut c, .application_data, c.poll(none, now)!)!
	mut sent := one.clone()
	sent << rest
	assert sent == all.map('RETIRE ${it}')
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
	mut c, _, now := event_test_start(.application_data)!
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
	c.write_stream(id, conn_bytes('data'), false)!
	c.poll(none, now)!
	c.write_stream(id, conn_bytes('more'), false)!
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
	retire_test_check(c, r.outgoing, [u64(0)], 0)!
	pn := ack_test_largest_sent_pn(c)
	large_write_fill_window(mut c)
	return c, pn, now
}

const conn_unacked_retirement_sequences = [u64(1), 2, 2, 1, 3]!

// RFC 9000 §5.1.2: retirements not yet acknowledged are limited to twice this
// endpoint's active_connection_id_limit (2 by default); one more is a
// CONNECTION_ID_LIMIT_ERROR. A sequence number retired twice counts once.
fn test_unacknowledged_retirements_are_limited() {
	mut c, _, now := retire_cap_start()!
	defer {
		c.handshake.free()
	}
	for seq in conn_unacked_retirement_sequences {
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

const conn_acked_retirement_sequences = [u64(1), 2, 3, 4]!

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
	for seq in conn_acked_retirement_sequences {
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
	mut c, pn, now := event_test_start(.handshake)!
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

const conn_handshake_spaces = [QuicPacketNumberSpace.initial, .handshake]!

// The congestion window holds 1-RTT packets only: lost Initial and Handshake
// frames are sent again with the window full, a full packet's worth and the
// rest after it.
fn test_lost_handshake_frames_are_sent_with_a_full_congestion_window() {
	for space in conn_handshake_spaces {
		mut c, pn, now := event_test_start(space)!
		want := event_test_expected_frame(c, space)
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

const conn_stream_directions = [true, false]!

// RFC 9000 §19.14: STREAMS_BLOCKED is reported once per limit value. After the
// frame is sent, another refused open_stream at the same limit queues nothing,
// in each direction.
fn test_streams_blocked_is_reported_once_per_limit_value() {
	for bidi in conn_stream_directions {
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
	mut want := []string{cap: 2}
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

fn test_stop_sending_discards_the_unsent_suffix() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer { c.handshake.free() }
	id := c.open_stream(true)!
	c.write_stream(id, large_write_data(5000), true)!
	c.congestion_control.congestion_window = c.congestion_control.bytes_in_flight + max_datagram_size
	first := large_write_streams(mut c, c.poll(none, now)!)!
	assert first.len == 1
	assert !first[0].fin
	c.handle_stop_sending_frame(StopSendingFrame{ stream_id: id, error_code: 7 })
	c.congestion_control.congestion_window += 10 * max_datagram_size
	result := c.poll(none, now)!
	assert large_write_streams(mut c, result)!.len == 0
	assert id !in c.pending_stream_write
	assert result.outgoing.len == 1
	keys := c.app_write_keys or { panic('missing keys') }
	frames := conn_test_decrypt_one_rtt(result.outgoing[0].bytes, c.dcid.len, keys)!
	reset := frames[0] as ResetStreamFrame
	assert reset.final_size == u64(first[0].data.len)
}

const conn_probe_modes = [false, true]!

fn test_full_stream_frame_still_fits_after_dcid_growth() {
	for probe in conn_probe_modes {
		mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
		defer { c.handshake.free() }
		c.dcid = [u8(1)]
		id := c.open_stream(true)!
		c.write_stream(id, large_write_data(5000), true)!
		c.congestion_control.congestion_window = c.congestion_control.bytes_in_flight + max_datagram_size
		first := large_write_streams(mut c, c.poll(none, now)!)!
		assert first.len == 1
		c.dcid = []u8{len: quic_v1_max_cid_len, init: 0xd0}
		mut result := PollResult{}
		if probe {
			c.send_pto_probe(.application_data, now, mut result)!
		} else {
			pn := ack_test_largest_sent_pn(c)
			c.app_sent_frames.on_lost([SentPacketInfo{ packet_number: pn }])
			c.congestion_control.congestion_window += 2 * max_datagram_size
			c.drain_lost_frames(.application_data, now, mut result)!
		}
		assert large_write_streams(mut c, result)! == first
	}
}

// test_new_connection_id_reused_stateless_reset_token_is_protocol_violation
// salvages the one NEW_CONNECTION_ID check from the stale
// default-ca-trust-store branch (vlang/v#28406) that current dev did not
// already have: RFC 9000 §10.3's "An endpoint MUST NOT reuse a stateless
// reset token within a connection." Current dev already rejects a reused
// connection ID and a repeated sequence with different values, but a token
// repeated under two DIFFERENT sequence numbers slipped through.
fn test_new_connection_id_reused_stateless_reset_token_is_protocol_violation() {
	mut params := generous_transport_params()
	params.active_connection_id_limit = 3
	mut c, _, now := drive_to_established(params, generous_transport_params())!
	defer {
		c.handshake.free()
	}
	mut result := PollResult{}
	c.dispatch_one_rtt_frame(NewConnectionIdFrame{
		sequence_number:       1
		connection_id:         [u8(1)]
		stateless_reset_token: []u8{len: stateless_reset_token_length, init: u8(0x11)}
	}, now, mut result)!
	c.dispatch_one_rtt_frame(NewConnectionIdFrame{
		sequence_number:       2
		connection_id:         [u8(2)]
		stateless_reset_token: []u8{len: stateless_reset_token_length, init: u8(0x11)}
	}, now, mut result) or {
		assert err.code() == int(quic_error_protocol_violation)
		assert err.msg().contains('stateless reset token')
		return
	}
	assert false, 'expected a stateless reset token reused under a different sequence to be rejected'
}
