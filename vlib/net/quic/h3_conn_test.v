module quic

import crypto.ecdsa
import crypto.sha256
import encoding.base64
import net.mbedtls

// Fixture-handshake harness duplicated from conn_test.v -- deliberately,
// per this module's own established convention documented at the top of
// conn_test.v: each _test.v file is its own independent compilation unit
// (V does not share symbols between sibling test files, only between a
// test file and the module's non-test .v files), confirmed the hard way
// while writing this file (a first draft tried to call conn_test.v's
// drive_to_established directly and failed with "unknown function").
//
// Fixture strategy for THIS file's own tests, once established: compose
// this harness with Phase 10/11's own already-tested encoders -- no new
// low-level byte-fixture authoring needed. A "fake server" here is just
// this test constructing QUIC-level STREAM frames for server-initiated
// stream IDs (uni base 3, step 4: 3, 7, 11...) carrying real h3_frame.v/
// qpack_*.v-encoded bytes, fed through the exact same c.poll(bytes, now)
// path a real datagram would take.

const conn_test_cert_pem = '-----BEGIN CERTIFICATE-----\nMIIEOTCCAyECFG64Q2g46jZb3kRbDOJWX/BwjSp6MA0GCSqGSIb3DQEBCwUAMEUx\nCzAJBgNVBAYTAkFVMRMwEQYDVQQIDApTb21lLVN0YXRlMSEwHwYDVQQKDBhJbnRl\ncm5ldCBXaWRnaXRzIFB0eSBMdGQwIBcNMjMwODAyMTcyOTQyWhgPMjA1MDEyMTcx\nNzI5NDJaMGsxCzAJBgNVBAYTAlVTMRMwEQYDVQQIDApDYWxpZm9ybmlhMRQwEgYD\nVQQHDAtMb3MgQW5nZWxlczEdMBsGA1UECgwUQ2F0YWx5c3QgRGV2ZWxvcG1lbnQx\nEjAQBgNVBAMMCWxvY2FsaG9zdDCCAiIwDQYJKoZIhvcNAQEBBQADggIPADCCAgoC\nggIBALqAI4fqUi+QBVWcsXglouLdOML5+w0+1hSR1KdO0Q5XPdQAs/yYWJ+KUkDw\nG++rfy9DUPq7FNRBVurXQkcAtn6gXdllGUSjwUiDo/N4mMOyS/2sufBuaeww7jVi\nrppH+zwP1tUnjRd6khl6bi1Ian9VSzr3Iy9CkXIg1GU4CPXkOydLeoQfepXxWoK1\nOUNwT3VKC/stAfY3j/NIIeiJYkyuRGFCkxn/BUjN+AsXiTugRcYKEFHdIPkOuCXp\nYbhf+lLsczpxCs3rdZG9b/N6mEDCzXTmeHkmsjdPTf+1k5DZZvKzVBBrgdxCgBb7\n5RwjF5v9WmnIc33wWgfJC6FaUzj9NYxYUbPHD+jTz0rJB/jj4u/xJlM/e5NRmXdW\n70pOMKXtWjRSolLOFIPKLY1qs3KMTAZxKKWPDDF7WlMJxMRt7nnnks5yw43Nog4C\njDLk1ZgETnPpLgo3jbmJdIv+OHKTJrBlVvDq7VTyixCoS5G8KoOmyQJhaXG6NwE2\niVhH5JIKgzgCfetfDsnjxqJ/qtrFXPa8FF2TsomD0NK/GZmIcs+9OeVB75Jn5uhF\nfLHScpiTbuu5w3P/LI/MqihLRB6RRNnRzPH8fIg5bYC9b770ta/8GcFRuYE8t+UR\nGtqXJoIKixbDlqV54kal8FQzYzhETf9+NM6Kb/lKEfG/pslvAgMBAAEwDQYJKoZI\nhvcNAQELBQADggEBALI3uNiNO0QE1brA3QYFK+d9ZroB72NrJ0UNkzYHDg2Fc6xg\n4aVVfaxY08+TmKc0JlMOW+pUxeCW/+UBSngdQiR9EE9xm0k0XIrAsy9RXxRvEtPu\nM1VI2h7ayp1Y2BrnQinevTSgtqLRyS1VbOFRl1FiyVvinw2I0KsDdAMNevAPXcOa\nQ8pUgUq6f56DkhocQaj+hxD/uV8HryNxuoSXnPhvfTN3z4YRGzsaWevJ9EYJliOM\n+XugcqfFJ+W7/QCEcAHCL+Bw6OydG5NFORr3p57PXjjcL/uKmxPBrWg2Bz6uT4uR\nMhj0zttiFHLAt9jGfyk6W57UNUja1e1ggftJJhs=\n-----END CERTIFICATE-----\n'

const conn_test_key_pem = '-----BEGIN RSA PRIVATE KEY-----\nMIIJKQIBAAKCAgEAuoAjh+pSL5AFVZyxeCWi4t04wvn7DT7WFJHUp07RDlc91ACz\n/JhYn4pSQPAb76t/L0NQ+rsU1EFW6tdCRwC2fqBd2WUZRKPBSIOj83iYw7JL/ay5\n8G5p7DDuNWKumkf7PA/W1SeNF3qSGXpuLUhqf1VLOvcjL0KRciDUZTgI9eQ7J0t6\nhB96lfFagrU5Q3BPdUoL+y0B9jeP80gh6IliTK5EYUKTGf8FSM34CxeJO6BFxgoQ\nUd0g+Q64JelhuF/6UuxzOnEKzet1kb1v83qYQMLNdOZ4eSayN09N/7WTkNlm8rNU\nEGuB3EKAFvvlHCMXm/1aachzffBaB8kLoVpTOP01jFhRs8cP6NPPSskH+OPi7/Em\nUz97k1GZd1bvSk4wpe1aNFKiUs4Ug8otjWqzcoxMBnEopY8MMXtaUwnExG3ueeeS\nznLDjc2iDgKMMuTVmAROc+kuCjeNuYl0i/44cpMmsGVW8OrtVPKLEKhLkbwqg6bJ\nAmFpcbo3ATaJWEfkkgqDOAJ9618OyePGon+q2sVc9rwUXZOyiYPQ0r8ZmYhyz705\n5UHvkmfm6EV8sdJymJNu67nDc/8sj8yqKEtEHpFE2dHM8fx8iDltgL1vvvS1r/wZ\nwVG5gTy35REa2pcmggqLFsOWpXniRqXwVDNjOERN/340zopv+UoR8b+myW8CAwEA\nAQKCAgEAkcoffF0JOBMOiHlAJhrNtSiX+ZruzNDlCxlgshUjyWEbfQG7sWbqSHUZ\njZflTrqyZqDpyca7Jp2ZM2Vocxa0klIMayfj08trCaOWY3pPeROE4d3HUJMPjEpH\nvEXTFdnVJIOBPgl3+vWfBfm17QIh9j4X3BVbVNNl3WCaiDGAl699Kl+Pe38cFeCh\nD3JZPEWsZ5SlvwjU8sNGbThjAWN8C1NjMuCXG4hGej5Ae3M/nPPR91jgnw4Me4Ut\nIL3K3RVyGqaqAPJjLsu0kWQUArJAGMfvUkXjwVklkaUV5SHtJBs+pdTXjyprTmJR\nvSXWWON5zkAEEJNY7QcZaeKYi96PFLUFI+ciEdnXn74CfSKhgZCBo+OyFZjDWW5R\nNmgAbZTN2RW0z+V54Lg36JfJrmiGs8TN06KwNjFo+iOJCdQnoUSIhTlmMfVbXPah\ntRfQvwqtfqVS9W/jkiGq9yDDqyXx093R/QTM/XqDlWJ2iOJFppOJefGFCWF6Fwll\nVT9povTAGQmXFiAxwFZxWtbFa0i8fP5QG80X6l/gRklSd6ZXAVvcLkaFGqxunDAe\nrYC2jBwHWRpVmbxw880SWRzlAsJXc7M8PQnBTlyX1mFZNnwAJgqplz0BQHQhQh4V\nqNfisUm9smtda+Hr9GBBUxs09ulery3I0lQjsArVxPqPVgUbFPECggEBANqLA5fH\n2LupOBoFH/fK5jixyGdSB8eJvU+XuS8RBBexnzTQApmDHiU7Axa/cKvxAfUgwBpU\n6OIsL6Lq6wowVInBgo7GraACwspGMIP8Z7+A8qDgSWIcpXP21Ny2RW+nukdH8ZnV\nTFtiFxLYU9GRfzSUcqvE0miKfMGP/S9Cqbew00K6CQ2xurLTR2AchfUQZJJIg7eF\nRBoftthXLQ+s1JoiLJX2gqCliFy32RMAUP+pKvKVJmVQh8bxEkoEzTV2eY7eTxsH\nJDH5hD66EZ5bW/nVAMruJ3iKjy3WvjDbnddNAz9IFKrd1RMP9dgSEKuSv/HhqwPe\n1q9Wm6LWZo8BlYcCggEBANp3M14QMcMxRlZE0TiSopi1CaE8OG0C9apToS1dol2s\n4lCsWHVPIC516LMPGU0bmCdtwJey1mgXQEKVxCWHkVhhoCKT/tN53o5qkptrhrXL\npbqmRfoMXI7LwJU+Vqi5fwSPGrSR/IzHwCUL7pHTbYN7wT5rr2rcC84XYSX31TFm\nNfMnbDuUk33ycAo07Vqts5A5FN+xViEUMFSDmfA2XmOAV77awz0l/3n3qOg9lQYe\nU4Av2nT19lGELirLInkB1ndLirWAcLaCBXKOLW4bzpNm9Bt8aiziVzcUzlJlLa+1\nnb/7//xzKi0eM/BhyJfhsmOz5B8AQ6Ca/keDk8M7JtkCggEARl8DDinE6VCpBv/l\ndlX4YgMlQ9fPN3pr4ig58iTpi3Ofj1L3s1TcLSLecMG+Vy9o8PTVxuTWhJWz1SMO\nAh7j6ePM1Yq2N9MLxDRrxOROyASOnCz8lEIjKL8vdc6fdz+sJO3OpzleuAJS6beM\n7euK6XRvpE3hbtZBK9bgsQonOkYPEOp0pds4AgM0dYdZvzrDF7OP7lVUQ5E4wFr5\n4JVHdEZS0wsoru/+g9STaqHscxaXBLvwPCl9Pxs7R2haZ7+5jr6Y/FwFVK5C3ivu\nJm7GpCDpe27KeO8tAZancXYWUlCzHfpo5Ug/Jz85a5UNlyHO+uUuuzVTLeyWew3M\nwnnBGwKCAQEAqGTBP3wUH3TX1p9s9cJxemvxZEra44woeIXF8wX9pV8hgzWVabb4\nA1f3ai31Pq5KdfnvPf8nrUxex/RRIOyCaDG4EW8qOS/zEKutHgef6nly4ZBQ2BC3\nN4pug5ttiNiSw5za5NyyYoGF5ghweA8UlwjJR6gRqri6kL0MsQt7VXyHkUmN787y\ncV5yZiut2PuTMVQOdu5miVDagAqAmdwOnXvMJtzRKU0kw4rWs0zklbbCfkhkh0sf\n9m2AeJPjmoqEGags3wKF3ugR8t8MvZbJgG0XNCiOXtKIj3iGIJTExm+jjNxd0OWk\nWOqy9lMpH4lky91ZtVuqxR0za0RMnWv24QKCAQBe8l0w9AYVNGDLv1jyPcbsncty\nNYI81yqe2mL+TC00sMCeil7C7WCP7kRklY01rH5q5gJ9Q1UV+bOj2fQdXDmQ5Bgo\n41jseh44gkbuXAeWcSDrDkJCrfvlNqFobTmUb8cdb9aQlHYfOJ31367LJspiw2SY\nmCbnLQ5sMnyBiMkcn0GfBV6IAkZVN73DPa8a1m/0Qrrv1GmBJFVbuZd9d/hAWpHa\nekhXPq0Sta+RNDfBR3aI5lAmVA17qRGiubQYJ+Ldq0aRJ40fGE51ctoSU/5RMcmh\n6+Qro+jSC94L46xMFp+1J5atgB1p/jVzTT/Ws7SLyotYUSL8zU7tcLiycQXs\n-----END RSA PRIVATE KEY-----\n'

const conn_test_cert_der = conn_test_pem_to_der(conn_test_cert_pem)
const conn_test_cert_framed = conn_test_build_fake_certificate(conn_test_cert_der)!

fn conn_test_pem_to_der(pem string) []u8 {
	body :=
		pem.replace('-----BEGIN CERTIFICATE-----', '').replace('-----END CERTIFICATE-----', '').replace('\n', '').trim_space()
	return base64.decode(body)
}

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
	return ks_ext.data[6..6 + key_exchange_len]
}

fn conn_test_build_fake_server_hello(server_random []u8, key_exchange []u8) ![]u8 {
	sv_data := [u8(tls_version_1_3 >> 8), u8(tls_version_1_3)]
	sv_ext := encode_extension(ext_supported_versions, sv_data)!

	mut ks_entry := []u8{cap: 4 + key_exchange.len}
	ks_entry << u8(named_group_secp256r1 >> 8)
	ks_entry << u8(named_group_secp256r1)
	ks_entry << u8(key_exchange.len >> 8)
	ks_entry << u8(key_exchange.len)
	ks_entry << key_exchange
	ks_ext := encode_extension(ext_key_share, ks_entry)!

	extensions_len := sv_ext.len + ks_ext.len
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
	body << sv_ext
	body << ks_ext
	return encode_handshake_message(.server_hello, body)!
}

fn conn_test_build_fake_encrypted_extensions(server_transport_params QuicTransportParameters) ![]u8 {
	encoded_tp := encode_transport_parameters(server_transport_params)!
	tp_ext := encode_extension(ext_quic_transport_parameters, encoded_tp)!

	name_bytes := h3_test_payload('h3')
	list_len := 1 + name_bytes.len
	mut alpn_data := []u8{cap: 2 + list_len}
	alpn_data << u8(list_len >> 8)
	alpn_data << u8(list_len)
	alpn_data << u8(name_bytes.len)
	alpn_data << name_bytes
	alpn_ext := encode_extension(ext_alpn, alpn_data)!

	extensions_len := alpn_ext.len + tp_ext.len
	mut body := []u8{cap: 2 + extensions_len}
	body << u8(extensions_len >> 8)
	body << u8(extensions_len)
	body << alpn_ext
	body << tp_ext
	return encode_handshake_message(.encrypted_extensions, body)!
}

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

// h3_test_next_app_pn is a 1-RTT packet number the fake server has not used yet. The
// client discards a repeated packet number as a duplicate (RFC 9000 §12.3).
fn h3_test_next_app_pn(c &QuicConn) u64 {
	largest := c.pn_spaces.application_data.largest_received or { return 0 }
	return largest + 1
}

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

// Recover the client's CRYPTO stream at one encryption level from the
// single-packet datagrams emitted by dial and poll in this fixture.
fn h3_test_client_crypto(outgoing []QuicDatagram, level LongPacketType, secret []u8) ![]u8 {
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
		mut packet := datagram.bytes.clone()
		opened := unprotect_packet(mut packet, offset, .long, keys, none)!
		for frame in parse_frames(opened.payload)! {
			if frame is CryptoFrame {
				stream.add(frame.offset, frame.data)!
			}
		}
	}
	return stream.data()
}

// Return the fake server's write keys for subsequent HTTP/3 traffic.
fn drive_to_established(own_params QuicTransportParameters, peer_params QuicTransportParameters) !(&QuicConn, QuicPacketProtectionKeys, u64) {
	mut now := u64(1000)
	mut c, initial_dg := dial(DialParams{
		server_name:          'example.com'
		ca_bundle_pem:        conn_test_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: own_params
	}, now)!
	assert initial_dg.bytes.len >= min_initial_datagram_size
	initial, _ := parse_long_header(initial_dg.bytes)!
	assert initial.typ == .initial
	initial_secrets := derive_initial_secrets(initial.dcid)!
	client_hello := h3_test_client_crypto([initial_dg], .initial, initial_secrets.client)!
	initial_server_keys := derive_packet_protection_keys(initial_secrets.server)!

	server_initial_scid := [u8(0xaa), 0xbb, 0xcc, 0xdd]

	server_pub, server_priv := ecdsa.generate_key(nid: .prime256v1)!
	defer {
		server_pub.free()
		unsafe { server_priv.free() }
	}
	server_ecdhe_public_bytes := server_pub.uncompressed_bytes()!
	server_random := []u8{len: 32, init: 0x22}
	client_key_exchange := conn_test_extract_client_hello_key_exchange(client_hello)!
	client_pub := ecdsa.PublicKey.from_uncompressed_bytes(client_key_exchange, nid: .prime256v1)!
	defer {
		client_pub.free()
	}
	server_shared_secret := server_priv.derive_shared_secret(client_pub)!
	server_hello_framed := conn_test_build_fake_server_hello(server_random, server_ecdhe_public_bytes)!

	early_secret := derive_early_secret()!
	mut server_transcript := conn_test_concat_bytes(client_hello, server_hello_framed)
	ch_sh_hash := sha256.sum256(server_transcript)
	server_handshake_secrets := derive_handshake_secrets(early_secret, server_shared_secret, ch_sh_hash)!

	sh_payload := encode_crypto_frame(0, server_hello_framed)!
	sh_datagram := build_fake_long_header_packet(.initial, c.scid, server_initial_scid, 0, sh_payload, initial_server_keys)!
	result1 := c.poll(sh_datagram.bytes, now)!
	assert result1.events.len == 0
	assert c.client_handshake().state() == .wait_encrypted_extensions
	now += 10

	hs_keys_server := derive_packet_protection_keys(server_handshake_secrets.server_secret)!
	mut ee_params := peer_params
	ee_params.initial_source_connection_id = server_initial_scid
	ee_params.original_destination_connection_id = initial.dcid
	ee_framed := conn_test_build_fake_encrypted_extensions(ee_params)!
	ee_payload := encode_crypto_frame(0, ee_framed)!
	ee_datagram := build_fake_long_header_packet(.handshake, c.scid, server_initial_scid, 0, ee_payload, hs_keys_server)!
	result2 := c.poll(ee_datagram.bytes, now)!
	assert result2.events.len == 0
	assert c.client_handshake().state() == .wait_certificate
	now += 10

	// Install the self-signed fixture after recording Certificate, as a
	// successful trust check would. Each connection owns its chain.
	real_chain := mbedtls.build_certificate_chain([conn_test_cert_der])!
	mut client_hs := c.client_handshake()
	client_hs.accumulate(conn_test_cert_framed)
	client_hs.verified_chain = &VerifiedCertificateChain{
		chain: real_chain
	}
	client_hs.certificate_transcript_hash = client_hs.transcript_hash()
	client_hs.state = .wait_certificate_verify

	server_transcript << ee_framed
	server_transcript << conn_test_cert_framed
	signed_content := certificate_verify_signed_content(.server, sha256.sum256(server_transcript))
	sig := conn_test_sign_certificate_verify(signed_content)!
	cv_framed := conn_test_build_fake_certificate_verify(sig_scheme_rsa_pss_rsae_sha256, sig)!
	cv_msg, _ := parse_handshake_message(cv_framed)!
	client_hs.process_certificate_verify(cv_msg, cv_framed)!
	assert c.client_handshake().state() == .wait_finished

	server_transcript << cv_framed
	finished_verify_data := compute_finished_verify_data(server_handshake_secrets.server_secret, sha256.sum256(server_transcript))!
	finished_framed := encode_handshake_message(.finished, finished_verify_data)!
	finished_payload := encode_crypto_frame(u64(ee_framed.len), finished_framed)!
	finished_datagram := build_fake_long_header_packet(.handshake, c.scid, server_initial_scid, 1, finished_payload, hs_keys_server)!
	result3 := c.poll(finished_datagram.bytes, now)!
	assert result3.events.len == 0
	assert c.client_handshake().state() == .connected
	now += 10

	server_transcript << finished_framed
	server_finished_hash := sha256.sum256(server_transcript)
	client_finished := h3_test_client_crypto(result3.outgoing, .handshake, server_handshake_secrets.client_secret)!
	msg, consumed := parse_handshake_message(client_finished)!
	assert consumed == client_finished.len
	assert msg.typ == .finished
	assert verify_finished(server_handshake_secrets.client_secret, server_finished_hash, msg.body)!

	server_app := derive_application_secrets(server_handshake_secrets.handshake_secret, server_finished_hash)!
	server_app_keys := derive_packet_protection_keys(server_app.server_secret)!
	mut hs_done_payload := [u8(frame_type_handshake_done)]
	hs_done_payload << [u8(0), 0, 0, 0]
	hs_done_datagram := build_fake_one_rtt_packet(c.scid, 0, hs_done_payload, server_app_keys, false)!
	result4 := c.poll(hs_done_datagram.bytes, now)!
	assert result4.events.any(it.kind == .handshake_confirmed)
	assert c.state() == .established
	now += 10

	return c, server_app_keys, now
}

// -----------------------------------------------------------------------
// H3Conn tests
// -----------------------------------------------------------------------

fn h3_test_conn() !(&QuicConn, &H3Conn, QuicPacketProtectionKeys, u64) {
	mut c, server_app_keys, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	mut h := new_h3_conn(mut c, H3ConnParams{
		settings:                     [
			H3Setting{
				identifier: qpack_settings_max_table_capacity_id
				value:      4096
			},
			H3Setting{
				identifier: qpack_settings_blocked_streams_id
				value:      1
			},
		]
		own_qpack_max_table_capacity: 4096
	})
	// established()/open_own_streams_if_ready need at least one poll() past
	// drive_to_established's own last poll() to actually queue our own
	// control+QPACK streams (queue-now-drain-later, same as QuicConn
	// itself) -- feed `none` to just run the H3Conn-side bookkeeping.
	h.poll(none, now)!
	return c, h, server_app_keys, now
}

// server_uni_stream_frame builds a STREAM frame for the `n`th server-
// initiated unidirectional stream (RFC 9000 §2.1: base 3, step 4) carrying
// `payload` at offset 0, FIN'd -- for tests that send exactly one shot per
// fake stream.
fn server_uni_stream_frame(n u64, payload []u8) ![]u8 {
	stream_id := u64(3) + n * 4
	return encode_stream_frame(stream_id, 0, payload, true, true)
}

// server_uni_stream_continuation_frame builds a NON-FIN STREAM frame for
// the `n`th server-initiated unidirectional stream at `offset` -- for
// tests that deliver one logical uni stream's bytes across more than one
// poll() call (e.g. simulating an encoder-stream instruction that arrives
// later than an earlier frame on that SAME stream, not a second stream).
fn server_uni_stream_continuation_frame(n u64, offset u64, payload []u8) ![]u8 {
	stream_id := u64(3) + n * 4
	return encode_stream_frame(stream_id, offset, payload, false, true)
}

const h3_test_control_header = encode_h3_control_stream_header()!
const h3_test_empty_settings = encode_settings_frame([]H3Setting{})!
const h3_test_control_with_settings = conn_test_concat_bytes(h3_test_control_header, h3_test_empty_settings)
const h3_test_data_frame = encode_data_frame([u8(1), 2, 3])!
const h3_test_x_payload = h3_test_payload('x')
const h3_test_x_frame = encode_data_frame(h3_test_x_payload)!

fn h3_test_payload(text string) []u8 {
	// Encoders copy these static literals into their buffers. Assertions only read them.
	return unsafe { text.str.vbytes(text.len) }
}

fn (mut e QpackEncoder) encode_h3_test_field(stream_id u64, name string, value string) !QpackEncodedFieldSection {
	lines := [QpackFieldLine{
		name:  name
		value: value
	}]
	return e.encode_field_section(stream_id, lines)
}

fn test_h3_conn_stream_setup_and_duplicate_settings() {
	mut c, mut h, server_keys, now := h3_test_conn()!
	defer {
		c.free()
	}
	assert h.established()
	opened := h.poll(none, now)!
	assert opened.outgoing.len > 0
	assert h.own_control_stream_id != none
	assert h.own_qpack_encoder_stream_id != none
	assert h.own_qpack_decoder_stream_id != none

	// An unknown stream type must not claim the peer's control stream.
	mut buf := encode_varint(u64(0x40))!
	buf << [u8(1), 2, 3, 4]
	unknown := server_uni_stream_frame(0, buf)!
	first := build_fake_one_rtt_packet(c.scid, h3_test_next_app_pn(c), unknown, server_keys, false)!
	ignored := h.poll(first.bytes, now + 1)!
	assert ignored.events.len == 0, ignored.events.str()
	assert h.peer_control_stream_id == none

	control := server_uni_stream_continuation_frame(1, 0, h3_test_control_with_settings)!
	second := build_fake_one_rtt_packet(c.scid, h3_test_next_app_pn(c), control, server_keys, false)!
	result := h.poll(second.bytes, now + 2)!
	assert h.peer_control_stream_id? == 7
	assert result.events.any(it.kind == .settings_received)
	check_qpack_exchange(mut h, server_keys, now + 3)!

	// Keep two frames in one read and check that the first SETTINGS
	// still counts after intervening traffic on the QPACK streams.
	tail := conn_test_concat_bytes(encode_goaway_frame(4)!, h3_test_empty_settings)
	offset := u64(h3_test_control_with_settings.len)
	duplicate := server_uni_stream_continuation_frame(1, offset, tail)!
	packet := build_fake_one_rtt_packet(c.scid, h3_test_next_app_pn(c), duplicate, server_keys, false)!
	h.poll(packet.bytes, now + 4) or {
		assert err.code() == int(H3ErrorCode.frame_unexpected), err.msg()
		return
	}
	assert false, 'a second SETTINGS frame on the control stream must be a connection error'
}

// The unknown and control streams used server indices 0 and 1.
// The next two streams carry the QPACK encoder and decoder instructions.
fn check_qpack_exchange(mut h H3Conn, server_keys QuicPacketProtectionKeys, now u64) ! {
	mut peer_encoder := new_qpack_encoder()
	set_cap_instr := peer_encoder.set_capacity(4096, 4096)!
	encoded := peer_encoder.encode_h3_test_field(0, 'x-test', 'hello')!

	mut enc_stream_buf := encode_qpack_encoder_stream_header()!
	enc_stream_buf << set_cap_instr
	enc_stream_buf << encoded.encoder_instructions
	enc_frame := server_uni_stream_frame(2, enc_stream_buf)!
	enc_datagram := build_fake_one_rtt_packet(h.qc.scid, h3_test_next_app_pn(h.qc), enc_frame, server_keys, false)!
	h.poll(enc_datagram.bytes, now)!

	dec_header := encode_qpack_decoder_stream_header()!
	dec_frame := server_uni_stream_frame(3, dec_header)!
	dec_datagram := build_fake_one_rtt_packet(h.qc.scid, h3_test_next_app_pn(h.qc), dec_frame, server_keys, false)!
	h.poll(dec_datagram.bytes, now)!
	assert h.peer_control_stream_id or { return error('missing control stream ID') } == 7
	assert h.peer_qpack_encoder_stream_id or { return error('missing encoder stream ID') } == 11
	assert h.peer_qpack_decoder_stream_id or { return error('missing decoder stream ID') } == 15

	stream_id := h.open_request_stream()!
	h.poll(none, now)!

	headers_frame := encode_headers_frame(encoded.field_section)!
	req_stream_frame := encode_stream_frame(stream_id, 0, headers_frame, true, true)!
	req_datagram := build_fake_one_rtt_packet(h.qc.scid, h3_test_next_app_pn(h.qc), req_stream_frame, server_keys, false)!
	result := h.poll(req_datagram.bytes, now)!
	headers_ev := result.events.filter(it.kind == .response_headers)
	assert headers_ev.len == 1, result.events.str()
	assert headers_ev[0].stream_id or { return error('missing response stream ID') } == stream_id
	assert headers_ev[0].headers.len == 1
	assert headers_ev[0].headers[0].name == 'x-test'
	assert headers_ev[0].headers[0].value == 'hello'
}

// RFC 9110 §15.2: a 103 followed by a 200 used to deliver the 103 as
// final headers and the 200 as trailers. Both statuses use static QPACK
// entries, so this response can be decoded even while another is blocked.
fn check_interim_response(mut h H3Conn, mut peer_encoder QpackEncoder, server_keys QuicPacketProtectionKeys, now u64) ! {
	stream_id := h.open_request_stream()!

	interim := peer_encoder.encode_h3_test_field(stream_id, ':status', '103')!
	assert interim.encoder_instructions.len == 0, 'a static-table-only reference must not need an encoder instruction'
	final := peer_encoder.encode_h3_test_field(stream_id, ':status', '200')!
	assert final.encoder_instructions.len == 0

	mut body := encode_headers_frame(interim.field_section)!
	body << encode_headers_frame(final.field_section)!
	req_stream_frame := encode_stream_frame(stream_id, 0, body, false, true)!
	req_datagram := build_fake_one_rtt_packet(h.qc.scid, h3_test_next_app_pn(h.qc), req_stream_frame, server_keys, false)!
	result := h.poll(req_datagram.bytes, now)!

	trailers_ev := result.events.filter(it.kind == .response_trailers)
	assert trailers_ev.len == 0, '103 must never be misdelivered as trailers: ${result.events.str()}'
	headers_ev := result.events.filter(it.kind == .response_headers)
	assert headers_ev.len == 1, 'exactly one response_headers event, for the 200, not the discarded 103: ${result.events.str()}'
	assert headers_ev[0].stream_id or { return error('missing response stream ID') } == stream_id
	assert headers_ev[0].headers.len == 1
	assert headers_ev[0].headers[0].name == ':status'
	assert headers_ev[0].headers[0].value == '200', 'the delivered response_headers must be the FINAL response, not the discarded 1xx interim one'
}

// A pooled connection must release per-request state without disturbing
// other requests that are still in flight (regression for PR #28129).
fn test_h3_conn_request_cleanup_and_cancel_push_error() {
	mut c, mut h, server_keys, now := h3_test_conn()!
	defer {
		c.free()
	}
	failed := h.open_request_stream()!
	active := h.open_request_stream()!
	h.poll(none, now)!
	for id in [failed, active] {
		assert id in h.request_streams
		assert id in h.request_decoders
	}

	// DATA before HEADERS fails the HTTP/3 request, but the peer can
	// still send on the underlying QUIC stream until it sends FIN.
	data := encode_stream_frame(failed, 0, h3_test_data_frame, false, true)!
	bad := build_fake_one_rtt_packet(c.scid, h3_test_next_app_pn(c), data, server_keys, false)!
	rejected := h.poll(bad.bytes, now)!
	errors := rejected.events.filter(it.kind == .request_error)
	assert errors.len == 1
	assert errors[0].stream_id? == failed
	assert failed !in h.request_streams
	assert failed !in h.request_decoders
	assert failed in h.dead_request_streams
	assert active in h.request_streams
	assert active in h.request_decoders

	mut peer_encoder := new_qpack_encoder()
	final := peer_encoder.encode_h3_test_field(active, ':status', '200')!
	headers := encode_headers_frame(final.field_section)!
	response := encode_stream_frame(active, 0, headers, true, true)!
	good := build_fake_one_rtt_packet(c.scid, h3_test_next_app_pn(c), response, server_keys, false)!
	completed := h.poll(good.bytes, now + 1)!
	ended := completed.events.filter(it.kind == .response_ended)
	assert ended.len == 1
	assert ended[0].stream_id? == active
	assert active !in h.request_streams
	assert active !in h.request_decoders
	assert active !in h.dead_request_streams
	assert failed in h.dead_request_streams

	// Only the failed stream's own FIN can release its remaining entry here.
	fin := encode_stream_frame(failed, u64(h3_test_data_frame.len), []u8{}, true, true)!
	last := build_fake_one_rtt_packet(c.scid, h3_test_next_app_pn(c), fin, server_keys, false)!
	h.poll(last.bytes, now + 2)!
	assert failed !in h.dead_request_streams

	// The connection survived the request error. CANCEL_PUSH
	// for an unauthorized push ID must fail the entire connection.
	assert h.established()
	buf := conn_test_concat_bytes(h3_test_control_with_settings, encode_cancel_push_frame(0)!)
	frame := server_uni_stream_frame(0, buf)!
	datagram := build_fake_one_rtt_packet(c.scid, h3_test_next_app_pn(c), frame, server_keys, false)!
	h.poll(datagram.bytes, now + 3) or {
		assert err.code() == int(H3ErrorCode.id_error), err.msg()
		return
	}
	assert false, 'CANCEL_PUSH must be rejected when no push ID was authorized'
}

// test_h3_conn_blocked_headers_retry_after_delayed_encoder_instruction is
// the standout new-integration-behavior case (no direct Phase 10/11 test
// precedent): a HEADERS frame referencing a dynamic-table entry arrives
// BEFORE the encoder-stream instruction that inserts it -- entirely
// ordinary under real network reordering/pacing, since request and
// encoder streams are independent QUIC streams with no ordering guarantee
// between them. QpackDecoder.decode_field_section must report the section
// blocked (not deliver garbage, not error), and H3Conn must queue it and
// automatically retry once the withheld instruction finally arrives.
fn test_h3_conn_blocked_headers_retry_after_delayed_encoder_instruction() {
	mut c, mut h, server_keys, now := h3_test_conn()!
	defer {
		c.free()
	}
	mut peer_encoder := new_qpack_encoder()
	set_cap_instr := peer_encoder.set_capacity(4096, 4096)!
	encoded := peer_encoder.encode_h3_test_field(0, 'x-blocked', 'later')!

	// Set the capacity so the decoder is READY to accept an insert, but
	// deliberately withhold the insert instruction itself -- a NON-FIN
	// frame on the encoder stream (index 1), since a second frame carrying
	// the withheld instruction follows LATER on this SAME stream, not as a
	// new one (QPACK permits at most one encoder stream per peer).
	enc_header := encode_qpack_encoder_stream_header()!
	cap_bytes := conn_test_concat_bytes(enc_header, set_cap_instr)
	cap_frame := server_uni_stream_continuation_frame(1, 0, cap_bytes)!
	cap_datagram := build_fake_one_rtt_packet(c.scid, h3_test_next_app_pn(c), cap_frame, server_keys, false)!
	h.poll(cap_datagram.bytes, now)!

	stream_id := h.open_request_stream()!
	h.poll(none, now)!

	headers_frame := encode_headers_frame(encoded.field_section)!
	req_stream_frame := encode_stream_frame(stream_id, 0, headers_frame, false, true)!
	req_datagram := build_fake_one_rtt_packet(c.scid, h3_test_next_app_pn(c), req_stream_frame, server_keys, false)!
	blocked_result := h.poll(req_datagram.bytes, now)!
	assert !blocked_result.events.any(it.kind == .response_headers), blocked_result.events.str()

	assert h.blocked_sections.len == 1
	check_interim_response(mut h, mut peer_encoder, server_keys, now + 1)!
	assert h.blocked_sections.len == 1
	assert h.blocked_sections[0].stream_id == stream_id

	// Deliver the previously-withheld insert instruction as a continuation
	// of the SAME encoder stream, in a LATER poll() call.
	insert_frame := server_uni_stream_continuation_frame(1, u64(cap_bytes.len), encoded.encoder_instructions)!
	insert_datagram := build_fake_one_rtt_packet(c.scid, h3_test_next_app_pn(c), insert_frame, server_keys, false)!
	unblocked_result := h.poll(insert_datagram.bytes, now + 2)!
	assert h.blocked_sections.len == 0
	headers_ev := unblocked_result.events.filter(it.kind == .response_headers)
	assert headers_ev.len == 1, unblocked_result.events.str()
	assert headers_ev[0].stream_id? == stream_id
	assert headers_ev[0].headers[0].name == 'x-blocked'
	assert headers_ev[0].headers[0].value == 'later'

	// The encoder stream arrived before the control stream. Its instructions
	// do not satisfy the requirement for SETTINGS first on the control stream.
	assert h.peer_control_stream_id == none
	header := conn_test_concat_bytes(h3_test_control_header, encode_goaway_frame(0)!)
	frame := server_uni_stream_frame(0, header)!
	datagram := build_fake_one_rtt_packet(c.scid, h3_test_next_app_pn(c), frame, server_keys, false)!
	h.poll(datagram.bytes, now + 3) or {
		assert err.code() == int(H3ErrorCode.missing_settings), err.msg()
		return
	}
	assert false, 'GOAWAY before SETTINGS must be a connection error'
}

// h3_test_request_bytes delivers `bytes` on request stream `stream_id` at
// `offset`, as the fake server, and polls once.
fn h3_test_request_bytes(mut c QuicConn, mut h H3Conn, keys QuicPacketProtectionKeys, stream_id u64, offset u64, bytes []u8, fin bool, now u64) !H3PollResult {
	frame := encode_stream_frame(stream_id, offset, bytes, fin, true)!
	datagram := build_fake_one_rtt_packet(c.scid, h3_test_next_app_pn(c), frame, keys, false)!
	return h.poll(datagram.bytes, now)!
}

// h3_test_status_200_headers_frame returns a HEADERS frame holding only
// `:status: 200`, a QPACK static-table entry, so it decodes at once.
fn h3_test_status_200_headers_frame(stream_id u64) ![]u8 {
	mut peer_encoder := new_qpack_encoder()
	section := peer_encoder.encode_field_section(stream_id, [
		QpackFieldLine{
			name:  ':status'
			value: '200'
		},
	])!
	return encode_headers_frame(section.field_section)!
}

// h3_test_frame_header returns a frame's type and declared length, with
// none of its payload.
fn h3_test_frame_header(frame_type u64, length u64) ![]u8 {
	mut out := encode_varint(frame_type)!
	out << encode_varint(length)!
	return out
}

// RFC 9114 §6.1: "Clients MUST treat receipt of a server-initiated
// bidirectional stream as a connection error of type
// H3_STREAM_CREATION_ERROR unless such an extension has been negotiated."
fn test_h3_conn_server_opened_bidirectional_stream_is_a_connection_error() {
	mut c, mut h, server_keys, now := h3_test_conn()!
	defer {
		c.free()
	}
	// Stream 1 is the first server-initiated bidirectional stream (RFC 9000 §2.1).
	h3_test_request_bytes(mut c, mut h, server_keys, 1, 0, [u8(0x21), 0], false, now) or {
		assert err.code() == int(H3ErrorCode.stream_creation_error), err.msg()
		return
	}
	assert false, 'a server-opened bidirectional stream must close the connection'
}

fn h3_test_append_response_data(mut dst []u8, events []H3Event) {
	for ev in events {
		if ev.kind == .response_data {
			dst << ev.data
		}
	}
}

// A DATA frame's payload reaches the caller as it arrives: the request
// stream holds none of it while the rest of the frame is still to come.
fn test_h3_conn_data_frame_payload_is_handed_on_as_it_arrives() {
	mut c, mut h, server_keys, now := h3_test_conn()!
	defer {
		c.free()
	}
	stream_id := h.open_request_stream()!
	h.poll(none, now)!
	mut payload := []u8{len: 3000}
	for i in 0 .. payload.len {
		payload[i] = u8(i % 251)
	}
	mut first := h3_test_status_200_headers_frame(stream_id)!
	first << h3_test_frame_header(h3_frame_data, u64(payload.len))!
	first << payload[..1000]
	mut got := []u8{cap: payload.len}
	r1 := h3_test_request_bytes(mut c, mut h, server_keys, stream_id, 0, first, false, now)!
	assert r1.events.any(it.kind == .response_headers), r1.events.str()
	h3_test_append_response_data(mut got, r1.events)
	assert got == payload[..1000], 'the first 1000 payload bytes must be handed on at once, got ${got.len}'
	decoder := h.request_decoders[stream_id] or { panic('the stream is still open') }
	assert decoder.pending_len() == 0
	r2 := h3_test_request_bytes(mut c, mut h, server_keys, stream_id, u64(first.len), payload[1000..2000], false,
		now)!
	h3_test_append_response_data(mut got, r2.events)
	assert got == payload[..2000]
	r3 := h3_test_request_bytes(mut c, mut h, server_keys, stream_id, u64(first.len + 1000), payload[2000..],
		true, now)!
	h3_test_append_response_data(mut got, r3.events)
	assert got == payload
	assert r3.events.any(it.kind == .response_ended), r3.events.str()
}

// An unknown or grease frame's payload is dropped as it arrives (RFC 9114
// §9), and the frames after it still decode.
fn test_h3_conn_unknown_frame_payload_is_discarded_as_it_arrives() {
	mut c, mut h, server_keys, now := h3_test_conn()!
	defer {
		c.free()
	}
	stream_id := h.open_request_stream()!
	h.poll(none, now)!
	grease := u64(0x1f * 3 + 0x21) // RFC 9114 §7.2.8
	mut first := h3_test_status_200_headers_frame(stream_id)!
	first << h3_test_frame_header(grease, 5000)!
	first << []u8{len: 2000, init: u8(0xaa)}
	h3_test_request_bytes(mut c, mut h, server_keys, stream_id, 0, first, false, now)!
	decoder := h.request_decoders[stream_id] or { panic('the stream is still open') }
	assert decoder.pending_len() < 16, 'held ${decoder.pending_len()} bytes of an unknown frame'
	payload := h3_test_payload('ok')
	data_frame := encode_data_frame(payload)!
	mut rest := []u8{len: 3000, cap: 3000 + data_frame.len, init: u8(0xbb)}
	rest << data_frame
	r := h3_test_request_bytes(mut c, mut h, server_keys, stream_id, u64(first.len), rest, true, now)!
	data := r.events.filter(it.kind == .response_data)
	assert data.len == 1, r.events.str()
	assert data[0].data == payload
	assert r.events.any(it.kind == .response_ended), r.events.str()
}

// A frame type Table 1 does not allow on a request stream is a connection
// error once its frame header is read, before its declared payload arrives.
fn test_h3_conn_forbidden_frame_type_on_request_stream_is_rejected_before_its_payload() {
	for frame_type in [h3_frame_settings, h3_frame_goaway, u64(0x02)] {
		mut c, mut h, server_keys, now := h3_test_conn()!
		stream_id := h.open_request_stream()!
		h.poll(none, now)!
		mut bytes := h3_test_status_200_headers_frame(stream_id)!
		bytes << h3_test_frame_header(frame_type, 50_000)!
		bytes << [u8(1), 2, 3, 4]
		h3_test_request_bytes(mut c, mut h, server_keys, stream_id, 0, bytes, false, now) or {
			assert err.code() == int(H3ErrorCode.frame_unexpected), 'type 0x${frame_type.hex()}: ${err.msg()}'
			c.free()
			continue
		}
		c.free()
		assert false, 'type 0x${frame_type.hex()} on a request stream must close the connection at once'
	}
}

// A HEADERS frame declared larger than 1 MiB fails its request with
// H3_EXCESSIVE_LOAD before any of the payload is held.
fn test_h3_conn_oversized_headers_frame_fails_the_request_before_buffering() {
	mut c, mut h, server_keys, now := h3_test_conn()!
	defer {
		c.free()
	}
	stream_id := h.open_request_stream()!
	h.poll(none, now)!
	mut bytes := h3_test_frame_header(h3_frame_headers, 2 * 1024 * 1024)!
	bytes << [u8(0), 0, 0, 0]
	r := h3_test_request_bytes(mut c, mut h, server_keys, stream_id, 0, bytes, false, now)!
	errs := r.events.filter(it.kind == .request_error)
	assert errs.len == 1, r.events.str()
	assert errs[0].error_code or { 0 } == H3ErrorCode.excessive_load.code()
	assert stream_id !in h.request_decoders
}

// A FIN inside a DATA frame does not end the response: the bytes that came
// are handed on, and the stream is not reported complete.
fn test_h3_conn_fin_inside_a_data_frame_does_not_end_the_response() {
	mut c, mut h, server_keys, now := h3_test_conn()!
	defer {
		c.free()
	}
	stream_id := h.open_request_stream()!
	h.poll(none, now)!
	mut bytes := h3_test_status_200_headers_frame(stream_id)!
	bytes << h3_test_frame_header(h3_frame_data, 10)!
	bytes << [u8(1), 2, 3, 4]
	r := h3_test_request_bytes(mut c, mut h, server_keys, stream_id, 0, bytes, false, now)!
	assert !r.events.any(it.kind == .response_ended), r.events.str()
	h3_test_request_bytes(mut c, mut h, server_keys, stream_id, u64(bytes.len), []u8{}, true, now) or {
		assert err.code() == int(H3ErrorCode.frame_error)
		return
	}
	assert false, 'expected H3_FRAME_ERROR on FIN inside a frame'
}

// An empty DATA frame gives no response_data event: data events carry
// bytes only. (dev gave one empty event per empty DATA frame.)
fn test_h3_conn_empty_data_frame_gives_no_data_event() {
	mut c, mut h, server_keys, now := h3_test_conn()!
	defer {
		c.free()
	}
	stream_id := h.open_request_stream()!
	h.poll(none, now)!
	mut bytes := h3_test_status_200_headers_frame(stream_id)!
	bytes << encode_data_frame([]u8{})!
	bytes << h3_test_x_frame
	r := h3_test_request_bytes(mut c, mut h, server_keys, stream_id, 0, bytes, true, now)!
	data := r.events.filter(it.kind == .response_data)
	assert data.len == 1, r.events.str()
	assert data[0].data == h3_test_x_payload
}

// A FIN inside a trailing HEADERS frame does not end the response: the
// frame never arrived whole (RFC 9114 §7.1).
fn test_h3_conn_fin_inside_a_trailing_headers_frame_does_not_end_the_response() {
	mut c, mut h, server_keys, now := h3_test_conn()!
	defer {
		c.free()
	}
	stream_id := h.open_request_stream()!
	h.poll(none, now)!
	mut bytes := h3_test_status_200_headers_frame(stream_id)!
	bytes << h3_test_x_frame
	trailers := h3_test_status_200_headers_frame(stream_id)!
	bytes << trailers[..trailers.len - 1]
	r := h3_test_request_bytes(mut c, mut h, server_keys, stream_id, 0, bytes, false, now)!
	assert r.events.any(it.kind == .response_data), r.events.str()
	assert !r.events.any(it.kind == .response_ended), r.events.str()
	h3_test_request_bytes(mut c, mut h, server_keys, stream_id, u64(bytes.len), []u8{}, true, now) or {
		assert err.code() == int(H3ErrorCode.frame_error)
		return
	}
	assert false, 'expected H3_FRAME_ERROR on FIN inside a frame'
}

// A FIN inside a frame header does not end the response either.
fn test_h3_conn_fin_inside_a_frame_header_does_not_end_the_response() {
	mut c, mut h, server_keys, now := h3_test_conn()!
	defer {
		c.free()
	}
	stream_id := h.open_request_stream()!
	h.poll(none, now)!
	mut bytes := h3_test_status_200_headers_frame(stream_id)!
	bytes << h3_test_x_frame
	header := h3_test_frame_header(h3_frame_headers, 300)!
	assert header.len == 3
	bytes << header[..2]
	r := h3_test_request_bytes(mut c, mut h, server_keys, stream_id, 0, bytes, false, now)!
	assert r.events.any(it.kind == .response_data), r.events.str()
	assert !r.events.any(it.kind == .response_ended), r.events.str()
	h3_test_request_bytes(mut c, mut h, server_keys, stream_id, u64(bytes.len), []u8{}, true, now) or {
		assert err.code() == int(H3ErrorCode.frame_error)
		return
	}
	assert false, 'expected H3_FRAME_ERROR on FIN inside a frame'
}

// A FIN inside the payload of an unknown frame does not end the response:
// the frame was cut short (RFC 9114 §7.1).
fn test_h3_conn_fin_inside_an_unknown_frame_payload_does_not_end_the_response() {
	mut c, mut h, server_keys, now := h3_test_conn()!
	defer {
		c.free()
	}
	stream_id := h.open_request_stream()!
	h.poll(none, now)!
	mut bytes := h3_test_status_200_headers_frame(stream_id)!
	bytes << h3_test_frame_header(u64(0x21), 5000)!
	bytes << []u8{len: 2000, init: 7}
	r := h3_test_request_bytes(mut c, mut h, server_keys, stream_id, 0, bytes, false, now)!
	assert r.events.any(it.kind == .response_headers), r.events.str()
	assert !r.events.any(it.kind == .response_ended), r.events.str()
	h3_test_request_bytes(mut c, mut h, server_keys, stream_id, u64(bytes.len), []u8{}, true, now) or {
		assert err.code() == int(H3ErrorCode.frame_error)
		return
	}
	assert false, 'expected H3_FRAME_ERROR on FIN inside a frame'
}

// An empty DATA frame before HEADERS is still DATA before HEADERS: the
// request fails, as it does for a DATA frame with a payload.
fn test_h3_conn_empty_data_frame_before_headers_fails_the_request() {
	mut c, mut h, server_keys, now := h3_test_conn()!
	defer {
		c.free()
	}
	stream_id := h.open_request_stream()!
	h.poll(none, now)!
	mut bytes := encode_data_frame([]u8{})!
	bytes << h3_test_status_200_headers_frame(stream_id)!
	r := h3_test_request_bytes(mut c, mut h, server_keys, stream_id, 0, bytes, false, now)!
	assert r.events.any(it.kind == .request_error), r.events.str()
	assert !r.events.any(it.kind == .response_headers), r.events.str()
}

// Each response_data event names the stream its bytes arrived on, so a
// caller with several requests open can route it.
fn test_h3_conn_data_events_carry_their_stream_id() {
	mut c, mut h, server_keys, now := h3_test_conn()!
	defer {
		c.free()
	}
	first_id := h.open_request_stream()!
	second_id := h.open_request_stream()!
	h.poll(none, now)!
	assert second_id != 0 && second_id != first_id
	mut bytes := h3_test_status_200_headers_frame(second_id)!
	payload := h3_test_payload('second')
	bytes << encode_data_frame(payload)!
	r := h3_test_request_bytes(mut c, mut h, server_keys, second_id, 0, bytes, false, now)!
	data := r.events.filter(it.kind == .response_data)
	assert data.len == 1, r.events.str()
	got_id := data[0].stream_id or { panic('a data event without a stream ID') }
	assert got_id == second_id
	assert data[0].data == payload
}

fn test_h3_conn_fin_before_missing_stream_data_waits_for_reassembly() {
	mut c, mut h, server_keys, now := h3_test_conn()!
	defer {
		c.free()
	}
	stream_id := h.open_request_stream()!
	h.poll(none, now)!
	mut bytes := h3_test_status_200_headers_frame(stream_id)!
	payload := h3_test_payload('xyz')
	bytes << encode_data_frame(payload)!
	last := bytes.len - 1
	early := h3_test_request_bytes(mut c, mut h, server_keys, stream_id, u64(last), bytes[last..], true, now)!
	assert !early.events.any(it.kind == .response_ended), early.events.str()
	done := h3_test_request_bytes(mut c, mut h, server_keys, stream_id, 0, bytes[..last], false, now)!
	assert done.events.any(it.kind == .response_data && it.data == payload), done.events.str()
	assert done.events.any(it.kind == .response_ended), done.events.str()
}

fn test_classify_h3_unidirectional_stream_type_known_kinds() {
	assert classify_h3_unidirectional_stream_type(0x00) == .control
	assert classify_h3_unidirectional_stream_type(0x01) == .push
	assert classify_h3_unidirectional_stream_type(0x21) == .reserved
	assert classify_h3_unidirectional_stream_type(0x40) == .reserved
	// 0x02/0x03 are QPACK's encoder/decoder stream types (RFC 9204) --
	// unrecognized here since QPACK is Phase 11, but MUST NOT be grease.
	assert classify_h3_unidirectional_stream_type(0x02) == .unknown
	assert classify_h3_unidirectional_stream_type(0x03) == .unknown
	assert classify_h3_unidirectional_stream_type(0xff) == .unknown
}

fn test_parse_h3_unidirectional_stream_header_control() {
	buf := [u8(0x00)]
	header := parse_h3_unidirectional_stream_header(buf) or { panic('expected a decoded header') }
	assert header.kind == .control
	assert header.raw_type == 0x00
	assert header.push_id == none
	assert header.consumed == 1
}

fn test_parse_h3_unidirectional_stream_header_push() {
	encoded := encode_h3_push_stream_header(12345)!
	header := parse_h3_unidirectional_stream_header(encoded) or {
		panic('expected a decoded header')
	}
	assert header.kind == .push
	assert header.raw_type == 0x01
	assert header.push_id? == u64(12345)
	assert header.consumed == encoded.len
}

fn test_parse_h3_unidirectional_stream_header_push_id_at_varint_max() {
	encoded := encode_h3_push_stream_header(max_varint)!
	header := parse_h3_unidirectional_stream_header(encoded) or {
		panic('expected a decoded header')
	}
	assert header.push_id? == max_varint
	assert header.consumed == encoded.len
}

fn test_parse_h3_unidirectional_stream_header_reserved() {
	buf := [u8(0x21)]
	header := parse_h3_unidirectional_stream_header(buf) or { panic('expected a decoded header') }
	assert header.kind == .reserved
}

// h3_header_is_none is a small test helper: true iff parsing buf returns
// `none` (not a decoded header) -- V's Option type has no direct `== none`
// comparison on a plain variable, so this wraps the idiomatic if-unwrap.
fn h3_header_is_none(buf []u8) bool {
	if _ := parse_h3_unidirectional_stream_header(buf) {
		return false
	}
	return true
}

fn test_parse_h3_unidirectional_stream_header_returns_none_on_empty_buffer() {
	buf := []u8{}
	assert h3_header_is_none(buf)
}

fn test_parse_h3_unidirectional_stream_header_returns_none_on_partial_type_varint() {
	// 0xC0-prefixed first byte declares an 8-byte varint -- one byte alone
	// is not enough, and this must be "wait for more", not an error.
	buf := [u8(0xC0)]
	assert h3_header_is_none(buf)
}

fn test_parse_h3_unidirectional_stream_header_returns_none_on_partial_push_id() {
	// Stream Type byte (push, 1 byte) present, but the Push ID varint's
	// declared length exceeds what's buffered so far.
	buf := [u8(h3_push_stream_type), 0x40] // 2-byte varint prefix, second byte missing
	assert h3_header_is_none(buf)
}

fn test_parse_h3_unidirectional_stream_header_incremental_feed_byte_by_byte() {
	full := encode_h3_push_stream_header(999)!
	for n in 1 .. full.len {
		partial := full[..n]
		assert h3_header_is_none(partial), 'expected none with only ${n}/${full.len} bytes buffered'
	}
	header := parse_h3_unidirectional_stream_header(full) or {
		panic('expected success with the full buffer')
	}
	assert header.push_id? == u64(999)
	assert header.consumed == full.len
}

fn test_encode_h3_control_stream_header_roundtrip() {
	encoded := encode_h3_control_stream_header()!
	header := parse_h3_unidirectional_stream_header(encoded) or {
		panic('expected a decoded header')
	}
	assert header.kind == .control
	assert header.consumed == encoded.len
}

fn test_is_h3_reserved_codepoint_matches_known_grease_values() {
	// RFC 9114 §6.2.3/§7.2.4.1/§7.2.8/§8.1 give the same first few terms
	// explicitly: 0x21, 0x40, ... through 0x3ffffffffffffffe.
	assert is_h3_reserved_codepoint(0x21)
	assert is_h3_reserved_codepoint(0x40)
	assert is_h3_reserved_codepoint(0x5f)
	assert is_h3_reserved_codepoint(0x7e)
	assert is_h3_reserved_codepoint(0x3ffffffffffffffe)
}

fn test_is_h3_reserved_codepoint_rejects_adjacent_non_grease_values() {
	// Boundary values immediately next to grease values must NOT match --
	// this is exactly the off-by-one a modular-arithmetic slip would produce.
	assert !is_h3_reserved_codepoint(0x20)
	assert !is_h3_reserved_codepoint(0x22)
	assert !is_h3_reserved_codepoint(0x3f)
	assert !is_h3_reserved_codepoint(0x41)
	assert !is_h3_reserved_codepoint(0x5e)
	assert !is_h3_reserved_codepoint(0x60)
}

fn test_is_h3_reserved_codepoint_rejects_defined_values() {
	// None of the values this phase actually assigns meaning to may ever
	// collide with the grease sequence -- spot-check the ones in scope.
	assert !is_h3_reserved_codepoint(0x00) // DATA / control stream type

	assert !is_h3_reserved_codepoint(0x01) // HEADERS / push stream type

	assert !is_h3_reserved_codepoint(0x03) // CANCEL_PUSH

	assert !is_h3_reserved_codepoint(0x04) // SETTINGS

	assert !is_h3_reserved_codepoint(0x06) // MAX_FIELD_SECTION_SIZE setting

	assert !is_h3_reserved_codepoint(0x07) // GOAWAY

	assert !is_h3_reserved_codepoint(0x0d) // MAX_PUSH_ID

	assert !is_h3_reserved_codepoint(0x0100) // H3_NO_ERROR

	assert !is_h3_reserved_codepoint(0x0110) // H3_VERSION_FALLBACK
}

fn test_is_h3_reserved_codepoint_rejects_values_below_first_grease_term() {
	assert !is_h3_reserved_codepoint(0)
	assert !is_h3_reserved_codepoint(1)
	assert !is_h3_reserved_codepoint(0x1f)
}

fn test_classify_qpack_stream_type() {
	assert classify_qpack_stream_type(0x02)? == .encoder
	assert classify_qpack_stream_type(0x03)? == .decoder
}

fn test_classify_qpack_stream_type_returns_none_for_non_qpack_types() {
	if _ := classify_qpack_stream_type(0x00) {
		assert false, '0x00 is HTTP/3 control, not QPACK'
	}
	if _ := classify_qpack_stream_type(0x01) {
		assert false, '0x01 is HTTP/3 push, not QPACK'
	}
	if _ := classify_qpack_stream_type(0x21) {
		assert false, '0x21 is a grease value, not QPACK'
	}
}

fn test_stream_registry_accepts_first_encoder_and_decoder_stream() {
	mut r := new_qpack_stream_registry()
	r.note_stream_opened(.encoder)!
	r.note_stream_opened(.decoder)!
}

fn test_stream_registry_rejects_second_encoder_stream() {
	mut r := new_qpack_stream_registry()
	r.note_stream_opened(.encoder)!
	if _ := r.note_stream_opened(.encoder) {
		assert false, 'expected an error for a second encoder stream'
	} else {
		assert err.code() == int(H3ErrorCode.stream_creation_error)
	}
}

fn test_stream_registry_rejects_second_decoder_stream() {
	mut r := new_qpack_stream_registry()
	r.note_stream_opened(.decoder)!
	if _ := r.note_stream_opened(.decoder) {
		assert false, 'expected an error for a second decoder stream'
	} else {
		assert err.code() == int(H3ErrorCode.stream_creation_error)
	}
}

fn test_stream_registry_encoder_and_decoder_are_independent() {
	mut r := new_qpack_stream_registry()
	r.note_stream_opened(.encoder)!
	// A second DECODER stream is fine -- only a REPEAT of the same kind errors.
	r.note_stream_opened(.decoder)!
}

fn test_qpack_max_table_capacity_from_settings_default_zero() {
	assert qpack_max_table_capacity_from_settings([]H3Setting{}) == 0
}

fn test_qpack_max_table_capacity_from_settings_present() {
	settings := [
		H3Setting{
			identifier: qpack_settings_max_table_capacity_id
			value:      4096
		},
	]
	assert qpack_max_table_capacity_from_settings(settings) == 4096
}

fn test_qpack_blocked_streams_from_settings_default_zero() {
	assert qpack_blocked_streams_from_settings([]H3Setting{}) == 0
}

fn test_qpack_blocked_streams_from_settings_present() {
	settings := [
		H3Setting{
			identifier: qpack_settings_blocked_streams_id
			value:      16
		},
	]
	assert qpack_blocked_streams_from_settings(settings) == 16
}

fn test_qpack_settings_ignore_unrelated_identifiers() {
	settings := [H3Setting{ identifier: 0x06, value: 999 }] // MAX_FIELD_SECTION_SIZE, unrelated
	assert qpack_max_table_capacity_from_settings(settings) == 0
	assert qpack_blocked_streams_from_settings(settings) == 0
}

fn test_h3_request_stream_starts_awaiting_response_headers() {
	s := new_h3_request_stream_state()
	assert s.phase() == .awaiting_response_headers
}

fn test_h3_request_stream_rejects_non_headers_first_frame() {
	mut s := new_h3_request_stream_state()
	if _ := s.note_frame_kind(false, true) {
		assert false, 'a DATA frame first must be rejected'
	} else {
		assert err.code() == int(H3ErrorCode.frame_unexpected)
	}
	assert s.phase() == .awaiting_response_headers
}

// A HEADERS frame no longer unconditionally advances the phase on its own:
// h3_conn.v decides, after QPACK-decoding the block's :status, whether it
// was the final response (note_final_response_headers()) or an RFC 9110
// §15.2 interim response (phase left unchanged, so the NEXT HEADERS is
// still treated as a response-headers candidate, not trailers). This is
// what lets any number of 1xx responses precede the final one.
fn test_h3_request_stream_headers_alone_does_not_advance_past_awaiting_response_headers() {
	mut s := new_h3_request_stream_state()
	s.note_frame_kind(true, false)! // e.g. a 103 Early Hints block
	assert s.phase() == .awaiting_response_headers
	s.note_frame_kind(true, false)! // e.g. the final 200 response
	assert s.phase() == .awaiting_response_headers, 'still not advanced -- note_final_response_headers() is what advances it'
}

fn test_h3_request_stream_note_final_response_headers_advances_to_in_body() {
	mut s := new_h3_request_stream_state()
	s.note_frame_kind(true, false)!
	s.note_final_response_headers()
	assert s.phase() == .in_body
}

fn test_h3_request_stream_note_final_response_headers_is_idempotent() {
	mut s := new_h3_request_stream_state()
	s.note_frame_kind(true, false)!
	s.note_final_response_headers()
	s.note_final_response_headers()
	assert s.phase() == .in_body
}

// The full RFC 9110 §15.2 sequence: multiple 1xx blocks, then the final
// response, then trailers.
fn test_h3_request_stream_a_headers_block_after_the_final_response_is_trailers() {
	mut s := new_h3_request_stream_state()
	s.note_frame_kind(true, false)! // 1xx #1
	s.note_frame_kind(true, false)! // 1xx #2
	s.note_frame_kind(true, false)! // final response candidate
	s.note_final_response_headers() // h3_conn.v determines this one was final
	assert s.phase() == .in_body
	s.note_frame_kind(true, false)! // trailers
	assert s.phase() == .trailers_received
}

fn test_h3_request_stream_accepts_headers_then_data_then_trailers() {
	mut s := new_h3_request_stream_state()
	s.note_frame_kind(true, false)! // response headers candidate
	s.note_final_response_headers() // h3_conn.v: not 1xx, this is the final response
	assert s.phase() == .in_body
	s.note_frame_kind(false, true)! // DATA
	assert s.phase() == .in_body
	s.note_frame_kind(false, true)! // more DATA
	assert s.phase() == .in_body
	s.note_frame_kind(true, false)! // trailers
	assert s.phase() == .trailers_received
}

fn test_h3_request_stream_rejects_non_data_non_headers_mid_body() {
	mut s := new_h3_request_stream_state()
	s.note_frame_kind(true, false)!
	s.note_final_response_headers()
	// A frame that is neither DATA nor HEADERS (e.g. a decoded PUSH_PROMISE,
	// represented here as frame_is_headers=false, frame_is_data=false).
	if _ := s.note_frame_kind(false, false) {
		assert false, 'a non-DATA, non-HEADERS frame mid-body must be rejected'
	} else {
		assert err.code() == int(H3ErrorCode.frame_unexpected)
	}
}

fn test_h3_request_stream_rejects_any_frame_after_trailers() {
	mut s := new_h3_request_stream_state()
	s.note_frame_kind(true, false)!
	s.note_final_response_headers()
	s.note_frame_kind(true, false)! // trailers
	assert s.phase() == .trailers_received
	if _ := s.note_frame_kind(false, true) {
		assert false, 'no frame is legal after trailers'
	} else {
		assert err.code() == int(H3ErrorCode.frame_unexpected)
	}
	if _ := s.note_frame_kind(true, false) {
		assert false, 'a second trailers block is not legal either'
	} else {
		assert err.code() == int(H3ErrorCode.frame_unexpected)
	}
}

fn test_h3_request_stream_note_fin_reaches_done_and_rejects_further_frames() {
	mut s := new_h3_request_stream_state()
	s.note_frame_kind(true, false)!
	s.note_fin()
	assert s.phase() == .done
	if _ := s.note_frame_kind(false, true) {
		assert false, 'no frame is legal once done'
	} else {
		assert err.code() == int(H3ErrorCode.frame_unexpected)
	}
	// Idempotent.
	s.note_fin()
	assert s.phase() == .done
}

fn test_h3_request_stream_note_fin_directly_from_in_body_skips_trailers() {
	// A response with no trailers: HEADERS -> DATA* -> FIN, no second
	// HEADERS block at all -- perfectly legal per §4.1 ("optionally, one
	// HEADERS frame containing the trailer section, if present").
	mut s := new_h3_request_stream_state()
	s.note_frame_kind(true, false)!
	s.note_final_response_headers()
	s.note_frame_kind(false, true)!
	s.note_fin()
	assert s.phase() == .done
}

fn test_is_h3_frame_valid_on_stream_table1_data_and_headers() {
	data := H3Frame(DataFrame{})
	headers := H3Frame(HeadersFrame{})
	assert !is_h3_frame_valid_on_stream(data, .control)
	assert is_h3_frame_valid_on_stream(data, .request)
	assert is_h3_frame_valid_on_stream(data, .push)
	assert !is_h3_frame_valid_on_stream(headers, .control)
	assert is_h3_frame_valid_on_stream(headers, .request)
	assert is_h3_frame_valid_on_stream(headers, .push)
}

fn test_is_h3_frame_valid_on_stream_table1_control_only_frames() {
	control_only := [
		H3Frame(CancelPushFrame{}),
		H3Frame(SettingsFrame{}),
		H3Frame(GoawayFrame{}),
		H3Frame(MaxPushIdFrame{}),
	]
	for f in control_only {
		assert is_h3_frame_valid_on_stream(f, .control)
		assert !is_h3_frame_valid_on_stream(f, .request)
		assert !is_h3_frame_valid_on_stream(f, .push)
	}
}

fn test_is_h3_frame_valid_on_stream_table1_push_promise() {
	pp := H3Frame(PushPromiseFrame{})
	assert !is_h3_frame_valid_on_stream(pp, .control)
	assert is_h3_frame_valid_on_stream(pp, .request)
	assert !is_h3_frame_valid_on_stream(pp, .push)
}

fn test_is_h3_frame_valid_on_stream_reserved_row_is_universal() {
	raw := H3Frame(H3RawFrame{
		frame_type: 0x21
	})
	assert is_h3_frame_valid_on_stream(raw, .control)
	assert is_h3_frame_valid_on_stream(raw, .request)
	assert is_h3_frame_valid_on_stream(raw, .push)
}

fn test_h3_control_stream_state_accepts_settings_first() {
	mut s := new_h3_control_stream_state()
	s.note_frame(H3Frame(SettingsFrame{}))!
	// A subsequent non-SETTINGS frame is fine.
	s.note_frame(H3Frame(GoawayFrame{}))!
}

fn test_h3_control_stream_state_rejects_non_settings_first_frame() {
	mut s := new_h3_control_stream_state()
	if _ := s.note_frame(H3Frame(GoawayFrame{})) {
		assert false, 'expected an error when the first frame is not SETTINGS'
	} else {
		assert err.code() == int(H3ErrorCode.missing_settings)
	}
}

fn test_h3_control_stream_state_rejects_grease_as_first_frame() {
	mut s := new_h3_control_stream_state()
	raw := H3Frame(H3RawFrame{
		frame_type: 0x21
	})
	if _ := s.note_frame(raw) {
		assert false, 'expected an error when the first frame is grease, not SETTINGS'
	} else {
		assert err.code() == int(H3ErrorCode.missing_settings)
	}
}

fn test_h3_control_stream_state_rejects_second_settings_frame() {
	mut s := new_h3_control_stream_state()
	s.note_frame(H3Frame(SettingsFrame{}))!
	if _ := s.note_frame(H3Frame(SettingsFrame{})) {
		assert false, 'expected an error for a second SETTINGS frame'
	} else {
		assert err.code() == int(H3ErrorCode.frame_unexpected)
	}
}

fn test_h3_control_stream_state_rejects_second_settings_frame_after_other_frames() {
	mut s := new_h3_control_stream_state()
	s.note_frame(H3Frame(SettingsFrame{}))!
	s.note_frame(H3Frame(GoawayFrame{}))!
	s.note_frame(H3Frame(CancelPushFrame{}))!
	if _ := s.note_frame(H3Frame(SettingsFrame{})) {
		assert false, 'expected an error for a second SETTINGS frame after other traffic'
	} else {
		assert err.code() == int(H3ErrorCode.frame_unexpected)
	}
}

const data_frame_payload = [u8(1), 2, 3, 4, 5]

fn test_data_frame_roundtrip() {
	encoded := encode_data_frame(data_frame_payload)!
	frame := decode_h3_frame_payload(h3_frame_data, encoded[2..])!
	match frame {
		DataFrame {
			assert frame.data == data_frame_payload
		}
		else {
			assert false, 'expected DataFrame'
		}
	}
	assert encoded[0] == u8(h3_frame_data)
	assert encoded[1] == u8(5) // length, 1-byte varint
}

fn test_headers_frame_roundtrip() {
	blob := [u8(0xaa), 0xbb, 0xcc]
	encoded := encode_headers_frame(blob)!
	frame := decode_h3_frame_payload(h3_frame_headers, encoded[2..])!
	match frame {
		HeadersFrame {
			assert frame.encoded_field_section == blob
		}
		else {
			assert false, 'expected HeadersFrame'
		}
	}
}

fn test_cancel_push_frame_roundtrip() {
	encoded := encode_cancel_push_frame(42)!
	frame := decode_h3_frame_payload(h3_frame_cancel_push, encoded[2..])!
	match frame {
		CancelPushFrame {
			assert frame.push_id == 42
		}
		else {
			assert false, 'expected CancelPushFrame'
		}
	}
}

fn test_cancel_push_frame_rejects_trailing_bytes() {
	payload := [u8(42), 0xff] // push ID followed by one stray byte
	if _ := decode_h3_frame_payload(h3_frame_cancel_push, payload) {
		assert false, 'expected an error for trailing bytes'
	} else {
		assert err.code() == int(H3ErrorCode.frame_error)
	}
}

fn test_goaway_frame_roundtrip() {
	encoded := encode_goaway_frame(1234)!
	frame := decode_h3_frame_payload(h3_frame_goaway, encoded[2..])!
	match frame {
		GoawayFrame {
			assert frame.id == 1234
		}
		else {
			assert false, 'expected GoawayFrame'
		}
	}
}

fn test_goaway_id_is_valid_client_initiated_bidi_stream_id() {
	assert goaway_id_is_valid_client_initiated_bidi_stream_id(0)
	assert goaway_id_is_valid_client_initiated_bidi_stream_id(4)
	assert goaway_id_is_valid_client_initiated_bidi_stream_id(8)
	// 1: client unidirectional; 2: server-initiated bidi; 3: server
	// unidirectional -- none of these are legal in a server-to-client
	// GOAWAY's stream-ID variant.
	assert !goaway_id_is_valid_client_initiated_bidi_stream_id(1)
	assert !goaway_id_is_valid_client_initiated_bidi_stream_id(2)
	assert !goaway_id_is_valid_client_initiated_bidi_stream_id(3)
	assert !goaway_id_is_valid_client_initiated_bidi_stream_id(5)
	assert !goaway_id_is_valid_client_initiated_bidi_stream_id(6)
	assert !goaway_id_is_valid_client_initiated_bidi_stream_id(7)
}

fn test_max_push_id_frame_roundtrip() {
	encoded := encode_max_push_id_frame(99)!
	frame := decode_h3_frame_payload(h3_frame_max_push_id, encoded[2..])!
	match frame {
		MaxPushIdFrame {
			assert frame.push_id == 99
		}
		else {
			assert false, 'expected MaxPushIdFrame'
		}
	}
}

fn test_push_promise_frame_decode_only() {
	// No encoder exists (v1 client role never sends PUSH_PROMISE, §7.2.5) --
	// build the payload by hand to exercise the decode path a client still
	// needs when RECEIVING one from a server.
	mut payload := encode_varint(77)! // push id
	field_section := [u8(0xde), 0xad, 0xbe, 0xef]
	payload << field_section
	frame := decode_h3_frame_payload(h3_frame_push_promise, payload)!
	match frame {
		PushPromiseFrame {
			assert frame.push_id == 77
			assert frame.encoded_field_section == field_section
		}
		else {
			assert false, 'expected PushPromiseFrame'
		}
	}
}

fn test_settings_frame_roundtrip_and_preserves_order() {
	settings := [
		H3Setting{
			identifier: 0x06
			value:      16384
		},
		H3Setting{
			identifier: 0x21 // grease -- must round-trip, not be dropped
			value:      0
		},
	]
	encoded := encode_settings_frame(settings)!
	frame := decode_h3_frame_payload(h3_frame_settings, encoded[2..])!
	match frame {
		SettingsFrame {
			assert frame.settings.len == 2
			assert frame.settings[0].identifier == 0x06
			assert frame.settings[0].value == 16384
			assert frame.settings[1].identifier == 0x21
		}
		else {
			assert false, 'expected SettingsFrame'
		}
	}
}

fn test_settings_frame_rejects_duplicate_identifier() {
	// Setting 0x06 appears twice with the two-byte varints for 100 and 200.
	payload := [u8(0x06), 0x40, 0x64, 0x06, 0x40, 0xc8]
	if _ := decode_h3_frame_payload(h3_frame_settings, payload) {
		assert false, 'expected an error for a duplicate identifier'
	} else {
		assert err.code() == int(H3ErrorCode.settings_error)
	}
}

fn test_settings_frame_rejects_reserved_h2_carryover_identifiers() {
	reserved_ids := [u64(0x00), 0x02, 0x03, 0x04, 0x05]!
	mut payload := [u8(0), 1] // one-byte identifier and value
	for id in reserved_ids {
		payload[0] = u8(id)
		if _ := decode_h3_frame_payload(h3_frame_settings, payload) {
			assert false, 'expected an error for reserved identifier 0x${id.hex()}'
		} else {
			assert err.code() == int(H3ErrorCode.settings_error)
		}
	}
}

fn test_settings_frame_accepts_unknown_non_reserved_identifier() {
	// 0x01/0x07 are QPACK's own identifiers (RFC 9204), not reserved by
	// RFC 9114 -- must be accepted (ignored, not rejected) at this layer.
	payload := [u8(0x01), 0x50, 0x00] // identifier 1, two-byte varint for 4096
	frame := decode_h3_frame_payload(h3_frame_settings, payload)!
	match frame {
		SettingsFrame {
			assert frame.settings.len == 1
			assert frame.settings[0].identifier == 0x01
		}
		else {
			assert false, 'expected SettingsFrame'
		}
	}
}

fn test_settings_frame_rejects_truncated_payload() {
	payload := [u8(0x06)] // value varint omitted entirely
	if _ := decode_h3_frame_payload(h3_frame_settings, payload) {
		assert false, 'expected an error for a truncated SETTINGS payload'
	} else {
		assert err.code() == int(H3ErrorCode.frame_error)
	}
}

fn test_settings_frame_empty_payload_is_valid() {
	// §7.2.4: "zero or more parameters" -- an empty SETTINGS frame is legal.
	frame := decode_h3_frame_payload(h3_frame_settings, [])!
	match frame {
		SettingsFrame {
			assert frame.settings.len == 0
		}
		else {
			assert false, 'expected SettingsFrame'
		}
	}
}

fn test_decode_rejects_reserved_h2_carryover_frame_types() {
	reserved := [u64(0x02), 0x06, 0x08, 0x09]!
	for t in reserved {
		if _ := decode_h3_frame_payload(t, []) {
			assert false, 'expected an error for reserved frame type 0x${t.hex()}'
		} else {
			assert err.code() == int(H3ErrorCode.frame_unexpected)
		}
	}
}

fn test_decode_grease_frame_type_is_ignored_not_rejected() {
	frame := decode_h3_frame_payload(0x21, data_frame_payload[..3])!
	match frame {
		H3RawFrame {
			assert frame.frame_type == 0x21
			assert frame.payload == data_frame_payload[..3]
		}
		else {
			assert false, 'expected H3RawFrame'
		}
	}
}

fn test_decode_genuinely_unknown_frame_type_is_ignored_not_rejected() {
	// 0x0a/0x0b/0x0c sit in the gap between the H2-carryover reserved set
	// and MAX_PUSH_ID (0x0d) -- not defined, not grease, not H2-reserved.
	payload := [u8(9), 9]
	frame := decode_h3_frame_payload(0x0a, payload)!
	match frame {
		H3RawFrame {
			assert frame.frame_type == 0x0a
			assert frame.payload == payload
		}
		else {
			assert false, 'expected H3RawFrame'
		}
	}
}

fn test_encode_h3_frame_envelope_refuses_reserved_frame_type() {
	if _ := encode_h3_frame_envelope(0x06, []) {
		assert false, 'expected an error encoding a reserved frame type'
	}
}

fn test_encode_h3_frame_envelope_length_prefix_matches_payload() {
	payload := []u8{len: 100, init: 0x42}
	encoded := encode_h3_frame_envelope(h3_frame_data, payload)!
	length, n := decode_varint(encoded[1..])!
	assert length == 100
	assert encoded.len == 1 + n + 100
}

// --- H3FrameDecoder: incremental / resumable parsing ---

fn test_h3_frame_decoder_returns_no_frame_on_empty_buffer() {
	mut d := new_h3_frame_decoder()
	result := d.next()!
	assert result.has_frame == false
}

fn test_h3_frame_decoder_waits_for_full_frame_byte_by_byte() {
	full := encode_data_frame(data_frame_payload)!
	mut d := new_h3_frame_decoder()
	for i := 0; i < full.len - 1; i++ {
		d.push(full[i..i + 1])
		result := d.next()!
		assert result.has_frame == false, 'expected no frame with ${i + 1}/${full.len} bytes fed'
	}
	d.push(full[full.len - 1..])
	result := d.next()!
	assert result.has_frame
	assert result.consumed == full.len
	match result.frame {
		DataFrame {
			assert result.frame.data == data_frame_payload
		}
		else {
			assert false, 'expected DataFrame'
		}
	}
}

fn test_h3_frame_decoder_handles_multiple_frames_in_one_push() {
	mut combined := encode_data_frame(data_frame_payload[..1])!
	combined << encode_cancel_push_frame(5)!
	combined << encode_max_push_id_frame(9)!

	mut d := new_h3_frame_decoder()
	d.push(combined)

	r1 := d.next()!
	assert r1.has_frame
	match r1.frame {
		DataFrame {
			assert r1.frame.data == data_frame_payload[..1]
		}
		else {
			assert false, 'expected DataFrame first'
		}
	}

	r2 := d.next()!
	assert r2.has_frame
	match r2.frame {
		CancelPushFrame {
			assert r2.frame.push_id == 5
		}
		else {
			assert false, 'expected CancelPushFrame second'
		}
	}

	r3 := d.next()!
	assert r3.has_frame
	match r3.frame {
		MaxPushIdFrame {
			assert r3.frame.push_id == 9
		}
		else {
			assert false, 'expected MaxPushIdFrame third'
		}
	}

	r4 := d.next()!
	assert r4.has_frame == false
	assert d.pending_len() == 0
}

fn test_h3_frame_decoder_huge_declared_length_with_insufficient_bytes_does_not_panic() {
	// Regression test for the u64-vs-int overflow this file's own review
	// caught before first compile: a declared Length near the varint max
	// (2^62-1) with only a few real bytes buffered must report "not ready
	// yet", never panic or misreport readiness via a truncated `int` cast.
	buf := [u8(h3_frame_data), 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 1, 2, 3]
	mut d := new_h3_frame_decoder()
	d.push(buf)
	result := d.next()!
	assert result.has_frame == false
	assert d.pending_len() == buf.len
}

fn test_h3_frame_decoder_returns_error_for_reserved_frame_type_and_stops_consuming() {
	buf := [u8(0x06), 0] // reserved (PING carryover), zero-length payload
	mut d := new_h3_frame_decoder()
	d.push(buf)
	if _ := d.next() {
		assert false, 'expected an error for a reserved frame type'
	} else {
		assert err.code() == int(H3ErrorCode.frame_unexpected)
	}
}

fn test_h3_frame_decoder_settings_split_across_pushes_mid_payload() {
	settings := [
		H3Setting{
			identifier: 0x06
			value:      42
		},
	]
	full := encode_settings_frame(settings)!
	mut d := new_h3_frame_decoder()
	// Feed the envelope (type+length) but stop partway through the payload.
	split_point := full.len - 1
	d.push(full[..split_point])
	mid_result := d.next()!
	assert mid_result.has_frame == false

	d.push(full[split_point..])
	final_result := d.next()!
	assert final_result.has_frame
	match final_result.frame {
		SettingsFrame {
			assert final_result.frame.settings.len == 1
			assert final_result.frame.settings[0].value == 42
		}
		else {
			assert false, 'expected SettingsFrame'
		}
	}
}

// request_reader_stream is HEADERS, a grease frame, DATA 'abc', an unknown
// type with an 8-byte type varint and no payload, an empty DATA frame,
// and DATA 'de'.
fn request_reader_stream() ![]u8 {
	mut s := encode_headers_frame([u8(0), 0, 0xd9])!
	s << encode_varint(u64(0x21))!
	s << encode_varint(u64(5))!
	s << [u8(9), 9, 9, 9, 9]
	s << encode_data_frame(h3_test_payload('abc'))!
	s << [u8(0xc0), 0, 0, 0, 0, 0, 0x12, 0x34] // type 0x1234 as an 8-byte varint
	s << encode_varint(u64(0))!
	s << encode_data_frame([]u8{})!
	s << encode_data_frame(h3_test_payload('de'))!
	return s
}

// read_request_stream feeds `stream` to a reader `step` bytes at a time and
// returns (HEADERS count, DATA frame starts, DATA bytes, largest held).
fn read_request_stream(stream []u8, step int) !(int, int, []u8, int) {
	mut r := new_h3_request_stream_reader()
	mut headers := 0
	mut starts := 0
	mut data := []u8{}
	mut most := 0
	mut i := 0
	for i < stream.len {
		end := if i + step < stream.len { i + step } else { stream.len }
		r.push(stream[i..end])
		i = end
		if r.pending_len() > most {
			most = r.pending_len()
		}
		for {
			item := r.next()!
			if !item.has_item {
				break
			}
			if item.is_data {
				if item.data_start {
					starts++
				}
				data << item.data
			} else if item.frame is HeadersFrame {
				headers++
			}
		}
	}
	assert r.at_frame_boundary()
	return headers, starts, data, most
}

fn test_h3_request_stream_reader_gives_the_same_frames_for_every_split() {
	stream := request_reader_stream()!
	expected := h3_test_payload('abcde')
	for step in [stream.len, 1, 2, 3, 7] {
		headers, starts, data, most := read_request_stream(stream, step)!
		assert headers == 1, 'step ${step}'
		assert starts == 3, 'step ${step}'
		assert data == expected, 'step ${step}'
		if step == 1 {
			// One byte at a time, only a frame header or the HEADERS payload is held.
			assert most <= 9, 'held ${most} bytes'
		}
	}
}

fn test_h3_request_stream_reader_refuses_control_frame_types_at_once() {
	for frame_type in [h3_frame_settings, h3_frame_goaway, h3_frame_cancel_push, h3_frame_max_push_id,
		u64(0x02), u64(0x06), u64(0x08), u64(0x09)] {
		mut r := new_h3_request_stream_reader()
		r.push(encode_varint(frame_type)!)
		r.push(encode_varint(u64(1000))!)
		if _ := r.next() {
			assert false, 'type 0x${frame_type.hex()} was accepted'
		} else {
			assert err.code() == int(H3ErrorCode.frame_unexpected), 'type 0x${frame_type.hex()}'
		}
	}
}

// The bound is one megabyte, HTTP/2's bound on a received header block;
// the test writes the number, so a changed constant fails it.
fn test_h3_request_stream_reader_bounds_headers_and_push_promise() {
	limit := u64(1024 * 1024)
	for frame_type in [h3_frame_headers, h3_frame_push_promise] {
		mut r := new_h3_request_stream_reader()
		r.push(encode_varint(frame_type)!)
		r.push(encode_varint(limit + 1)!)
		if _ := r.next() {
			assert false, 'type 0x${frame_type.hex()} above the limit was accepted'
		} else {
			assert err.code() == int(H3ErrorCode.excessive_load)
		}
		mut ok := new_h3_request_stream_reader()
		ok.push(encode_varint(frame_type)!)
		ok.push(encode_varint(limit)!)
		item := ok.next()!
		assert !item.has_item, 'a frame at the limit waits for its payload'
	}
}

// test_h3_conn_classifies_uni_stream_header_when_combined_with_large_payload
// is a direct regression test for a real interop bug: pump_pending_uni_header
// used to check the 32-byte header-buffering cap BEFORE ever attempting to
// classify the stream, so a peer writing its Stream Type header and a large
// (but otherwise ordinary) SETTINGS frame in ONE write -- entirely legal per
// RFC 9114, since nothing requires the header to arrive in its own STREAM
// frame -- was wrongly rejected as "sent more than 32 bytes without
// completing its type header," even though classification only ever needed
// the header's own single leading byte.
fn test_h3_conn_classifies_uni_stream_header_when_combined_with_large_payload() {
	mut c, mut h, server_keys, now := h3_test_conn()!
	defer {
		c.free()
	}
	mut buf := encode_h3_control_stream_header()!
	mut settings := []H3Setting{}
	for i in 0 .. 8 {
		settings << H3Setting{
			identifier: u64(0x21 + i * 0x1f) // RFC 9114 §7.2.8 grease identifiers
			value:      u64(1_000_000 + i)
		}
	}
	buf << encode_settings_frame(settings)!
	assert buf.len > 32, 'test setup: need a combined header+payload write bigger than the 32-byte cap'
	frame := server_uni_stream_frame(0, buf)!
	datagram := build_fake_one_rtt_packet(c.scid, h3_test_next_app_pn(c), frame, server_keys, false)!
	result := h.poll(datagram.bytes, now)!
	assert result.events.any(it.kind == .settings_received)
}

// test_h3_conn_buffers_encoder_instruction_before_own_encoder_stream_opened
// is a direct regression test for a real interop bug: apply_peer_settings
// used to SILENTLY DROP the Set Dynamic Table Capacity instruction it
// generated (from applying the peer's SETTINGS_QPACK_MAX_TABLE_CAPACITY) if
// this connection's own QPACK encoder stream hadn't been opened yet --
// while still mutating this encoder's LOCAL capacity state regardless, so
// it went on to insert dynamic-table entries the PEER's decoder was never
// told it could accept.
fn test_h3_conn_buffers_encoder_instruction_before_own_encoder_stream_opened() {
	mut c, _, now := drive_to_established(generous_transport_params(), generous_transport_params())!
	defer {
		c.free()
	}
	mut h := new_h3_conn(mut c, H3ConnParams{
		settings:                     [
			H3Setting{
				identifier: qpack_settings_max_table_capacity_id
				value:      4096
			},
		]
		own_qpack_max_table_capacity: 4096
	})
	// Deliberately skip h3_test_conn()'s own extra h.poll(none, now) --
	// own_qpack_encoder_stream_id must still be none here, matching the
	// real race window.
	assert h.own_qpack_encoder_stream_id == none

	h.apply_peer_settings([
		H3Setting{
			identifier: qpack_settings_max_table_capacity_id
			value:      4096
		},
	]) or { assert false, 'apply_peer_settings must not error just because our own encoder stream is not open yet: ${err}' }
	assert h.pending_own_encoder_instructions.len > 0

	h.poll(none, now)!
	assert h.own_qpack_encoder_stream_id != none
	assert h.pending_own_encoder_instructions.len == 0
	// Queue-now-drain-later, same as QuicConn.write_stream's own contract --
	// the bytes open_own_streams_if_ready just queued on the encoder stream
	// (header + the flushed instruction) drain on the NEXT poll() call.
	result := h.poll(none, now + 10)!
	assert result.outgoing.len > 0
}

fn test_h3_cancel_request_keeps_other_responses_live() {
	mut c, mut h, keys, now := h3_test_conn()!
	defer { c.free() }
	id := h.open_request_stream()!
	other := h.open_request_stream()!
	h.poll(none, now)!
	h.cancel_request(id)!
	h.cancel_request(id)!
	assert id !in h.request_decoders
	assert other in h.request_decoders
	assert c.app_sent_frames.pending_stop_sending[id] == encode_stop_sending_frame(id, H3ErrorCode.request_cancelled.code())!
	sent := h.poll(none, now)!
	assert sent.outgoing.len > 0
	c.stop_sending(id, H3ErrorCode.request_cancelled.code())!
	assert c.app_sent_frames.pending_stop_sending.len == 0
	before := c.conn_bytes_read
	late := h3_test_request_bytes(mut c, mut h, keys, id, 0, h3_test_data_frame, true, now)!
	assert late.events.filter(it.kind == .response_data).len == 0
	assert c.conn_bytes_read == before + u64(h3_test_data_frame.len)
	assert c.read_stream(id)!.len == 0
	response := h3_test_request_bytes(mut c, mut h, keys, other, 0, h3_test_status_200_headers_frame(other)!, true, now)!
	assert response.events.filter(it.kind == .response_headers).len == 1
}

fn test_cancel_blocked_response_releases_qpack_references() ! {
	check_cancel_dynamic_headers(false)!
}

fn test_cancel_unread_response_releases_qpack_references() ! {
	check_cancel_dynamic_headers(true)!
}

fn check_cancel_dynamic_headers(paused bool) ! {
	mut c, mut h, keys, now := h3_test_conn()!
	defer { c.free() }
	mut encoder := new_qpack_encoder()
	cap := encoder.set_capacity(4096, 4096)!
	id := h.open_request_stream()!
	encoded := encoder.encode_h3_test_field(id, 'x-blocked', 'later')!
	frame := server_uni_stream_continuation_frame(1, 0, conn_test_concat_bytes(encode_qpack_encoder_stream_header()!, cap))!
	packet := build_fake_one_rtt_packet(c.scid, h3_test_next_app_pn(c), frame, keys, false)!
	h.poll(packet.bytes, now)!
	h.set_request_read_paused(id, paused)
	h3_test_request_bytes(mut c, mut h, keys, id, 0, encode_headers_frame(encoded.field_section)!, false, now)!
	assert h.has_blocked_section_for(id) == !paused
	h.cancel_request(id)!
	h.cancel_request(id)!
	assert !h.has_blocked_section_for(id)
	dec_id := h.own_qpack_decoder_stream_id or { return error('missing decoder stream') }
	assert c.pending_stream_write[dec_id].data == encode_qpack_stream_cancellation(id)
}

fn test_unblocked_headers_wait_for_paused_data_before_fin() ! {
	mut c, mut h, keys, now := h3_test_conn()!
	defer { c.free() }
	mut encoder := new_qpack_encoder()
	cap := encoder.set_capacity(4096, 4096)!
	id := h.open_request_stream()!
	encoded := encoder.encode_h3_test_field(id, 'x-blocked', 'later')!
	prefix := conn_test_concat_bytes(encode_qpack_encoder_stream_header()!, cap)
	frame := server_uni_stream_continuation_frame(1, 0, prefix)!
	packet := build_fake_one_rtt_packet(c.scid, h3_test_next_app_pn(c), frame, keys, false)!
	h.poll(packet.bytes, now)!
	headers := encode_headers_frame(encoded.field_section)!
	h3_test_request_bytes(mut c, mut h, keys, id, 0, headers, false, now)!
	assert h.has_blocked_section_for(id)
	h.set_request_read_paused(id, true)
	data := encode_data_frame('body'.bytes())!
	h3_test_request_bytes(mut c, mut h, keys, id, u64(headers.len), data, true, now)!
	insert := server_uni_stream_continuation_frame(1, u64(prefix.len), encoded.encoder_instructions)!
	delayed := build_fake_one_rtt_packet(c.scid, h3_test_next_app_pn(c), insert, keys, false)!
	ready := h.poll(delayed.bytes, now)!
	assert ready.events.map(it.kind) == [H3EventKind.response_headers]
	h.set_request_read_paused(id, false)
	resumed := h.poll(none, now)!
	assert resumed.events.map(it.kind) == [H3EventKind.response_data, .response_ended]
	assert resumed.events[0].data == 'body'.bytes()
}

fn test_paused_request_keeps_stream_credit_until_resumed() ! {
	mut c, mut h, keys, now := h3_test_conn()!
	defer { c.free() }
	id := h.open_request_stream()!
	other := h.open_request_stream()!
	h.set_request_read_paused(id, true)
	mut bytes := h3_test_status_200_headers_frame(id)!
	bytes << encode_data_frame('data'.bytes())!
	paused := h3_test_request_bytes(mut c, mut h, keys, id, 0, bytes, false, now)!
	assert !paused.events.any(it.kind == .response_data)
	active := h3_test_request_bytes(mut c, mut h, keys, other, 0, bytes, false, now)!
	assert active.events.filter(it.kind == .response_data).len == 1
	window := c.stream_recv_windows[id] or { return error('missing receive window') }
	assert window.read == 0
	h.set_request_read_paused(id, false)
	resumed := h.poll(none, now)!
	assert resumed.events.filter(it.kind == .response_data).len == 1
	assert window.read == u64(bytes.len)
}
