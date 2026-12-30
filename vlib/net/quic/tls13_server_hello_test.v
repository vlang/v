module quic

import encoding.binary
import encoding.hex

// RFC 8448 §3's own ServerHello handshake message (90 octets, including
// the 4-byte handshake header), extracted programmatically from the raw
// RFC text (same source as tls13_keyschedule_test.v's vectors). A real,
// independently-sourced happy-path test for parse_server_hello.
const rfc8448_server_hello_message = '020000560303a6af06a4121860dc5e6e60249cd34c95930c8ac5cb1434dac155772ed3e2692800130100002e00330024001d0020c9828876112095fe66762bdbf7c672e156d6cc253b833df1dd69b1b04e751f0f002b00020304'
const rfc8448_server_hello_random = 'a6af06a4121860dc5e6e60249cd34c95930c8ac5cb1434dac155772ed3e26928'
const rfc8448_server_hello_x25519_key_exchange = 'c9828876112095fe66762bdbf7c672e156d6cc253b833df1dd69b1b04e751f0f'

fn test_parse_server_hello_matches_rfc8448_vector() {
	full := hex.decode(rfc8448_server_hello_message)!
	msg, consumed := parse_handshake_message(full)!
	assert consumed == full.len
	assert msg.typ == .server_hello

	result := parse_server_hello(msg.body)!
	match result {
		ParsedServerHello {
			assert result.random == hex.decode(rfc8448_server_hello_random)!
			assert result.cipher_suite == cipher_suite_tls_aes_128_gcm_sha256
			assert result.selected_version == tls_version_1_3
			assert result.key_share_group == 0x001d // x25519, per RFC 8448's own trace

			assert result.key_share_key_exchange == hex.decode(rfc8448_server_hello_x25519_key_exchange)!
			assert result.extensions.len == 2
		}
		ParsedHelloRetryRequest {
			assert false, 'RFC 8448 vector must decode as a real ServerHello, not HRR'
		}
	}
}

fn build_test_u16_vector(data []u8) []u8 {
	mut buf := []u8{cap: 2 + data.len}
	buf << u8(data.len >> 8)
	buf << u8(data.len)
	buf << data
	return buf
}

const test_no_extensions = []u8{}
const test_hrr_random = hello_retry_request_random[..]
const test_hrr_key_share_ext = encode_extension(ext_key_share, [u8(0x00), 0x17])!
const test_server_alpn_ext = encode_extension(ext_alpn, [u8(0), 3, 2, u8(`h`), u8(`3`)])!
const test_empty_key_exchange_ext = encode_extension(ext_key_share, [u8(0), 0x17, 0, 0])!
const test_zero_key_share_ext = build_test_key_share_server_entry(0x0017, []u8{len: 65})
const test_zero_server_random = []u8{len: 32}

fn build_test_server_hello(random []u8, key_share_ext []u8, extra_extensions []u8) []u8 {
	extensions_len := key_share_ext.len + test_supported_versions_ext.len + extra_extensions.len
	// Eight fixed bytes cover the version, empty session ID, cipher, compression and vector length.
	mut body := []u8{cap: 8 + random.len + extensions_len}
	body << u8(0x03)
	body << u8(0x03)
	body << random
	body << u8(0) // empty legacy_session_id_echo
	body << u8(cipher_suite_tls_aes_128_gcm_sha256 >> 8)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256)
	body << u8(0) // legacy_compression_method
	body << u8(extensions_len >> 8)
	body << u8(extensions_len)
	body << key_share_ext
	body << test_supported_versions_ext
	body << extra_extensions
	return body
}

fn build_test_key_share_server_entry(group u16, key_exchange []u8) []u8 {
	mut entry := []u8{cap: 4 + key_exchange.len}
	entry << u8(group >> 8)
	entry << u8(group)
	entry << u8(key_exchange.len >> 8)
	entry << u8(key_exchange.len)
	entry << key_exchange
	return encode_extension(ext_key_share, entry) or { panic(err) }
}

fn test_parse_server_hello_detects_hello_retry_request() {
	// KeyShareHelloRetryRequest: just a NamedGroup, no key_exchange data.
	body := build_test_server_hello(test_hrr_random, test_hrr_key_share_ext, test_no_extensions)

	result := parse_server_hello(body)!
	match result {
		ParsedHelloRetryRequest {
			assert result.cipher_suite == cipher_suite_tls_aes_128_gcm_sha256
			assert result.selected_version == tls_version_1_3
			selected_group := result.selected_group or {
				panic('expected a key_share-carried group to be present')
			}

			assert selected_group == 0x0017
			assert result.cookie == none
		}
		ParsedServerHello {
			assert false, 'the magic HelloRetryRequest random must decode as HRR, not a real ServerHello'
		}
	}
}

// test_parse_server_hello_hello_retry_request_cookie_only is a regression
// test for a Codex finding (vlang/v#27680 pullrequestreview-4806500473):
// key_share was previously treated as mandatory in every HelloRetryRequest,
// rejecting a valid RFC 8446 §4.1.4 cookie-only HRR (requesting only an
// anti-DoS cookie round-trip, since the client's already-offered key_share
// is acceptable) before it could ever be represented as a
// ParsedHelloRetryRequest.
fn test_parse_server_hello_hello_retry_request_cookie_only() {
	cookie_data := [u8(0), 5, 9, 8, 7, 6, 5]
	cookie_value := cookie_data[2..]
	cookie_ext := encode_extension(ext_cookie, cookie_data) or { panic(err) }
	body := build_test_server_hello(test_hrr_random, test_no_extensions, cookie_ext)

	result := parse_server_hello(body)!
	match result {
		ParsedHelloRetryRequest {
			assert result.selected_group == none
			got_cookie := result.cookie or { panic('expected a cookie to be present') }
			assert got_cookie == cookie_value
		}
		ParsedServerHello {
			assert false, 'expected a cookie-only HelloRetryRequest'
		}
	}
}

fn test_parse_server_hello_hello_retry_request_with_cookie() {
	cookie_data := [u8(0), 5, 1, 2, 3, 4, 5]
	cookie_value := cookie_data[2..]
	cookie_ext := encode_extension(ext_cookie, cookie_data) or { panic(err) }
	body := build_test_server_hello(test_hrr_random, test_hrr_key_share_ext, cookie_ext)

	result := parse_server_hello(body)!
	match result {
		ParsedHelloRetryRequest {
			got_cookie := result.cookie or { panic('expected a cookie to be present') }
			assert got_cookie == cookie_value
		}
		ParsedServerHello {
			assert false, 'expected HRR'
		}
	}
}

const test_supported_versions_ext = encode_extension(ext_supported_versions, [
	u8(tls_version_1_3 >> 8),
	u8(tls_version_1_3),
])!

// Start with the legacy version and a zeroed 32-byte random. The fixed fields
// through the extensions length take 40 bytes with an empty session ID.
fn build_test_server_hello_prefix(version u16, variable_len int) []u8 {
	mut body := []u8{len: 34, cap: 40 + variable_len}
	body[0] = u8(version >> 8)
	body[1] = u8(version)
	return body
}

fn test_parse_server_hello_rejects_wrong_legacy_version() {
	mut body := build_test_server_hello_prefix(0x0304, 0) // wrong: must be 0x0303
	body << u8(0)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256 >> 8)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256)
	body << u8(0)
	body << u8(0)
	body << u8(0)
	parse_server_hello(body) or {
		assert err.msg().contains('legacy_version')
		return
	}
	assert false, 'expected an error for a wrong legacy_version'
}

fn test_parse_server_hello_rejects_nonempty_session_id_echo() {
	key_share := [u8(0x00), 0x17, 0x00, 0x01, 0x00]
	ks_ext := encode_extension(ext_key_share, key_share) or { panic(err) }
	extensions_len := ks_ext.len + test_supported_versions_ext.len
	mut body := build_test_server_hello_prefix(0x0303, 1 + extensions_len)
	body << u8(1) // non-empty session id echo -- always wrong, we never send one
	body << u8(0xaa)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256 >> 8)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256)
	body << u8(0)
	body << u8(extensions_len >> 8)
	body << u8(extensions_len)
	body << ks_ext
	body << test_supported_versions_ext
	parse_server_hello(body) or {
		assert err.msg().contains('legacy_session_id_echo')
		return
	}
	assert false, 'expected an error for a non-empty legacy_session_id_echo'
}

fn test_parse_server_hello_rejects_nonzero_compression_method() {
	extensions_len := test_zero_key_share_ext.len + test_supported_versions_ext.len
	mut body := build_test_server_hello_prefix(0x0303, extensions_len)
	body << u8(0)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256 >> 8)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256)
	body << u8(1) // wrong: must be 0
	body << u8(extensions_len >> 8)
	body << u8(extensions_len)
	body << test_zero_key_share_ext
	body << test_supported_versions_ext
	parse_server_hello(body) or {
		assert err.msg().contains('legacy_compression_method')
		return
	}
	assert false, 'expected an error for a non-zero legacy_compression_method'
}

fn test_parse_server_hello_rejects_missing_supported_versions() {
	mut body := build_test_server_hello_prefix(0x0303, test_zero_key_share_ext.len)
	body << u8(0)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256 >> 8)
	body << u8(cipher_suite_tls_aes_128_gcm_sha256)
	body << u8(0)
	body << u8(test_zero_key_share_ext.len >> 8)
	body << u8(test_zero_key_share_ext.len)
	body << test_zero_key_share_ext
	parse_server_hello(body) or {
		assert err.msg().contains('supported_versions')
		return
	}
	assert false, 'expected an error for a missing supported_versions extension'
}

fn test_parse_server_hello_rejects_missing_key_share() {
	body := build_test_server_hello(test_zero_server_random, test_no_extensions, test_no_extensions)
	parse_server_hello(body) or {
		assert err.msg().contains('key_share')
		return
	}
	assert false, 'expected an error for a missing key_share extension'
}

fn test_parse_server_hello_rejects_empty_key_exchange() {
	// group=0017, key_exchange_len=0000, no key_exchange bytes -- violates
	// RFC 8446 §4.2.8's opaque key_exchange<1..2^16-1> minimum.
	body := build_test_server_hello(test_zero_server_random, test_empty_key_exchange_ext, test_no_extensions)
	parse_server_hello(body) or {
		assert err.msg().contains('must not be empty')
		return
	}
	assert false, 'expected an error for an empty key_exchange'
}

fn test_parse_extension_list_rejects_duplicate_extension() {
	mut buf := []u8{cap: 2 * test_supported_versions_ext.len}
	buf << test_supported_versions_ext
	buf << test_supported_versions_ext
	parse_extension_list(buf) or {
		assert err.msg().contains('duplicate')
		assert err.code() == int(tls_alert_to_quic_error(.illegal_parameter))
		return
	}
	assert false, 'expected an error for a duplicate extension'
}

// A server that repeats an extension in its ServerHello, its EncryptedExtensions or a
// certificate entry gets the same illegal_parameter code as a client that does.
fn test_parse_server_hello_names_illegal_parameter_for_a_repeated_extension() {
	key_exchange := []u8{len: 65, init: 0x04}
	ks_ext := build_test_key_share_server_entry(named_group_secp256r1, key_exchange)
	body := build_test_server_hello(test_zero_server_random, ks_ext, test_supported_versions_ext)
	parse_server_hello(body) or {
		assert err.code() == int(tls_alert_to_quic_error(.illegal_parameter)), '${err.code()}: ${err.msg()}'
		return
	}
	assert false, 'expected an error for a repeated extension in ServerHello'
}

fn test_parse_encrypted_extensions_names_illegal_parameter_for_a_repeated_extension() {
	mut body := [u8(0), 8]
	body << [u8(0xff), 0x01, 0, 0]
	body << [u8(0xff), 0x01, 0, 0]
	parse_encrypted_extensions(body) or {
		assert err.code() == int(tls_alert_to_quic_error(.illegal_parameter)), '${err.code()}: ${err.msg()}'
		return
	}
	assert false, 'expected an error for a repeated extension in EncryptedExtensions'
}

// A certificate entry that repeats an extension gets the same code as the two parsers above.
fn test_parse_certificate_names_illegal_parameter_for_a_repeated_extension() {
	body := [u8(0), 0, 0, 14, 0, 0, 1, 0x30, 0, 8, 0xff, 0x01, 0, 0, 0xff, 0x01, 0, 0]
	parse_certificate(body) or {
		assert err.code() == int(tls_alert_to_quic_error(.illegal_parameter)), '${err.code()}: ${err.msg()}'
		return
	}
	assert false, 'expected an error for a repeated extension in a certificate entry'
}

// The supported_versions extension declares five bytes but contains only one.
const truncated_extension = [u8(0x00), 0x2b, 0x00, 0x05, 0x01]

fn test_parse_extension_list_rejects_truncated_header() {
	parse_extension_list(truncated_extension[..3]) or {
		assert err.msg().contains('truncated')
		// A plain error has code 0: the server sends it as decode_error, not illegal_parameter.
		assert err.code() == 0, '${err.code()}: ${err.msg()}'
		return
	}
	assert false, 'expected an error for a truncated extension header'
}

fn test_parse_extension_list_rejects_length_exceeding_buffer() {
	parse_extension_list(truncated_extension) or {
		assert err.msg().contains('exceeding')
		assert err.code() == 0, '${err.code()}: ${err.msg()}'
		return
	}
	assert false, 'expected an error for a declared length exceeding the buffer'
}

// A second copy of a type whose length runs past the end is a plain error, not a repeat:
// the length is checked before the type is looked up.
fn test_parse_extension_list_reads_the_length_before_it_looks_for_a_repeat() {
	buf := [u8(0xff), 0x01, 0, 0, 0xff, 0x01, 0, 5, 1]
	parse_extension_list(buf) or {
		assert err.msg().contains('exceeding'), '${err.code()}: ${err.msg()}'
		assert err.code() == 0, '${err.code()}: ${err.msg()}'
		return
	}
	assert false, 'expected an error for a second copy whose length runs past the end'
}

fn test_parse_encrypted_extensions_empty() {
	extensions := parse_encrypted_extensions([]u8{len: 2})!
	assert extensions.len == 0
}

fn test_parse_encrypted_extensions_with_quic_transport_parameters() {
	params := QuicTransportParameters{
		max_idle_timeout: 30000
	}
	ext := encode_quic_transport_parameters_extension(params)!
	body := build_test_u16_vector(ext)

	extensions := parse_encrypted_extensions(body)!
	found := find_extension(extensions, ext_quic_transport_parameters) or {
		panic('expected quic_transport_parameters to be present')
	}
	decoded := decode_transport_parameters(found.data)!
	assert decoded.max_idle_timeout? == 30000
}

// Encode the outer vector and its single extension in one buffer.
fn build_test_single_extension(typ u16, data []u8) []u8 {
	if data.len > 0xffff - 4 {
		panic('test extension exceeds the vector length limit')
	}
	mut body := []u8{len: 6, cap: 6 + data.len}
	binary.big_endian_put_u16_at(mut body, u16(4 + data.len), 0)
	binary.big_endian_put_u16_at(mut body, typ, 2)
	binary.big_endian_put_u16_at(mut body, u16(data.len), 4)
	body << data
	return body
}

// A four-byte list containing one extension with no data.
fn build_test_single_empty_extension(typ u16) []u8 {
	return [u8(0), 4, u8(typ >> 8), u8(typ), 0, 0]
}

fn test_parse_encrypted_extensions_rejects_early_data() {
	body := build_test_single_empty_extension(ext_early_data)
	parse_encrypted_extensions(body) or {
		assert err.msg().contains('early_data')
		return
	}
	assert false, 'expected an error for a forbidden early_data extension'
}

// test_parse_encrypted_extensions_rejects_key_share is a regression test for
// a Codex finding (vlang/v#27680 pullrequestreview-4783410111):
// parse_encrypted_extensions only ever rejected early_data, so an
// EncryptedExtensions carrying key_share or supported_versions -- both
// ClientHello/ServerHello/HelloRetryRequest-only per RFC 8446 §4.2's own
// per-message table, illegal in EncryptedExtensions regardless of what was
// offered -- passed through unrejected.
fn test_parse_encrypted_extensions_rejects_key_share() {
	body := build_test_u16_vector(test_empty_key_exchange_ext)
	parse_encrypted_extensions(body) or {
		assert err.msg().contains('0x0033') // ext_key_share == 0x33

		assert err.code() == int(tls_alert_to_quic_error(.unsupported_extension))
		return
	}
	assert false, 'expected an error for a key_share extension in EncryptedExtensions'
}

fn test_parse_encrypted_extensions_accepts_empty_server_name() {
	body := build_test_single_empty_extension(ext_server_name)
	extensions := parse_encrypted_extensions(body)!
	found := find_extension(extensions, ext_server_name) or {
		panic('expected server_name to be present')
	}
	assert found.data.len == 0
}

// test_parse_encrypted_extensions_rejects_nonempty_server_name is a
// regression test for a Codex finding (vlang/v#27680
// pullrequestreview-4806500473): RFC 6066 §3 requires the server's
// server_name acknowledgement extension_data to be empty ("the server
// SHALL include an extension of type 'server_name' in the (extended)
// server hello. The 'extension_data' field of this extension SHALL be
// empty."), but this was never validated -- a malformed non-empty payload
// passed through silently.
fn test_parse_encrypted_extensions_rejects_nonempty_server_name() {
	data := [u8(1), 2, 3]
	body := build_test_single_extension(ext_server_name, data)
	parse_encrypted_extensions(body) or {
		assert err.msg().contains('server_name')
		assert err.msg().contains('empty')
		return
	}
	assert false, 'expected an error for a non-empty server_name extension_data'
}

fn test_parse_encrypted_extensions_accepts_wellformed_supported_groups() {
	data := [u8(0), 2, u8(named_group_secp256r1 >> 8), u8(named_group_secp256r1)]
	body := build_test_single_extension(ext_supported_groups, data)
	extensions := parse_encrypted_extensions(body)!
	found := find_extension(extensions, ext_supported_groups) or {
		panic('expected supported_groups to be present')
	}
	assert found.data.len == 4
}

// test_parse_encrypted_extensions_rejects_malformed_supported_groups is a
// regression test for a Codex finding (vlang/v#27680
// pullrequestreview-4822597219): only the outer extension TLV framing was
// validated for supported_groups; its inner NamedGroupList length prefix
// (RFC 8446 §4.2.7 / RFC 7919) was never checked against the bytes actually
// present. A payload claiming a 2-byte NamedGroupList with only 1 byte
// present previously parsed successfully into an opaque, never-consumed
// extension.
fn test_parse_encrypted_extensions_rejects_malformed_supported_groups() {
	data := [u8(0), 2, 0xAA]
	body := build_test_single_extension(ext_supported_groups, data)
	parse_encrypted_extensions(body) or {
		assert err.msg().contains('supported_groups')
		assert err.msg().contains('does not match')
		return
	}
	assert false, 'expected an error for a malformed supported_groups NamedGroupList'
}

fn test_parse_encrypted_extensions_rejects_length_mismatch() {
	body := [u8(0x00), 0x05]
	parse_encrypted_extensions(body) or {
		assert err.msg().contains('does not match')
		return
	}
	assert false, 'expected an error for an extensions length not matching the body'
}

// test_parse_server_hello_rejects_unsolicited_alpn and
// test_parse_server_hello_hello_retry_request_rejects_unsolicited_extension
// are regression tests for a Codex finding (vlang/v#27680
// pullrequestreview-4791164664): parse_server_hello had no extension
// allowlist at all -- alpn (EncryptedExtensions-only per RFC 8446 §4.2's
// per-message table) or any other extension this client didn't request
// passed through both the real-ServerHello and HelloRetryRequest branches
// silently ignored, instead of the mandatory unsupported_extension abort
// (RFC 8446 §4.2).
fn test_parse_server_hello_rejects_unsolicited_alpn() {
	key_exchange := []u8{len: 65, init: 0x04}
	ks_ext := build_test_key_share_server_entry(named_group_secp256r1, key_exchange)
	body := build_test_server_hello(test_zero_server_random, ks_ext, test_server_alpn_ext)
	parse_server_hello(body) or {
		assert err.msg().contains('0x0010') // ext_alpn == 0x10

		assert err.code() == int(tls_alert_to_quic_error(.unsupported_extension))
		return
	}
	assert false, 'expected an error for an unsolicited alpn extension in ServerHello'
}

fn test_parse_server_hello_hello_retry_request_rejects_unsolicited_extension() {
	body := build_test_server_hello(test_hrr_random, test_hrr_key_share_ext, test_server_alpn_ext)
	parse_server_hello(body) or {
		assert err.msg().contains('HelloRetryRequest')
		assert err.code() == int(tls_alert_to_quic_error(.unsupported_extension))
		return
	}
	assert false, 'expected an error for an unsolicited alpn extension in HelloRetryRequest'
}

// build_server_hello / build_encrypted_extensions (Phase 13a, server-role
// construction). Round-tripped through this same file's own parse
// functions, which is a real cross-check: build_server_hello and
// parse_server_hello are independently written against the RFC text, not
// against each other, so a round trip that only ever validated the wire
// shape it itself produced would prove nothing.

fn test_build_server_hello_round_trips_through_parse_server_hello() {
	random := []u8{len: 32, init: 0x11}
	key := []u8{len: 65, init: 0x04}
	msg := build_server_hello(random: random, ecdhe_public_key: key)!
	parsed_msg, consumed := parse_handshake_message(msg)!
	assert consumed == msg.len
	assert parsed_msg.typ == .server_hello
	result := parse_server_hello(parsed_msg.body)!
	match result {
		ParsedServerHello {
			assert result.random == random
			assert result.cipher_suite == cipher_suite_tls_aes_128_gcm_sha256
			assert result.selected_version == tls_version_1_3
			assert result.key_share_group == named_group_secp256r1
			assert result.key_share_key_exchange == key
			assert result.extensions.len == 2
		}
		ParsedHelloRetryRequest {
			assert false, 'expected a real ServerHello, not HRR'
		}
	}
}

fn test_build_server_hello_rejects_wrong_random_length() {
	build_server_hello(random: []u8{len: 31}, ecdhe_public_key: []u8{len: 65}) or {
		assert err.msg().contains('32 bytes')
		return
	}
	assert false, 'expected an error for a 31-byte random'
}

// A real caller must never be able to accidentally produce a ServerHello
// that a peer would interpret as a HelloRetryRequest -- the two share a
// wire type, distinguished ONLY by this exact 32-byte value (RFC 8446
// §4.1.3), so colliding with it by construction (e.g. a broken RNG, or a
// test fixture reusing the constant) must be caught here rather than
// silently producing an ambiguous message.
fn test_build_server_hello_rejects_hello_retry_request_random_collision() {
	build_server_hello(
		random:           hello_retry_request_random[..].clone()
		ecdhe_public_key: []u8{len: 65}
	) or {
		assert err.msg().contains('HelloRetryRequest')
		return
	}
	assert false, 'expected an error when random collides with the HelloRetryRequest magic value'
}

fn test_build_encrypted_extensions_round_trips_through_parse_encrypted_extensions() {
	params := QuicTransportParameters{
		initial_source_connection_id:       []u8{len: 8, init: 0xaa}
		original_destination_connection_id: []u8{len: 8, init: 0xbb}
	}
	msg := build_encrypted_extensions(
		transport_parameters:    params
		selected_alpn:           'h3'
		acknowledge_server_name: true
	)!
	parsed_msg, consumed := parse_handshake_message(msg)!
	assert consumed == msg.len
	assert parsed_msg.typ == .encrypted_extensions
	extensions := parse_encrypted_extensions(parsed_msg.body)!
	assert extensions.len == 3

	sn := find_extension(extensions, ext_server_name) or { panic('missing server_name') }
	assert sn.data.len == 0

	alpn_ext := find_extension(extensions, ext_alpn) or { panic('missing alpn') }
	assert decode_alpn_response(alpn_ext.data)! == 'h3'

	tp_ext := find_extension(extensions, ext_quic_transport_parameters) or {
		panic('missing quic_transport_parameters')
	}
	decoded := decode_transport_parameters(tp_ext.data)!
	assert decoded.initial_source_connection_id? == []u8{len: 8, init: 0xaa}
	assert decoded.original_destination_connection_id? == []u8{len: 8, init: 0xbb}
}

fn test_build_encrypted_extensions_omits_server_name_when_not_acknowledging() {
	params := QuicTransportParameters{
		initial_source_connection_id:       []u8{len: 8, init: 0xaa}
		original_destination_connection_id: []u8{len: 8, init: 0xbb}
	}
	msg := build_encrypted_extensions(transport_parameters: params, selected_alpn: 'h3')!
	_, consumed := parse_handshake_message(msg)!
	assert consumed == msg.len
	parsed_msg, _ := parse_handshake_message(msg)!
	extensions := parse_encrypted_extensions(parsed_msg.body)!
	assert extensions.len == 2
	if _ := find_extension(extensions, ext_server_name) {
		assert false, 'server_name must be absent when acknowledge_server_name is false'
	}
}

fn test_build_encrypted_extensions_requires_selected_alpn() {
	params := QuicTransportParameters{
		initial_source_connection_id:       []u8{len: 8, init: 0xaa}
		original_destination_connection_id: []u8{len: 8, init: 0xbb}
	}
	build_encrypted_extensions(transport_parameters: params, selected_alpn: '') or {
		assert err.msg().contains('ALPN')
		return
	}
	assert false, 'expected an error for an empty selected_alpn'
}

fn test_build_encrypted_extensions_requires_initial_source_connection_id() {
	params := QuicTransportParameters{
		original_destination_connection_id: []u8{len: 8, init: 0xbb}
	}
	build_encrypted_extensions(transport_parameters: params, selected_alpn: 'h3') or {
		assert err.msg().contains('initial_source_connection_id')
		return
	}
	assert false, 'expected an error for a missing initial_source_connection_id'
}

fn test_build_encrypted_extensions_requires_original_destination_connection_id() {
	params := QuicTransportParameters{
		initial_source_connection_id: []u8{len: 8, init: 0xaa}
	}
	build_encrypted_extensions(transport_parameters: params, selected_alpn: 'h3') or {
		assert err.msg().contains('original_destination_connection_id')
		return
	}
	assert false, 'expected an error for a missing original_destination_connection_id'
}

// build_hello_retry_request (Phase 13a, server-role construction).
// Round-tripped through this same file's own parse_server_hello, which
// dispatches to the HelloRetryRequest branch purely by matching the fixed
// magic random value -- the same real cross-check discipline as
// build_server_hello's own tests above.

fn test_build_hello_retry_request_with_group_and_cookie_round_trips() {
	msg := build_hello_retry_request(
		selected_group: named_group_secp256r1
		cookie:         [u8(1), 2, 3, 4]
	)!
	parsed_msg, consumed := parse_handshake_message(msg)!
	assert consumed == msg.len
	assert parsed_msg.typ == .server_hello // HRR shares ServerHello's wire type
	result := parse_server_hello(parsed_msg.body)!
	match result {
		ParsedHelloRetryRequest {
			assert result.cipher_suite == cipher_suite_tls_aes_128_gcm_sha256
			assert result.selected_version == tls_version_1_3
			assert result.selected_group? == named_group_secp256r1
			assert result.cookie? == [u8(1), 2, 3, 4]
		}
		ParsedServerHello {
			assert false, 'expected a HelloRetryRequest, not a real ServerHello'
		}
	}
}

fn test_build_hello_retry_request_cookie_only_round_trips() {
	// RFC 8446 §4.1.4: key_share is not mandatory in an HRR when the
	// client's already-offered share is acceptable -- only
	// supported_versions is mandatory.
	msg := build_hello_retry_request(cookie: [u8(9), 9])!
	parsed_msg, _ := parse_handshake_message(msg)!
	result := parse_server_hello(parsed_msg.body)!
	match result {
		ParsedHelloRetryRequest {
			assert result.selected_group == none
			assert result.cookie? == [u8(9), 9]
		}
		ParsedServerHello {
			assert false, 'expected a HelloRetryRequest, not a real ServerHello'
		}
	}
}

fn test_build_hello_retry_request_rejects_oversized_cookie() {
	build_hello_retry_request(cookie: []u8{len: 0xffff}) or {
		assert err.msg().contains('cookie length')
		return
	}
	assert false, 'expected an error for an oversized cookie'
}
