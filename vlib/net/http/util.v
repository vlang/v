// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module http

import net

const vschannel_connect_failed_msg = 'Failed to connect to host'

const vschannel_sec_e_internal_error = -2146893052

// A fast version that avoids allocations in s.split()
// returns the locations of the 2 spaces
// "GET / HTTP/1.1" => ["GET" "/" "HTTP/1.1"]
fn fast_request_words(line string) (int, int) {
	space1 := line.index(' ') or { return 0, 0 }
	space2 := line.index_after(' ', space1 + 1) or { return 0, 0 }
	return space1, space2
}

fn vschannel_error_message(err_code int) string {
	$if windows {
		if err_code >= int(net.WsaError.wsaeintr)
			&& err_code <= int(net.WsaError.wsa_ipsec_name_policy_error) {
			return '(${err_code}) ${net.wsa_error(err_code)}'
		}
	}
	if err_code < 0 {
		return '0x${u32(err_code):08x}'
	}
	return '${err_code}'
}

fn vschannel_connect_error(err_code int) IError {
	if err_code == 0 {
		return error(vschannel_connect_failed_msg)
	}
	return error_with_code(vschannel_connect_failed_msg, err_code)
}

fn vschannel_should_report_connect_failure(err_code int) bool {
	if err_code == vschannel_sec_e_internal_error {
		return true
	}
	$if windows {
		return err_code in [int(net.WsaError.wsaenotconn), int(net.WsaError.wsaenetdown),
			int(net.WsaError.wsaenetunreach), int(net.WsaError.wsaetimedout),
			int(net.WsaError.wsaeconnrefused), int(net.WsaError.wsaehostdown),
			int(net.WsaError.wsaehostunreach), int(net.WsaError.wsahost_not_found),
			int(net.WsaError.wsatry_again), int(net.WsaError.wsano_recovery),
			int(net.WsaError.wsano_data)]
	}
	return false
}

fn vschannel_looks_like_connect_failure_response(response_text string) bool {
	trimmed := response_text.trim_space()
	return trimmed.starts_with('Error ') && (trimmed.contains('sending data to server')
		|| trimmed.contains('Error performing handshake'))
}

// vschannel_is_certificate_rejection reports whether an SChannel status, as
// vschannel reports it (a sign-extended 32-bit HRESULT), says that a certificate
// was rejected. The codes are those of winerror.h for a certificate that is
// untrusted, distrusted, expired, revoked, misused, malformed or for another
// name. Most come from vschannel's own check of the server's certificate, but
// SChannel gives some of them (SEC_E_UNTRUSTED_ROOT, SEC_E_CERT_UNKNOWN,
// SEC_E_CERT_EXPIRED, CRYPT_E_REVOKED) also for a fatal alert the server sends,
// such as one that rejects the client's certificate. Either way another attempt
// meets the same certificate. Revocation servers that cannot be reached are left
// out: another attempt may reach them.
fn vschannel_is_certificate_rejection(err_code int) bool {
	return u32(err_code) in [
		u32(0x80090322), // SEC_E_WRONG_PRINCIPAL
		0x80090325, // SEC_E_UNTRUSTED_ROOT
		0x80090327, // SEC_E_CERT_UNKNOWN
		0x80090328, // SEC_E_CERT_EXPIRED
		0x80090349, // SEC_E_CERT_WRONG_USAGE
		0x80090352, // SEC_E_ISSUING_CA_UNTRUSTED
		0x80092010, // CRYPT_E_REVOKED
		0x80096004, // TRUST_E_CERT_SIGNATURE
		0x80096019, // TRUST_E_BASIC_CONSTRAINTS
		0x800b0101, // CERT_E_EXPIRED
		0x800b0102, // CERT_E_VALIDITYPERIODNESTING
		0x800b0103, // CERT_E_ROLE
		0x800b0104, // CERT_E_PATHLENCONST
		0x800b0105, // CERT_E_CRITICAL
		0x800b0106, // CERT_E_PURPOSE
		0x800b0107, // CERT_E_ISSUERCHAINING
		0x800b0108, // CERT_E_MALFORMED
		0x800b0109, // CERT_E_UNTRUSTEDROOT
		0x800b010a, // CERT_E_CHAINING
		0x800b010c, // CERT_E_REVOKED
		0x800b010d, // CERT_E_UNTRUSTEDTESTROOT
		0x800b010f, // CERT_E_CN_NO_MATCH
		0x800b0110, // CERT_E_WRONG_USAGE
		0x800b0111, // TRUST_E_EXPLICIT_DISTRUST
		0x800b0112, // CERT_E_UNTRUSTEDCA
		0x800b0113, // CERT_E_INVALID_POLICY
		0x800b0114, // CERT_E_INVALID_NAME
	]
}

// vschannel_request_error turns a vschannel status into the error a request
// returns. A certificate rejection gets net.err_tls_certificate_invalid_code,
// the code net.mbedtls gives when it rejects the server's certificate, so that a
// request is not retried for it; the message keeps the SChannel status. Unlike
// net.mbedtls, it also covers a fatal certificate alert from the server (see
// vschannel_is_certificate_rejection).
fn vschannel_request_error(err_code int) IError {
	if vschannel_should_report_connect_failure(err_code) {
		return vschannel_connect_error(err_code)
	}
	msg := 'http: vschannel request failed: ${vschannel_error_message(err_code)}'
	if vschannel_is_certificate_rejection(err_code) {
		return error_with_code(msg, net.err_tls_certificate_invalid_code)
	}
	return error_with_code(msg, err_code)
}

fn vschannel_parse_response(response_text string, err_code int, opts ResponseParseOptions) !Response {
	if response_text.len < 5 || response_text[..5].to_lower() != 'http/' {
		if vschannel_should_report_connect_failure(err_code)
			|| vschannel_looks_like_connect_failure_response(response_text) {
			return vschannel_connect_error(err_code)
		}
	}
	return parse_response_with_options(response_text, opts)
}
