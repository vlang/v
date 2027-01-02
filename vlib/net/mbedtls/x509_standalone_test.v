module mbedtls

import encoding.base64
import strconv

// This test exists to answer a specific question for the net.quic (HTTP/3)
// work (see https://github.com/vlang/v/issues/27675): can mbedTLS's X.509
// parse/verify functions be called standalone, without ever constructing an
// mbedtls_ssl_context, on this platform? net.quic needs exactly this — it
// never builds an SSL session, only parses/validates certificates seen in a
// QUIC CRYPTO-frame-carried TLS 1.3 Certificate message.
//
// Deliberately does NOT call v_mbedtls_threading_setup() itself: the point is
// to confirm the module's own `init()` (which every other net.mbedtls user
// already relies on via `import net.mbedtls`) is sufficient on its own, with
import net
import os

// no additional standalone-usage setup required.

// self-signed test certificate, reused from vlib/net/http/server_tls_test.v
const standalone_test_cert = '-----BEGIN CERTIFICATE-----\nMIIEOTCCAyECFG64Q2g46jZb3kRbDOJWX/BwjSp6MA0GCSqGSIb3DQEBCwUAMEUx\nCzAJBgNVBAYTAkFVMRMwEQYDVQQIDApTb21lLVN0YXRlMSEwHwYDVQQKDBhJbnRl\ncm5ldCBXaWRnaXRzIFB0eSBMdGQwIBcNMjMwODAyMTcyOTQyWhgPMjA1MDEyMTcx\nNzI5NDJaMGsxCzAJBgNVBAYTAlVTMRMwEQYDVQQIDApDYWxpZm9ybmlhMRQwEgYD\nVQQHDAtMb3MgQW5nZWxlczEdMBsGA1UECgwUQ2F0YWx5c3QgRGV2ZWxvcG1lbnQx\nEjAQBgNVBAMMCWxvY2FsaG9zdDCCAiIwDQYJKoZIhvcNAQEBBQADggIPADCCAgoC\nggIBALqAI4fqUi+QBVWcsXglouLdOML5+w0+1hSR1KdO0Q5XPdQAs/yYWJ+KUkDw\nG++rfy9DUPq7FNRBVurXQkcAtn6gXdllGUSjwUiDo/N4mMOyS/2sufBuaeww7jVi\nrppH+zwP1tUnjRd6khl6bi1Ian9VSzr3Iy9CkXIg1GU4CPXkOydLeoQfepXxWoK1\nOUNwT3VKC/stAfY3j/NIIeiJYkyuRGFCkxn/BUjN+AsXiTugRcYKEFHdIPkOuCXp\nYbhf+lLsczpxCs3rdZG9b/N6mEDCzXTmeHkmsjdPTf+1k5DZZvKzVBBrgdxCgBb7\n5RwjF5v9WmnIc33wWgfJC6FaUzj9NYxYUbPHD+jTz0rJB/jj4u/xJlM/e5NRmXdW\n70pOMKXtWjRSolLOFIPKLY1qs3KMTAZxKKWPDDF7WlMJxMRt7nnnks5yw43Nog4C\njDLk1ZgETnPpLgo3jbmJdIv+OHKTJrBlVvDq7VTyixCoS5G8KoOmyQJhaXG6NwE2\niVhH5JIKgzgCfetfDsnjxqJ/qtrFXPa8FF2TsomD0NK/GZmIcs+9OeVB75Jn5uhF\nfLHScpiTbuu5w3P/LI/MqihLRB6RRNnRzPH8fIg5bYC9b770ta/8GcFRuYE8t+UR\nGtqXJoIKixbDlqV54kal8FQzYzhETf9+NM6Kb/lKEfG/pslvAgMBAAEwDQYJKoZI\nhvcNAQELBQADggEBALI3uNiNO0QE1brA3QYFK+d9ZroB72NrJ0UNkzYHDg2Fc6xg\n4aVVfaxY08+TmKc0JlMOW+pUxeCW/+UBSngdQiR9EE9xm0k0XIrAsy9RXxRvEtPu\nM1VI2h7ayp1Y2BrnQinevTSgtqLRyS1VbOFRl1FiyVvinw2I0KsDdAMNevAPXcOa\nQ8pUgUq6f56DkhocQaj+hxD/uV8HryNxuoSXnPhvfTN3z4YRGzsaWevJ9EYJliOM\n+XugcqfFJ+W7/QCEcAHCL+Bw6OydG5NFORr3p57PXjjcL/uKmxPBrWg2Bz6uT4uR\nMhj0zttiFHLAt9jGfyk6W57UNUja1e1ggftJJhs=\n-----END CERTIFICATE-----\n'

fn test_x509_parse_and_verify_without_ssl_context() {
	mut crt := C.mbedtls_x509_crt{}
	C.mbedtls_x509_crt_init(&crt)
	defer {
		C.mbedtls_x509_crt_free(&crt)
	}

	// mbedtls_x509_crt_parse wants a NUL-terminated PEM buffer, with the NUL
	// counted in the length. Use .str (V's own internally NUL-terminated
	// C-string buffer), not .bytes() -- .bytes() allocates a fresh []u8 of
	// exactly .len bytes with no trailing NUL, so len+1 with that buffer
	// reads one byte past the allocation (confirmed via ASan:
	// heap-buffer-overflow in mbedtls_x509_crt_parse).
	parse_res := C.mbedtls_x509_crt_parse(&crt, standalone_test_cert.str, uint(standalone_test_cert.len + 1))
	assert parse_res == 0, 'mbedtls_x509_crt_parse failed standalone (no ssl_context in scope): ${parse_res}'

	// Verify the self-signed leaf cert against itself as the sole trust
	// anchor — exactly the "chain validation with no mbedtls_ssl_context"
	// call shape net.quic needs for validating a peer's Certificate message.
	//
	// This particular test cert has no CA:TRUE basic constraint (it's a leaf
	// server cert, not a root CA), so mbedTLS correctly refuses to treat it
	// as a valid trust anchor for itself: MBEDTLS_ERR_X509_CERT_VERIFY_FAILED
	// (-9984) with MBEDTLS_X509_BADCERT_NOT_TRUSTED (0x08) set. That's the
	// right answer, and it's exactly the proof needed here — the call ran
	// standalone, with no mbedtls_ssl_context anywhere in scope, and mbedTLS's
	// real X.509 chain-validation logic (the CA-constraint check) executed
	// and returned a correct, structured result rather than crashing/no-op'ing.
	mut flags := u32(0)
	verify_res := C.mbedtls_x509_crt_verify(&crt, &crt, unsafe { nil }, unsafe { nil }, &flags,
		unsafe { nil }, unsafe { nil })
	assert verify_res == C.MBEDTLS_ERR_X509_CERT_VERIFY_FAILED
	assert flags & u32(C.MBEDTLS_X509_BADCERT_NOT_TRUSTED) != 0
}

// pem_to_der extracts the DER bytes from a single-certificate PEM block.
// build_certificate_chain takes DER, not PEM (see its own doc comment for
// why the two are not interchangeable here), so tests need real DER
// input, not the PEM string this file's own local constant provides.
fn pem_to_der(pem string) []u8 {
	body :=
		pem.replace('-----BEGIN CERTIFICATE-----', '').replace('-----END CERTIFICATE-----', '').replace('\n', '').trim_space()
	return base64.decode(body)
}

fn test_build_certificate_chain_single_cert_then_verify_fails_not_a_ca() {
	der := pem_to_der(standalone_test_cert)
	chain := build_certificate_chain([der])!
	defer {
		free_certificate_chain(chain)
	}
	// Same real-world answer as x509_standalone_test.v's own direct
	// C.mbedtls_x509_crt_verify call against this same cert: it has no
	// CA:TRUE basic constraint (it's a leaf server cert), so verifying it
	// against itself as the sole trust anchor must fail with "not
	// trusted", not succeed and not crash. This proves
	// build_certificate_chain's parsed chain behaves identically to a
	// directly-constructed one -- the wrapper isn't silently producing a
	// differently-shaped chain.
	verify_certificate_chain(chain, standalone_test_cert, 'localhost') or {
		assert err.msg().contains('verification failed')
		return
	}
	assert false, 'expected verification to fail: standalone_test_cert has no CA:TRUE basic constraint'
}

// test_verify_certificate_chain_rejects_hostname_mismatch proves the
// hostname (`cn`) actually gets checked: even setting aside the
// not-a-CA/not-trusted failure above (which alone would make ANY
// hostname argument look like it "worked", since the call fails either
// way), a hostname that does not match the leaf's CN must surface
// MBEDTLS_X509_BADCERT_CN_MISMATCH (0x04) in the reported flags --
// proving mbedtls_x509_crt_verify's `cn` parameter is actually wired to
// the caller-supplied hostname now, not silently nil.
fn test_verify_certificate_chain_rejects_hostname_mismatch() {
	der := pem_to_der(standalone_test_cert)
	chain := build_certificate_chain([der])!
	defer {
		free_certificate_chain(chain)
	}
	verify_certificate_chain(chain, standalone_test_cert, 'not-the-right-host.invalid') or {
		assert err.msg().contains('flags: 0x')
		flags_hex := err.msg().all_after('flags: 0x')
		flags := strconv.parse_uint(flags_hex, 16, 32) or {
			assert false, 'could not parse flags from error message: ${err.msg()}'
			return
		}
		assert u32(flags) & 0x04 != 0, 'expected MBEDTLS_X509_BADCERT_CN_MISMATCH (0x04) in flags 0x${flags:x}'
		return
	}
	assert false, 'expected verification to fail: hostname does not match the certificate CN (localhost)'
}

fn test_build_certificate_chain_rejects_empty_list() {
	build_certificate_chain([][]u8{}) or {
		assert err.msg().contains('empty')
		return
	}
	assert false, 'expected an error for an empty certificate list'
}

fn test_build_certificate_chain_rejects_malformed_der() {
	build_certificate_chain([[u8(0xff), 0xff, 0xff, 0xff]]) or { return }
	assert false, 'expected an error for malformed DER data'
}

fn test_verify_certificate_chain_rejects_unparseable_ca_bundle() {
	der := pem_to_der(standalone_test_cert)
	chain := build_certificate_chain([der])!
	defer {
		free_certificate_chain(chain)
	}
	verify_certificate_chain(chain, 'not a real PEM bundle', 'localhost') or {
		assert err.msg().contains('failed to parse CA bundle')
		return
	}
	assert false, 'expected an error for an unparseable CA bundle'
}

fn test_mbedtls_ssl_listener_preserves_ipv6_literal_by_default() ! {
	$if macos || linux {
		cert_path := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.crt')
		key_path := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.key')
		mut listener := new_ssl_listener('[::1]:0', SSLConnectConfig{
			cert:     cert_path
			cert_key: key_path
		})!
		listener.shutdown()!
	}
}

fn test_mbedtls_ssl_listener_preserves_unspecified_ipv6_by_default() ! {
	$if macos || linux {
		cert_path := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.crt')
		key_path := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.key')
		mut listener := new_ssl_listener(':0', SSLConnectConfig{
			cert:     cert_path
			cert_key: key_path
		})!
		listener.shutdown()!
	}
}

fn test_mbedtls_ssl_listener_infers_hostname_family() ! {
	$if macos || linux {
		addrs := net.resolve_addrs('localhost:0', .unspec, .tcp)!
		assert addrs.len > 0
		cert_path := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.crt')
		key_path := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.key')
		mut listener := new_ssl_listener('localhost:0', SSLConnectConfig{
			cert:     cert_path
			cert_key: key_path
		})!
		defer {
			listener.shutdown() or {}
		}
		family := net.addr_from_socket_handle(listener.server_fd.fd)!.family()
		assert addrs.any(it.family() == family)
	}
}

fn test_shutdown_releases_unconnected_client_context() ! {
	mut conn := new_ssl_conn(alpn_protocols: ['http/1.1'])!
	assert conn.alpn_list != unsafe { nil }
	conn.shutdown()!
	assert !conn.opened
	assert conn.alpn_list == unsafe { nil }
	mut rejected := false
	conn.shutdown() or {
		rejected = true
		assert err.msg().contains('connection was not open')
	}
	assert rejected
}

const test_cert_dir = os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert')

fn test_system_ca_file_prefers_ssl_cert_file() {
	ca_path := os.join_path(test_cert_dir, 'ca.crt')
	os.setenv('SSL_CERT_FILE', ca_path, true)
	defer {
		os.unsetenv('SSL_CERT_FILE')
	}
	probe := probe_system_ca_store()
	assert probe.state == .available
	assert probe.path == ca_path
}

fn test_validate_without_verify_uses_the_system_ca_bundle() ! {
	$if macos || linux {
		os.setenv('SSL_CERT_FILE', os.join_path(test_cert_dir, 'ca.crt'), true)
		defer {
			os.unsetenv('SSL_CERT_FILE')
		}
		mut listener := new_ssl_listener('127.0.0.1:0', SSLConnectConfig{
			cert:     os.join_path(test_cert_dir, 'server.crt')
			cert_key: os.join_path(test_cert_dir, 'server.key')
		})!
		defer {
			listener.shutdown() or {}
		}
		port := net.addr_from_socket_handle(listener.server_fd.fd)!.port()!
		server := spawn fn [mut listener] () {
			mut conn := listener.accept() or { return }
			conn.shutdown() or {}
		}()
		mut client := new_ssl_conn(validate: true)!
		client.dial('localhost', port)!
		client.shutdown()!
		server.wait()
	}
}

// A well-formed PEM block, whose content is not a certificate that mbedTLS can parse.
const unsupported_test_cert = '-----BEGIN CERTIFICATE-----\nMIIB\n-----END CERTIFICATE-----\n'

fn with_default_ca_file(name string, pem string, check fn () !) ! {
	path := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}.pem')
	os.write_file(path, pem)!
	previous := os.getenv_opt('SSL_CERT_FILE')
	os.setenv('SSL_CERT_FILE', path, true)
	defer {
		if value := previous {
			os.setenv('SSL_CERT_FILE', value, true)
		} else {
			os.unsetenv('SSL_CERT_FILE')
		}
		os.rm(path) or {}
	}
	check()!
}

fn test_default_ca_store_skips_unsupported_certificates() ! {
	cert_dir := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert')
	ca_cert := os.read_file(os.join_path(cert_dir, 'ca.crt'))!
	server_cert := os.read_file(os.join_path(cert_dir, 'server.crt'))!.find_between('-----BEGIN CERTIFICATE-----',
		'-----END CERTIFICATE-----')
	pem := unsupported_test_cert + ca_cert + '\n' + unsupported_test_cert
	with_default_ca_file('partly_unsupported_ca', pem, fn [server_cert] () ! {
		mut conn := new_ssl_conn(validate: true)!
		conn.shutdown()!

		chain := build_certificate_chain([pem_to_der(server_cert)])!
		defer {
			free_certificate_chain(chain)
		}
		verify_certificate_chain(chain, '', 'localhost')!
	})!
}

fn test_default_ca_store_without_usable_certificates_is_an_error() ! {
	with_default_ca_file('unsupported_ca', unsupported_test_cert, fn () ! {
		if mut conn := new_ssl_conn(validate: true) {
			conn.shutdown()!
			assert false, 'expected an error for a store without usable certificates'
		} else {
			assert err.code() == net.err_tls_certificate_invalid_code
			assert err.msg().contains('failed to parse the default CA bundle')
		}
	})!
}

fn test_explicit_ca_bundle_with_an_unsupported_certificate_is_rejected() ! {
	pem := standalone_test_cert + unsupported_test_cert
	if mut conn := new_ssl_conn(validate: true, verify: pem, in_memory_verification: true) {
		conn.shutdown()!
		assert false, 'expected an error for a partly malformed explicit bundle'
	}
	chain := build_certificate_chain([pem_to_der(standalone_test_cert)])!
	defer {
		free_certificate_chain(chain)
	}
	if _ := verify_certificate_chain(chain, pem, 'localhost') {
		assert false, 'expected an error for a partly malformed explicit bundle'
	} else {
		assert err.msg().contains('failed to parse CA bundle')
	}
}

fn test_parsed_der_length_excludes_bytes_after_the_certificate() ! {
	server := pem_to_der(standalone_test_cert)
	client := pem_to_der(os.read_file(os.join_path(test_cert_dir, 'client.crt'))!)
	assert server.len != client.len, 'the two certificates must differ in size for this test to tell them apart'
	mut padded := client.clone()
	padded << [u8(1), 2, 3]
	assert parsed_der_length(server)! == server.len
	assert parsed_der_length(client)! == client.len
	assert parsed_der_length(padded)! == client.len
}
