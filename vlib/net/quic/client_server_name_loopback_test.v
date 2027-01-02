// vtest build: present_openssl?
// vtest vflags: -d use_openssl
module quic

import crypto.ecdsa
import encoding.base64
import encoding.hex

// sni_test_cert_pem is a self-signed P-256 certificate (CA:TRUE, so the client can use it as its
// trust anchor) with SAN DNS:localhost, IP:127.0.0.1 and IP:::1. sni_test_key_seed_hex is its
// private scalar. Both were made with openssl ecparam / openssl req -x509.
const sni_test_cert_pem = '-----BEGIN CERTIFICATE-----\nMIIBrzCCAVSgAwIBAgIUH+KbSw4M6mZ0jFlvRyDwTOJWzB8wCgYIKoZIzj0EAwIw\nFDESMBAGA1UEAwwJbG9jYWxob3N0MCAXDTI2MTIzMTIyMzYzOVoYDzIxMjYxMjA3\nMjIzNjM5WjAUMRIwEAYDVQQDDAlsb2NhbGhvc3QwWTATBgcqhkjOPQIBBggqhkjO\nPQMBBwNCAAS8srlEkHf8nqrvi79qr8z6EXtOiR1uYysAPYINJECqs+rHjmU+8I+W\nAv2KmikvEzxU8vImkJrjCslWmFiUTsUIo4GBMH8wHQYDVR0OBBYEFPOf0f9GxgBu\nxdIzrTrAFxZWU8NCMB8GA1UdIwQYMBaAFPOf0f9GxgBuxdIzrTrAFxZWU8NCMCwG\nA1UdEQQlMCOCCWxvY2FsaG9zdIcEfwAAAYcQAAAAAAAAAAAAAAAAAAAAATAPBgNV\nHRMBAf8EBTADAQH/MAoGCCqGSM49BAMCA0kAMEYCIQD0dx44gfO7P0BriEtyI8HX\n+p4XSsdCCXMKpAG3muU5JgIhAIOGbG4xOwj4EPKMBAL/L9vQaBKqb1C3PDJvkGrn\nZH0E\n-----END CERTIFICATE-----\n'

// sni_dns_only_cert_pem is the same key and name as sni_test_cert_pem but with SAN DNS:localhost only
// and no IP SAN, so an IP name has nothing to match in it.
const sni_dns_only_cert_pem = '-----BEGIN CERTIFICATE-----\nMIIBlTCCATugAwIBAgIUbps97bt5tVwHk+NxtdMRVk2HHOkwCgYIKoZIzj0EAwIw\nFDESMBAGA1UEAwwJbG9jYWxob3N0MCAXDTI3MDEwMTAwMjExNFoYDzIxMjYxMjA4\nMDAyMTE0WjAUMRIwEAYDVQQDDAlsb2NhbGhvc3QwWTATBgcqhkjOPQIBBggqhkjO\nPQMBBwNCAAS8srlEkHf8nqrvi79qr8z6EXtOiR1uYysAPYINJECqs+rHjmU+8I+W\nAv2KmikvEzxU8vImkJrjCslWmFiUTsUIo2kwZzAdBgNVHQ4EFgQU85/R/0bGAG7F\n0jOtOsAXFlZTw0IwHwYDVR0jBBgwFoAU85/R/0bGAG7F0jOtOsAXFlZTw0IwFAYD\nVR0RBA0wC4IJbG9jYWxob3N0MA8GA1UdEwEB/wQFMAMBAf8wCgYIKoZIzj0EAwID\nSAAwRQIgH6EL2Pa9yI5ip68A43mQ3UXvj7vvwfwbizvesL5mJ14CIQCrltur/tBP\nlv1Dct1k6GRNisIDuJvyQ89oPSe/kKo9dg==\n-----END CERTIFICATE-----\n'

const sni_test_key_seed_hex = 'a5ee90aa16bd2688f8600e756df7521d72350d26fb6e56bdc960657ee013e445'

// sni_bad_certificate_close marks a refusal that came from the certificate check: the client sent
// CONNECTION_CLOSE (0x1c) with crypto error 0x100 + 42 (bad_certificate), varint bytes 0x41 0x2a.
const sni_bad_certificate_close = 'bad_certificate'

// sni_loopback_handshake dials `server_name` against a server holding cert_pem (also the client trust anchor) and drives
// both ends over datagrams until the client is established. Any failure on the way is returned.
fn sni_loopback_handshake(server_name string, cert_pem string) ! {
	seed := hex.decode(sni_test_key_seed_hex)!
	mut signing_key := ecdsa.new_key_from_seed(seed, fixed_size: true)!
	defer {
		signing_key.free()
	}
	params := QuicTransportParameters{
		max_idle_timeout:                    30000
		initial_max_data:                    1 << 20
		initial_max_stream_data_bidi_local:  1 << 16
		initial_max_stream_data_bidi_remote: 1 << 16
		initial_max_streams_bidi:            4
		initial_max_streams_uni:             4
	}
	mut client, client_dg := dial(DialParams{
		server_name:          server_name
		ca_bundle_pem:        cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: params
	}, 0)!
	mut client_hs := client.client_handshake()
	defer {
		client_hs.free()
	}
	body := cert_pem.replace('-----BEGIN CERTIFICATE-----', '').replace('-----END CERTIFICATE-----',
		'').replace('\n', '').trim_space()
	mut server, server_result := accept(client_dg.bytes, AcceptParams{
		transport_parameters: params
		alpn_protocols:       ['h3']
		certificate_chain:    [
			CertificateEntry{
				cert_data: base64.decode(body)
			},
		]
		signing_key:          signing_key
	}, 0)!
	defer {
		if mut sh := server.server_handshake {
			sh.free()
		}
	}
	mut client_outgoing := []QuicDatagram{}
	mut server_outgoing := server_result.outgoing.clone()
	mut now := u64(0)
	mut rounds := 0
	for (client_outgoing.len > 0 || server_outgoing.len > 0) && rounds < 20 {
		rounds += 1
		now += 10
		mut next_client_outgoing := []QuicDatagram{}
		mut next_server_outgoing := []QuicDatagram{}
		for dg in server_outgoing {
			r := client.poll(dg.bytes, now)!
			next_client_outgoing << r.outgoing
		}
		for dg in client_outgoing {
			r := server.poll(dg.bytes, now)!
			next_server_outgoing << r.outgoing
		}
		client_outgoing = next_client_outgoing.clone()
		server_outgoing = next_server_outgoing.clone()
	}
	if client.state() != .established {
		close := client.sent_close_payload or { []u8{} }
		if close.len >= 3 && close[0] == 0x1c && close[1] == 0x41 && close[2] == 0x2a {
			return error('${sni_bad_certificate_close}: the client closed with TLS alert 42')
		}
		return error('client not established after ${rounds} rounds, state ${client.state()}, close ${close}')
	}
}

// Client server_name rows I1 and V1-V3: every spelling of the certificate's own names completes a
// real handshake (an IP literal sends no server_name extension, and the address is still checked
// against the certificate's IP SANs).
fn test_loopback_handshake_completes_for_each_spelling_of_the_certificates_names() {
	for name in ['localhost', 'localhost.', '127.0.0.1', '[::1]', '[::1].', '::1'] {
		sni_loopback_handshake(name, sni_test_cert_pem) or { assert false, '${name}: ${err}' }
	}
}

// A name the certificate is not for is still refused, with and without the normalisation.
fn test_loopback_handshake_refuses_a_name_the_certificate_is_not_for() {
	for name in ['192.0.2.1', 'example.com', 'example.com.', '[2001:db8::1]'] {
		sni_loopback_handshake(name, sni_test_cert_pem) or {
			assert err.msg().starts_with(sni_bad_certificate_close), '${name}: refused for another reason: ${err}'
			continue
		}
		assert false, '${name}: the handshake completed against a certificate that is not for it'
	}
}

// Row V3: a certificate with only a DNS name refuses an IP name even though that name sends no
// server_name extension; the control row `localhost` shows the certificate itself is accepted.
fn test_loopback_handshake_checks_an_ip_name_against_the_certificates_ip_names() {
	sni_loopback_handshake('localhost', sni_dns_only_cert_pem) or {
		assert false, 'control row localhost: ${err}'
	}
	for name in ['127.0.0.1', '[::1]'] {
		sni_loopback_handshake(name, sni_dns_only_cert_pem) or {
			assert err.msg().starts_with(sni_bad_certificate_close), '${name}: refused for another reason: ${err}'
			continue
		}
		assert false, '${name}: the handshake completed against a certificate with no IP name'
	}
}
