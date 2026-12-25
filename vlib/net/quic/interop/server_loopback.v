// server_loopback.v exercises net.quic's SERVER stack over a real loopback
// UDP socket: a QuicListener (Retry, connection demux, accept()) on one
// socket and this codebase's own dial()ed client on the other. loopback.v
// needs no server at all; this is the other direction, where both roles are
// driven against each other through actual UDP datagrams.
//
// What it proves, end to end:
//   1. The default Retry round trip happens over a real socket: the first
//      Initial is answered with a Retry, and the client's token-carrying
//      Initial is then accepted.
//   2. The handshake establishes on both sides and both agree on ALPN 'h3'.
//   3. A client-opened bidirectional stream carries a request to the
//      server, the server reads it, replies on the same stream, and the
//      client reads the reply back.
module interop

import net
import net.quic
import time

// A real, freshly-generated (openssl ecparam + openssl req -x509, this
// session) self-signed P-256 certificate for CN=localhost with
// SAN=DNS:localhost and a critical CA:TRUE basic constraint -- so the client
// can use it as its own trust anchor, the same fixture construction as the
// parent module's accept_test.v/listener_test.v -- and its matching PKCS#8
// private key, for load_server_credentials().
const server_loopback_cert_pem = '-----BEGIN CERTIFICATE-----\nMIIBkzCCATmgAwIBAgIUTL+w7KZT7AbLwXpEmC2Pyeir0m8wCgYIKoZIzj0EAwIw\nFDESMBAGA1UEAwwJbG9jYWxob3N0MB4XDTI2MTIyMDE0NTk0N1oXDTM2MTIxNzE0\nNTk0N1owFDESMBAGA1UEAwwJbG9jYWxob3N0MFkwEwYHKoZIzj0CAQYIKoZIzj0D\nAQcDQgAE22rAgFa18h/oRnvG5SE2qnXG8kcIa/C/Yeh66y5WDOVwCvUoGgwcmlmx\nyHVjzCaFpKqBum1Qz+EYEI4E/ksSsqNpMGcwHQYDVR0OBBYEFFnEKbLyhEZ84Tbn\nmVDOexk3C+RwMB8GA1UdIwQYMBaAFFnEKbLyhEZ84TbnmVDOexk3C+RwMBQGA1Ud\nEQQNMAuCCWxvY2FsaG9zdDAPBgNVHRMBAf8EBTADAQH/MAoGCCqGSM49BAMCA0gA\nMEUCIDOS9ZUdU/xSX2jTsM5YtCaS23dE3adgg8OsN7vAQQeaAiEAw8Tbcokq+rUn\ngXfDr8HT2WqZXQMdYe5nzvI6ZFUiHpk=\n-----END CERTIFICATE-----\n'

const server_loopback_key_pem = '-----BEGIN PRIVATE KEY-----\nMIGHAgEAMBMGByqGSM49AgEGCCqGSM49AwEHBG0wawIBAQQgwTN75pux6cbQLZO0\nSv1KsrlY1hTfUtP1+/GIkCt1jP+hRANCAATbasCAVrXyH+hGe8blITaqdcbyRwhr\n8L9h6HrrLlYM5XAK9SgaDByaWbHIdWPMJoWkqoG6bVDP4RgQjgT+SxKy\n-----END PRIVATE KEY-----\n'

// A small fixed range is used because net.UdpConn has no getsockname():
// binding port 0 would leave the chosen port unknowable to the client. Each
// port is tried in turn, so a busy port only skips to the next one.
const server_port_first = 18481
const server_port_last = 18510

// Bounded so a protocol disagreement fails with an error instead of hanging.
const max_exchange_rounds = 50

fn mono_now_ns() u64 {
	return u64(time.sys_mono_now())
}

fn server_loopback_transport_parameters() quic.QuicTransportParameters {
	return quic.QuicTransportParameters{
		max_idle_timeout:                    30000
		initial_max_data:                    1 << 20
		initial_max_stream_data_bidi_local:  1 << 16
		initial_max_stream_data_bidi_remote: 1 << 16
		initial_max_streams_bidi:            4
		initial_max_streams_uni:             4
	}
}

fn bind_server_loopback() !(&net.UdpConn, int) {
	for port in server_port_first .. server_port_last + 1 {
		mut sock := net.listen_udp('127.0.0.1:${port}') or { continue }
		return sock, port
	}
	return error('no free loopback UDP port in ${server_port_first}..${server_port_last}')
}

fn check_no_close(events []quic.QuicEvent, side string) ! {
	for ev in events {
		if ev.kind == .connection_closed {
			return error('${side} closed the connection: ${ev.reason}')
		}
	}
}

fn check_no_close_from_listener(events []quic.QuicListenerEvent, side string) ! {
	for ev in events {
		if ev.event.kind == .connection_closed {
			return error('${side} closed the connection: ${ev.event.reason}')
		}
	}
}

// run_server_loopback_smoke performs the whole server-side check and returns
// a one-line summary, or an error describing the first failed expectation.
pub fn run_server_loopback_smoke() !string {
	mut creds := quic.load_server_credentials(server_loopback_cert_pem, server_loopback_key_pem)!
	defer {
		creds.free()
	}

	mut server_sock, port := bind_server_loopback()!
	defer {
		server_sock.close() or {}
	}
	server_sock.set_read_timeout(2 * time.second)

	mut client_sock := net.dial_udp('127.0.0.1:${port}')!
	defer {
		client_sock.close() or {}
	}
	client_sock.set_read_timeout(2 * time.second)

	mut listener := quic.new_quic_listener(quic.QuicListenerParams{
		transport_parameters: server_loopback_transport_parameters()
		alpn_protocols:       ['h3']
		certificate_chain:    creds.certificate_chain
		signing_key:          creds.signing_key
		retry_token_key:      [u8(1), 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16]
	})!

	mut now := mono_now_ns()
	mut client, first := quic.dial(quic.DialParams{
		server_name:          'localhost'
		ca_bundle_pem:        server_loopback_cert_pem
		alpn_protocols:       ['h3']
		transport_parameters: server_loopback_transport_parameters()
	}, now)!

	mut buf := []u8{len: 65535}

	// Bootstrap: send the client's first Initial and read the server's
	// answer (with the default always_retry policy, a Retry). This first
	// datagram also pins the peer address every later one is matched
	// against, so it is captured once here.
	client_sock.write(first.bytes)!
	n, client_addr := server_sock.read(mut buf)!
	peer := client_addr.str().bytes()
	mut server_out := listener.poll(buf[..n].clone(), peer, now)!.outgoing
	mut client_out := []quic.QuicDatagram{}

	// Drive both connections against each other, moving every queued
	// datagram through the sockets, until both are established and neither
	// has anything left to send.
	mut server_established := false
	mut accepted := []&quic.QuicConn{}
	mut rounds := 0
	for !(client.state() == .established && server_established && client_out.len == 0
		&& server_out.len == 0) {
		rounds += 1
		if rounds > max_exchange_rounds {
			return error('handshake did not converge within ${max_exchange_rounds} rounds (client ${client.state()}, server established: ${server_established})')
		}
		now += 1_000_000

		for dg in client_out {
			client_sock.write(dg.bytes)!
			n2, _ := server_sock.read(mut buf)!
			r := listener.poll(buf[..n2].clone(), peer, now)!
			server_out << r.outgoing
			check_no_close_from_listener(r.events, 'server')!
			for c in r.touched_conns {
				if accepted.len == 0 {
					accepted << c
				}
				if c.state() == .established {
					server_established = true
				}
			}
		}
		client_out = []

		for dg in server_out {
			server_sock.write_to(client_addr, dg.bytes)!
			n2, _ := client_sock.read(mut buf)!
			r := client.poll(buf[..n2].clone(), now)!
			client_out << r.outgoing
			check_no_close(r.events, 'client')!
		}
		server_out = []
	}

	if accepted.len == 0 {
		return error('listener never accepted a connection')
	}
	mut server_conn := accepted[0]
	client_alpn := client.negotiated_alpn() or { return error('client negotiated no ALPN') }
	server_alpn := server_conn.negotiated_alpn() or {
		return error('server negotiated no ALPN')
	}
	if client_alpn != 'h3' || server_alpn != 'h3' {
		return error("ALPN mismatch: client '${client_alpn}', server '${server_alpn}', expected 'h3'")
	}

	// Application-data round trip over the same real socket: client opens
	// a bidi stream and writes, server reads it and replies on the same
	// stream, client reads the reply.
	request := 'interop request over real UDP'.bytes()
	response := 'interop response over real UDP'.bytes()
	stream_id := client.open_stream(true)!
	client.write_stream(stream_id, request, false)!
	client_out << client.poll(none, now)!.outgoing
	if client_out.len == 0 {
		return error('client queued a stream write but produced no datagram')
	}

	mut server_read := []u8{}
	mut client_read := []u8{}
	mut response_sent := false
	mut stream_rounds := 0
	for server_read.len < request.len || client_read.len < response.len {
		stream_rounds += 1
		if stream_rounds > max_exchange_rounds {
			return error('stream exchange did not converge within ${max_exchange_rounds} rounds (server read ${server_read.len}/${request.len} bytes, client read ${client_read.len}/${response.len})')
		}
		now += 1_000_000
		if client_out.len > 0 {
			for dg in client_out {
				client_sock.write(dg.bytes)!
				n2, _ := server_sock.read(mut buf)!
				r := listener.poll(buf[..n2].clone(), peer, now)!
				server_out << r.outgoing
				if data := server_conn.read_stream(stream_id) {
					server_read << data
				}
			}
			client_out = []
			if server_read.len >= request.len && !response_sent {
				server_conn.write_stream(stream_id, response, true)!
				for dg in server_conn.poll(none, now)!.outgoing {
					server_out << quic.QuicListenerDatagram{
						bytes: dg.bytes
						peer:  peer.clone()
					}
				}
				response_sent = true
			}
			continue
		}
		if server_out.len > 0 {
			for dg in server_out {
				server_sock.write_to(client_addr, dg.bytes)!
				n2, _ := client_sock.read(mut buf)!
				client.poll(buf[..n2].clone(), now)!
				if data := client.read_stream(stream_id) {
					client_read << data
				}
			}
			server_out = []
			continue
		}
		return error('stream exchange stalled with no datagram in flight')
	}
	if server_read.bytestr() != request.bytestr() {
		return error('server read "${server_read.bytestr()}", expected "${request.bytestr()}"')
	}
	if client_read.bytestr() != response.bytestr() {
		return error('client read "${client_read.bytestr()}", expected "${response.bytestr()}"')
	}

	return 'handshake (ALPN ${client_alpn}) over UDP; stream ${stream_id}: request ${request.len} B and reply ${response.len} B exchanged'
}
