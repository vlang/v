// loopback.v exercises net.quic's CLIENT stack over a real loopback UDP
// socket, without needing any QUIC server (server support is a later phase).
//
// What it proves, end to end:
//   1. dial() builds a first flight that is a valid QUIC v1 Initial long
//      header, padded to at least 1200 bytes (RFC 9000 §14.1).
//   2. Those exact bytes travel over a real 127.0.0.1 UDP socket.
//   3. Feeding an unexpected datagram back into poll() does not close the
//      connection (a client must silently discard packets it cannot use).
//   4. The armed PTO timer, when it expires, makes the client retransmit.
//
// It is driven by interop_test.v and run_interop.vsh; it is not a peer
// interop test, just the local half the harness can always run.
module interop

import net
import net.quic
import time

// A small fixed range is used because net.UdpConn has no getsockname():
// binding port 0 would leave the chosen port unknowable to the client. Each
// port is tried in turn, so a busy port only skips to the next one.
const port_first = 18450
const port_last = 18480

fn now_ms() u64 {
	return time.sys_mono_now() / 1_000_000
}

fn ensure(ok bool, what string) ! {
	if !ok {
		return error(what)
	}
}

fn bind_loopback() !(&net.UdpConn, int) {
	for port in port_first .. port_last + 1 {
		mut listener := net.listen_udp('127.0.0.1:${port}') or { continue }
		return listener, port
	}
	return error('no free loopback UDP port in ${port_first}..${port_last}')
}

// run_loopback_smoke performs the whole check and returns a one-line summary,
// or an error describing the first failed expectation.
pub fn run_loopback_smoke() !string {
	mut listener, port := bind_loopback()!
	defer {
		listener.close() or {}
	}
	listener.set_read_timeout(2 * time.second)

	mut client_sock := net.dial_udp('127.0.0.1:${port}')!
	defer {
		client_sock.close() or {}
	}

	now := now_ms()
	mut conn, first := quic.dial(quic.DialParams{
		server_name:          'localhost'
		alpn_protocols:       ['h3']
		transport_parameters: quic.QuicTransportParameters{}
	}, now)!
	defer {
		conn.close(0, 'loopback smoke done')
	}

	// 1. The first flight is a padded QUIC v1 Initial.
	ensure(first.bytes.len >= 1200, 'client Initial datagram is ${first.bytes.len} bytes, RFC 9000 §14.1 requires at least 1200')!
	header, _ := quic.parse_long_header(first.bytes)!
	ensure(header.typ == .initial, 'first flight is not an Initial packet (got ${header.typ})')!
	ensure(header.version == quic.quic_v1, 'first flight has version 0x${header.version:08x}, expected QUIC v1')!
	ensure(header.dcid.len == 8, 'Initial DCID is ${header.dcid.len} bytes, expected the 8-byte default')!

	// 2. The same bytes cross a real loopback UDP socket unchanged.
	written := client_sock.write(first.bytes)!
	ensure(written == first.bytes.len, 'wrote ${written} of ${first.bytes.len} Initial bytes')!
	mut buf := []u8{len: 65535}
	read, _ := listener.read(mut buf)!
	ensure(read == first.bytes.len, 'loopback read ${read} bytes, expected ${first.bytes.len}')!
	received := buf[..read].clone()

	// 3. An unexpected datagram (here: our own Initial, which a client cannot
	//    decrypt) must be discarded without closing the connection.
	after_garbage := conn.poll(received, now)!
	for event in after_garbage.events {
		ensure(event.kind != .connection_closed, 'client closed on an undecryptable datagram: ${event.reason}')!
	}
	ensure(conn.state() == .handshaking, 'client left handshaking after an undecryptable datagram (state ${conn.state()})')!

	// 4. The armed PTO, once it expires, retransmits the Initial flight.
	idle := conn.poll(none, now)!
	deadline := idle.next_timeout or { return error('client did not arm a PTO timer after the first flight') }
	retransmit := conn.process_timeouts(deadline + 1)!
	ensure(retransmit.outgoing.len > 0, 'PTO at ${deadline} ms produced no retransmission')!

	return 'Initial ${first.bytes.len} B padded, UDP loopback ${read} B, PTO retransmitted ${retransmit.outgoing.len} datagram(s)'
}
