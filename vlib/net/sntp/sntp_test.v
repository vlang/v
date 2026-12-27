module sntp

import net
import time

fn test_encode_golden() {
	p := Packet{
		version: 4
		mode:    .client
	}
	data := p.encode()
	assert data.len == 48
	// Leap indicator 0, version 4 (100), mode 3 (011).
	assert data[0] == 0x23
	decoded := decode(data) or { panic(err) }
	assert decoded.version == 4
	assert decoded.mode == .client
}

fn test_decode_rejects_short_packet() {
	if _ := decode([u8(0x23), 0]) {
		assert false, 'short packet decoded'
	}
}

fn test_decode_rejects_unknown_version() {
	mut data := []u8{len: 48}
	data[0] = 0x07 // version 0, mode 7
	if _ := decode(data) {
		assert false, 'bad version decoded'
	}
}

fn test_ntp_unix_conversion() {
	// 2026-01-01T00:00:00Z.
	unix := i64(1_767_225_600)
	ntp := unix_micros_to_ntp(unix * 1_000_000)
	assert (ntp >> 32) == u32(3_976_214_400)
	back := ntp_to_unix_micros(ntp, unix * 1_000_000)
	assert back == unix * 1_000_000
}

fn test_ntp_era_rollover() {
	// Ten seconds after the 2036 wrap the seconds field is small again; the
	// era nearest the reference date must be chosen.
	reference := i64(2_085_974_400) * 1_000_000
	wrapped := u64(u32(10)) << 32
	got := ntp_to_unix_micros(wrapped, reference) / 1_000_000
	delta := if got > reference / 1_000_000 {
		got - reference / 1_000_000
	} else {
		reference / 1_000_000 - got
	}
	assert delta < 86_400, 'era not resolved: ${got}'
}

fn test_ntp_fraction() {
	// A half-second fraction converts to 500000 microseconds.
	ntp := u64(u32(3_976_214_400)) << 32 | u64(u32(0x8000_0000))
	got := ntp_to_unix_micros(ntp, i64(1_767_225_600) * 1_000_000)
	assert got == i64(1_767_225_600) * 1_000_000 + 500_000
}

// serve_once answers one SNTP request like a stratum-1 server would.
fn serve_once(mut conn net.UdpConn, stale bool) {
	mut buf := []u8{len: 128}
	n, addr := conn.read(mut buf) or { return }
	request := decode(buf[..n]) or { return }
	now := time.now().unix_micro()
	response := Packet{
		version:            4
		mode:               .server
		stratum:            1
		origin_timestamp:   if stale {
			request.transmit_timestamp - 1
		} else {
			request.transmit_timestamp
		}
		receive_timestamp:  unix_micros_to_ntp(now)
		transmit_timestamp: unix_micros_to_ntp(now)
	}
	conn.write_to(addr, response.encode()) or {}
	conn.close() or {}
}

fn test_query_loopback() ! {
	mut server := net.listen_udp('127.0.0.1:0')!
	port := server.sock.address()!.str().all_after_last(':').int()
	spawn serve_once(mut server, false)
	result := query(server: '127.0.0.1', port: port, timeout: 2 * time.second)!
	assert result.offset > -2 * time.second
	assert result.offset < 2 * time.second
	assert result.delay >= 0
	assert result.delay < 2 * time.second
	assert result.stratum == 1
}

// serve_kiss answers with a kiss-o'-death packet.
fn serve_kiss(mut conn net.UdpConn) {
	mut buf := []u8{len: 128}
	n, addr := conn.read(mut buf) or { return }
	request := decode(buf[..n]) or { return }
	response := Packet{
		version:          4
		mode:             .server
		stratum:          0
		origin_timestamp: request.transmit_timestamp
		reference_id:     u32(`R`) << 24 | u32(`A`) << 16 | u32(`T`) << 8 | u32(`E`)
	}
	conn.write_to(addr, response.encode()) or {}
	conn.close() or {}
}

fn test_query_kiss_of_death() ! {
	mut server := net.listen_udp('127.0.0.1:0')!
	port := server.sock.address()!.str().all_after_last(':').int()
	spawn serve_kiss(mut server)
	query(server: '127.0.0.1', port: port, timeout: 2 * time.second) or {
		assert err.msg().contains("kiss-o'-death RATE"), err.msg()
		return
	}
	assert false, 'kiss-o-death response was accepted'
}

fn test_query_rejects_reply_for_another_request() ! {
	mut server := net.listen_udp('127.0.0.1:0')!
	port := server.sock.address()!.str().all_after_last(':').int()
	spawn serve_once(mut server, true)
	query(server: '127.0.0.1', port: port, timeout: 2 * time.second) or {
		assert err.msg().contains('origin timestamp'), err.msg()
		return
	}
	assert false, 'accepted a reply to another request'
}

fn test_ntp_pre_epoch_fraction() {
	assert ntp_to_unix_micros(unix_micros_to_ntp(-500_000), 0) == -500_000
}

fn serve_from_two_ports(mut conn net.UdpConn) ! {
	defer { conn.close() or {} }
	mut other := net.listen_udp('127.0.0.1:0')!
	defer { other.close() or {} }
	mut buf := []u8{len: 48}
	n, addr := conn.read(mut buf)!
	request := decode(buf[..n])!
	mut reply := Packet{
		mode:               .server
		stratum:            2
		origin_timestamp:   request.transmit_timestamp
		receive_timestamp:  request.transmit_timestamp
		transmit_timestamp: request.transmit_timestamp
	}
	other.write_to(addr, reply.encode())!
	reply.stratum = 1
	conn.write_to(addr, reply.encode())!
}

fn test_query_only_accepts_the_configured_endpoint() ! {
	mut server := net.listen_udp('127.0.0.1:0')!
	port := server.sock.address()!.str().all_after_last(':').int()
	t := spawn serve_from_two_ports(mut server)
	result := query(server: '127.0.0.1', port: port, timeout: 2 * time.second)!
	t.wait()!
	assert result.stratum == 1
}

fn test_server_endpoint() {
	for server in ['::1', '[::1]'] {
		assert QueryOptions{ server: server, port: 123 }.endpoint() == '[::1]:123'
	}
	assert QueryOptions{ server: 'time.example', port: 123 }.endpoint() == 'time.example:123'
}
