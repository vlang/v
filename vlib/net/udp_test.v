import net
import time

fn echo_server(mut c net.UdpConn, ready chan bool) {
	mut buf := []u8{len: 100}
	ready <- true
	read, addr := c.read(mut buf) or { panic('echo server could not read: ${err}') }
	eprintln('Server got addr ${addr}, read: ${read} | buf: ${buf}')
	c.write_to(addr, buf[..read]) or { panic('echo server could not write: ${err}') }
}

fn echo(server_addr string) ! {
	mut c := net.dial_udp(server_addr) or { panic('could not net.dial_udp: ${err}') }
	defer {
		c.close() or {}
	}
	c.set_read_timeout(time.second)
	data := 'Hello from vlib/net!'

	c.write_string(data) or { panic('could not write_string: ${err}') }

	mut buf := []u8{len: 100, init: 0}
	read, addr := c.read(mut buf) or { panic('could not read: ${err}') }

	assert read == data.len
	println('Got address ${addr}')
	// Can't test this here because loopback addresses
	// are mapped to other addresses
	// assert addr.str() == '127.0.0.1:30001'

	for i := 0; i < read; i++ {
		assert buf[i] == data[i]
	}

	println('Got "${buf.bytestr()}"')

	c.close()!
}

fn test_udp() {
	mut l := net.listen_udp('127.0.0.1:0') or { panic('could not listen_udp: ${err}') }
	defer {
		l.close() or {}
	}
	l.set_read_timeout(time.second)
	server_addr := l.sock.address() or { panic(err) }
	ready := chan bool{cap: 1}
	server := spawn echo_server(mut l, ready)
	defer {
		server.wait()
	}
	// Thread startup must not consume the client's read timeout.
	_ = <-ready
	echo(server_addr.str()) or { panic('could not echo: ${err}') }
}

fn send_udp_packet(addr string, payload string) ! {
	mut conn := net.dial_udp(addr)!
	defer {
		conn.close() or {}
	}
	conn.write_string(payload)!
}

fn test_udp_read_timeout_is_honored_for_blocking_reads() ! {
	mut listener := net.listen_udp('127.0.0.1:0')!
	defer {
		listener.close() or {}
	}
	addr := listener.sock.address()!.str()
	timeout := $if windows { 20 * time.millisecond } $else { 10 * time.millisecond }
	payload := 'late udp packet'
	send := chan bool{cap: 1}

	sender := spawn fn (addr string, payload string, send chan bool) ! {
		// If read ignores its timeout, send anyway so the test fails instead of hanging.
		select {
			_ := <-send {
			}
			2 * time.second {
			}
		}
		send_udp_packet(addr, payload)!
	}(addr, payload, send)
	listener.set_read_timeout(timeout)

	mut buf := []u8{len: payload.len}
	timed_out := if _, _ := listener.read(mut buf) {
		false
	} else {
		err.code() == net.err_timed_out_code
	}
	send <- true
	sender.wait()!
	assert timed_out, 'expected udp read timeout before the packet arrived'

	listener.set_read_timeout(time.second)
	read, _ := listener.read(mut buf)!
	assert read == payload.len
	assert buf[..read].bytestr() == payload
}

fn test_udp_empty_datagram_reads_as_zero_bytes() ! {
	mut listener := net.listen_udp('127.0.0.1:0')!
	defer {
		listener.close() or {}
	}
	addr := listener.sock.address()!.str()
	mut sender := net.dial_udp(addr)!
	defer {
		sender.close() or {}
	}
	sender.write([]u8{})!
	sender.write_string('after')!
	listener.set_read_timeout(time.second)
	mut buf := []u8{len: 16}
	// an empty datagram is a datagram, not an error or the end of a stream
	n, from := listener.read(mut buf)!
	assert n == 0
	assert from.str().starts_with('127.0.0.1:')
	n2, _ := listener.read(mut buf)!
	assert buf[..n2].bytestr() == 'after'
}

fn test_udp_empty_datagram_arriving_during_the_read_is_zero_bytes() ! {
	mut listener := net.listen_udp('127.0.0.1:0')!
	defer {
		listener.close() or {}
	}
	addr := listener.sock.address()!.str()
	listener.set_read_timeout(time.second)
	mut buf := []u8{len: 16}
	// Give a non-blocking read time to reach its EAGAIN retry before sending.
	sender := spawn fn (addr string) ! {
		time.sleep(10 * time.millisecond)
		send_udp_packet(addr, '')!
	}(addr)
	n, _ := listener.read(mut buf)!
	assert n == 0
	sender.wait()!
}

fn test_udp_multicast_ipv4_socket_options() ! {
	mut listener := net.listen_udp('0.0.0.0:0')!
	defer {
		listener.close() or {}
	}

	listener.join_multicast_group('224.0.0.1', '0.0.0.0')!
	listener.leave_multicast_group('224.0.0.1', '0.0.0.0')!
	listener.set_multicast_ttl(2)!
	listener.set_multicast_loop(true)!
	listener.set_multicast_loop(false)!
	listener.set_multicast_interface('0.0.0.0')!
}

fn test_udp_multicast_validates_inputs() ! {
	mut listener := net.listen_udp('0.0.0.0:0')!
	defer {
		listener.close() or {}
	}

	mut ttl_failed := false
	listener.set_multicast_ttl(-1) or {
		ttl_failed = true
		assert err.msg().contains('multicast ttl')
	}
	assert ttl_failed

	mut non_multicast_failed := false
	listener.join_multicast_group('127.0.0.1', '') or {
		non_multicast_failed = true
		assert err.msg().contains('not an ipv4 multicast address')
	}
	assert non_multicast_failed

	mut iface_failed := false
	listener.set_multicast_interface('not-an-ip') or {
		iface_failed = true
		assert err.msg().contains('ipv4 multicast interface')
	}
	assert iface_failed
}

fn test_udp_read_deadline_wins_over_the_default_timeout() ! {
	mut listener := net.listen_udp('127.0.0.1:0')!
	defer {
		listener.close() or {}
	}
	// Even with timer tolerance, the deadline must outlast the default read timeout.
	wait := $if windows { 200 * time.millisecond } $else { 150 * time.millisecond }
	tolerance := $if windows { 30 * time.millisecond } $else { 10 * time.millisecond }
	min_elapsed := wait - tolerance
	assert min_elapsed > listener.read_timeout()
	mut buf := []u8{len: 8}
	sw := time.new_stopwatch()
	listener.set_read_deadline(time.now().add(wait))
	if _, _ := listener.read(mut buf) {
		assert false, 'nothing was sent'
	} else {
		assert err.code() == net.err_timed_out_code
	}
	elapsed := sw.elapsed()
	assert elapsed >= min_elapsed, 'returned after ${elapsed}'
}
