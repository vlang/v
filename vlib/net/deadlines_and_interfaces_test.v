module net

import time

fn check_connection_deadline_getters[T](mut conn T) ! {
	for i, deadline in [time.Time{}, time.unix(0), time.unix(-1), time.unix_nanosecond(0, 1),
		time.now().add(time.second)] {
		conn.set_read_deadline(deadline)
		conn.set_write_deadline(deadline)
		if i < 2 {
			if actual := conn.read_deadline() {
				assert false, 'unset read deadline returned ${actual}'
			}
			if actual := conn.write_deadline() {
				assert false, 'unset write deadline returned ${actual}'
			}
		} else {
			assert conn.read_deadline()! == deadline
			assert conn.write_deadline()! == deadline
		}
	}
}

fn test_connection_deadline_getters_agree_with_wait_state() ! {
	mut tcp := TcpConn{}
	mut udp := UdpConn{}
	mut raw := RawConn{}
	check_connection_deadline_getters(mut tcp)!
	check_connection_deadline_getters(mut udp)!
	check_connection_deadline_getters(mut raw)!
}

fn test_accept_deadline_getter_agrees_with_wait_state() ! {
	mut listener := TcpListener{}
	for i, deadline in [time.Time{}, time.unix(0), time.unix(-1), time.unix_nanosecond(0, 1),
		time.now().add(time.second)] {
		listener.set_accept_deadline(deadline)
		if i < 2 {
			if actual := listener.accept_deadline() {
				assert false, 'unset accept deadline returned ${actual}'
			}
		} else {
			assert listener.accept_deadline()! == deadline
		}
	}
}

fn send_deadline_probe(addr string, delay time.Duration, cancel chan bool) {
	if delay > 0 {
		select {
			_ := <-cancel {
				return
			}
			delay {
			}
		}
	}
	mut sender := dial_udp(addr) or { panic(err) }
	defer {
		sender.close() or {}
	}
	sender.write_string('chunked') or { panic(err) }
}

fn test_select_deadline_retries_chunks_and_preserves_unset_sentinels() ! {
	chunk := $if windows { 5 * time.millisecond } $else { time.millisecond }
	future := time.parse_iso8601('9999-12-31T23:59:59Z')!
	for deadline in [time.Time{}, time.unix(0), future] {
		mut listener := listen_udp('127.0.0.1:0')!
		defer {
			listener.close() or {}
		}
		delay := if deadline == future { 10 * chunk } else { time.Duration(0) }
		writer := spawn send_deadline_probe(listener.sock.address()!.str(), delay, chan bool{cap: 1})
		ready := select_deadline_chunked(listener.sock.handle, .read, deadline, chunk)!
		writer.wait()
		assert ready
		mut buf := []u8{len: 16}
		read, _ := listener.read(mut buf)!
		assert buf[..read].bytestr() == 'chunked'
	}
}

fn test_select_deadline_chunks_still_expire_at_the_real_deadline() ! {
	mut listener := listen_udp('127.0.0.1:0')!
	defer {
		listener.close() or {}
	}
	chunk := $if windows { 5 * time.millisecond } $else { time.millisecond }
	cancel := chan bool{cap: 1}
	writer := spawn send_deadline_probe(listener.sock.address()!.str(), 50 * time.millisecond, cancel)
	ready := select_deadline_chunked(listener.sock.handle, .read,
		time.now().add(4 * chunk), chunk) or {
		assert err.code() == err_timed_out.code()
		false
	}
	cancel <- true
	writer.wait()
	assert !ready, 'wait continued past its finite deadline until data arrived'
}

fn test_interfaces_have_loopback() {
	ifaces := interfaces()!
	assert ifaces.len > 0
	mut found_loopback := false
	for f in ifaces {
		assert f.name != ''
		for a in f.addrs {
			if a == '127.0.0.1' || a == '::1' {
				found_loopback = true
			}
		}
	}
	assert found_loopback, 'expected a loopback address on some interface'
}

fn test_is_ip() {
	assert is_ipv4('127.0.0.1')
	assert !is_ipv4('::1')
	assert is_ipv6('::1')
	assert is_ip('127.0.0.1')
	assert is_ip('::1')
	assert !is_ip('not an ip')
}

fn test_listen_tcp_tries_resolved_addresses_in_order() ! {
	unavailable := resolve_addrs('192.0.2.1:0', .ip, .tcp)![0]
	available := resolve_addrs('127.0.0.1:0', .ip, .tcp)![0]
	mut listener :=
		listen_tcp_with_addresses([unavailable, available], 'resolved addresses', ListenOptions{})!
	defer {
		listener.close() or {}
	}
	assert listener.addr()!.family() == .ip
}
