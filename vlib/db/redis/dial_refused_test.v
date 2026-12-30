module redis

import net
import time

// Windows reports a refused loopback connect after about 2 s, so the deadline must be longer.
const refused_connect_timeout = 5 * time.second

// A refused connect must fail even when it is reported after select, through SO_ERROR,
// and before the deadline: Winsock reports it in select's exception set, not the write set.
// The message must carry the reason that SO_ERROR gave, not the 0 it starts from.
fn test_dial_connection_with_timeout_reports_a_refused_connect() {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := listener.addr()!.port()!
	listener.close()!
	sw := time.new_stopwatch()
	mut conn := dial_connection(Config{
		host:            '127.0.0.1'
		port:            port
		connect_timeout: refused_connect_timeout
	}) or {
		assert err.msg().starts_with('TCP connect failed'), err.msg()
		assert !err.msg().ends_with('(0)'), 'the refusal lost its reason: ${err.msg()}'
		assert sw.elapsed() < refused_connect_timeout, 'the refusal waited out the deadline'
		return
	}
	conn.close() or {}
	assert false, 'connected to a closed port ${port}'
}

// A refused first address must leave the deadline to the next one: `localhost` can resolve
// to `[::1]` before `127.0.0.1`, and here only the IPv4 address listens. The connection
// must reach this listener, not another program listening on `[::1]` at the same port.
fn test_dial_connection_with_timeout_tries_the_next_address_after_a_refusal() {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer {
		listener.close() or {}
	}
	port := listener.addr()!.port()!
	mut conn := dial_connection(Config{
		host:            'localhost'
		port:            port
		connect_timeout: refused_connect_timeout
	}) or {
		assert false, 'localhost:${port} did not connect: ${err.msg()}'
		return
	}
	defer {
		conn.close() or {}
	}
	listener.set_accept_timeout(refused_connect_timeout)
	mut accepted := listener.accept() or {
		assert false, 'localhost:${port} connected, but not to the IPv4 listener: ${err.msg()}'
		return
	}
	accepted.close() or {}
}
