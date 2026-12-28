// Regression tests for the picoev request-handling bugs fixed in this branch:
// requests split over several reads, bodies announced by Content-Length, the
// max_headers setting, timeouts added before serve(), unresolvable hosts,
// repeated headers across reads, and answers larger than the socket buffer.
module picoev

import net
import pico_http_parser
import time

// TestState carries per-test results to the callbacks, which receive it as
// user_data (or, for event callbacks, through pv.user_data).
struct TestState {
mut:
	too_long bool
	any_err  bool
	timeout  bool
	headers  int
}

fn unused_test_port() int {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0') or { panic(err) }
	port := (listener.addr() or { panic(err) }).port() or { panic(err) }
	listener.close() or {}
	return int(port)
}

// wait_for_buffered_part waits until the server has read the first part of a
// split request into its per-connection buffer. The buffer offset survives
// only when raw_callback keeps pv.idx on EAGAIN; without that, the offset is
// reset and this times out.
fn wait_for_buffered_part(mut pv Picoev) bool {
	for _ in 0 .. 300 {
		for j := 0; j < max_fds; j++ {
			if pv.idx[j] > 0 {
				return true
			}
		}
		time.sleep(10 * time.millisecond)
	}
	return false
}

fn ok_cb(_ voidptr, _ pico_http_parser.Request, mut res pico_http_parser.Response) {
	res.http_ok()
	res.plain()
	res.body('ok')
	res.end()
}

fn echo_body_cb(_ voidptr, req pico_http_parser.Request, mut res pico_http_parser.Response) {
	res.http_ok()
	res.plain()
	res.body(req.body)
	res.end()
}

// #37506: a request whose headers arrive in two TCP segments must not lose
// its first part.
fn test_request_split_between_header_parts_is_not_lost() {
	port := unused_test_port()
	mut pv := new(port: port, family: .ip, cb: ok_cb) or { panic(err) }
	spawn pv.serve()
	mut c := net.dial_tcp('127.0.0.1:${port}') or { panic(err) }
	c.set_read_deadline(time.now().add(5 * time.second))
	c.write_string('GET / H') or { panic(err) }
	assert wait_for_buffered_part(mut pv), 'server never buffered the first part'
	c.write_string('TTP/1.1\r\nHost: x\r\n\r\n') or { panic(err) }
	mut buf := []u8{len: 200}
	n := c.read(mut buf) or { panic('no answer for a split request: ${err}') }
	assert buf[..n].bytestr().contains('200 OK')
	c.close() or {}
}

fn too_long_err_cb(data voidptr, _ pico_http_parser.Request, mut res pico_http_parser.Response,
	e IError) {
	if e.msg() == 'RequestIsTooLongError' {
		(&TestState(data)).too_long = true
	}
	res.end()
}

// #37507: a request longer than max_read must be reported, not silently closed.
fn test_too_long_request_reports_request_is_too_long() {
	mut st := &TestState{}
	port := unused_test_port()
	mut pv := new(
		port:      port
		family:    .ip
		cb:        ok_cb
		err_cb:    too_long_err_cb
		user_data: st
	) or { panic(err) }
	spawn pv.serve()
	mut c := net.dial_tcp('127.0.0.1:${port}') or { panic(err) }
	c.write_string('GET / HTTP/1.1\r\nX: ' + 'a'.repeat(5000) + '\r\n\r\n') or { panic(err) }
	time.sleep(300 * time.millisecond)
	assert st.too_long, 'no RequestIsTooLongError for a 5000-byte header'
	c.close() or {}
}

// #37508: a body that arrives after the headers must reach the callback whole.
fn test_body_after_headers_is_not_cut_off() {
	port := unused_test_port()
	mut pv := new(port: port, family: .ip, cb: echo_body_cb) or { panic(err) }
	spawn pv.serve()
	mut c := net.dial_tcp('127.0.0.1:${port}') or { panic(err) }
	c.write_string('POST / HTTP/1.1\r\nContent-Length: 5\r\n\r\n') or { panic(err) }
	// A server that ignores Content-Length answers the headers alone right
	// away; give it a moment to do so before sending the body.
	c.set_read_deadline(time.now().add(400 * time.millisecond))
	mut buf := []u8{len: 300}
	mut n := c.read(mut buf) or { 0 }
	if n > 0 {
		assert false, 'answered before the body arrived: ${buf[..n].bytestr()}'
	}
	c.write_string('hello') or { panic(err) }
	c.set_read_deadline(time.now().add(5 * time.second))
	n = c.read(mut buf) or { panic('no answer for a split body: ${err}') }
	assert buf[..n].bytestr().contains('hello')
	c.close() or {}
}

fn any_err_cb(data voidptr, _ pico_http_parser.Request, mut res pico_http_parser.Response,
	_ IError) {
	(&TestState(data)).any_err = true
	res.end()
}

// #37509: Config.max_headers must be the limit the parser enforces.
fn test_max_headers_config_is_used() {
	mut st := &TestState{}
	port := unused_test_port()
	mut pv := new(
		port:        port
		family:      .ip
		cb:          ok_cb
		err_cb:      any_err_cb
		max_headers: 10
		user_data:   st
	) or { panic(err) }
	spawn pv.serve()
	mut c := net.dial_tcp('127.0.0.1:${port}') or { panic(err) }
	c.set_read_deadline(time.now().add(5 * time.second))
	mut req := 'GET / HTTP/1.1\r\n'
	for i := 0; i < 20; i++ {
		req += 'X-H${i}: y\r\n'
	}
	req += '\r\n'
	c.write_string(req) or { panic(err) }
	time.sleep(300 * time.millisecond)
	assert st.any_err, '20 headers accepted with max_headers: 10'
	c.close() or {}
}

fn timeout_cb(fd int, events int, context voidptr) {
	if events & picoev_timeout != 0 {
		(&TestState((&Picoev(context)).user_data)).timeout = true
	}
}

// #37511: a timeout given to add() before serve() must not fire at once.
fn test_timeout_added_before_serve_does_not_fire_at_once() {
	mut st := &TestState{}
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0') or { panic(err) }
	mut pv := new(port: unused_test_port(), family: .ip, user_data: st) or { panic(err) }
	assert pv.add(listener.sock.handle, picoev_read, 3, timeout_cb) == 0
	// loop_once sets loop.now for the first time and waits one second; the
	// deadline must still lie ahead of it, not in 1970.
	pv.loop_once(1)
	assert !st.timeout, 'a 3s timeout added before serve() fired at once'
	listener.close() or {}
}

// #37512: new() must return an error when the host cannot be resolved.
fn test_new_with_unresolvable_host_returns_error() {
	mut ok := true
	new(host: 'no-such-host.invalid', port: 8080) or {
		ok = false
		return
	}
	assert !ok
}

fn count_headers_cb(data voidptr, req pico_http_parser.Request, mut res pico_http_parser.Response) {
	(&TestState(data)).headers = req.num_headers
	res.http_ok()
	res.end()
}

// #37514: headers parsed from an earlier, incomplete read must not be added
// again when the rest of the request arrives. The duplicate appears only when
// the second part is read inside the same event as the first, so hammer the
// window with different gaps and a first part whose parse takes a while.
fn test_split_headers_are_not_repeated() {
	mut st := &TestState{
		headers: -1
	}
	port := unused_test_port()
	mut pv := new(port: port, family: .ip, cb: count_headers_cb, user_data: st) or {
		panic(err)
	}
	spawn pv.serve()
	mut part1 := 'GET / HTTP/1.1\r\n'
	for i := 0; i < 90; i++ {
		part1 += 'X-H${i}: y\r\n'
	}
	part1 += 'Acc'
	mut buf := []u8{len: 200}
	gaps := [0, 200, 500, 1000, 2000]
	for i := 0; i < 200; i++ {
		mut c := net.dial_tcp('127.0.0.1:${port}') or { panic(err) }
		c.set_read_deadline(time.now().add(5 * time.second))
		c.write_string(part1) or { panic(err) }
		gap := gaps[i % gaps.len]
		if gap > 0 {
			time.sleep(gap * time.microsecond)
		}
		c.write_string('ept: */*\r\n\r\n') or { panic(err) }
		n := c.read(mut buf) or { panic('no answer for split headers: ${err}') }
		assert n > 0
		if st.headers != 91 {
			c.close() or {}
			assert false, 'iteration ${i}: handler saw ${st.headers} headers, want 91'
		}
		c.close() or {}
	}
}
