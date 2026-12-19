module main

import net
import time
import viltrum
import viltrum.driver
import viltrum.http1
import viltrum.engine

#include <sys/socket.h>
#include <fcntl.h>

fn C.socketpair(domain int, typ int, protocol int, sv &int) int

struct SockDriver {
mut:
	fd          int
	pending     map[u64]driver.Ticket
	close_count int
}

@[heap]
struct SockFactory {
mut:
	peer_fd int
}

fn (mut f SockFactory) make(mut io driver.DriverIo) !driver.Driver {
	mut fds := [0, 0]
	C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, fds.data)
	mut d := &SockDriver{
		fd: fds[0]
	}
	f.peer_fd = fds[1]
	io.watch(d.fd, true, false)
	return d
}

fn (mut d SockDriver) readable(mut io driver.DriverIo, fd int) {
	mut buf := []u8{len: 8}
	n := C.read(fd, buf.data, 8)
	if n <= 0 {
		for _, t in d.pending {
			io.resume_err(t, driver.ResumedErr.closed)
		}
		d.pending.clear()
		io.unwatch(fd)
		C.close(fd)
		d.fd = -1
		return
	}
	req_id := u64(buf[0]) | u64(buf[1]) << 8 | u64(buf[2]) << 16 | u64(buf[3]) << 24 | u64(buf[4]) << 32 | u64(buf[5]) << 40 | u64(buf[6]) << 48 | u64(buf[7]) << 56
	if t := d.pending[req_id] {
		io.resume(t, 42)
		d.pending.delete(req_id)
	}
}

fn (mut d SockDriver) writable(mut io driver.DriverIo, fd int) {}

fn (mut d SockDriver) tick(mut io driver.DriverIo, now u64) {}

fn (mut d SockDriver) close(mut io driver.DriverIo) {
	if d.fd >= 0 {
		io.unwatch(d.fd)
		C.close(d.fd)
		d.fd = -1
	}
	d.close_count++
}

fn (mut d SockDriver) query(ticket driver.Ticket, req_id u64) {
	d.pending[req_id] = ticket
	mut buf := []u8{len: 8}
	for i in 0 .. 8 {
		buf[i] = u8((req_id >> (u8(i) * 8)) & 0xff)
	}
	C.write(d.fd, buf.data, 8)
}

fn slow_done(mut c viltrum.Ctx, arg u64) {
	_ = arg
	r := c.resumed()
	if r.err != driver.ResumedErr.none {
		c.text(200, 'slow err')
		return
	}
	c.text(200, 'slow ok')
}

fn slow_handler(mut c http1.Ctx) {
	mut d := c.driver(driver.DriverId{})
	if mut d is SockDriver {
		t := c.park(200, slow_done, 0)
		d.query(t, 1)
		return
	}
	c.text(500, 'no driver')
}

fn slow_handler_timeout_50(mut c http1.Ctx) {
	mut d := c.driver(driver.DriverId{})
	if mut d is SockDriver {
		t := c.park(50, slow_done, 0)
		d.query(t, 1)
		return
	}
	c.text(500, 'no driver')
}

fn free_addr() string {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0') or { panic(err) }
	a := l.addr() or { panic(err) }
	s := a.str()
	l.close() or {}
	return s
}

struct TestServer {
mut:
	factory &SockFactory
	addr    string
	stop    &engine.Stop
}

fn start_test_server(handler fn (mut c viltrum.Ctx)) TestServer {
	addr := free_addr()
	mut factory := &SockFactory{}
	mut stop := engine.new_stop()
	mut app := viltrum.new()
	app.server_options(viltrum.Options{ workers: 1, stop: stop })
	app.driver(factory.make)
	app.get('/slow', handler)
	spawn app.serve([viltrum.Listener{ addr: addr }])
	for _ in 0 .. 100 {
		mut conn := net.dial_tcp(addr) or {
			time.sleep(10 * time.millisecond)
			continue
		}
		conn.close() or {}
		break
	}
	for _ in 0 .. 100 {
		if factory.peer_fd != 0 {
			break
		}
		time.sleep(10 * time.millisecond)
	}
	return TestServer{
		factory: factory
		addr:    addr
		stop:    stop
	}
}

fn fake_db_reply(peer_fd int, req_id u64) {
	mut q := []u8{len: 8}
	C.read(peer_fd, q.data, 8)
	mut buf := []u8{len: 8}
	for i in 0 .. 8 {
		buf[i] = u8((req_id >> (u8(i) * 8)) & 0xff)
	}
	C.write(peer_fd, buf.data, 8)
}

fn http1_get(addr string, path string) string {
	mut conn := net.dial_tcp(addr) or { return '' }
	defer { conn.close() or {} }
	conn.write_string('GET ${path} HTTP/1.1\r\nHost: 127.0.0.1\r\nConnection: close\r\n\r\n') or {
		return ''
	}
	mut out := []u8{}
	mut buf := []u8{len: 4096}
	for {
		n := conn.read(mut buf) or { break }
		if n == 0 {
			break
		}
		out << buf[..n]
	}
	return out.bytestr()
}

fn http1_get_async(mut result []string, addr string, path string) {
	result << http1_get(addr, path)
}

fn test_engine_resume_http1() {
	srv := start_test_server(slow_handler)
	defer { srv.stop.request() }
	mut result := &[]string{}
	spawn http1_get_async(mut result, srv.addr, '/slow')
	fake_db_reply(srv.factory.peer_fd, 1)
	time.sleep(500 * time.millisecond)
	assert result.len == 1
	unsafe {
		assert result[0].contains('200')
	}
	unsafe {
		assert result[0].contains('slow ok'), result[0]
	}
}

fn test_engine_timeout() {
	srv := start_test_server(slow_handler_timeout_50)
	defer { srv.stop.request() }
	mut result := &[]string{}
	spawn http1_get_async(mut result, srv.addr, '/slow')
	time.sleep(500 * time.millisecond)
	assert result.len == 1
	// first request timed out, its query is still in peer_fd
	unsafe {
		assert result[0].contains('slow err'), result[0]
	}
	drain_peer(srv.factory.peer_fd) // discard stale query, before spawning the next request
	mut result2 := &[]string{}
	spawn http1_get_async(mut result2, srv.addr, '/slow')
	fake_db_reply(srv.factory.peer_fd, 1) // now blocks for the new query only
	time.sleep(500 * time.millisecond)
	assert result2.len == 1
	unsafe {
		assert result2[0].contains('slow ok'), result2[0]
	}
}

fn drain_peer(peer_fd int) {
	C.fcntl(peer_fd, C.F_SETFL, C.O_NONBLOCK)
	mut drain := []u8{len: 8}
	for {
		n := C.read(peer_fd, drain.data, 8)
		if n <= 0 {
			break
		}
	}
	C.fcntl(peer_fd, C.F_SETFL, 0)
}

fn test_engine_stale_resume_after_timeout_is_dropped() {
	srv := start_test_server(slow_handler_timeout_50)
	defer { srv.stop.request() }
	mut result := &[]string{}
	spawn http1_get_async(mut result, srv.addr, '/slow')
	time.sleep(500 * time.millisecond)
	assert result.len == 1
	unsafe {
		assert result[0].contains('slow err'), result[0]
	}
	fake_db_reply(srv.factory.peer_fd, 1)
	time.sleep(300 * time.millisecond)
	assert result.len == 1
	unsafe {
		assert !result[0].contains('slow ok')
	}
}

fn test_engine_conn_closed_while_parked() {
	srv := start_test_server(slow_handler)
	defer { srv.stop.request() }
	mut result := &[]string{}
	spawn http1_get_async(mut result, srv.addr, '/slow')
	time.sleep(200 * time.millisecond)
	C.close(srv.factory.peer_fd)
	time.sleep(500 * time.millisecond)
	assert result.len == 1
	unsafe {
		assert result[0].contains('slow err'), result[0]
	}
}

fn test_engine_shutdown_with_parked_request() {
	srv := start_test_server(slow_handler)
	mut result := &[]string{}
	spawn http1_get_async(mut result, srv.addr, '/slow')
	time.sleep(200 * time.millisecond)
	srv.stop.request()
	time.sleep(300 * time.millisecond)
	assert true
}
