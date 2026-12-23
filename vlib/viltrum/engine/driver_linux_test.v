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

@[heap]
struct Ticks {
mut:
	n int
}

struct WakeDriver {
mut:
	t &Ticks
}

fn (mut d WakeDriver) readable(mut io driver.DriverIo, fd int) {}

fn (mut d WakeDriver) writable(mut io driver.DriverIo, fd int) {}

fn (mut d WakeDriver) tick(mut io driver.DriverIo, now u64) {
	d.t.n++
}

fn (mut d WakeDriver) close(mut io driver.DriverIo) {}

// A factory may ask for its first tick: wake_at works from the factory too.
fn test_wake_at_from_the_factory() {
	mut ticks := &Ticks{}
	addr := free_addr()
	mut stop := engine.new_stop()
	defer {
		stop.request()
	}
	mut app := viltrum.new()
	app.server_options(viltrum.Options{ workers: 1, stop: stop })
	app.driver(fn [ticks] (mut io driver.DriverIo) !driver.Driver {
		io.wake_at(time.sys_mono_now() + 50 * u64(time.millisecond))
		return &WakeDriver{
			t: ticks
		}
	})
	app.get('/slow', slow_handler)
	spawn app.serve([viltrum.Listener{ addr: addr }])
	time.sleep(300 * time.millisecond)
	assert ticks.n == 1 // the one the factory asked for
	assert http1_get(addr, '/slow').contains('500') // served: no SockDriver here
}

// server_options after app.driver keeps the driver: the id app.driver returned still
// names it.
fn test_server_options_keep_the_drivers() {
	addr := free_addr()
	mut factory := &SockFactory{}
	mut stop := engine.new_stop()
	defer {
		stop.request()
	}
	mut app := viltrum.new()
	app.driver(factory.make)
	app.server_options(viltrum.Options{ workers: 1, stop: stop })
	app.get('/slow', slow_handler)
	spawn app.serve([viltrum.Listener{ addr: addr }])
	for _ in 0 .. 100 {
		if factory.peer_fd != 0 {
			break
		}
		time.sleep(10 * time.millisecond)
	}
	mut result := &[]string{}
	spawn http1_get_async(mut result, addr, '/slow')
	fake_db_reply(factory.peer_fd, 1)
	time.sleep(300 * time.millisecond)
	assert result.len == 1
	unsafe {
		assert result[0].contains('slow ok'), result[0]
	}
}

struct CloseDriver {
mut:
	fd     int
	closed &Ticks
}

fn (mut d CloseDriver) readable(mut io driver.DriverIo, fd int) {}

fn (mut d CloseDriver) writable(mut io driver.DriverIo, fd int) {}

fn (mut d CloseDriver) tick(mut io driver.DriverIo, now u64) {}

// close asks its io for what an open driver may
fn (mut d CloseDriver) close(mut io driver.DriverIo) {
	io.wake_at(0)
	io.watch(d.fd, true, true)
	io.unwatch(d.fd)
	d.closed.n++
}

// A driver's close may call its io as tick does: at shutdown that does nothing, and
// the server stops.
fn test_driver_close_may_use_its_io() {
	mut closed := &Ticks{}
	mut sv := [2]int{}
	C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sv[0])
	fd := sv[0]
	addr := free_addr()
	mut stop := engine.new_stop()
	mut app := viltrum.new()
	app.server_options(viltrum.Options{ workers: 1, stop: stop })
	app.driver(fn [fd, closed] (mut io driver.DriverIo) !driver.Driver {
		return &CloseDriver{
			fd:     fd
			closed: closed
		}
	})
	app.get('/slow', slow_handler)
	th := spawn app.serve([viltrum.Listener{ addr: addr }])
	time.sleep(200 * time.millisecond)
	stop.request()
	th.wait() or { panic(err) }
	assert closed.n == 1
}

// An fd of -1 (a client library's socket before it has one, as PQsocket gives) is
// ignored by watch and unwatch, from the factory as from a callback: the worker serves on.
fn test_driver_io_ignores_a_negative_fd() {
	addr := free_addr()
	mut stop := engine.new_stop()
	defer {
		stop.request()
	}
	mut app := viltrum.new()
	app.server_options(viltrum.Options{ workers: 1, stop: stop })
	app.driver(fn (mut io driver.DriverIo) !driver.Driver {
		io.watch(-1, true, true)
		io.unwatch(-1)
		return &WakeDriver{
			t: &Ticks{}
		}
	})
	app.get('/slow', slow_handler)
	spawn app.serve([viltrum.Listener{ addr: addr }])
	time.sleep(200 * time.millisecond)
	assert http1_get(addr, '/slow').contains('500') // served: no SockDriver here
}

// KeptDriver keeps the io its factory got and resumes from tick what handlers queued.
struct KeptDriver {
mut:
	io     driver.DriverIo
	queued []driver.Ticket
}

fn (mut d KeptDriver) readable(mut io driver.DriverIo, fd int) {}

fn (mut d KeptDriver) writable(mut io driver.DriverIo, fd int) {}

fn (mut d KeptDriver) tick(mut io driver.DriverIo, now u64) {
	for t in d.queued {
		io.resume(t, 7)
	}
	d.queued.clear()
}

fn (mut d KeptDriver) close(mut io driver.DriverIo) {}

fn kept_done(mut c viltrum.Ctx, arg u64) {
	r := c.resumed()
	if r.err == driver.ResumedErr.none && r.val == 7 {
		c.text(200, 'kept ok')
		return
	}
	c.text(200, 'kept err')
}

fn kept_handler(mut c http1.Ctx) {
	mut d := c.driver(driver.DriverId{})
	if mut d is KeptDriver {
		d.queued << c.park(3000, kept_done, 0)
		d.io.wake_at(0) // a handler has no io of its own: the kept one asks for a tick this turn
		return
	}
	c.text(500, 'no driver')
}

// A driver may keep its io and use it from a handler on its worker; what its tick
// resumes is answered on the next turn, not after the worker's next wait (up to 1 s).
fn test_kept_io_and_resume_from_tick() {
	addr := free_addr()
	mut stop := engine.new_stop()
	defer {
		stop.request()
	}
	mut app := viltrum.new()
	app.server_options(viltrum.Options{ workers: 1, stop: stop })
	app.driver(fn (mut io driver.DriverIo) !driver.Driver {
		return &KeptDriver{
			io: io
		}
	})
	app.get('/slow', kept_handler)
	spawn app.serve([viltrum.Listener{ addr: addr }])
	time.sleep(200 * time.millisecond)
	for _ in 0 .. 3 {
		sw := time.new_stopwatch()
		r := http1_get(addr, '/slow')
		ms := sw.elapsed().milliseconds()
		assert r.contains('kept ok'), r
		assert ms < 300, '${ms} ms'
	}
}
