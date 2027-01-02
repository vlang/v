module engine

import net
import os
import time
import viltrum.driver
import viltrum.http1
import viltrum.router

const big_body = 'b'.repeat(5 * 1024 * 1024)

fn h_path(mut c http1.Ctx) {
	c.text(200, c.path())
}

// h_fill answers 4000 bytes that start with the path: a response the engine sends
// through its batch slab (at most send_copy_max), told apart by the path.
fn h_fill(mut c http1.Ctx) {
	p := c.path()
	c.text(200, p + 'x'.repeat(4000 - p.len))
}

fn h_echo(mut c http1.Ctx) {
	c.bytes(200, 'text/plain', c.body())
}

fn h_big(mut c http1.Ctx) {
	c.text(200, big_body)
}

// A file past file_inline_max, so it is streamed with sendfile after the head.
const file_body = 'f'.repeat(3 * 1024 * 1024) + 'end'
const file_path = os.join_path(os.temp_dir(), 'viltrum-serve-${os.getpid()}.bin')

fn h_file(mut c http1.Ctx) {
	c.file(file_path)
}

fn h_delay_done(mut c http1.Ctx, ms u64) {
	c.text_int(200, i64(ms))
}

fn h_delay(mut c http1.Ctx) {
	ms := c.param_int('ms') or { 0 }
	c.after(int(ms), h_delay_done, u64(ms))
}

fn h_wake_done(mut c http1.Ctx, arg u64) {
	c.text_int(200, i64(arg))
}

fn h_wake(mut c http1.Ctx) {
	c.suspend(1, 5000, h_wake_done, 42)
}

fn h_wake_early(mut c http1.Ctx) {
	c.suspend(u64(3) | (u64(1) << 32), 5000, h_wake_done, 9)
}

fn h_wake_timeout(mut c http1.Ctx) {
	c.suspend(4, 40, h_wake_done, 7)
}

// TestDriver stands in for a database client on App.driver: a park's ticket is
// resumed when the driver's eventfd turns readable (now), or on a tick (later).
struct TestDriver {
mut:
	efd   int
	now   []driver.DriverResume
	later []driver.DriverResume
	due   u64
}

fn new_test_driver(mut io driver.DriverIo) !driver.Driver {
	efd := C.eventfd(0, C.EFD_NONBLOCK | C.EFD_CLOEXEC)
	if efd < 0 {
		return error('eventfd')
	}
	io.watch(efd, true, false)
	return &TestDriver{
		efd: efd
	}
}

fn (mut d TestDriver) readable(mut io driver.DriverIo, fd int) {
	mut n := u64(0)
	C.read(fd, &n, 8)
	for r in d.now {
		if r.err == .none {
			io.resume(r.ticket, r.val)
		} else {
			io.resume_err(r.ticket, r.err)
		}
	}
	d.now.clear()
	if d.later.len > 0 {
		io.wake_at(d.due)
	}
}

fn (mut d TestDriver) writable(mut io driver.DriverIo, fd int) {}

fn (mut d TestDriver) tick(mut io driver.DriverIo, now u64) {
	for r in d.later {
		io.resume(r.ticket, r.val)
	}
	d.later.clear()
}

fn (mut d TestDriver) close(mut io driver.DriverIo) {
	io.unwatch(d.efd)
	C.close(d.efd)
}

// drv_park parks c and has this worker's TestDriver resume it with val, through its
// fd, or after later_ms on a tick.
fn drv_park(mut c http1.Ctx, ms int, cb http1.Resume, val u64, later_ms int) {
	t := c.park(ms, cb, 0)
	mut d := c.driver(driver.DriverId{})
	if mut d is TestDriver {
		if later_ms > 0 {
			d.later << driver.DriverResume{
				ticket: t
				val:    val
			}
			d.due = time.sys_mono_now() + u64(later_ms) * 1_000_000
		} else {
			d.now << driver.DriverResume{
				ticket: t
				val:    val
			}
		}
		one := u64(1)
		C.write(d.efd, &one, 8)
	}
}

fn drv_done(mut c http1.Ctx, _ u64) {
	r := c.resumed()
	c.text(200, '${r.val} ${r.err}')
}

fn drv_again(mut c http1.Ctx, _ u64) {
	drv_park(mut c, 2000, drv_done, 9, 0)
}

// /drv/:val resumes with val at once; /drv-never/:ms is never resumed;
// /drv-late/:ms is resumed 150 ms in, after its timeout; /drv-twice parks twice.
fn h_drv(mut c http1.Ctx) {
	drv_park(mut c, 2000, drv_done, u64(c.param_int('val') or { 0 }), 0)
}

fn h_drv_never(mut c http1.Ctx) {
	_ = c.park(int(c.param_int('ms') or { 0 }), drv_done, 0)
}

fn h_drv_late(mut c http1.Ctx) {
	drv_park(mut c, int(c.param_int('ms') or { 0 }), drv_done, 5, 150)
}

fn h_drv_twice(mut c http1.Ctx) {
	drv_park(mut c, 2000, drv_again, 1, 0)
}

fn drv_opts() Options {
	return Options{
		driver_factories: [driver.DriverFactory(new_test_driver)]
	}
}

fn ws_echo(mut s http1.Ws, m http1.WsMessage) {
	if m.binary {
		s.send_binary(m.data)
	} else {
		s.send_text(m.text())
	}
}

const ws_h = &http1.WsHandler{
	on_message:   ws_echo
	idle_timeout: 300 * time.millisecond
}

fn h_ws(mut c http1.Ctx) {
	c.ws_upgrade(ws_h)
}

fn chat_msg(mut s http1.Ws, m http1.WsMessage) {
	t := m.text()
	if t.starts_with('sub:') {
		s.subscribe(t[4..])
		s.send_text('subscribed')
	} else if t.starts_with('pub:') {
		i := t.index_after(':', 4) or { return }
		s.publish(t[4..i], t[i + 1..])
	} else if t == 'id' {
		id := s.id()
		s.send_text('${id.worker} ${id.fd} ${id.gen}')
	}
}

const chat_h = &http1.WsHandler{
	on_message: chat_msg
}

fn h_chat(mut c http1.Ctx) {
	c.ws_upgrade(chat_h)
}

// an SSE stream: an event at once, then one every 20 ms, three in all, then the end
fn ev_tick(mut s http1.Stream, arg u64) {
	if arg == 3 {
		s.end()
		return
	}
	s.event('tick', 'n')
	s.after(20, ev_tick, arg + 1)
}

fn ev_open(mut s http1.Stream, mut c http1.Ctx) {
	s.event('', 'hello')
	s.after(20, ev_tick, 0)
}

const ev_h = &http1.StreamHandler{
	on_open: ev_open
}

fn h_events(mut c http1.Ctx) {
	c.sse(ev_h)
}

// a 5 MiB body generated 64 KiB at a time as the client takes it
const gen_piece = []u8{len: 64 * 1024, init: u8(`a` + index % 26)}

fn gen_more(mut s http1.Stream) {
	n := u64(s.data)
	if n == 80 {
		s.end()
		return
	}
	s.write(gen_piece)
	s.data = voidptr(n + 1)
}

const gen_h = &http1.StreamHandler{
	on_drain: gen_more
}

fn h_gen(mut c http1.Ctx) {
	c.stream(200, 'application/octet-stream', gen_h)
}

fn sub_ready(mut s http1.Stream, mut c http1.Ctx) {
	s.subscribe('news')
	s.event('ready', '')
}

const sub_h = &http1.StreamHandler{
	on_open: sub_ready
}

fn h_sub(mut c http1.Ctx) {
	c.sse(sub_h)
}

// a stream that fills the socket at once (more than its buffers take), then ticks for
// ever: 80 bytes every 10 ms, which is no write progress unless the client reads
const pump_fill = []u8{len: 32 * 1024 * 1024, init: u8(`p`)}

fn pump_tick(mut s http1.Stream, arg u64) {
	s.write_string('tick tick tick tick tick tick tick tick tick tick tick tick tick tick tick\n')
	s.after(10, pump_tick, arg)
}

fn pump_open(mut s http1.Stream, mut c http1.Ctx) {
	s.write(pump_fill)
	s.after(10, pump_tick, 0)
}

const pump_h = &http1.StreamHandler{
	on_open: pump_open
}

fn h_pump(mut c http1.Ctx) {
	c.stream(200, 'application/octet-stream', pump_h)
}

fn make_router() &router.Router {
	mut r := &router.Router{}
	r.add(.get, '/pump', [http1.Handler(h_pump)]) or { panic(err) }
	r.add(.get, '/events', [http1.Handler(h_events)]) or { panic(err) }
	r.add(.get, '/gen', [http1.Handler(h_gen)]) or { panic(err) }
	r.add(.get, '/sub', [http1.Handler(h_sub)]) or { panic(err) }
	r.add(.get, '/p/*rest', [http1.Handler(h_path)]) or { panic(err) }
	r.add(.get, '/f/*rest', [http1.Handler(h_fill)]) or { panic(err) }
	r.add(.get, '/hold', [http1.Handler(h_hold)]) or { panic(err) }
	r.add(.get, '/ws', [http1.Handler(h_ws)]) or { panic(err) }
	r.add(.get, '/chat', [http1.Handler(h_chat)]) or { panic(err) }
	r.add(.post, '/echo', [http1.Handler(h_echo)]) or { panic(err) }
	r.add(.get, '/big', [http1.Handler(h_big)]) or { panic(err) }
	r.add(.get, '/file', [http1.Handler(h_file)]) or { panic(err) }
	r.add(.get, '/delay/:ms', [http1.Handler(h_delay)]) or { panic(err) }
	r.add(.get, '/wake', [http1.Handler(h_wake)]) or { panic(err) }
	r.add(.get, '/wake-early', [http1.Handler(h_wake_early)]) or { panic(err) }
	r.add(.get, '/wake-timeout', [http1.Handler(h_wake_timeout)]) or { panic(err) }
	r.add(.get, '/drv/:val', [http1.Handler(h_drv)]) or { panic(err) }
	r.add(.get, '/drv-never/:ms', [http1.Handler(h_drv_never)]) or { panic(err) }
	r.add(.get, '/drv-late/:ms', [http1.Handler(h_drv_late)]) or { panic(err) }
	r.add(.get, '/drv-twice', [http1.Handler(h_drv_twice)]) or { panic(err) }
	return r
}

fn free_addr() string {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0') or { panic(err) }
	a := l.addr() or { panic(err) }
	s := a.str()
	l.close() or {}
	return s
}

fn start(opts Options) (string, &Stop) {
	return start_on(false, opts)
}

// start_on is start with HTTP/2 (prior knowledge) allowed on the listener when h2
// is set.
fn start_on(h2 bool, opts Options) (string, &Stop) {
	addr := free_addr()
	mut stop := new_stop()
	o := Options{
		...opts
		workers:        2
		handle_signals: false
		stop:           stop
		send_date:      false
	}
	r := make_router()
	ls := [Listener{
		addr:  addr
		http2: h2
	}]
	spawn fn [ls, r, o] () {
		serve_listeners(ls, r, o) or { eprintln(err) }
	}()
	for _ in 0 .. 100 {
		mut c := net.dial_tcp(addr) or {
			time.sleep(20 * time.millisecond)
			continue
		}
		c.close() or {}
		break
	}
	time.sleep(50 * time.millisecond)
	return addr, stop
}

fn dial(addr string) &net.TcpConn {
	mut c := net.dial_tcp(addr) or { panic(err) }
	c.set_read_timeout(5 * time.second)
	c.set_write_timeout(5 * time.second)
	return c
}

struct Reader {
mut:
	buf []u8
}

fn (mut r Reader) fill(mut conn net.TcpConn) ! {
	mut tmp := []u8{len: 64 * 1024}
	n := conn.read(mut tmp)!
	if n <= 0 {
		return error('eof')
	}
	r.buf << tmp[..n]
}

fn head_end(b []u8) int {
	for i := 0; i + 3 < b.len; i++ {
		if b[i] == `\r` && b[i + 1] == `\n` && b[i + 2] == `\r` && b[i + 3] == `\n` {
			return i + 4
		}
	}
	return -1
}

// response reads the next Content-Length framed response.
fn (mut r Reader) response(mut conn net.TcpConn) !(int, string) {
	for {
		end := head_end(r.buf)
		if end < 0 {
			r.fill(mut conn)!
			continue
		}
		cl := http1.header_value(r.buf[..end], 'content-length')
		n := if cl.found() { r.buf[cl.start..cl.start + cl.len].bytestr().int() } else { 0 }
		if r.buf.len < end + n {
			r.fill(mut conn)!
			continue
		}
		status := r.buf[9..12].bytestr().int()
		body := r.buf[end..end + n].bytestr()
		r.buf = r.buf[end + n..].clone()
		return status, body
	}
	return error('unreachable')
}

// closed is true when the connection ends before another complete response.
fn (mut r Reader) closed(mut conn net.TcpConn) bool {
	_, _ := r.response(mut conn) or { return true }
	return false
}

// read_until_eof returns the bytes read and whether the peer closed (eof) rather
// than the client read timeout firing.
fn read_until_eof(mut conn net.TcpConn) (int, bool) {
	mut tmp := []u8{len: 64 * 1024}
	mut total := 0
	for {
		n := conn.read(mut tmp) or { return total, err.code() != net.err_timed_out_code }
		if n <= 0 {
			return total, true
		}
		total += n
	}
	return total, true
}

fn test_wake_answers_before_the_timeout() {
	h := new_hub()
	addr, mut stop := start(Options{
		hub: h
	})
	defer {
		stop.request()
	}
	spawn fn [h] () {
		time.sleep(40 * time.millisecond)
		h.wake(1)
	}()
	mut c := dial(addr)
	sw := time.new_stopwatch()
	c.write('GET /wake HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n'.bytes()) or { panic(err) }
	mut r := Reader{}
	st, body := r.response(mut c) or { panic(err) }
	elapsed := sw.elapsed().milliseconds()
	assert st == 200
	assert body == '42'
	assert elapsed < 1000
	c.close() or {}
}

fn test_wake_before_park_answers_immediately() {
	h := new_hub()
	addr, mut stop := start(Options{
		hub: h
	})
	defer {
		stop.request()
	}
	h.wake(u64(3) | (u64(1) << 32))
	mut c := dial(addr)
	sw := time.new_stopwatch()
	c.write('GET /wake-early HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n'.bytes()) or {
		panic(err)
	}
	mut r := Reader{}
	st, body := r.response(mut c) or { panic(err) }
	elapsed := sw.elapsed().milliseconds()
	assert st == 200
	assert body == '9'
	assert elapsed < 1000
	c.close() or {}
}

fn test_suspend_timeout_answers_without_a_wake() {
	addr, mut stop := start(Options{})
	defer {
		stop.request()
	}
	mut c := dial(addr)
	sw := time.new_stopwatch()
	c.write('GET /wake-timeout HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n'.bytes()) or {
		panic(err)
	}
	mut r := Reader{}
	st, body := r.response(mut c) or { panic(err) }
	elapsed := sw.elapsed().milliseconds()
	assert st == 200
	assert body == '7'
	assert elapsed < 1000
	c.close() or {}
}

fn test_pipelined_burst_with_bodies() {
	addr, mut stop := start(Options{})
	defer {
		stop.request()
	}
	mut c := dial(addr)
	mut burst := ''
	for i in 0 .. 300 {
		match i % 3 {
			0 {
				burst += 'GET /p/${i} HTTP/1.1\r\nHost: x\r\n\r\n'
			}
			1 {
				burst += 'POST /echo HTTP/1.1\r\nHost: x\r\nContent-Length: ${i.str().len}\r\n\r\n${i}'
			}
			else {
				burst += 'POST /echo HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n${i.str().len:x}\r\n${i}\r\n0\r\n\r\n'
			}
		}
	}
	c.write(burst.bytes()) or { panic(err) }
	mut r := Reader{}
	for i in 0 .. 300 {
		st, body := r.response(mut c) or { panic('${i}: ${err}') }
		assert st == 200
		want := if i % 3 == 0 { '/p/${i}' } else { '${i}' }
		assert body == want, '${i}'
	}
	c.close() or {}
}

fn test_bad_request_and_close_mid_burst() {
	addr, mut stop := start(Options{})
	defer {
		stop.request()
	}
	ok := 'GET /p/a HTTP/1.1\r\nHost: x\r\n\r\n'
	tails := {
		'GET /p/b HTTP/1.1\r\nHost : x\r\n\r\n':                     400
		'GET /p/b HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n': 200
	}
	for tail, want in tails {
		mut c := dial(addr)
		c.write((ok + tail + ok).bytes()) or { panic(err) }
		mut r := Reader{}
		st1, _ := r.response(mut c) or { panic(err) }
		st2, _ := r.response(mut c) or { panic(err) }
		assert st1 == 200
		assert st2 == want
		assert r.closed(mut c), 'served after the connection should have closed'
		c.close() or {}
	}
}

fn test_trickled_requests() {
	addr, mut stop := start(Options{})
	defer {
		stop.request()
	}
	mut c := dial(addr)
	reqs :=
		'POST /echo HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n4\r\nWiki\r\n0\r\n\r\n' +
			'POST /echo HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\n\r\nhello'
	for b in reqs.bytes() {
		c.write([b]) or { panic(err) }
		time.sleep(time.millisecond)
	}
	mut r := Reader{}
	_, b1 := r.response(mut c) or { panic(err) }
	_, b2 := r.response(mut c) or { panic(err) }
	assert b1 == 'Wiki' && b2 == 'hello'
	c.close() or {}
}

// Review Focus 2: a response far larger than the write buffer arrives complete and
// in order with the next pipelined response.
fn test_large_response_survives_partial_writes() {
	addr, mut stop := start(Options{})
	defer {
		stop.request()
	}
	mut c := dial(addr)
	c.write('GET /big HTTP/1.1\r\nHost: x\r\n\r\nGET /p/after HTTP/1.1\r\nHost: x\r\n\r\n'.bytes()) or {
		panic(err)
	}
	mut r := Reader{}
	_, big := r.response(mut c) or { panic(err) }
	_, after := r.response(mut c) or { panic(err) }
	assert big.len == big_body.len && big == big_body
	assert after == '/p/after'
	c.close() or {}
}

// Small responses sent while the client reads nothing: the socket fills, so a send takes
// part of a response, or none, and the rest must go out before the responses written
// after it. Every response arrives whole and in order.
fn test_small_responses_into_a_full_socket_stay_in_order() {
	addr, mut stop := start(Options{})
	defer {
		stop.request()
	}
	mut c := dial(addr)
	n := 2000
	for i in 0 .. n {
		c.write('GET /f/${i} HTTP/1.1\r\nHost: x\r\n\r\n'.bytes()) or { panic(err) }
		time.sleep(200 * time.microsecond) // one request a read, mostly: one small response a send
	}
	mut r := Reader{}
	for i in 0 .. n {
		status, body := r.response(mut c) or { panic('response ${i}: ${err}') }
		assert status == 200
		assert body.len == 4000 && body.starts_with('/f/${i}x'), 'response ${i}'
	}
	c.close() or {}
}

fn h_hold(mut c http1.Ctx) {
	time.sleep(500 * time.microsecond)
	c.text(200, 'held')
}

// burst sends req on every connection while the only worker is held in a handler, so
// one turn finds them all: their responses go out as a batch (Loop.send_batch), which a
// turn with one or two does not use.
fn burst(hold &net.TcpConn, cs []&net.TcpConn, req string) {
	h := 'GET /hold HTTP/1.1\r\nHost: x\r\n\r\n'
	assert C.send(hold.sock.handle, h.str, h.len, 0) == h.len
	time.sleep(100 * time.microsecond) // it is in the handler by now
	for c in cs {
		assert C.send(c.sock.handle, req.str, req.len, 0) == req.len
	}
}

fn take(c &net.TcpConn, want int, mut buf []u8) {
	mut got := 0
	for got < want {
		r := C.recv(c.sock.handle, unsafe { &u8(buf.data) + got }, want - got, 0)
		if r < 0 && C.errno == C.EINTR {
			continue // the GC's signal
		}
		assert r > 0
		got += int(r)
	}
}

// wait_for_stop lets the last test's server, which looks at its stop flag once a second,
// close: the 16 bytes that allocates are not a request's.
fn wait_for_stop() {
	time.sleep(1100 * time.millisecond)
}

// Batched responses allocate nothing, and into sockets that fill up, where a send takes
// part of a response or none, each connection still gets its own, whole and in order.
fn test_batched_responses() {
	wait_for_stop()
	addr, mut stop := start(Options{ workers: 1 })
	defer {
		stop.request()
	}
	mut hold := dial(addr)
	mut cs := []&net.TcpConn{}
	for _ in 0 .. 4 {
		cs << dial(addr)
	}
	head := 'HTTP/1.1 200 OK\r\nContent-Type: text/plain; charset=utf-8\r\nContent-Length: '
	held := head + '4\r\n\r\nheld'
	zero := head + '7\r\n\r\n/p/zero'
	mut buf := []u8{len: 4096}
	mut before := u64(0)
	for i in 0 .. 600 {
		if i == 100 {
			before = u64(http1.allocated_bytes())
		}
		burst(hold, cs, 'GET /p/zero HTTP/1.1\r\nHost: x\r\n\r\n')
		take(hold, held.len, mut buf)
		for c in cs {
			take(c, zero.len, mut buf)
			assert unsafe { tos(buf.data, zero.len) } == zero
		}
	}
	assert u64(http1.allocated_bytes()) - before == 0
	n := 2000
	for i in 0 .. n {
		burst(hold, cs, 'GET /f/${i} HTTP/1.1\r\nHost: x\r\n\r\n')
		take(hold, held.len, mut buf)
	}
	for mut c in cs {
		mut r := Reader{}
		for i in 0 .. n {
			status, body := r.response(mut c) or { panic('response ${i}: ${err}') }
			assert status == 200
			assert body.len == 4000 && body.starts_with('/f/${i}x'), 'response ${i}'
		}
		c.close() or {}
	}
	hold.close() or {}
}

// roundtrips calls send and recv itself: net's read_ptr and write_ptr may allocate.
fn roundtrips(mut c net.TcpConn, req string, want int, mut buf []u8, n int) {
	fd := c.sock.handle
	for _ in 0 .. n {
		assert C.send(fd, req.str, req.len, 0) == req.len
		mut got := 0
		for got < want {
			r := C.recv(fd, unsafe { &u8(buf.data) + got }, buf.len - got, 0)
			assert r > 0
			got += int(r)
		}
	}
}

// Once buffers are warm, cleartext requests allocate nothing on the GC heap, one at a
// time or pipelined (test_batched_responses does it with their sends batched).
fn test_hot_path_allocates_nothing() {
	wait_for_stop()
	addr, mut stop := start(Options{})
	defer {
		stop.request()
	}
	mut c := dial(addr)
	one := 'GET /p/zero HTTP/1.1\r\nHost: x\r\n\r\n'
	want := 'HTTP/1.1 200 OK\r\nContent-Type: text/plain; charset=utf-8\r\nContent-Length: 7\r\n\r\n/p/zero'
	sixteen := one.repeat(16)
	mut buf := []u8{len: 64 * 1024}
	roundtrips(mut c, one, want.len, mut buf, 200)
	roundtrips(mut c, sixteen, 16 * want.len, mut buf, 200)
	before := http1.allocated_bytes()
	roundtrips(mut c, one, want.len, mut buf, 2000)
	roundtrips(mut c, sixteen, 16 * want.len, mut buf, 2000)
	assert http1.allocated_bytes() - before == 0
	assert unsafe { tos(buf.data, want.len) } == want
	c.close() or {}
}

// Review Focus 3: a client that pipelines and never reads is closed by write_timeout.
fn test_client_that_never_reads_is_closed() {
	addr, mut stop := start(Options{
		write_timeout: time.second
	})
	defer {
		stop.request()
	}
	mut c := dial(addr)
	c.write('GET /big HTTP/1.1\r\nHost: x\r\n\r\n'.repeat(30).bytes()) or { panic(err) }
	time.sleep(3500 * time.millisecond)
	got, _ := read_until_eof(mut c)
	assert got < 30 * big_body.len
	c.close() or {}
}

// A streaming response whose timers keep adding output does not keep a client that
// reads none of it alive past write_timeout: the timeout counts from the last write
// progress, not from the last write attempt.
fn test_stream_to_a_client_that_never_reads_is_closed() {
	addr, mut stop := start(Options{
		write_timeout: time.second
		max_pending:   64 * 1024 * 1024 // the "too slow" cut-off stays out of reach
	})
	defer {
		stop.request()
	}
	mut c := dial(addr)
	c.write('GET /pump HTTP/1.1\r\nHost: x\r\n\r\n'.bytes()) or { panic(err) }
	time.sleep(4 * time.second)
	// what the socket buffers took, then the end; a server still writing would hand
	// over the whole fill and keep ticking
	mut tmp := []u8{len: 64 * 1024}
	mut got := 0
	mut eof := false
	for got < pump_fill.len {
		n := c.read(mut tmp) or {
			eof = err.code() != net.err_timed_out_code
			break
		}
		if n <= 0 {
			eof = true
			break
		}
		got += n
	}
	assert eof, 'server did not close the stream nobody reads'
	c.close() or {}
}

// Review Focus 4: trickling header bytes does not keep a connection alive past
// read_timeout.
fn test_slowloris_is_closed() {
	addr, mut stop := start(Options{
		read_timeout: time.second
	})
	defer {
		stop.request()
	}
	mut c := dial(addr)
	c.write('GET /p/x HTTP/1.1\r\n'.bytes()) or { panic(err) }
	for _ in 0 .. 12 {
		time.sleep(200 * time.millisecond)
		c.write('X'.bytes()) or { break }
	}
	time.sleep(500 * time.millisecond)
	got, eof := read_until_eof(mut c)
	assert got == 0 && eof, 'server did not close the slow connection'
	c.close() or {}
}

fn test_idle_timeout_and_max_conns() {
	addr, mut stop := start(Options{
		idle_timeout: time.second
		max_conns:    1
	})
	defer {
		stop.request()
	}
	mut a := dial(addr)
	a.write('GET /p/a HTTP/1.1\r\nHost: x\r\n\r\n'.bytes()) or { panic(err) }
	mut ra := Reader{}
	st, _ := ra.response(mut a) or { panic(err) }
	assert st == 200
	mut b := dial(addr)
	mut rb := Reader{}
	st503, _ := rb.response(mut b) or { panic(err) }
	assert st503 == 503
	b.close() or {}
	time.sleep(2500 * time.millisecond)
	got, eof := read_until_eof(mut a)
	assert got == 0 && eof, 'server did not close the idle connection'
	a.close() or {}
}

fn test_stop_closes_listeners() {
	addr, mut stop := start(Options{})
	stop.request()
	time.sleep(1500 * time.millisecond)
	mut c := net.dial_tcp(addr) or { return } // refused: what we want
	c.close() or {}
	assert false, 'still accepting after stop'
}

fn delay_for(i int) int {
	return 50 + (i * 13) % 150
}

// Many connections wait at once, each on its own delay: every one gets its own value
// no sooner than it asked, and the workers stay free to serve others meanwhile.
fn test_deferred_responses_concurrently() {
	addr, mut stop := start(Options{})
	defer {
		stop.request()
	}
	n := 300
	mut conns := []&net.TcpConn{}
	mut sent := []u64{}
	for i in 0 .. n {
		mut c := dial(addr)
		sent << time.sys_mono_now()
		c.write_string('GET /delay/${delay_for(i)} HTTP/1.1\r\nHost: x\r\n\r\n') or { panic(err) }
		conns << c
	}
	mut q := dial(addr)
	t0 := time.sys_mono_now()
	q.write_string('GET /p/now HTTP/1.1\r\nHost: x\r\n\r\n') or { panic(err) }
	mut rq := Reader{}
	_, now_body := rq.response(mut q) or { panic(err) }
	assert now_body == '/p/now'
	assert time.sys_mono_now() - t0 < 40 * u64(time.millisecond), 'a worker was held by a waiting request'
	for i in 0 .. n {
		mut r := Reader{}
		status, body := r.response(mut conns[i]) or { panic(err) }
		assert status == 200 && body == delay_for(i).str()
		assert time.sys_mono_now() - sent[i] >= u64(delay_for(i)) * u64(time.millisecond)
	}
	for mut c in conns {
		c.close() or {}
	}
}

// A request pipelined behind a deferred one is answered after it, in order; a
// connection closed while waiting leaves a timer that must not answer anybody else.
fn test_deferred_pipeline_and_closed_waiter() {
	addr, mut stop := start(Options{})
	defer {
		stop.request()
	}
	for _ in 0 .. 20 {
		mut gone := dial(addr)
		gone.write_string('GET /delay/30 HTTP/1.1\r\nHost: x\r\n\r\n') or { panic(err) }
		gone.close() or {}
	}
	mut c := dial(addr)
	c.write_string('GET /delay/60 HTTP/1.1\r\nHost: x\r\n\r\nGET /p/after HTTP/1.1\r\nHost: x\r\n\r\n') or {
		panic(err)
	}
	t0 := time.sys_mono_now()
	mut r := Reader{}
	_, first := r.response(mut c) or { panic(err) }
	assert first == '60' && time.sys_mono_now() - t0 >= 50 * u64(time.millisecond)
	_, second := r.response(mut c) or { panic(err) }
	assert second == '/p/after'
	c.close() or {}
}

// Over HTTP/2 a deferred response holds only its own stream: on one connection the
// stream after two waiting ones is answered at once, and the two waits overlap.
fn test_h2c_deferred() {
	v := sh('curl --version')
	if v.exit_code != 0 || !v.output.contains('HTTP2') {
		eprintln('skip: curl with HTTP/2 not found')
		return
	}
	addr, mut stop := start_on(true, Options{})
	defer {
		stop.request()
	}
	urls := 'http://${addr}/delay/300 http://${addr}/delay/300 http://${addr}/p/fast'
	t0 := time.sys_mono_now()
	r :=
		sh('curl -s --http2-prior-knowledge --parallel -o /dev/null -o /dev/null -o /dev/null -w "%{url_effective} %{response_code} %{http_version} %{num_connects} %{time_total}\\n" ${urls}')
	took := time.sys_mono_now() - t0
	lines := r.output.trim_space().split_into_lines()
	assert lines.len == 3, r.output
	mut connects := 0
	for line in lines {
		f := line.split(' ')
		assert f.len == 5 && f[1] == '200' && f[2] == '2', r.output
		connects += f[3].int()
		if f[0].ends_with('/p/fast') {
			assert f[4].f64() < 0.2, r.output
		} else {
			assert f[4].f64() >= 0.3, r.output
		}
	}
	assert connects == 1, r.output
	assert took < 550 * u64(time.millisecond), r.output
}

// App.driver over HTTP/1.1: a parked request gets its driver's value, or .timeout
// from its timer, and a resume that comes after the timeout does not answer the next
// park on the same connection.
fn test_driver_park() {
	addr, mut stop := start(drv_opts())
	defer {
		stop.request()
	}
	mut c := dial(addr)
	mut r := Reader{}
	mut t0 := time.sys_mono_now()
	c.write_string('GET /drv/7 HTTP/1.1\r\nHost: x\r\n\r\n') or { panic(err) }
	_, b1 := r.response(mut c) or { panic(err) }
	assert b1 == '7 none' && time.sys_mono_now() - t0 < 500 * u64(time.millisecond)
	t0 = time.sys_mono_now()
	c.write_string('GET /drv-never/60 HTTP/1.1\r\nHost: x\r\n\r\n') or { panic(err) }
	_, b2 := r.response(mut c) or { panic(err) }
	assert b2 == '0 timeout' && time.sys_mono_now() - t0 >= 50 * u64(time.millisecond)
	c.write_string('GET /drv-twice HTTP/1.1\r\nHost: x\r\n\r\n') or { panic(err) }
	_, b3 := r.response(mut c) or { panic(err) }
	assert b3 == '9 none'
	// the late resume (150 ms) finds the second park, which it must not answer
	t0 = time.sys_mono_now()
	c.write_string('GET /drv-late/40 HTTP/1.1\r\nHost: x\r\n\r\nGET /drv-never/300 HTTP/1.1\r\nHost: x\r\n\r\n') or {
		panic(err)
	}
	_, b4 := r.response(mut c) or { panic(err) }
	assert b4 == '0 timeout'
	_, b5 := r.response(mut c) or { panic(err) }
	assert b5 == '0 timeout' && time.sys_mono_now() - t0 >= 300 * u64(time.millisecond)
	// what is pipelined behind a park waits for it
	c.write_string('GET /drv/3 HTTP/1.1\r\nHost: x\r\n\r\nGET /p/after HTTP/1.1\r\nHost: x\r\n\r\n') or {
		panic(err)
	}
	_, b6 := r.response(mut c) or { panic(err) }
	_, b7 := r.response(mut c) or { panic(err) }
	assert b6 == '3 none' && b7 == '/p/after'
	c.close() or {}
}

// The same over HTTP/2 (h2c): each stream gets its own park's result, and a park holds
// only its stream.
fn test_h2c_driver_park() {
	v := sh('curl --version')
	if v.exit_code != 0 || !v.output.contains('HTTP2') {
		eprintln('skip: curl with HTTP/2 not found')
		return
	}
	addr, mut stop := start_on(true, drv_opts())
	defer {
		stop.request()
	}
	dir := os.join_path(os.temp_dir(), 'viltrum-drv-${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	paths := ['/drv/7', '/drv-never/200', '/drv-twice', '/drv-late/40', '/p/fast']
	mut args := ''
	for i, p in paths {
		args += ' -o ${dir}/${i} http://${addr}${p}'
	}
	r :=
		sh('curl -s --http2-prior-knowledge --parallel -w "%{url_effective} %{response_code} %{http_version} %{num_connects} %{time_total}\\n"${args}')
	lines := r.output.trim_space().split_into_lines()
	assert lines.len == paths.len, r.output
	mut connects := 0
	for line in lines {
		f := line.split(' ')
		assert f.len == 5 && f[1] == '200' && f[2] == '2', r.output
		connects += f[3].int()
		if f[0].ends_with('/p/fast') {
			assert f[4].f64() < 0.15, r.output
		}
		if f[0].ends_with('/drv-never/200') {
			assert f[4].f64() >= 0.2, r.output
		}
	}
	assert connects == 1, r.output
	want := ['7 none', '0 timeout', '9 none', '0 timeout', '/p/fast']
	for i, w in want {
		got := os.read_file('${dir}/${i}') or { panic(err) }
		assert got == w, '${paths[i]}: ${got}'
	}
}

// read_until reads from conn until what it got ends with end.
fn read_until(mut conn net.TcpConn, end string) string {
	mut got := []u8{}
	mut tmp := []u8{len: 4096}
	for !got.bytestr().ends_with(end) {
		n := conn.read(mut tmp) or { panic('${err}: got ${got.bytestr()}') }
		if n <= 0 {
			panic('closed: got ${got.bytestr()}')
		}
		got << tmp[..n]
	}
	return got.bytestr()
}

// Streams over a socket: an SSE stream as curl sees it, a body generated as the
// client takes it, and a publish from another thread reaching a subscribed stream.
fn test_streams() {
	v := sh('curl --version')
	if v.exit_code != 0 {
		eprintln('skip: curl not found')
		return
	}
	mut hub := new_hub()
	addr, mut stop := start(Options{
		hub: hub
	})
	defer {
		stop.request()
	}
	t0 := time.sys_mono_now()
	ev := sh('curl -sN http://${addr}/events')
	assert ev.output == 'data: hello\n\n' + 'event: tick\ndata: n\n\n'.repeat(3), ev.output
	assert time.sys_mono_now() - t0 >= 80 * u64(time.millisecond)
	head := sh('curl -sI http://${addr}/events')
	assert head.output.contains('Content-Type: text/event-stream'), head.output
	gen := sh('curl -s -o /dev/null -w "%{http_code} %{size_download}" http://${addr}/gen')
	assert gen.output == '200 ${80 * 64 * 1024}', gen.output
	// HTTP/1.0 gets the bytes unchunked, ended by the close
	gen10 := sh('curl -s --http1.0 -o /dev/null -w "%{size_download}" http://${addr}/gen')
	assert gen10.output == '${80 * 64 * 1024}', gen10.output
	// the same bytes as were generated, in order, over one keep-alive connection twice
	sum := sh('curl -s http://${addr}/gen http://${addr}/gen | md5sum')
	mut want := []u8{}
	for _ in 0 .. 160 {
		want << gen_piece
	}
	os.write_file_array(file_path + '.gen', want) or { panic(err) }
	defer {
		os.rm(file_path + '.gen') or {}
	}
	want_sum := sh('md5sum < ${file_path}.gen')
	assert sum.output == want_sum.output
	// a publish from this thread reaches the subscribed stream on its worker
	mut c := dial(addr)
	c.write_string('GET /sub HTTP/1.1\r\nHost: x\r\n\r\n') or { panic(err) }
	read_until(mut c, 'event: ready\ndata: \n\n\r\n')
	// an open stream does not hold its worker
	mut q := dial(addr)
	q.write_string('GET /p/meanwhile HTTP/1.1\r\nHost: x\r\n\r\n') or { panic(err) }
	mut rq := Reader{}
	_, body := rq.response(mut q) or { panic(err) }
	assert body == '/p/meanwhile'
	q.close() or {}
	hub.post(http1.sse_post('news', http1.StreamId{}, http1.StreamId{}, '', 'news', 'hi') or {
		panic('sse_post')
	})
	assert read_until(mut c, '\r\n').ends_with('event: news\ndata: hi\n\n\r\n')
	c.close() or {}
}

// The same streams over HTTP/2 (h2c), as curl sees them: an SSE stream, a generated
// body following the windows, and both at once beside a plain request on one
// connection, which the streams do not hold up.
fn test_h2c_streams() {
	v := sh('curl --version')
	if v.exit_code != 0 || !v.output.contains('HTTP2') {
		eprintln('skip: curl with HTTP/2 not found')
		return
	}
	addr, mut stop := start_on(true, Options{})
	defer {
		stop.request()
	}
	h2 := 'curl -s --http2-prior-knowledge'
	ev := sh('${h2} -N http://${addr}/events')
	assert ev.output == 'data: hello\n\n' + 'event: tick\ndata: n\n\n'.repeat(3), ev.output
	gen :=
		sh('${h2} -o /dev/null -w "%{http_version} %{http_code} %{size_download}" http://${addr}/gen')
	assert gen.output == '2 200 ${80 * 64 * 1024}', gen.output
	sum := sh('${h2} http://${addr}/gen | md5sum')
	mut want := []u8{}
	for _ in 0 .. 80 {
		want << gen_piece
	}
	os.write_file_array(file_path + '.h2gen', want) or { panic(err) }
	defer {
		os.rm(file_path + '.h2gen') or {}
	}
	assert sum.output == sh('md5sum < ${file_path}.h2gen').output
	urls := 'http://${addr}/events http://${addr}/gen http://${addr}/events http://${addr}/p/fast'
	r :=
		sh('${h2} --parallel -o /dev/null -o /dev/null -o /dev/null -o /dev/null -w "%{url_effective} %{response_code} %{size_download} %{num_connects} %{time_total}\\n" ${urls}')
	lines := r.output.trim_space().split_into_lines()
	assert lines.len == 4, r.output
	mut connects := 0
	mut fast := 0.0
	mut events := []f64{}
	for line in lines {
		f := line.split(' ')
		assert f.len == 5 && f[1] == '200', r.output
		connects += f[3].int()
		if f[0].ends_with('/p/fast') {
			fast = f[4].f64()
		} else if f[0].ends_with('/gen') {
			assert f[2] == '${80 * 64 * 1024}', r.output
		} else {
			assert f[2] == '${ev.output.len}' && f[4].f64() >= 0.06, r.output // three ticks 20 ms apart
			events << f[4].f64()
		}
	}
	assert connects == 1, r.output
	assert events.len == 2 && fast < events[0] && fast < events[1], r.output
}

// i32: sv is C's int[2], which an &int is not on V master
fn C.socketpair(domain int, typ int, protocol int, sv &i32) int

// fd numbers are process-wide, so with SO_REUSEPORT any worker sees any of them.
// A worker must pool its closed Conns, not keep one per fd number it ever saw:
// under connection churn that was a Conn per fd per worker (GBs at 64 workers).
fn test_closed_conns_are_pooled_per_worker() {
	mut stop := new_stop()
	mut count := &ConnCount{}
	mut l := &Loop{
		w:     new_worker(make_router(), Options{}, 0)
		epfd:  C.epoll_create1(0)
		lfds:  []int{}
		stop:  stop
		count: count
	}
	mut peers := []int{}
	mut first := unsafe { &Conn(nil) }
	mut last_fd := -1
	mut grew := 0
	for _ in 0 .. 100 {
		sv := [2]i32{}
		assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sv[0]) == 0
		kept, fd := int(sv[0]), int(sv[1])
		// the kept end holds the fd number just freed, so connections get ever higher
		// numbers; servers of earlier tests still closing may free a lower one
		peers << kept
		if fd > last_fd {
			grew++
		}
		last_fd = fd
		mut c := l.conn_for(fd)
		c.reset(fd)
		if isnil(first) {
			first = c
		}
		assert voidptr(c) == voidptr(first)
		l.close(mut c)
		assert isnil(l.conns.get(fd))
	}
	assert l.free.len == 1 && grew >= 90
	for fd in peers {
		C.close(fd)
	}
	C.close(l.epfd)
}

const ws_upgrade_req = 'GET /ws HTTP/1.1\r\nHost: x\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\r\n'

// ws_cframe is a masked client frame.
fn ws_cframe(op u8, payload []u8) []u8 {
	mask := [u8(0xa1), 0x0b, 0x77, 0x3c]
	mut out := [u8(0x80 | op)]
	n := payload.len
	if n < 126 {
		out << u8(0x80 | n)
	} else if n < 65536 {
		out << [u8(0x80 | 126), u8(n >> 8), u8(n)]
	} else {
		out << u8(0x80 | 127)
		for i in 0 .. 8 {
			out << u8(u64(n) >> (56 - 8 * i))
		}
	}
	out << mask
	for i, b in payload {
		out << b ^ mask[i & 3]
	}
	return out
}

// ws_open upgrades conn and leaves what followed the 101 in r.
fn ws_open(mut conn net.TcpConn, mut r Reader) ! {
	ws_open_path(mut conn, mut r, '/ws')!
}

fn ws_open_path(mut conn net.TcpConn, mut r Reader, path string) ! {
	conn.write(ws_upgrade_req.replace('/ws ', path + ' ').bytes())!
	for head_end(r.buf) < 0 {
		r.fill(mut conn)!
	}
	end := head_end(r.buf)
	assert r.buf[..end].bytestr().starts_with('HTTP/1.1 101 Switching Protocols\r\n')
	r.buf = r.buf[end..].clone()
}

// ws_read reads one server frame.
fn ws_read(mut conn net.TcpConn, mut r Reader) !(u8, []u8) {
	for {
		if r.buf.len >= 2 {
			mut n := u64(r.buf[1] & 0x7f)
			mut h := 2
			if n == 126 && r.buf.len >= 4 {
				n = u64(r.buf[2]) << 8 | u64(r.buf[3])
				h = 4
			} else if n == 127 && r.buf.len >= 10 {
				n = 0
				for k in 2 .. 10 {
					n = n << 8 | u64(r.buf[k])
				}
				h = 10
			}
			if (n < 126 || h > 2) && u64(r.buf.len) >= u64(h) + n {
				op := r.buf[0] & 0x0f
				data := r.buf[h..h + int(n)].clone()
				r.buf = r.buf[h + int(n)..].clone()
				return op, data
			}
		}
		r.fill(mut conn)!
	}
	return error('unreachable')
}

fn test_websocket_over_the_event_loop() {
	addr, mut stop := start(Options{})
	defer {
		stop.request()
	}
	mut c := dial(addr)
	mut r := Reader{}
	ws_open(mut c, mut r)!
	// a 600 KB message written in pieces grows the read buffer and comes back whole
	big := []u8{len: 600 * 1024, init: u8(index * 13)}
	f := ws_cframe(http1.ws_binary, big)
	for i := 0; i < f.len; i += 50000 {
		c.write(f[i..if i + 50000 < f.len { i + 50000 } else { f.len }])!
	}
	op, data := ws_read(mut c, mut r)!
	assert op == http1.ws_binary && data == big
	mut burst := []u8{}
	for i in 0 .. 100 {
		burst << ws_cframe(http1.ws_text, 'm${i}'.bytes())
	}
	c.write(burst)!
	for i in 0 .. 100 {
		op2, d2 := ws_read(mut c, mut r)!
		assert op2 == http1.ws_text && d2.bytestr() == 'm${i}'
	}
	// the Close is answered, then the server closes the connection
	c.write(ws_cframe(http1.ws_close, [u8(0x03), 0xe8]))!
	op3, d3 := ws_read(mut c, mut r)!
	assert op3 == http1.ws_close && d3 == [u8(0x03), 0xe8]
	_, eof := read_until_eof(mut c)
	assert eof
	c.close() or {}
	// a quiet connection is closed after the handler's idle timeout (swept each second)
	mut q := dial(addr)
	mut rq := Reader{}
	ws_open(mut q, mut rq)!
	t0 := time.ticks()
	_, eof2 := read_until_eof(mut q)
	assert eof2 && time.ticks() - t0 < 3000
	q.close() or {}
}

// Subscribers spread over both workers get what a client publishes (not the
// publisher), what another thread publishes, and a direct send by id.
fn test_websocket_publish_across_workers() {
	mut hub := new_hub()
	addr, mut stop := start(Options{
		hub: hub
	})
	defer {
		stop.request()
	}
	mut conns := []&net.TcpConn{}
	mut readers := []&Reader{}
	mut workers := map[string]bool{}
	// SO_REUSEPORT hashes connections, so a fixed 8 all land on one worker ~1 run in 128: dial until both have one.
	for conns.len < 8 || (workers.len < 2 && conns.len < 64) {
		mut c := dial(addr)
		mut r := &Reader{}
		ws_open_path(mut c, mut r, '/chat')!
		c.write(ws_cframe(http1.ws_text, 'sub:room'.bytes()))!
		_, ok := ws_read(mut c, mut r)!
		assert ok.bytestr() == 'subscribed'
		c.write(ws_cframe(http1.ws_text, 'id'.bytes()))!
		_, id := ws_read(mut c, mut r)!
		workers[id.bytestr().all_before(' ')] = true
		conns << c
		readers << r
	}
	assert workers.len == 2, 'subscribers on both workers'
	conns[0].write(ws_cframe(http1.ws_text, 'pub:room:hi all'.bytes()))!
	for i in 1 .. conns.len {
		_, got := ws_read(mut conns[i], mut readers[i])!
		assert got.bytestr() == 'hi all'
	}
	spawn fn [hub] () {
		hub.post(http1.ws_post('room', http1.WsId{}, http1.WsId{}, http1.ws_text, c'from a thread',
			13))
	}()
	for i in 0 .. conns.len {
		_, got := ws_read(mut conns[i], mut readers[i])!
		assert got.bytestr() == 'from a thread', '${i}'
	}
	conns[5].write(ws_cframe(http1.ws_text, 'id'.bytes()))!
	_, raw := ws_read(mut conns[5], mut readers[5])!
	p := raw.bytestr().split(' ')
	hub.post(http1.ws_post('', http1.WsId{ worker: p[0].int(), fd: p[1].int(), gen: u32(p[2].int()) }, http1.WsId{},
		http1.ws_text, c'just you', 8))
	_, dm := ws_read(mut conns[5], mut readers[5])!
	assert dm.bytestr() == 'just you'
	for mut c in conns {
		c.close() or {}
	}
}

// A streamed file, read late so sendfile stops on a full socket, then a range of it
// and a plain request pipelined behind: all in order, all whole.
fn test_file_is_streamed_in_order() {
	os.write_file(file_path, file_body) or { panic(err) }
	defer {
		os.rm(file_path) or {}
	}
	addr, mut stop := start(Options{})
	defer {
		stop.request()
	}
	mut c := dial(addr)
	c.write(('GET /file HTTP/1.1\r\nHost: x\r\n\r\n' +
		'GET /file HTTP/1.1\r\nHost: x\r\nRange: bytes=-3\r\n\r\n' +
		'GET /p/after HTTP/1.1\r\nHost: x\r\n\r\n').bytes()) or { panic(err) }
	time.sleep(300 * time.millisecond)
	mut r := Reader{}
	st1, whole := r.response(mut c) or { panic(err) }
	assert st1 == 200 && whole.len == file_body.len && whole == file_body
	st2, tail := r.response(mut c) or { panic(err) }
	assert st2 == 206 && tail == 'end'
	st3, after := r.response(mut c) or { panic(err) }
	assert st3 == 200 && after == '/p/after'
	c.close() or {}
}

fn open_fds() int {
	return (os.ls('/proc/self/fd') or { [] }).len
}

// Clients that leave mid-file: the open file is closed with the connection.
fn test_file_closed_with_the_connection() {
	os.write_file(file_path, file_body) or { panic(err) }
	defer {
		os.rm(file_path) or {}
	}
	addr, mut stop := start(Options{
		write_timeout: time.second
	})
	defer {
		stop.request()
	}
	before := open_fds()
	for _ in 0 .. 8 {
		mut c := dial(addr)
		c.write('GET /file HTTP/1.1\r\nHost: x\r\n\r\n'.bytes()) or { panic(err) }
		time.sleep(20 * time.millisecond)
		c.close() or {}
	}
	// a client that stays but never reads is cut by write_timeout, more than socket
	// buffers hold still unsent
	mut idle := dial(addr)
	idle.write('GET /file HTTP/1.1\r\nHost: x\r\n\r\n'.repeat(20).bytes()) or { panic(err) }
	time.sleep(3500 * time.millisecond)
	got, _ := read_until_eof(mut idle)
	assert got < 20 * file_body.len
	idle.close() or {}
	time.sleep(200 * time.millisecond)
	assert open_fds() <= before
}

// A client that writes its whole upload before reading: the 413 comes before the
// body, and the connection is drained rather than reset, so the upload completes and
// the 413 is still there to read.
fn test_refused_upload_is_drained_not_reset() {
	addr, mut stop := start(Options{})
	defer {
		stop.request()
	}
	body := 'u'.repeat(4 * 1024 * 1024)
	mut c := dial(addr)
	c.write('POST /echo HTTP/1.1\r\nHost: x\r\nContent-Length: ${body.len}\r\n\r\n'.bytes()) or {
		panic(err)
	}
	time.sleep(50 * time.millisecond) // the 413 is out and the server is closing
	// a lingering socket reads through a small buffer: 4 MiB take ~12 s, and V master
	// counts the timeout over the whole write
	c.set_write_timeout(30 * time.second)
	c.write(body.bytes()) or { assert false, 'upload reset: ${err}' }
	mut r := Reader{}
	st, _ := r.response(mut c) or { panic(err) }
	assert st == 413
	assert r.closed(mut c)
	c.close() or {}
}

// A chunked body of one-byte chunks reaches the read cap on its size lines before the
// body limit: 413, not a silent close.
fn test_chunk_overhead_at_the_read_cap_is_413() {
	addr, mut stop := start(Options{
		limits: http1.Limits{
			max_body_bytes: 64 * 1024
		}
	})
	defer {
		stop.request()
	}
	mut c := dial(addr)
	head := 'POST /echo HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n'
	c.write((head + '1\r\nx\r\n'.repeat(60000)).bytes()) or { assert false, 'reset: ${err}' }
	mut r := Reader{}
	st, body := r.response(mut c) or { panic(err) }
	assert st == 413 && body == 'payload too large'
	assert r.closed(mut c)
	c.close() or {}
}

// A lingering client that neither sends nor closes is closed after linger_idle_ms.
fn test_lingering_client_is_closed() {
	addr, mut stop := start(Options{})
	defer {
		stop.request()
	}
	mut c := dial(addr)
	c.write('GET /p/x HTTP/1.1\r\nHost : x\r\n\r\n'.bytes()) or { panic(err) }
	mut r := Reader{}
	st, _ := r.response(mut c) or { panic(err) }
	assert st == 400
	assert r.closed(mut c) // the server's FIN follows the response
	// lingering, what the client sends is dropped without a reset
	c.write('more'.bytes()) or { panic(err) }
	time.sleep(100 * time.millisecond)
	c.write('more'.bytes()) or { assert false, 'reset while lingering: ${err}' }
	// once the server has closed, the next write is answered with RST
	time.sleep((linger_idle_ms + 1500) * time.millisecond)
	c.write('late'.bytes()) or {}
	time.sleep(100 * time.millisecond)
	mut reset := false
	c.write('late'.bytes()) or { reset = true }
	assert reset, 'still lingering after linger_idle_ms'
	c.close() or {}
}

// The loop sleeps until the next deferred response, not until the next whole
// millisecond: epoll_wait's rounding made /delay answers up to 1 ms late.
fn test_wait_ns_keeps_sub_millisecond_timeouts() {
	mut stop := new_stop()
	mut count := &ConnCount{}
	mut l := &Loop{
		w:     new_worker(make_router(), Options{}, 0)
		stop:  stop
		count: count
	}
	assert l.wait_ns() == max_wait_ns
	l.w.timers.push(time.sys_mono_now() + 300_000, 0, 0, 0)
	ns := l.wait_ns()
	assert ns > 0 && ns <= 300_000
	l.w.timers.push(time.sys_mono_now() + 10 * u64(time.second), 1, 0, 0)
	assert l.wait_ns() <= 300_000 // the earliest one counts
	l.w.timers.push(0, 2, 0, 0)
	assert l.wait_ns() == 0
}

// With its tick a worker sleeps without a timeout, except for what is due before the tick.
fn test_wait_ns_leaves_the_second_to_the_tick() {
	mut stop := new_stop()
	mut count := &ConnCount{}
	mut l := &Loop{
		w:     new_worker(make_router(), Options{}, 0)
		epfd:  C.epoll_create1(0)
		stop:  stop
		count: count
	}
	l.open_tick()
	defer {
		C.close(l.tick)
		C.close(l.epfd)
	}
	assert l.tick >= 0
	assert l.wait_ns() == -1
	l.w.timers.push(time.sys_mono_now() + 10 * u64(time.second), 0, 0, 0)
	assert l.wait_ns() == -1
	l.w.timers.push(time.sys_mono_now() + 300_000, 1, 0, 0)
	ns := l.wait_ns()
	assert ns > 0 && ns <= 300_000
	mut ev := C.epoll_event{}
	t0 := time.ticks()
	assert C.viltrum_epoll_wait(l.epfd, &ev, 1, -1) == 1 // sleeps until the tick
	assert unsafe { ev.data.fd } == l.tick
	assert time.ticks() - t0 < 1500
	l.now = time.ticks()
	l.last_sweep = l.now
	l.on_other(l.tick, ev.events)
	assert l.now - l.last_sweep >= 1000 // this turn sweeps
	assert C.viltrum_epoll_wait(l.epfd, &ev, 1, 0) == 0 // and the tick is read
}

// Port 0 asks the kernel for a port once: the other workers join that port instead
// of each getting a port of its own.
fn test_port_zero_is_one_port_for_every_worker() {
	mut lns := [Listener{
		addr: '127.0.0.1:0'
	}, Listener{
		addr: free_addr()
	}]
	fixed := lns[1].addr
	lfds := open_listeners(mut lns, 3) or { panic(err) }
	assert lns[0].addr != '127.0.0.1:0' && lns[0].addr.starts_with('127.0.0.1:')
	assert lns[1].addr == fixed
	first_addr := net.addr_from_socket_handle(lfds[0][0]) or { panic(err) }
	port := first_addr.port() or { panic(err) }
	assert lns[0].addr == '127.0.0.1:${port}'
	for row in lfds {
		assert row.len == 2
		row_addr := net.addr_from_socket_handle(row[0]) or { panic(err) }
		assert (row_addr.port() or { panic(err) }) == port
	}
	for row in lfds {
		for fd in row {
			C.close(fd)
		}
	}
}

// A listener that cannot bind fails the start and leaves no socket open, its own
// included.
fn test_failed_listen_leaves_nothing_open() {
	// held without SO_REUSEPORT, so no worker can join it
	mut taken := net.listen_tcp(.ip, '127.0.0.1:0') or { panic(err) }
	busy := (taken.addr() or { panic(err) }).str()
	before := open_fds()
	mut lns := [Listener{
		addr: '127.0.0.1:0'
	}, Listener{
		addr: busy
	}]
	if _ := open_listeners(mut lns, 2) {
		assert false, 'bound a port that is taken'
	}
	assert open_fds() == before
	taken.close() or {}
}

fn test_gc_pace_grows_the_heap_only_when_collections_come_often() {
	$if gcboehm ? {
		mut n := gc_pace(0)
		heap := gc_heap()
		for _ in 0 .. 3 {
			gc_collect()
		}
		n = gc_pace(n)
		// Boehm may give a little back between collections (V master's does): no
		// exact sizes, only grown or not
		assert gc_heap() < heap + heap / 2
		for _ in 0 .. 12 {
			gc_collect()
		}
		gc_pace(n)
		assert gc_heap() >= heap + heap / 2
	}
}

// sh runs cmd through /bin/sh like os.execute, which V master deprecates.
fn sh(cmd string) os.Result {
	return os.exec(['/bin/sh', '-c', cmd])
}

// A request whose body arrives in two reads must be served with its own head, even
// when other connections on the same worker were served in between.
fn test_split_body_keeps_its_own_head() {
	addr, mut stop := start(Options{})
	defer {
		stop.request()
	}
	mut a := dial(addr)
	a.write_string('POST /echo HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\n\r\nhe') or {
		panic(err)
	}
	time.sleep(100 * time.millisecond)
	for _ in 0 .. 8 {
		mut b := dial(addr)
		b.write_string('GET /p/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb HTTP/1.1\r\nHost: x\r\n\r\n') or {
			panic(err)
		}
		mut rb := Reader{}
		status_b, _ := rb.response(mut b) or { panic(err) }
		assert status_b == 200
		b.close() or {}
	}
	a.write_string('llo') or { panic(err) }
	mut ra := Reader{}
	status, body := ra.response(mut a) or { panic(err) }
	assert status == 200
	assert body == 'hello'
	a.close() or {}
}

// A worker's moves on and off its CPU, and an administrator's taskset in between, which
// the next move must not undo.
fn test_pin_follow() {
	all := affinity()
	if mask_cpus(all) < 2 {
		eprintln('one CPU here: skipped')
		return
	}
	defer {
		set_affinity(all)
	}
	mut p := pin_cpu(nth_cpu(all, 0))
	own := affinity()
	assert mask_cpus(own) == 1
	p.on = false
	p.follow()
	assert affinity() == all
	p.on = true
	p.follow()
	assert affinity() == own

	other := pin_cpu(nth_cpu(all, 1)).own // from outside: taskset -p
	p.on = false
	p.follow()
	assert affinity() == other
	assert p.own.len == 0
}

// Below the threshold viltrum_ring_batch calls send(), from it on the ring sends. Either
// way every socket gets its own part of the slab, an entry whose connection closed (fd -1)
// is skipped, and a socket that is full has sent 0.
fn test_ring_batch_on_both_sides_of_the_threshold() {
	ring := C.viltrum_ring_new(ring_entries)
	defer {
		C.viltrum_ring_free(ring)
	}
	if isnil(ring) {
		eprintln('no io_uring here, so no worker calls viltrum_ring_batch: skipped')
		return
	}
	for n in [1, 2, 3, 40] {
		mut q := []C.viltrum_send{len: n}
		mut slab := []u8{}
		mut fds := [][2]i32{}
		for i in 0 .. n {
			sv := [2]i32{}
			assert C.socketpair(C.AF_UNIX, C.SOCK_STREAM, 0, &sv[0]) == 0
			fds << sv
			text := 'response ${i};'
			q[i].fd = if i == 1 && n > 2 { -1 } else { int(sv[0]) }
			q[i].off = slab.len
			q[i].len = text.len
			slab << text.bytes()
		}
		if n > 1 {
			junk := []u8{len: 4096}
			for C.send(fds[n - 1][0], junk.data, junk.len, C.MSG_DONTWAIT) > 0 {
			}
		}
		assert C.viltrum_ring_batch(ring, q.data, n, slab.data) == 0
		for i in 0 .. n {
			if i > 0 && (i == 1 || i == n - 1) {
				assert q[i].sent == 0
			} else {
				mut buf := []u8{len: 64}
				got := C.recv(fds[i][1], buf.data, buf.len, C.MSG_DONTWAIT)
				assert buf[..int(got)].bytestr() == 'response ${i};'
				assert q[i].sent == int(got)
			}
			C.close(fds[i][0])
			C.close(fds[i][1])
		}
	}
}
