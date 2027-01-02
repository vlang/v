module engine

import os
import rand
import time
import viltrum.http1
import viltrum.router

struct Item {
	id    int
	name  string
	price int
	tags  []string
}

struct Page {
	items []Item
	count int
}

fn make_items() []Item {
	mut a := []Item{}
	for i in 0 .. 20 {
		a << Item{
			id:    i
			name:  'Item number ${i}'
			price: i * 3
			tags:  ['tag-a', 'tag-b']
		}
	}
	return a
}

const items = make_items()

fn first_items(n int) []Item {
	mut v := unsafe { items }
	unsafe {
		v.len = if n < items.len { n } else { items.len }
	}
	return v
}

fn baseline(mut c http1.Ctx) {
	sum := (c.query_int('a') or { 0 }) + (c.query_int('b') or { 0 }) + (c.body_int() or { 0 })
	c.text_int(200, sum)
}

fn pipeline(mut c http1.Ctx) {
	c.text(200, 'ok')
}

fn json_page(mut c http1.Ctx) {
	n := int(c.param_int('count') or { 0 })
	c.json(200, Page{
		items: first_items(n)
		count: n
	})
}

fn silent(mut c http1.Ctx) {}

fn delay_done(mut c http1.Ctx, ms u64) {
	c.text_int(200, i64(ms))
}

fn delay(mut c http1.Ctx) {
	ms := c.param_int('ms') or { 0 }
	c.after(int(ms), delay_done, u64(ms))
}

// Each worker keeps its own match state while sharing the read-only routes.
const shared_http1_router = make_router()

fn make_router() &router.Router {
	mut r := &router.Router{}
	r.add(.get, '/baseline11', [http1.Handler(baseline)]) or { panic(err) }
	r.add(.post, '/baseline11', [http1.Handler(baseline)]) or { panic(err) }
	r.add(.get, '/pipeline', [http1.Handler(pipeline)]) or { panic(err) }
	r.add(.get, '/json/:count', [http1.Handler(json_page)]) or { panic(err) }
	r.add(.get, '/gz/:count', [http1.Handler(http1.gzip_middleware), http1.Handler(json_page)]) or {
		panic(err)
	}
	r.add(.get, '/silent', [http1.Handler(silent)]) or { panic(err) }
	r.add(.get, '/delay/:ms', [http1.Handler(delay)]) or { panic(err) }
	r.add(.get, '/rdelay/:ms', [http1.Handler(http1.gzip_middleware), http1.Handler(delay)]) or {
		panic(err)
	}
	return r
}

fn run(mut w Worker, mut c Conn, req string) {
	unsafe {
		c.io.rbuf.len = 0
		c.io.wbuf.len = 0
	}
	http1.append_str(mut c.io.rbuf, req)
	c.close_after = false
	c.io.frame.reset()
	w.process(mut c)
}

// response_view borrows the output until the next write or buffer reset.
fn response_view(c &Conn) string {
	return http1.str_view(c.io.wbuf, 0, c.io.wbuf.len)
}

const shapes = {
	'get':          'GET /baseline11?a=13&b=42 HTTP/1.1\r\nHost: x\r\n\r\n'
	'get_escaped':  'GET /baseline11?%61=1%33&b=4%32 HTTP/1.1\r\nHost: x\r\n\r\n'
	'post_cl':      'POST /baseline11?a=13&b=42 HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\n\r\n20'
	'post_chunked': 'POST /baseline11?a=13&b=42 HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n2\r\n20\r\n0\r\n\r\n'
	'pipelined':    'GET /pipeline HTTP/1.1\r\nHost: x\r\n\r\n'.repeat(16)
	'json':         'GET /json/10 HTTP/1.1\r\nHost: x\r\n\r\n'
	'json_gzip':    'GET /gz/10 HTTP/1.1\r\nHost: x\r\nAccept-Encoding: gzip, br\r\n\r\n'
	'crlf_between': 'POST /baseline11 HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\n\r\n20\r\nGET /pipeline HTTP/1.1\r\nHost: x\r\n\r\n'
}

fn test_each_shape_is_answered() {
	mut w := new_worker(shared_http1_router, Options{ send_date: false }, 0)
	mut c := new_conn()
	run(mut w, mut c, shapes['get'])
	assert response_view(c) == 'HTTP/1.1 200 OK\r\nContent-Type: text/plain; charset=utf-8\r\nContent-Length: 2\r\n\r\n55'
	run(mut w, mut c, shapes['get_escaped'])
	assert response_view(c).ends_with('\r\n\r\n55')
	run(mut w, mut c, shapes['post_cl'])
	assert response_view(c).ends_with('\r\n\r\n75')
	run(mut w, mut c, shapes['post_chunked'])
	assert response_view(c).ends_with('\r\n\r\n75')
	run(mut w, mut c, shapes['pipelined'])
	assert response_view(c).count('\r\n\r\nok') == 16
	run(mut w, mut c, shapes['json'])
	assert response_view(c).contains('"count":10}')
	run(mut w, mut c, shapes['json_gzip'])
	assert response_view(c).contains('Content-Encoding: gzip\r\n')
	assert c.io.rbuf.len == 0 && !c.close_after
}

// The acceptance gate of the whole rewrite: once buffers have grown to their working
// size, serving a request allocates nothing on the GC heap.
fn test_hot_path_allocates_nothing() {
	mut w := new_worker(make_router(), Options{}, 0)
	mut c := new_conn()
	for name, req in shapes {
		for _ in 0 .. 200 {
			run(mut w, mut c, req)
		}
		before := http1.allocated_bytes()
		for _ in 0 .. 10000 {
			run(mut w, mut c, req)
		}
		assert http1.allocated_bytes() - before == 0, '${name} allocates'
	}
}

// Review Focus 1: a handler that never responds still produces a response.
fn test_silent_handler_gets_500_and_close() {
	mut w := new_worker(shared_http1_router, Options{ send_date: false }, 0)
	mut c := new_conn()
	run(mut w, mut c,
		'GET /silent HTTP/1.1\r\nHost: x\r\n\r\nGET /pipeline HTTP/1.1\r\nHost: x\r\n\r\n')
	s := response_view(c)
	assert s.starts_with('HTTP/1.1 500 Internal Server Error\r\n')
	assert s.contains('Connection: close\r\n') && s.count('HTTP/1.1') == 1
	assert c.close_after
}

fn test_bad_request_mid_pipeline() {
	mut w := new_worker(shared_http1_router, Options{ send_date: false }, 0)
	mut c := new_conn()
	ok := 'GET /pipeline HTTP/1.1\r\nHost: x\r\n\r\n'
	run(mut w, mut c, ok + ok + 'GET /pipeline HTTP/1.1\r\nHost : x\r\n\r\n' + ok)
	s := response_view(c)
	assert s.count('\r\n\r\nok') == 2
	assert s.contains('HTTP/1.1 400 Bad Request\r\n') && s.ends_with('bad header name')
	assert c.close_after && c.io.rbuf.len == 0
}

fn test_expect_continue_and_partial_requests() {
	mut w := new_worker(shared_http1_router, Options{ send_date: false }, 0)
	mut c := new_conn()
	run(mut w, mut c,
		'POST /baseline11?a=1&b=2 HTTP/1.1\r\nHost: x\r\nExpect: 100-continue\r\nContent-Length: 2\r\n\r\n')
	assert response_view(c) == 'HTTP/1.1 100 Continue\r\n\r\n'
	assert c.reading && c.io.rbuf.len > 0
	unsafe {
		c.io.wbuf.len = 0
	}
	http1.append_str(mut c.io.rbuf, '20')
	w.process(mut c)
	assert response_view(c).ends_with('\r\n\r\n23')
	assert !c.reading && c.io.rbuf.len == 0
}

fn test_no_continue_for_http10() {
	mut w := new_worker(shared_http1_router, Options{ send_date: false }, 0)
	mut c := new_conn()
	run(mut w, mut c,
		'POST /baseline11?a=1&b=2 HTTP/1.0\r\nHost: x\r\nExpect: 100-continue\r\nContent-Length: 2\r\n\r\n')
	assert !response_view(c).contains('100 Continue')
	http1.append_str(mut c.io.rbuf, '20')
	w.process(mut c)
	s := response_view(c)
	assert s.ends_with('\r\n\r\n23') && !s.contains('100 Continue')
}

fn test_empty_lines_before_a_request_are_ignored() {
	mut w := new_worker(shared_http1_router, Options{ send_date: false }, 0)
	mut c := new_conn()
	ok := 'GET /pipeline HTTP/1.1\r\nHost: x\r\n\r\n'
	// a CRLF after a POST body, and two before the next request
	post := 'POST /baseline11?a=1&b=2 HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\n\r\n20'
	run(mut w, mut c, post + '\r\n\r\n\r\n' + ok)
	s := response_view(c)
	assert s.count('HTTP/1.1 200 OK') == 2 && s.contains('\r\n\r\n23') && s.ends_with('\r\n\r\nok')
	assert c.io.rbuf.len == 0 && !c.reading && !c.close_after
	// only empty lines buffered: nothing to answer, nothing partial
	run(mut w, mut c, '\r\n\r\n')
	assert c.io.wbuf.len == 0 && c.io.rbuf.len == 0 && !c.reading
	// a CR waits for its LF
	run(mut w, mut c, '\r')
	assert c.io.wbuf.len == 0 && c.reading
	http1.append_str(mut c.io.rbuf, '\n')
	http1.append_str(mut c.io.rbuf, ok)
	w.process(mut c)
	assert response_view(c).ends_with('\r\n\r\nok') && c.io.rbuf.len == 0
	// an HTTP/1.0 request behind an empty line still gets no 100 Continue
	run(mut w, mut c,
		'\r\nPOST /baseline11?a=1&b=2 HTTP/1.0\r\nHost: x\r\nExpect: 100-continue\r\nContent-Length: 2\r\n\r\n')
	assert c.io.wbuf.len == 0
}

fn test_misses_and_missing_host() {
	mut w := new_worker(shared_http1_router, Options{ send_date: false }, 0)
	mut c := new_conn()
	run(mut w, mut c, 'GET /nope HTTP/1.1\r\nHost: x\r\n\r\n')
	assert response_view(c).starts_with('HTTP/1.1 404 Not Found\r\n')
	run(mut w, mut c, 'DELETE /pipeline HTTP/1.1\r\nHost: x\r\n\r\n')
	assert response_view(c).starts_with('HTTP/1.1 405 Method Not Allowed\r\n')
	run(mut w, mut c, 'GET /pipeline HTTP/1.1\r\n\r\n')
	assert response_view(c).starts_with('HTTP/1.1 400 Bad Request\r\n') && c.close_after
	run(mut w, mut c, 'GET /pipeline HTTP/1.0\r\n\r\n')
	assert response_view(c).ends_with('ok') && c.close_after
}

fn test_pipelining_pauses_at_max_pending() {
	mut w := new_worker(shared_http1_router, Options{
		send_date:   false
		max_pending: 200
	}, 0)
	mut c := new_conn()
	run(mut w, mut c, shapes['pipelined'])
	first := response_view(c).count('\r\n\r\nok')
	assert first > 0 && first < 16
	mut total := first
	for total < 16 {
		unsafe {
			c.io.wbuf.len = 0
		}
		w.process(mut c)
		total += response_view(c).count('\r\n\r\nok')
	}
	assert total == 16 && c.io.rbuf.len == 0
}

fn test_deferred_response_keeps_pipeline_order() {
	mut w := new_worker(shared_http1_router, Options{ send_date: false }, 0)
	mut c := new_conn()
	run(mut w, mut c,
		'GET /delay/5 HTTP/1.1\r\nHost: x\r\n\r\nGET /pipeline HTTP/1.1\r\nHost: x\r\n\r\n')
	assert c.waiting && c.io.wbuf.len == 0 && c.io.rbuf.len > 0 && !c.close_after
	assert w.timers.a.len == 1 && w.timers.a[0].fd == c.fd && w.timers.a[0].gen == c.gen
	w.resume(mut c)
	w.process(mut c)
	assert response_view(c) ==
		'HTTP/1.1 200 OK\r\nContent-Type: text/plain; charset=utf-8\r\nContent-Length: 1\r\n\r\n5' +
			'HTTP/1.1 200 OK\r\nContent-Type: text/plain; charset=utf-8\r\nContent-Length: 2\r\n\r\nok'
	assert !c.waiting && c.io.rbuf.len == 0
}

// Connection: close holds until the deferred response is written, then applies.
fn test_deferred_response_with_close() {
	mut w := new_worker(shared_http1_router, Options{ send_date: false }, 0)
	mut c := new_conn()
	run(mut w, mut c, 'GET /rdelay/7 HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n')
	assert c.waiting && !c.close_after
	w.resume(mut c)
	s := response_view(c)
	assert s.contains('Connection: close\r\n') && s.ends_with('\r\n\r\n7') && c.close_after
}

fn test_deferred_zero_answers_at_once() {
	mut w := new_worker(shared_http1_router, Options{ send_date: false }, 0)
	mut c := new_conn()
	run(mut w, mut c, 'GET /delay/0 HTTP/1.1\r\nHost: x\r\n\r\n')
	assert !c.waiting && response_view(c).ends_with('\r\n\r\n0') && w.timers.a.len == 0
}

fn test_deferred_response_allocates_nothing() {
	mut w := new_worker(make_router(), Options{}, 0)
	mut c := new_conn()
	req := 'GET /delay/10 HTTP/1.1\r\nHost: x\r\n\r\n'
	for _ in 0 .. 200 {
		run(mut w, mut c, req)
		w.resume(mut c)
		_ = w.timers.pop()
	}
	before := http1.allocated_bytes()
	for _ in 0 .. 10000 {
		run(mut w, mut c, req)
		w.resume(mut c)
		_ = w.timers.pop()
	}
	assert http1.allocated_bytes() - before == 0
}

// File answers too, once pbuf and the Conn's buffers are grown: a small file, a 304,
// a range, a directory index, a streamed file (closed after each run), a 404.
fn test_file_answers_allocate_nothing() {
	dir := os.join_path(os.temp_dir(), 'viltrum-alloc-${os.getpid()}')
	os.mkdir_all(os.join_path(dir, 'sub')) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	os.write_file(os.join_path(dir, 'a.css'), 'x'.repeat(3000)) or { panic(err) }
	os.write_file(os.join_path(dir, 'sub', 'index.html'), '<p>i</p>') or { panic(err) }
	os.write_file(os.join_path(dir, 'big.bin'), 'y'.repeat(http1.file_inline_max + 1)) or {
		panic(err)
	}
	time.sleep(30 * time.millisecond) // so that copies are kept from the first request on
	mut r := &router.Router{}
	r.add(.get, '/s/*filepath', [
		http1.Handler(fn [dir] (mut c http1.Ctx) {
			c.static_file(dir, c.param('filepath') or { '' })
		}),
	]) or { panic(err) }
	mut w := new_worker(r, Options{}, 0)
	mut c := new_conn()
	run(mut w, mut c, 'GET /s/a.css HTTP/1.1\r\nHost: x\r\n\r\n')
	etag := response_view(c).all_after('ETag: ').all_before('\r\n')
	reqs := {
		'small': 'GET /s/a.css HTTP/1.1\r\nHost: x\r\n\r\n'
		'304':   'GET /s/a.css HTTP/1.1\r\nHost: x\r\nIf-None-Match: ${etag}\r\n\r\n'
		'range': 'GET /s/a.css HTTP/1.1\r\nHost: x\r\nRange: bytes=10-19\r\n\r\n'
		'index': 'GET /s/sub/ HTTP/1.1\r\nHost: x\r\n\r\n'
		'big':   'GET /s/big.bin HTTP/1.1\r\nHost: x\r\n\r\n'
		'404':   'GET /s/missing.txt HTTP/1.1\r\nHost: x\r\n\r\n'
	}
	for name, req in reqs {
		for _ in 0 .. 200 {
			run(mut w, mut c, req)
			c.end_file()
		}
		before := http1.allocated_bytes()
		for _ in 0 .. 5000 {
			run(mut w, mut c, req)
			c.end_file()
		}
		assert http1.allocated_bytes() - before == 0, '${name} allocates'
	}
	run(mut w, mut c, reqs['304'])
	assert response_view(c).starts_with('HTTP/1.1 304 ')
	run(mut w, mut c, reqs['big'])
	assert c.io.file_fd >= 0 && c.io.file_left == http1.file_inline_max + 1
	c.end_file()
}

// Request shapes live for the entire test and are only read by append_bytes.
fn request_bytes(req string) []u8 {
	return unsafe { req.str.vbytes(req.len) }
}

// Inspect the response before finish_lent returns the buffers to the pool.
fn serve_lent(mut w Worker, mut c Conn, req []u8) {
	w.lend(mut c)
	http1.append_bytes(mut c.io.rbuf, req)
	w.process(mut c)
}

fn finish_lent(mut w Worker, mut c Conn) {
	c.io.wbuf.clear()
	w.settle(mut c)
}

// serve_whole is serve_lent and finish_lent in one; it returns what was written.
fn serve_whole(mut w Worker, mut c Conn, req []u8) string {
	serve_lent(mut w, mut c, req)
	out := c.io.wbuf.bytestr()
	finish_lent(mut w, mut c)
	return out
}

// A connection holds buffers only while something is in them: once its request is
// answered and out it holds none, and the next event borrows them back.
fn test_quiet_connection_holds_no_buffers() {
	mut w := new_worker(shared_http1_router, Options{ send_date: false }, 0)
	mut c := &Conn{}
	assert c.io.rbuf.cap == 0 && c.io.wbuf.cap == 0
	req := request_bytes(shapes['get'])
	serve_lent(mut w, mut c, req)
	assert response_view(c).ends_with('\r\n\r\n55')
	finish_lent(mut w, mut c)
	assert c.idle() && w.ios.n == 1 && w.rpool.n == 0 && w.wpool.n == 0
	// a request cut short keeps its read buffer until the rest comes; the write buffer,
	// empty, goes back
	serve_lent(mut w, mut c, req[..10])
	assert response_view(c) == ''
	finish_lent(mut w, mut c)
	assert c.io.rbuf.len == 10 && c.io.rbuf.cap > 0 && c.io.wbuf.cap == 0 && w.ios.n == 0
	assert w.rpool.n == 0 && w.wpool.n == 1
	serve_lent(mut w, mut c, req[10..])
	assert response_view(c).ends_with('\r\n\r\n55')
	finish_lent(mut w, mut c)
	assert c.idle() && w.ios.n == 1
	// output the socket has not taken keeps the write buffer
	serve_lent(mut w, mut c, req)
	c.out_armed = true
	w.settle(mut c)
	assert c.io.wbuf.len > 0 && c.io.wbuf.cap > 0 && c.io.rbuf.cap == 0
	// a buffer one response grew past what is worth keeping is not pooled
	c.out_armed = false
	unsafe { c.io.wbuf.grow_cap(shrink_wbuf_above) }
	unsafe {
		c.io.wbuf.len = 0
	}
	pooled := w.wpool.n
	w.settle(mut c)
	assert c.io.wbuf.cap == 0 && w.wpool.n == pooled && w.bpool.n == 0
	// one it grew less is kept apart, a limited number of them, for lend_big
	assert !c.big_out
	for i in 0 .. big_pool_max + 2 {
		c = &Conn{}
		w.lend(mut c)
		unsafe { c.io.wbuf.grow_cap(4 * write_buf_size) }
		w.settle(mut c)
		assert c.io.wbuf.cap == 0
		want := if i < big_pool_max { i + 1 } else { big_pool_max }
		assert w.bpool.n == want
	}
	// a connection whose responses grew wbuf gets a grown one the next time
	assert c.big_out
	w.lend(mut c)
	assert c.io.wbuf.cap > write_buf_size && w.bpool.n == big_pool_max - 1
	w.settle(mut c)
	assert w.bpool.n == big_pool_max
	// any other gets a small one, which lend_big swaps for a grown one
	mut d := &Conn{}
	w.lend(mut d)
	assert d.io.wbuf.cap == write_buf_size
	small := w.wpool.n
	w.lend_big(mut d)
	assert d.io.wbuf.cap > write_buf_size && w.bpool.n == big_pool_max - 1 && w.wpool.n == small + 1
	// and with no grown one left, a small one
	for w.bpool.n > 0 {
		_ = w.bpool.take(0)
	}
	w.lend(mut c)
	assert c.io.wbuf.cap == write_buf_size
}

// A deferred response keeps the connection's Io, with its record, but no buffer. Another
// connection served meanwhile gets a different one, and the wait answers as it would have.
fn test_waiting_connection_keeps_its_io() {
	mut w := new_worker(make_router(), Options{ send_date: false }, 0)
	mut c := &Conn{}
	mut d := &Conn{}
	req := 'GET /delay/1 HTTP/1.1\r\nHost: x\r\n\r\n'.bytes()
	for _ in 0 .. 3 {
		assert serve_whole(mut w, mut c, req) == ''
		assert c.waiting && !c.idle() && c.io.rbuf.cap == 0 && c.io.wbuf.cap == 0
		assert serve_whole(mut w, mut d, shapes['get'].bytes()).ends_with('\r\n\r\n55')
		assert d.idle() && w.ios.n == 1
		w.lend(mut c)
		w.resume(mut c)
		assert c.io.wbuf.bytestr().starts_with('HTTP/1.1 200 OK\r\n')
		unsafe {
			c.io.wbuf.len = 0
		}
		w.settle(mut c)
		// the wait answered from d's buffers: one pair served both
		assert c.idle() && w.ios.n == 1 && w.bare.n == 1
		assert w.rpool.n == 0 && w.wpool.n == 0
	}
	assert idle_io.rbuf.cap == 0 && idle_io.wbuf.cap == 0 && isnil(idle_io.pending.cb)
}

// Many quiet connections share a few buffers: served one after another, they never
// hold more than one pair between them.
fn test_quiet_connections_share_the_pool() {
	mut w := new_worker(make_router(), Options{ send_date: false }, 0)
	req := request_bytes(shapes['pipelined'])
	mut conns := []&Conn{cap: 100}
	for _ in 0 .. 100 {
		conns << &Conn{}
	}
	for _ in 0 .. 3 {
		for mut c in conns {
			serve_lent(mut w, mut c, req)
			assert response_view(c).count('\r\n\r\nok') == 16
			finish_lent(mut w, mut c)
		}
	}
	assert w.ios.n == 1 && w.rpool.n == 0 && w.wpool.n == 0
	assert conns.all(it.idle())
}

// pooled_buffers counts the read and write buffers in w's pools, those inside a free Io too.
fn pooled_buffers(w &Worker) (int, int) {
	mut r, mut o := w.rpool.n, w.wpool.n
	for io in w.ios.slots[..w.ios.n] {
		r += int(io.rbuf.cap > 0)
		o += int(io.wbuf.cap > 0)
	}
	return r, o
}

// Connections that wait on a timer in turn share buffers as quiet ones do: there are never
// more than were in use at the same moment, however many connections wait.
fn test_waiting_connections_share_the_pool() {
	req := 'GET /delay/1 HTTP/1.1\r\nHost: x\r\n\r\n'.bytes()
	for at_once in [1, 4] {
		mut w := new_worker(make_router(), Options{ send_date: false }, 0)
		mut conns := []&Conn{}
		for _ in 0 .. 100 {
			conns << &Conn{}
		}
		for _ in 0 .. 3 {
			for mut c in conns {
				assert serve_whole(mut w, mut c, req) == ''
				assert c.waiting
			}
			for i := 0; i < conns.len; i += at_once {
				for mut c in conns[i..i + at_once] {
					w.lend(mut c)
					w.resume(mut c)
				}
				for mut c in conns[i..i + at_once] {
					assert c.io.wbuf.bytestr().starts_with('HTTP/1.1 200 OK\r\n')
					unsafe {
						c.io.wbuf.len = 0
					}
					w.settle(mut c)
					assert c.idle()
				}
			}
		}
		r, o := pooled_buffers(w)
		assert r == at_once
		assert o == at_once
	}
}

// Lending and taking back allocate nothing once the pools hold a buffer of each.
fn test_lent_buffers_allocate_nothing() {
	mut w := new_worker(make_router(), Options{}, 0)
	mut a := &Conn{}
	mut pair := [a, &Conn{}]
	for name, raw in shapes {
		req := request_bytes(raw)
		for _ in 0 .. 200 {
			serve_lent(mut w, mut a, req)
			finish_lent(mut w, mut a)
		}
		before := http1.allocated_bytes()
		for _ in 0 .. 5000 {
			for mut c in pair {
				serve_lent(mut w, mut c, req)
				finish_lent(mut w, mut c)
			}
		}
		assert http1.allocated_bytes() - before == 0, '${name} allocates'
	}
}

// Limits.max_headers is enforced: more fields than that answer 431 and close.
fn test_max_headers_limit() {
	mut w := new_worker(shared_http1_router, Options{
		send_date: false
		limits:    http1.Limits{
			max_headers: 4
		}
	}, 0)
	mut c := new_conn()
	run(mut w, mut c, 'GET /pipeline HTTP/1.1\r\nHost: x\r\nA: 1\r\nB: 2\r\nC: 3\r\n\r\n')
	assert response_view(c).ends_with('ok') && !c.close_after
	run(mut w, mut c,
		'GET /pipeline HTTP/1.1\r\nHost: x\r\nA: 1\r\nB: 2\r\nC: 3\r\nD: 4\r\n\r\n')
	assert response_view(c).starts_with('HTTP/1.1 431 ') && c.close_after
}

// Every open connection holds a Conn, whatever else it does. Boehm hands out up to 127 bytes
// as 128, two whole cache lines.
fn test_conn_size() {
	assert sizeof(Conn) < 128
	// one waiting on a timer or a driver holds an Io too, 256 bytes up to 255
	assert sizeof(Io) < 256
}

// Streaming responses on the worker, driven through process and process_waiting like
// the HTTP/1.1 tests: requests in through c.io.rbuf, the stream out of c.io.wbuf.

struct Counter {
mut:
	opened int
	closed int
}

const counts = &Counter{}

fn count_open() {
	mut k := unsafe { counts }
	k.opened++
}

fn count_close(mut s http1.Stream) {
	mut k := unsafe { counts }
	k.closed++
}

// tick sends an event, arg more times, then ends the stream
fn sse_tick(mut s http1.Stream, arg u64) {
	if arg == 0 {
		s.end()
		return
	}
	s.event('tick', 'x')
	s.after(1, sse_tick, arg - 1)
}

fn sse_open(mut s http1.Stream, mut c http1.Ctx) {
	count_open()
	s.event_id('1', 'hello', c.path())
	s.after(5, sse_tick, u64(c.query_int('n') or { 2 }))
}

const sse_h = &http1.StreamHandler{
	on_open:  sse_open
	on_close: count_close
}

// gen writes a chunk each time the last one is out, five in all
fn gen_drain(mut s http1.Stream) {
	n := u64(s.data)
	if n == 5 {
		s.end()
		return
	}
	s.write_string('chunk')
	s.data = voidptr(n + 1)
}

const gen_h = &http1.StreamHandler{
	on_drain: gen_drain
	on_close: count_close
}

fn sub_open(mut s http1.Stream, mut c http1.Ctx) {
	s.subscribe('news')
}

const sub_h = &http1.StreamHandler{
	on_open:   sub_open
	on_close:  count_close
	heartbeat: 15 * time.second
}

fn h_sse(mut c http1.Ctx) {
	c.sse(sse_h)
}

fn h_gen(mut c http1.Ctx) {
	c.stream(200, 'text/plain', gen_h)
}

fn h_sub(mut c http1.Ctx) {
	c.sse(sub_h)
}

fn h_plain(mut c http1.Ctx) {
	c.text(200, 'after')
}

const shared_stream_router = stream_router()

fn stream_router() &router.Router {
	mut r := &router.Router{}
	r.add(.get, '/sse', [http1.Handler(h_sse)]) or { panic(err) }
	r.add(.get, '/gen', [http1.Handler(h_gen)]) or { panic(err) }
	r.add(.get, '/sub', [http1.Handler(h_sub)]) or { panic(err) }
	r.add(.get, '/p', [http1.Handler(h_plain)]) or { panic(err) }
	return r
}

fn stream_worker(opts Options) &Worker {
	return new_worker(shared_stream_router, Options{
		...opts
		send_date: false
	}, 0)
}

fn run_stream(mut w Worker, req string) &Conn {
	mut c := new_conn()
	http1.append_str(mut c.io.rbuf, req)
	w.process_waiting(mut c)
	return c
}

fn body_after_head(c &Conn) string {
	s := response_view(c)
	start := (s.index('\r\n\r\n') or { panic(s) }) + 4
	return http1.str_view(c.io.wbuf, start, s.len - start)
}

// An SSE stream: its events as on_open and its timers write them, chunked, then the
// request pipelined behind it.
fn test_sse_stream_then_pipelined_request() {
	mut w := stream_worker(Options{})
	closed := counts.closed
	c := run_stream(mut w, 'GET /sse?n=2 HTTP/1.1\r\nHost: x\r\n\r\nGET /p HTTP/1.1\r\nHost: x\r\n\r\n')
	s := response_view(c)
	assert s.starts_with('HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n'), s
	assert s.contains('Transfer-Encoding: chunked\r\n')
	assert body_after_head(c).starts_with('1f\r\nid: 1\nevent: hello\ndata: /sse\n\n\r\n' +
		'15\r\nevent: tick\ndata: x\n\n\r\n'.repeat(2) + '0\r\n\r\nHTTP/1.1 200 OK\r\n')
	assert s.ends_with('\r\n\r\nafter')
	assert counts.closed == closed + 1 && isnil(c.st) && !c.close_after && c.io.rbuf.len == 0
}

// A body generated as the client takes it: on_drain runs each time the output is out.
fn test_stream_generated_on_drain() {
	mut w := stream_worker(Options{})
	c := run_stream(mut w, 'GET /gen HTTP/1.1\r\nHost: x\r\n\r\n')
	assert body_after_head(c) == '5\r\nchunk\r\n'.repeat(5) + '0\r\n\r\n'
	assert !c.close_after
	// HTTP/1.0 has no chunks: the body is the bytes, and the connection closes after
	d := run_stream(mut w, 'GET /gen HTTP/1.0\r\n\r\n')
	assert body_after_head(d) == 'chunk'.repeat(5) && d.close_after
	assert !response_view(d).contains('Transfer-Encoding')
}

// Connection: close waits for the end of the stream, then applies.
fn test_stream_with_connection_close() {
	mut w := stream_worker(Options{})
	mut c := new_conn()
	http1.append_str(mut c.io.rbuf, 'GET /sse?n=1 HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n')
	w.process(mut c)
	assert !isnil(c.st) && !c.close_after && !c.reading
	for !isnil(c.st) {
		w.st_run_inline(mut c)
	}
	assert c.close_after && response_view(c).ends_with('0\r\n\r\n')
	w.timers = Timers{}
}

// open_sub is a connection on fd 3 whose stream is subscribed to news.
fn open_sub(mut w Worker) (&Conn, &FdTable) {
	mut c := new_conn()
	c.reset(3)
	http1.append_str(mut c.io.rbuf, 'GET /sub HTTP/1.1\r\nHost: x\r\n\r\n')
	w.process(mut c)
	assert !isnil(c.st) && c.live.subs.len == 1
	unsafe {
		c.io.wbuf.len = 0
	}
	mut conns := &FdTable{}
	conns.set(3, c)
	return c, conns
}

// Bytes sent to one stream and published to a topic reach it as chunks; what is for
// another stream, or for the topic's WebSocket subscribers, does not.
fn test_send_and_publish_reach_the_stream() {
	mut w := stream_worker(Options{})
	mut c, conns := open_sub(mut w)
	me := http1.StreamId{
		worker: 0
		fd:     3
		gen:    c.gen
		stream: c.live.st_serial
	}
	mut touched := []&Conn{}
	w.deliver(http1.stream_post('', me, http1.StreamId{}, c'one', 3), conns, mut touched)
	w.deliver(http1.stream_post('news', http1.StreamId{}, http1.StreamId{}, c'two', 3), conns, mut touched)
	w.deliver(http1.sse_post('news', http1.StreamId{}, http1.StreamId{}, '', 'e', 'three') or {
		panic('sse_post')
	}, conns, mut touched)
	stale := http1.StreamId{
		...me
		stream: me.stream + 1
	}
	w.deliver(http1.stream_post('', stale, http1.StreamId{}, c'no', 2), conns, mut touched)
	w.deliver(http1.ws_post('news', http1.WsId{}, http1.WsId{}, http1.ws_text, c'ws', 2), conns, mut touched)
	assert response_view(c) == '3\r\none\r\n3\r\ntwo\r\n16\r\nevent: e\ndata: three\n\n\r\n'
	assert touched.len == 1 && c.touched
	// the stream that ends leaves its topics
	w.st_end(mut c)
	assert c.live.subs.len == 0 && w.topics.len == 0 && isnil(c.st)
}

// A client that lets four times max_pending pile up unread is closed.
fn test_slow_stream_is_closed() {
	mut w := stream_worker(Options{ max_pending: 1000 })
	mut c, conns := open_sub(mut w)
	mut touched := []&Conn{}
	big := []u8{len: 1500}
	for _ in 0 .. 3 {
		w.deliver(http1.stream_post('news', http1.StreamId{}, http1.StreamId{}, big.data, big.len), conns, mut touched)
	}
	assert !c.close_after
	w.deliver(http1.stream_post('news', http1.StreamId{}, http1.StreamId{}, big.data, big.len), conns, mut touched)
	assert c.close_after
}

// A quiet SSE stream gets a comment once its handler's heartbeat passes.
fn test_heartbeat() {
	mut w := stream_worker(Options{})
	mut c, _ := open_sub(mut w)
	assert !w.st_heartbeat(mut c, c.live.st_last + 14000)
	assert w.st_heartbeat(mut c, c.live.st_last + 15000)
	assert response_view(c) == '4\r\n: \n\n\r\n'
	assert !w.st_heartbeat(mut c, c.live.st_last + 1000) // the comment counts as output
}

fn alloc_tick(mut s http1.Stream, arg u64) {
	s.event('tick', 'x')
	s.after(1, alloc_tick, arg)
}

// The zero-allocation gate, for streams: once warm, a timer's event and a send to the
// stream allocate nothing.
fn test_stream_allocates_nothing() {
	mut w := stream_worker(Options{})
	mut c, conns := open_sub(mut w)
	me := http1.StreamId{
		fd:     3
		gen:    c.gen
		stream: c.live.st_serial
	}
	post := http1.stream_post('', me, http1.StreamId{}, c'data: x\n\n', 9)
	mut touched := []&Conn{}
	w.timers.push_tick(0, 3, c.gen, c.live.st_serial, alloc_tick, 0)
	mut before := u64(0)
	for k in 0 .. 6000 {
		if k == 1000 {
			before = http1.allocated_bytes()
		}
		t := w.timers.pop()
		assert w.st_tick(mut c, t.stream, t.cb(), t.arg)
		w.deliver(post, conns, mut touched)
		touched.clear()
		c.touched = false
		unsafe {
			c.io.wbuf.len = 0
		}
	}
	assert http1.allocated_bytes() - before == 0
}

fn test_timers_pop_in_due_order() {
	mut t := Timers{}
	rand.seed([u32(7), 9])
	for i in 0 .. 1000 {
		t.push(u64(rand.intn(500) or { 0 }), i, 0, 0)
	}
	mut last := u64(0)
	for t.a.len > 0 {
		x := t.pop()
		assert x.due >= last
		last = x.due
	}
}

fn test_mask_cpus_and_nth_cpu() {
	// CPUs 1, 3, 64 and 130
	mask := [u64(0b1010), u64(1), u64(0b100)]
	assert mask_cpus(mask) == 4
	assert nth_cpu(mask, 0) == 1
	assert nth_cpu(mask, 1) == 3
	assert nth_cpu(mask, 2) == 64
	assert nth_cpu(mask, 3) == 130
	assert nth_cpu(mask, 4) == -1
	assert mask_cpus([]u64{}) == 0
	assert nth_cpu([]u64{}, 0) == -1
	assert nth_cpu([u64(1) << 63], 0) == 63
}

fn test_a_worker_is_pinned_from_half_busy_and_let_go_below_a_quarter() {
	mut p := Pin{
		on: true
	}
	assert p.moves(1_000, 1_000_000) // started pinned, idle since
	assert !p.on
	assert !p.moves(401_000, 2_000_000) // 40% busy: not yet
	assert p.moves(901_000, 3_000_000) // 50%
	assert p.on
	assert !p.moves(1_151_000, 4_000_000) // 25%: stays
	assert p.moves(1_391_000, 5_000_000) // 24%
	assert !p.on
}

fn test_spin_needs_two_quick_waits_and_one_slow_wait_ends_it() {
	mut s := Spin{
		window: 50_000
	}
	s.after(3, 1000, 21_000) // events within 20 us
	assert !s.hot() // one quick wait may be chance at a low rate
	s.after(1, 30_000, 75_000)
	assert s.hot()
	s.after(1, 80_000, 100_000)
	assert s.hot()
	s.after(1, 100_000, 300_000) // slept 200 us
	assert !s.hot()
	s.after(1, 0, 10_000)
	s.after(0, 10_000, 20_000) // the timeout passed with nothing ready
	assert !s.hot()
}

// The table against a plain map, over fds as the kernel gives them (the lowest free
// number, some of them other workers') and in strides, opened and closed at random.
fn test_fd_table_agrees_with_a_map() {
	for stride in [1, 64, 4096] {
		mut t := FdTable{}
		mut want := map[int]&Conn{}
		mut seed := u32(stride)
		for _ in 0 .. 20_000 {
			seed = seed * 1664525 + 1013904223
			fd := int((seed >> 8) % 700) * stride
			if fd in want {
				t.delete(fd)
				want.delete(fd)
			} else {
				c := &Conn{
					fd: fd
				}
				t.set(fd, c)
				want[fd] = c
			}
			assert t.n == want.len
			assert isnil(t.get(fd)) == (fd !in want)
		}
		for fd in 0 .. 700 {
			c := t.get(fd * stride)
			if fd * stride in want {
				assert c.fd == fd * stride
			} else {
				assert isnil(c)
			}
		}
		assert t.keys.len <= 2048
	}
}

fn test_fd_table_empty_and_unknown_fds() {
	mut t := FdTable{}
	assert isnil(t.get(5))
	t.delete(5)
	t.set(5, &Conn{
		fd: 5
	})
	assert isnil(t.get(-1))
	assert isnil(t.get(6))
	t.delete(6)
	assert t.get(5).fd == 5
	t.delete(5)
	assert t.n == 0 && isnil(t.get(5))
}

// A database that is down fails every connection: its name is resolved again at most
// once a second, not once per failure.
fn test_pg_host_resolves_at_most_once_a_second() {
	mut h := &HostAddr{
		name: '127.0.0.1:1'
	}
	h.refresh()
	first := h.last
	assert first != 0
	time.sleep(100 * time.millisecond) // the resolve has finished
	h.refresh()
	assert h.last == first
	// a spec built without a URL has no name: nothing to resolve
	mut bare := &HostAddr{}
	bare.refresh()
	assert bare.last == 0
}

// Literal addresses only: nothing here asks DNS.

fn test_new_upstream_accepts() {
	a := new_upstream('http://127.0.0.1:9', UpstreamOptions{})!
	assert a.host == '127.0.0.1:9'
	// no port: 80 is dialled, and Host stays as the URL gave it
	b := new_upstream('http://127.0.0.1/', UpstreamOptions{})!
	assert b.host == '127.0.0.1'
	c := new_upstream('http://127.0.0.1:9', UpstreamOptions{ max_queue: 0 })!
	assert c.opts.max_queue == 0
	assert isnil(c.tls)
}

fn test_new_upstream_refuses() {
	for url in ['https://', 'https://127.0.0.1/api', '127.0.0.1:80', 'ftp://127.0.0.1', 'http://',
		'http:///', 'http://127.0.0.1/api', 'http://127.0.0.1?x=1', 'http://127.0.0.1#f',
		'http://u@127.0.0.1', 'http://127.0.0.1 x'] {
		new_upstream(url, UpstreamOptions{}) or { continue }
		assert false, url
	}
	for o in [UpstreamOptions{
		max_conns: 0
	}, UpstreamOptions{
		max_queue: -1
	}, UpstreamOptions{
		max_reply: 0
	}] {
		new_upstream('http://127.0.0.1:9', o) or { continue }
		assert false, '${o}'
	}
}

@[heap]
struct Seen {
mut:
	opened int
	closed []int
	room   string
}

fn echo_msg(mut s http1.Ws, m http1.WsMessage) {
	if m.binary {
		s.send_binary(m.data)
	} else if m.text() == 'bye' {
		s.close(4000, 'done')
	} else {
		s.send_text(m.text())
	}
}

// full_handler records its callbacks in seen.
fn full_handler(mut seen Seen) &http1.WsHandler {
	return &http1.WsHandler{
		on_open:    fn [mut seen] (mut s http1.Ws, mut c http1.Ctx) {
			seen.opened++
			seen.room = (c.param('room') or { '' }).clone()
			s.send_text('hi ${seen.room}')
		}
		on_message: echo_msg
		on_close:   fn [mut seen] (mut s http1.Ws, code int) {
			seen.closed << code
			s.send_text('dropped')
		}
		protocols:  ['v2.chat', 'chat']
	}
}

// chat_msg understands 'sub:T', 'unsub:T', 'pub:T:text' and 'id'; it echoes the rest.
fn chat_msg(mut s http1.Ws, m http1.WsMessage) {
	t := m.text()
	if t.starts_with('sub:') {
		s.subscribe(t[4..])
		s.send_text('subscribed')
	} else if t.starts_with('unsub:') {
		s.unsubscribe(t[6..])
	} else if t.starts_with('pub:') {
		i := t.index_after(':', 4) or { return }
		s.publish(t[4..i], t[i + 1..])
	} else if t == 'id' {
		id := s.id()
		s.send_text('${id.worker} ${id.fd} ${id.gen}')
	} else {
		s.send_text(t)
	}
}

fn up(h &http1.WsHandler) http1.Handler {
	return fn [h] (mut c http1.Ctx) {
		c.ws_upgrade(h)
	}
}

const shared_echo_router = echo_router()

fn echo_router() &router.Router {
	mut r := &router.Router{}
	r.add(.get, '/ws', [up(&http1.WsHandler{ on_message: echo_msg })]) or { panic(err) }
	return r
}

const shared_ws_router = ws_router()

fn ws_router() &router.Router {
	mut r := echo_router()
	r.add(.get, '/chat', [up(&http1.WsHandler{ on_message: chat_msg })]) or { panic(err) }
	r.add(.get, '/small', [
		up(&http1.WsHandler{ on_message: echo_msg, max_message: 100 }),
	]) or { panic(err) }
	return r
}

fn new_ws_worker(opts Options) &Worker {
	return new_worker(shared_ws_router, opts, 0)
}

const ws_test_key = 'dGhlIHNhbXBsZSBub25jZQ=='

fn upgrade_req(path string, extra string) string {
	return 'GET ${path} HTTP/1.1\r\nHost: x\r\nUpgrade: websocket\r\nConnection: keep-alive, Upgrade\r\nSec-WebSocket-Key: ${ws_test_key}\r\nSec-WebSocket-Version: 13\r\n${extra}\r\n'
}

const client_mask = [u8(0x37), 0xfa, 0x21, 0x3d]

fn append_client_header(mut out []u8, op u8, fin bool, n int) {
	out << u8((if fin { 0x80 } else { 0 }) | op)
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
	out << client_mask
}

// Mask strings and byte arrays directly into the outgoing frame.
fn append_cframe[T](mut out []u8, op u8, fin bool, payload T) {
	// A masked frame header occupies at most 14 bytes.
	out.ensure_cap(out.len + 14 + payload.len)
	append_client_header(mut out, op, fin, payload.len)
	for i, b in payload {
		out << b ^ client_mask[i & 3]
	}
}

// cframe is a client frame: masked, as RFC 6455 requires.
fn cframe[T](op u8, fin bool, payload T) []u8 {
	mut out := []u8{cap: 14 + payload.len}
	append_cframe(mut out, op, fin, payload)
	return out
}

fn ctext(s string) []u8 {
	return cframe(http1.ws_text, true, s)
}

fn cclose(code int) []u8 {
	return cframe(http1.ws_close, true, [u8(code >> 8), u8(code)])
}

// Frame payloads and text borrow the output buffer until it is reused.
struct SFrame {
	op   u8
	fin  bool
	data []u8
}

fn (f SFrame) text() string {
	return http1.str_view(f.data, 0, f.data.len)
}

// read_sframe returns the frame at i and the offset of the next frame.
fn read_sframe(b []u8, i int) (SFrame, int) {
	assert b[i + 1] & 0x80 == 0, 'server frames are not masked'
	mut n := u64(b[i + 1] & 0x7f)
	mut h := 2
	if n == 126 {
		n = u64(b[i + 2]) << 8 | u64(b[i + 3])
		h = 4
	} else if n == 127 {
		n = 0
		for k in 2 .. 10 {
			n = n << 8 | u64(b[i + k])
		}
		h = 10
	}
	return SFrame{
		op:   b[i] & 0x0f
		fin:  b[i] & 0x80 != 0
		data: b[i + h..i + h + int(n)]
	}, i + h + int(n)
}

fn single_sframe(b []u8) SFrame {
	f, end := read_sframe(b, 0)
	assert end == b.len, 'expected exactly one server frame'
	return f
}

// sframes splits server output after the 101 head into frames, checking each is unmasked.
fn sframes(b []u8) []SFrame {
	mut i := 0
	mut out := []SFrame{}
	for i < b.len {
		f, next := read_sframe(b, i)
		out << f
		i = next
	}
	return out
}

fn count_sframes(b []u8) int {
	mut count := 0
	mut i := 0
	for i < b.len {
		_, next := read_sframe(b, i)
		i = next
		count++
	}
	return count
}

fn after_head(b []u8) []u8 {
	s := http1.str_view(b, 0, b.len)
	i := s.index('\r\n\r\n') or { return b }
	return b[i + 4..]
}

fn feed_request(mut w Worker, mut c Conn, req string) {
	http1.append_str(mut c.io.rbuf, req)
	process_input(mut w, mut c)
}

fn feed(mut w Worker, mut c Conn, b []u8) {
	unsafe { c.io.rbuf.push_many(b.data, b.len) }
	process_input(mut w, mut c)
}

fn feed_frame[T](mut w Worker, mut c Conn, op u8, fin bool, payload T) {
	append_cframe(mut c.io.rbuf, op, fin, payload)
	process_input(mut w, mut c)
}

fn process_input(mut w Worker, mut c Conn) {
	w.process(mut c)
	for !c.close_after && c.io.rbuf.len > 0 {
		before := c.io.rbuf.len
		w.process(mut c)
		if c.io.rbuf.len == before {
			break
		}
	}
}

const ws_upgrade = upgrade_req('/ws', '')
const small_upgrade = upgrade_req('/small', '')
const chat_upgrade = upgrade_req('/chat', '')

fn upgraded_echo() (&Worker, &Conn) {
	mut w := new_worker(shared_echo_router, Options{ send_date: false }, 0)
	mut c := new_conn()
	c.fd = 3
	feed_request(mut w, mut c, ws_upgrade)
	return w, c
}

fn fresh_echo() (&Worker, &Conn) {
	w, mut c := upgraded_echo()
	c.io.wbuf.clear()
	return w, c
}

fn test_handshake() {
	_, c := upgraded_echo()
	head := response_view(c)
	assert head.starts_with('HTTP/1.1 101 Switching Protocols\r\n')
	assert head.contains('Upgrade: websocket\r\n') && head.contains('Connection: Upgrade\r\n')
	assert head.contains('Sec-WebSocket-Accept: s3pPLMBiTxaQ9kYGzzhZRbK+xOo=\r\n')
	assert !head.contains('Content-Length') && !head.contains('Sec-WebSocket-Protocol')
	assert !isnil(c.ws) && !c.close_after && !c.reading
}

fn test_echo_text_binary_and_burst() {
	mut w, mut c := fresh_echo()
	bin := []u8{len: 256, init: u8(index * 7)}
	append_cframe(mut c.io.rbuf, http1.ws_text, true, 'hello')
	append_cframe(mut c.io.rbuf, http1.ws_binary, true, bin)
	for i in 0 .. 5 {
		append_cframe(mut c.io.rbuf, http1.ws_text, true, 'msg-${i}')
	}
	process_input(mut w, mut c)
	f := sframes(c.io.wbuf)
	assert f.len == 7
	assert f[0].op == http1.ws_text && f[0].fin && f[0].text() == 'hello'
	assert f[1].op == http1.ws_binary && f[1].data == bin
	for i in 0 .. 5 {
		assert f[2 + i].text() == 'msg-${i}'
	}
	assert c.io.rbuf.len == 0
}

fn test_frames_behind_the_upgrade_in_one_read() {
	mut w := new_ws_worker(Options{ send_date: false })
	mut c := new_conn()
	http1.append_str(mut c.io.rbuf, ws_upgrade)
	append_cframe(mut c.io.rbuf, http1.ws_text, true, 'early')
	process_input(mut w, mut c)
	f := single_sframe(after_head(c.io.wbuf))
	assert f.text() == 'early'
}

fn test_frames_split_across_reads() {
	mut w, mut c := fresh_echo()
	msg := 'x'.repeat(300) // 16-bit length
	b := ctext(msg)
	for i in 0 .. b.len {
		feed(mut w, mut c, b[i..i + 1])
		if i < b.len - 1 {
			assert c.io.wbuf.len == 0
		}
	}
	f := single_sframe(c.io.wbuf)
	assert f.text() == msg
}

fn test_large_message_uses_64_bit_length() {
	mut w, mut c := fresh_echo()
	bin := []u8{len: 70000, init: u8(index)}
	feed_frame(mut w, mut c, http1.ws_binary, true, bin)
	f := single_sframe(c.io.wbuf)
	assert f.data == bin
	assert c.io.wbuf[1] == 127
}

fn test_fragments_with_ping_between() {
	mut w, mut c := fresh_echo()
	append_cframe(mut c.io.rbuf, http1.ws_text, false, 'frag')
	append_cframe(mut c.io.rbuf, 0, false, 'men')
	append_cframe(mut c.io.rbuf, http1.ws_ping, true, 'p!')
	append_cframe(mut c.io.rbuf, 0, true, 'ted')
	process_input(mut w, mut c)
	f := sframes(c.io.wbuf)
	assert f.len == 2
	assert f[0].op == http1.ws_pong && f[0].text() == 'p!'
	assert f[1].op == http1.ws_text && f[1].text() == 'fragmented'
	assert c.ws_frag == 0 && c.live.ws_msg.len == 0
}

// Fragments being joined count against the worker's ws_held_max, all connections
// together; a message that would pass it closes with 1013, and what a connection held
// is given back when it completes its message or goes away.
fn test_fragments_share_a_budget() {
	mut w, mut c := fresh_echo()
	feed_frame(mut w, mut c, http1.ws_text, false, 'abc')
	assert w.ws_held == 3
	feed_frame(mut w, mut c, 0, true, 'de')
	assert w.ws_held == 0 && single_sframe(c.io.wbuf).text() == 'abcde'
	unsafe {
		c.io.wbuf.len = 0
	}
	w.ws_held = ws_held_max - 4 // what other connections are joining
	feed_frame(mut w, mut c, http1.ws_text, false, 'abcd')
	assert !c.close_after && w.ws_held == ws_held_max
	feed_frame(mut w, mut c, 0, false, 'e')
	f := single_sframe(c.io.wbuf)
	assert f.op == http1.ws_close
	assert c.close_after && c.live.ws_code == 1013
}

fn test_pong_is_absorbed() {
	mut w, mut c := fresh_echo()
	feed_frame(mut w, mut c, http1.ws_pong, true, []u8{})
	assert c.io.wbuf.len == 0 && !c.close_after
}

fn test_client_close_is_answered() {
	mut w, mut c := fresh_echo()
	mut b := cclose(1000)
	append_cframe(mut b, http1.ws_text, true, 'after close')
	feed(mut w, mut c, b)
	f := single_sframe(c.io.wbuf)
	assert f.op == http1.ws_close && f.data == [u8(0x03), 0xe8]
	assert c.close_after && c.live.ws_code == 1000 && c.io.rbuf.len == 0
	// a Close without a code is answered without one
	mut w2, mut c2 := fresh_echo()
	feed_frame(mut w2, mut c2, http1.ws_close, true, []u8{})
	f2 := single_sframe(c2.io.wbuf)
	assert f2.data.len == 0 && c2.live.ws_code == 1005
}

struct ProtocolErrorTest {
mut:
	worker &Worker = new_ws_worker(Options{ send_date: false })
	conn   &Conn   = new_conn()
	frame  []u8    = []u8{cap: 14 + 126}
}

// Each case starts with a new handshake on the reset connection.
fn (mut t ProtocolErrorTest) open_small() {
	t.conn.reset(3)
	feed_request(mut t.worker, mut t.conn, small_upgrade)
	t.conn.io.wbuf.clear()
}

fn (mut t ProtocolErrorTest) fails_with(b []u8, code int) {
	t.open_small()
	feed(mut t.worker, mut t.conn, b)
	f := single_sframe(t.conn.io.wbuf)
	assert f.op == http1.ws_close, b.hex()
	got := int(u16(f.data[0]) << 8 | u16(f.data[1]))
	assert got == code && t.conn.close_after && t.conn.live.ws_code == code, b.hex()
	t.worker.ws_end(mut t.conn)
}

fn (mut t ProtocolErrorTest) start_frame[T](op u8, fin bool, payload T) {
	t.frame.clear()
	append_cframe(mut t.frame, op, fin, payload)
}

fn (mut t ProtocolErrorTest) frame_fails_with[T](op u8, fin bool, payload T, code int) {
	t.start_frame(op, fin, payload)
	t.fails_with(t.frame, code)
}

fn test_protocol_errors_close_the_connection() {
	mut t := ProtocolErrorTest{}
	t.start_frame(http1.ws_text, true, 'hi')
	t.frame[1] &= 0x7f
	t.fails_with(t.frame, 1002)
	t.start_frame(http1.ws_text, true, 'hi')
	t.frame[0] |= 0x40
	t.fails_with(t.frame, 1002)
	t.frame_fails_with(3, true, []u8{}, 1002)
	t.frame_fails_with(0xb, true, []u8{}, 1002)
	t.frame_fails_with(http1.ws_ping, false, []u8{}, 1002)
	t.frame_fails_with(http1.ws_ping, true, []u8{len: 126}, 1002)
	t.frame_fails_with(0, true, 'x', 1002)
	t.start_frame(http1.ws_text, false, 'a')
	append_cframe(mut t.frame, http1.ws_text, true, 'b')
	t.fails_with(t.frame, 1002)
	t.frame_fails_with(http1.ws_close, true, [u8(3)], 1002)
	t.fails_with(cclose(1005), 1002)
	t.fails_with(cclose(999), 1002)
	t.frame_fails_with(http1.ws_text, true, [u8(0xc3), 0x28], 1007)
	bad_reason := [u8(0x03), 0xe8, 0xff]
	t.frame_fails_with(http1.ws_close, true, bad_reason, 1007)
	t.frame_fails_with(http1.ws_text, true, 'y'.repeat(101), 1009)
	t.start_frame(http1.ws_binary, false, []u8{len: 60})
	append_cframe(mut t.frame, 0, true, []u8{len: 41})
	t.fails_with(t.frame, 1009)
	// the size check comes from the header alone, before the payload arrives
	t.open_small()
	append_client_header(mut t.conn.io.rbuf, http1.ws_binary, true, 1 << 20)
	process_input(mut t.worker, mut t.conn)
	assert t.conn.close_after && t.conn.live.ws_code == 1009
}

fn test_server_close_waits_for_the_client() {
	mut w, mut c := fresh_echo()
	append_cframe(mut c.io.rbuf, http1.ws_text, true, 'bye')
	append_cframe(mut c.io.rbuf, http1.ws_text, true, 'ignored')
	process_input(mut w, mut c)
	f := single_sframe(c.io.wbuf)
	assert f.op == http1.ws_close && f.text()[2..] == 'done'
	assert c.ws_closing && !c.close_after
	unsafe {
		c.io.wbuf.len = 0
	}
	feed(mut w, mut c, cclose(4000))
	assert c.io.wbuf.len == 0 && c.close_after && c.live.ws_code == 4000
}

fn test_ws_subprotocol_is_case_sensitive() {
	mut seen := &Seen{}
	mut r := ws_router()
	r.add(.get, '/room/:room', [up(full_handler(mut seen))]) or { panic(err) }
	mut w := new_worker(r, Options{ send_date: false }, 0)
	for offer, expected in {
		'Chat':          ''
		'V2.chat, chat': 'chat'
	} {
		mut c := new_conn()
		req := upgrade_req('/room/red', 'sEC-WebSocket-Protocol: ${offer}\r\n')
		feed_request(mut w, mut c, req.replace('Upgrade: websocket', 'Upgrade: WebSocket'))
		assert response_view(c).starts_with('HTTP/1.1 101')
		assert w.ws.protocol() == expected
		if expected == '' {
			assert !response_view(c).contains('Sec-WebSocket-Protocol')
		} else {
			assert response_view(c).contains('Sec-WebSocket-Protocol: ${expected}\r\n')
		}
		w.ws_end(mut c)
	}
}

fn test_open_close_params_and_subprotocol() {
	mut seen := &Seen{}
	mut r := ws_router()
	r.add(.get, '/room/:room', [up(full_handler(mut seen))]) or { panic(err) }
	mut w := new_worker(r, Options{ send_date: false }, 0)
	mut c := new_conn()
	feed_request(mut w, mut c,
		upgrade_req('/room/blue', 'Sec-WebSocket-Protocol: chat, v2.chat\r\n'))
	assert response_view(c).contains('Sec-WebSocket-Protocol: v2.chat\r\n')
	assert seen.opened == 1 && seen.room == 'blue'
	// on_open's message follows the 101 in the same output
	f := single_sframe(after_head(c.io.wbuf))
	assert f.text() == 'hi blue'
	assert w.ws.protocol() == 'v2.chat'
	unsafe {
		c.io.wbuf.len = 0
	}
	feed(mut w, mut c, cclose(1001))
	unsafe {
		c.io.wbuf.len = 0
	}
	w.ws_end(mut c)
	w.ws_end(mut c)
	assert seen.closed == [1001] && c.io.wbuf.len == 0 && isnil(c.ws)
	mut c2 := new_conn()
	feed_request(mut w, mut c2, upgrade_req('/room/red', ''))
	assert !response_view(c2).contains('Sec-WebSocket-Protocol')
	assert seen.opened == 2 && seen.room == 'red'
	// a connection that ends without a Close reports 1006
	w.ws_end(mut c2)
	assert seen.closed == [1001, 1006]
}

fn test_bad_upgrades_are_refused() {
	old_version := ws_upgrade.replace('Version: 13', 'Version: 8')
	mut w := new_ws_worker(Options{ send_date: false })
	mut c := new_conn()
	cases := {
		'GET /ws HTTP/1.1\r\nHost: x\r\n\r\n':                                                                                                                       '426'
		old_version:                                                                                                                                                 '426'
		ws_upgrade.replace(ws_test_key, 'short'):                                                                                                                    '400'
		ws_upgrade.replace('keep-alive, Upgrade', 'keep-alive'):                                                                                                     '400'
		upgrade_req('/ws', 'Content-Length: 2\r\n') + 'ab':                                                                                                          '400'
		ws_upgrade.replace('HTTP/1.1', 'HTTP/1.0'):                                                                                                                  '400'
		'GET /ws HTTP/1.1\r\nHost: x\r\nUpgrade: websocket\r\nConnection: Upgrade, close\r\nSec-WebSocket-Key: ${ws_test_key}\r\nSec-WebSocket-Version: 13\r\n\r\n': '400'
	}
	for raw, code in cases {
		unsafe {
			c.io.rbuf.len = 0
			c.io.wbuf.len = 0
		}
		c.reset(3)
		feed_request(mut w, mut c, raw)
		s := response_view(c)
		assert s.starts_with('HTTP/1.1 ${code} '), raw
		assert isnil(c.ws), raw
	}
	unsafe {
		c.io.wbuf.len = 0
	}
	c.reset(3)
	feed_request(mut w, mut c, old_version)
	assert response_view(c).contains('Sec-WebSocket-Version: 13\r\n')
}

fn test_backpressure_pauses_reading_frames() {
	mut w := new_ws_worker(Options{
		send_date:   false
		max_pending: 100
	})
	mut c := new_conn()
	feed_request(mut w, mut c, ws_upgrade)
	unsafe {
		c.io.wbuf.len = 0
	}
	b := ctext('0123456789').repeat(20)
	unsafe { c.io.rbuf.push_many(b.data, b.len) }
	w.process(mut c)
	first := count_sframes(c.io.wbuf)
	assert first > 0 && first < 20
	mut total := first
	for total < 20 {
		unsafe {
			c.io.wbuf.len = 0
		}
		w.process(mut c)
		total += count_sframes(c.io.wbuf)
	}
	assert total == 20 && c.io.rbuf.len == 0
}

fn test_echo_allocates_nothing() {
	mut w, mut c := fresh_echo()
	mut b := []u8{cap: 3 * 14 + 11 + 300 + 1}
	append_cframe(mut b, http1.ws_text, true, 'hello there')
	append_cframe(mut b, http1.ws_binary, true, []u8{len: 300})
	append_cframe(mut b, http1.ws_ping, true, 'p')
	run_ws := fn [b] (mut w Worker, mut c Conn) {
		unsafe {
			c.io.wbuf.len = 0
			c.io.rbuf.push_many(b.data, b.len)
		}
		w.process(mut c)
	}
	for _ in 0 .. 200 {
		run_ws(mut w, mut c)
	}
	before := http1.allocated_bytes()
	for _ in 0 .. 10000 {
		run_ws(mut w, mut c)
	}
	assert http1.allocated_bytes() - before == 0
	assert sframes(c.io.wbuf).len == 3
}

fn topic_size(w &Worker, name string) int {
	t := w.topics[name] or { return 0 }
	return t.conns.len
}

// joined upgrades a connection on fd to /chat and clears its output.
fn joined(mut w Worker, fd int, mut conns FdTable) &Conn {
	mut c := new_conn()
	c.reset(fd)
	w.gen++
	c.gen = w.gen
	conns.set(fd, c)
	feed_request(mut w, mut c, chat_upgrade)
	unsafe {
		c.io.wbuf.len = 0
	}
	return c
}

fn clear_out(cs []&Conn) {
	for c in cs {
		unsafe {
			c.io.wbuf.len = 0
		}
	}
}

// deliver_all is the event loop's inbox drain without the sockets.
fn deliver_all(mut w Worker, mut h Hub, conns &FdTable) []&Conn {
	mut posts := []&http1.WsPost{}
	h.boxes[0].take(mut posts)
	mut touched := []&Conn{}
	for p in posts {
		w.deliver(p, conns, mut touched)
	}
	for mut c in touched {
		c.touched = false
	}
	return touched
}

// one_inbox_hub is a Hub for one worker without the eventfd (Hub.open is Linux only):
// these tests drain the inbox by hand, so nothing polls it.
fn one_inbox_hub() &Hub {
	return &Hub{
		boxes: [&Inbox{}]
	}
}

fn test_publish_subscribe_and_direct_send() {
	mut h := one_inbox_hub()
	mut w := new_ws_worker(Options{ send_date: false })
	w.hub = h
	mut conns := FdTable{}
	mut a := joined(mut w, 3, mut conns)
	mut b := joined(mut w, 4, mut conns)
	mut c := joined(mut w, 5, mut conns)
	clients := [a, b, c]
	subscribe := ctext('sub:room')
	feed(mut w, mut a, subscribe)
	feed(mut w, mut b, subscribe)
	feed(mut w, mut b, subscribe) // twice is once
	assert topic_size(w, 'room') == 2 && b.live.subs.len == 1
	clear_out(clients)
	feed_frame(mut w, mut a, http1.ws_text, true, 'pub:room:hello')
	assert a.io.wbuf.len == 0 // nothing until the inbox is drained
	touched := deliver_all(mut w, mut h, &conns)
	assert single_sframe(b.io.wbuf).text() == 'hello' && a.io.wbuf.len == 0 && c.io.wbuf.len == 0
	assert touched.len == 1 && voidptr(touched[0]) == voidptr(b)
	// from outside a callback every subscriber gets it, the publisher too
	clear_out(clients)
	h.post(http1.ws_post('room', http1.WsId{}, http1.WsId{}, http1.ws_binary, c'x', 1))
	h.post(http1.ws_post('nobody', http1.WsId{}, http1.WsId{}, http1.ws_text, c'y', 1))
	deliver_all(mut w, mut h, &conns)
	binary_frame := single_sframe(a.io.wbuf)
	assert binary_frame.op == http1.ws_binary && binary_frame.text() == 'x' && single_sframe(b.io.wbuf).text() == 'x'
	assert c.io.wbuf.len == 0
	// direct send by id; a stale id (the connection was replaced) is dropped
	clear_out(clients)
	feed_frame(mut w, mut c, http1.ws_text, true, 'id')
	parts := single_sframe(c.io.wbuf).text().split(' ')
	id := http1.WsId{
		worker: parts[0].int()
		fd:     parts[1].int()
		gen:    u32(parts[2].int())
	}
	assert id.fd == 5 && id.gen == c.gen
	c.io.wbuf.clear()
	h.post(http1.ws_post('', id, http1.WsId{}, http1.ws_text, c'dm', 2))
	h.post(http1.ws_post('', http1.WsId{ fd: 5, gen: c.gen + 100 }, http1.WsId{}, http1.ws_text,
		c'stale', 5))
	deliver_all(mut w, mut h, &conns)
	assert single_sframe(c.io.wbuf).text() == 'dm'
	// unsubscribe and close leave the topic, the last one out removes it
	feed_frame(mut w, mut b, http1.ws_text, true, 'unsub:room')
	assert topic_size(w, 'room') == 1 && b.live.subs.len == 0
	w.ws_end(mut a)
	assert 'room' !in w.topics && a.live.subs.len == 0
}

fn test_publish_to_a_slow_client_closes_it() {
	mut h := one_inbox_hub()
	mut w := new_ws_worker(Options{
		send_date:   false
		max_pending: 100
	})
	w.hub = h
	mut conns := FdTable{}
	mut a := joined(mut w, 3, mut conns)
	feed_frame(mut w, mut a, http1.ws_text, true, 'sub:t')
	for _ in 0 .. 50 {
		h.post(http1.ws_post('t', http1.WsId{}, http1.WsId{}, http1.ws_text, c'0123456789', 10))
	}
	deliver_all(mut w, mut h, &conns)
	f := sframes(a.io.wbuf)
	assert f.last().op == http1.ws_close && a.close_after && a.live.ws_code == 1008
	assert f.len < 50
}

// Mutation fuzzer for the WebSocket frame reader (ws_process), in the style of
// http1/fuzz_test.v: valid client frames, mutated, fed in one to three reads.

fn fuzz_echo(mut s http1.Ws, m http1.WsMessage) {
	if m.binary {
		s.send_binary(m.data)
	} else {
		s.send_text(m.text())
	}
}

fn fuzz_up(h &http1.WsHandler) http1.Handler {
	return fn [h] (mut c http1.Ctx) {
		c.ws_upgrade(h)
	}
}

// fuzz_worker serves /ws (1 MiB messages) and /small (100 bytes), both echoing.
fn fuzz_worker() &Worker {
	mut r := &router.Router{}
	r.add(.get, '/ws', [fuzz_up(&http1.WsHandler{ on_message: fuzz_echo })]) or { panic(err) }
	r.add(.get, '/small', [
		fuzz_up(&http1.WsHandler{ on_message: fuzz_echo, max_message: 100 }),
	]) or { panic(err) }
	return new_worker(r, Options{ send_date: false }, 0)
}

fn fuzz_feed(mut w Worker, mut c Conn, b []u8) {
	unsafe { c.io.rbuf.push_many(b.data, b.len) }
	for {
		before := c.io.rbuf.len
		w.process(mut c)
		if c.close_after || c.io.rbuf.len == 0 || c.io.rbuf.len == before {
			break
		}
	}
}

fn fuzz_upgrade_request(path string) []u8 {
	return 'GET ${path} HTTP/1.1\r\nHost: x\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\r\n'.bytes()
}

// upgrade resets c and consumes the 101 response.
fn upgrade(mut w Worker, mut c Conn, request []u8) {
	c.reset(3)
	fuzz_feed(mut w, mut c, request)
	assert !isnil(c.ws) && response_view(c).starts_with('HTTP/1.1 101 ')
	unsafe {
		c.io.wbuf.len = 0
	}
}

const fuzz_mask = [u8(0x5a), 0x01, 0xc3, 0x7e]

// Return the end offset so a seed can span several frames.
fn append_fuzz_frame(mut out []u8, op u8, fin bool, payload string) int {
	n := payload.len
	out << u8((if fin { 0x80 } else { 0 }) | op)
	if n < 126 {
		out << u8(0x80 | n)
	} else if n < 65536 {
		out << u8(0x80 | 126)
		out << u8(n >> 8)
		out << u8(n)
	} else {
		out << u8(0x80 | 127)
		for i in 0 .. 8 {
			out << u8(u64(n) >> (56 - 8 * i))
		}
	}
	out << fuzz_mask
	for i, b in payload {
		out << b ^ fuzz_mask[i & 3]
	}
	return out.len
}

// frame_size is the length of the frame at the start of b, 0 when its header is not
// all there yet. It trusts the length field and checks nothing else.
fn frame_size(b []u8) u64 {
	if b.len < 2 {
		return 0
	}
	n := u64(b[1] & 0x7f)
	if n < 126 {
		return if b.len < 6 { u64(0) } else { 6 + n }
	}
	if n == 126 {
		return if b.len < 8 { u64(0) } else { 8 + (u64(b[2]) << 8 | u64(b[3])) }
	}
	if b.len < 14 {
		return 0
	}
	mut m := u64(0)
	for i in 2 .. 10 {
		m = m << 8 | u64(b[i])
	}
	return 14 + m
}

// Check each server frame in place. A closing connection must end with exactly one Close.
fn check_server_frames(c &Conn, input []u8) {
	b := c.io.wbuf
	mut closes := 0
	mut close_start := 0
	mut close_end := 0
	mut i := 0
	for i < b.len {
		assert b.len - i >= 2, b.hex()
		assert b[i + 1] & 0x80 == 0, 'server frames are not masked'
		mut n := u64(b[i + 1] & 0x7f)
		mut h := 2
		if n == 126 {
			assert b.len - i >= 4
			n = u64(b[i + 2]) << 8 | u64(b[i + 3])
			h = 4
		} else if n == 127 {
			assert b.len - i >= 10
			n = 0
			for k in 2 .. 10 {
				n = n << 8 | u64(b[i + k])
			}
			h = 10
		}
		assert u64(b.len - i - h) >= n, 'truncated server frame'
		op := b[i] & 0x0f
		i += h
		if !c.close_after {
			assert op in [http1.ws_text, http1.ws_binary, http1.ws_pong], input.hex()
		} else if op == http1.ws_close {
			closes++
			close_start = i
			close_end = i + int(n)
		}
		i += int(n)
	}
	if c.close_after {
		assert closes == 1 && close_end == b.len, input.hex()
		if close_end - close_start >= 2 {
			code := int(u16(b[close_start]) << 8 | u16(b[close_start + 1]))
			assert code == c.live.ws_code, input.hex()
			assert http1.ws_valid_close_code(code), input.hex()
		}
	}
}

const ws_fuzz_tokens = [[u8(0x81)], [u8(0x82)], [u8(0x80)], [u8(0x01)], [u8(0x88)], [u8(0x89)],
	[u8(0x8a)], [u8(0x7e)], [u8(0x7f)], [u8(0xfe)], [u8(0xff)], [u8(0x00)], [u8(0xc3), 0x28],
	[u8(0xed), 0xa0, 0x80], [u8(0xf4), 0x90, 0x80, 0x80], [u8(0x03), 0xe8], [u8(0x03), 0xed],
	[u8(0xff), 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]]

fn ws_fuzz_seeds() [][]u8 {
	mut data := []u8{cap: 320}
	mut ends := []int{cap: 9}
	ends << append_fuzz_frame(mut data, http1.ws_text, true, 'hello')
	ends << append_fuzz_frame(mut data, http1.ws_binary, true, '\x00\x01\x02\xff')
	ends << append_fuzz_frame(mut data, http1.ws_text, true, 'caf\xc3\xa9 \xf0\x9f\x98\x80')
	ends << append_fuzz_frame(mut data, http1.ws_text, true, 'a'.repeat(200))
	append_fuzz_frame(mut data, http1.ws_text, false, 'hel')
	append_fuzz_frame(mut data, http1.ws_ping, true, 'p')
	ends << append_fuzz_frame(mut data, 0, true, 'lo')
	ends << append_fuzz_frame(mut data, http1.ws_ping, true, 'ping')
	ends << append_fuzz_frame(mut data, http1.ws_pong, true, '')
	ends << append_fuzz_frame(mut data, http1.ws_close, true, '\x03\xe8ok')
	append_fuzz_frame(mut data, http1.ws_text, true, 'a')
	ends << append_fuzz_frame(mut data, http1.ws_binary, true, 'b')
	// Take the read-only slices after the buffer has finished growing.
	mut seeds := [][]u8{cap: ends.len}
	mut start := 0
	for end in ends {
		seeds << data[start..end]
		start = end
	}
	return seeds
}

fn ws_mutate(mut out []u8) {
	pos := if out.len == 0 { 0 } else { rand.intn(out.len) or { 0 } }
	op := rand.intn(6) or { 0 }
	match op {
		0 {
			if out.len > 0 {
				out[pos] = u8(rand.intn(256) or { 0 })
			}
		}
		1 {
			if out.len > 0 {
				out[pos] ^= u8(1) << u8(rand.intn(8) or { 0 })
			}
		}
		2 {
			if out.len > 0 {
				out.delete(pos)
			}
		}
		3 {
			// a local, not inline: see mutate in http1/fuzz_test.v
			tok := ws_fuzz_tokens[rand.intn(ws_fuzz_tokens.len) or { 0 }]
			out.insert(pos, tok)
		}
		4 {
			end := pos + (rand.intn(16) or { 0 })
			out.delete_many(pos, if end < out.len { end - pos } else { out.len - pos })
		}
		else {
			out.trim(pos)
		}
	}
}

// Invariants: no panic; the server writes only whole, unmasked frames; a connection
// it fails gets one Close with the code it reports; and while it stays open, what is
// left in rbuf is never a whole frame it should have handled.
fn test_fuzz_ws_frames() {
	iters := os.getenv_opt('VILTRUM_FUZZ_ITERS') or { '20000' }.int()
	rand.seed([u32(0x5eed), 0x4])
	seeds := ws_fuzz_seeds()
	requests := [fuzz_upgrade_request('/ws'), fuzz_upgrade_request('/small')]!
	mut b := []u8{cap: 256}
	mut w := fuzz_worker()
	mut c := new_conn()
	for _ in 0 .. iters {
		b.clear()
		b << seeds[rand.intn(seeds.len) or { 0 }]
		for _ in 0 .. 1 + (rand.intn(4) or { 0 }) {
			ws_mutate(mut b)
		}
		upgrade(mut w, mut c, requests[rand.intn(2) or { 0 }])
		mut at := 0
		for at < b.len && !c.close_after {
			step := 1 + (rand.intn(b.len - at) or { 0 })
			fuzz_feed(mut w, mut c, http1.view(b, at, step))
			at += step
		}
		check_server_frames(c, b)
		if !c.close_after {
			size := frame_size(c.io.rbuf)
			assert size == 0 || size > u64(c.io.rbuf.len), b.hex()
		}
		w.ws_end(mut c)
	}
}

// Mutation fuzzer for HTTP/1.1 requests as they reach a connection: pipelined, with
// Content-Length and chunked bodies, cut into reads at any byte.

const h1_fuzz_seeds = [
	'GET /a?x=1&y=%20 HTTP/1.1\r\nHost: x\r\n\r\n',
	'POST /echo HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\n\r\nhello',
	'POST /echo HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhello\r\n3;a=b\r\nabc\r\n0\r\n\r\n',
	'POST /echo HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\nA;n="q\\"s"\r\n0123456789\r\n0\r\nX-T: v\r\n\r\n',
	'POST /echo HTTP/1.1\r\nHost: x\r\nExpect: 100-continue\r\nContent-Length: 2\r\n\r\nok',
	'HEAD /a HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n',
	'GET /a HTTP/1.0\r\nConnection: keep-alive\r\n\r\n',
]

const h1_fuzz_tokens = '\r\n|\r|\n|\r\n\r\n| |\t|:|;|=|"|\\|\x00|\xff|0\r\n\r\n|0|f|ffffffff|100000000|-1|+5|0x5|%|/../'.split('|')

const h1_fuzz_lines = ['Content-Length: 3\r\n', 'Transfer-Encoding: chunked\r\n', 'HTTP/1.1',
	'Transfer-Encoding: gzip\r\n', 'Connection: close\r\n', 'Expect: 100-continue\r\n']

fn h1_fuzz_worker() &Worker {
	mut r := &router.Router{}
	r.add(.get, '/a', [
		fn (mut c http1.Ctx) {
			c.text(200, c.query_param('x') or { '-' })
		},
	]) or { panic(err) }
	r.add(.post, '/echo', [
		fn (mut c http1.Ctx) {
			c.bytes(200, 'text/plain', c.body())
		},
	]) or { panic(err) }
	return new_worker(r, Options{
		send_date: false
		limits:    http1.Limits{
			max_body_bytes: 64
		}
	}, 0)
}

fn h1_mutate(b []u8) []u8 {
	mut out := b.clone()
	pos := rand.intn(out.len + 1) or { 0 }
	op := rand.intn(5) or { 0 }
	match op {
		0 {
			if pos < out.len {
				out[pos] = u8(rand.intn(256) or { 0 })
			}
		}
		1 {
			if pos < out.len {
				out.delete(pos)
			}
		}
		2, 3 {
			// a local, not inline: see mutate in http1/fuzz_test.v
			from := if op == 2 { h1_fuzz_tokens } else { h1_fuzz_lines }
			tok := from[rand.intn(from.len) or { 0 }].bytes()
			out.insert(pos, tok)
		}
		else {
			end := pos + (rand.intn(16) or { 0 })
			out = out[..pos].clone()
			out << b[if end < b.len { end } else { b.len }..]
		}
	}

	return out
}

// h1_answers feeds b to a fresh connection in the reads that end at cuts and returns what
// it wrote, whether it closes, and what it still holds.
fn h1_answers(mut w Worker, mut c Conn, b []u8, cuts []int) (string, bool, string) {
	c.reset(3)
	mut at := 0
	for cut in cuts {
		unsafe { c.io.rbuf.push_many(&u8(b.data) + at, cut - at) }
		at = cut
		for {
			before := c.io.rbuf.len
			w.process(mut c)
			if c.close_after || c.io.rbuf.len == 0 || c.io.rbuf.len == before {
				break
			}
		}
		if c.close_after {
			break
		}
	}
	return c.io.wbuf.bytestr(), c.close_after, if c.close_after {
		''
	} else {
		c.io.rbuf.bytestr()
	}
}

// h1_known is out without the interim answer, which goes out only when the body is not in
// the same read, and without the words of a refusal: a head whole in one read may be
// refused for its first fault, one in pieces for the fault that shows first.
fn h1_known(out string) string {
	s := out.replace('HTTP/1.1 100 Continue\r\n\r\n', '')
	last := s.last_index('HTTP/1.1 ') or { return s }
	return if s[last + 9..].starts_with('4') { s[..last + 12] } else { s }
}

// Invariants: no panic, and where the reads fall changes nothing: the same answers, the
// same bytes left over, the connection closed or kept alike.
fn test_fuzz_requests_in_pieces() {
	iters := os.getenv_opt('VILTRUM_FUZZ_ITERS') or { '20000' }.int()
	rand.seed([u32(0x5eed), 0x6])
	mut w := h1_fuzz_worker()
	mut c := new_conn()
	mut served := 0
	for _ in 0 .. iters {
		mut b := []u8{}
		for _ in 0 .. 1 + (rand.intn(3) or { 0 }) {
			b << h1_fuzz_seeds[rand.intn(h1_fuzz_seeds.len) or { 0 }].bytes()
		}
		for _ in 0 .. rand.intn(4) or { 0 } {
			b = h1_mutate(b)
		}
		if b.len == 0 {
			continue
		}
		out, closed, left := h1_answers(mut w, mut c, b, [b.len])
		mut cuts := []int{}
		mut at := 0
		small := rand.intn(2) or { 0 } == 0
		for at < b.len {
			at += 1 + (rand.intn(if small { 3 } else { b.len }) or { 0 })
			cuts << if at < b.len { at } else { b.len }
		}
		out2, closed2, left2 := h1_answers(mut w, mut c, b, cuts)
		assert h1_known(out2) == h1_known(out), '${b.bytestr()} ${cuts}'
		assert closed2 == closed && left2 == left, '${b.bytestr()} ${cuts}'
		served += int(out.contains(' 200 OK'))
	}
	assert served > iters / 4
}

fn test_ws_close_reason_utf8_boundary() {
	for suffix in ['é', '€', '😀'] {
		for split in 0 .. suffix.len + 1 {
			prefix := 'a'.repeat(123 - split)
			mut out := []u8{}
			http1.ws_close_frame(mut out, 1000, prefix + suffix + 'x')
			frame := single_sframe(out)
			assert frame.op == http1.ws_close
			assert frame.data[..2] == [u8(3), 232]
			expected := if split == suffix.len { prefix + suffix } else { prefix }
			assert frame.text()[2..] == expected
		}
	}
}
