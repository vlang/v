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

fn run(mut w Worker, mut c Conn, req []u8) {
	unsafe {
		c.rbuf.len = 0
		c.wbuf.len = 0
		c.rbuf.push_many(req.data, req.len)
	}
	c.close_after = false
	c.frame.reset()
	w.process(mut c)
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
	mut w := new_worker(make_router(), Options{ send_date: false }, 0)
	mut c := new_conn()
	run(mut w, mut c, shapes['get'].bytes())
	assert c.wbuf.bytestr() == 'HTTP/1.1 200 OK\r\nContent-Type: text/plain; charset=utf-8\r\nContent-Length: 2\r\n\r\n55'
	run(mut w, mut c, shapes['get_escaped'].bytes())
	assert c.wbuf.bytestr().ends_with('\r\n\r\n55')
	run(mut w, mut c, shapes['post_cl'].bytes())
	assert c.wbuf.bytestr().ends_with('\r\n\r\n75')
	run(mut w, mut c, shapes['post_chunked'].bytes())
	assert c.wbuf.bytestr().ends_with('\r\n\r\n75')
	run(mut w, mut c, shapes['pipelined'].bytes())
	assert c.wbuf.bytestr().count('\r\n\r\nok') == 16
	run(mut w, mut c, shapes['json'].bytes())
	assert c.wbuf.bytestr().contains('"count":10}')
	run(mut w, mut c, shapes['json_gzip'].bytes())
	assert c.wbuf.bytestr().contains('Content-Encoding: gzip\r\n')
	assert c.rbuf.len == 0 && !c.close_after
}

// The acceptance gate of the whole rewrite: once buffers have grown to their working
// size, serving a request allocates nothing on the GC heap.
fn test_hot_path_allocates_nothing() {
	mut w := new_worker(make_router(), Options{}, 0)
	mut c := new_conn()
	for name, raw in shapes {
		req := raw.bytes()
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
	mut w := new_worker(make_router(), Options{ send_date: false }, 0)
	mut c := new_conn()
	run(mut w, mut c,
		'GET /silent HTTP/1.1\r\nHost: x\r\n\r\nGET /pipeline HTTP/1.1\r\nHost: x\r\n\r\n'.bytes())
	s := c.wbuf.bytestr()
	assert s.starts_with('HTTP/1.1 500 Internal Server Error\r\n')
	assert s.contains('Connection: close\r\n') && s.count('HTTP/1.1') == 1
	assert c.close_after
}

fn test_bad_request_mid_pipeline() {
	mut w := new_worker(make_router(), Options{ send_date: false }, 0)
	mut c := new_conn()
	ok := 'GET /pipeline HTTP/1.1\r\nHost: x\r\n\r\n'
	run(mut w, mut c, (ok + ok + 'GET /pipeline HTTP/1.1\r\nHost : x\r\n\r\n' + ok).bytes())
	s := c.wbuf.bytestr()
	assert s.count('\r\n\r\nok') == 2
	assert s.contains('HTTP/1.1 400 Bad Request\r\n') && s.ends_with('bad header name')
	assert c.close_after && c.rbuf.len == 0
}

fn test_expect_continue_and_partial_requests() {
	mut w := new_worker(make_router(), Options{ send_date: false }, 0)
	mut c := new_conn()
	run(mut w, mut c,
		'POST /baseline11?a=1&b=2 HTTP/1.1\r\nHost: x\r\nExpect: 100-continue\r\nContent-Length: 2\r\n\r\n'.bytes())
	assert c.wbuf.bytestr() == 'HTTP/1.1 100 Continue\r\n\r\n'
	assert c.reading && c.rbuf.len > 0
	unsafe {
		c.wbuf.len = 0
	}
	c.rbuf << '20'.bytes()
	w.process(mut c)
	assert c.wbuf.bytestr().ends_with('\r\n\r\n23')
	assert !c.reading && c.rbuf.len == 0
}

fn test_no_continue_for_http10() {
	mut w := new_worker(make_router(), Options{ send_date: false }, 0)
	mut c := new_conn()
	run(mut w, mut c,
		'POST /baseline11?a=1&b=2 HTTP/1.0\r\nHost: x\r\nExpect: 100-continue\r\nContent-Length: 2\r\n\r\n'.bytes())
	assert !c.wbuf.bytestr().contains('100 Continue')
	c.rbuf << '20'.bytes()
	w.process(mut c)
	assert c.wbuf.bytestr().ends_with('\r\n\r\n23') && !c.wbuf.bytestr().contains('100 Continue')
}

fn test_empty_lines_before_a_request_are_ignored() {
	mut w := new_worker(make_router(), Options{ send_date: false }, 0)
	mut c := new_conn()
	ok := 'GET /pipeline HTTP/1.1\r\nHost: x\r\n\r\n'
	// a CRLF after a POST body, and two before the next request
	post := 'POST /baseline11?a=1&b=2 HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\n\r\n20'
	run(mut w, mut c, (post + '\r\n\r\n\r\n' + ok).bytes())
	s := c.wbuf.bytestr()
	assert s.count('HTTP/1.1 200 OK') == 2 && s.contains('\r\n\r\n23') && s.ends_with('\r\n\r\nok')
	assert c.rbuf.len == 0 && !c.reading && !c.close_after
	// only empty lines buffered: nothing to answer, nothing partial
	run(mut w, mut c, '\r\n\r\n'.bytes())
	assert c.wbuf.len == 0 && c.rbuf.len == 0 && !c.reading
	// a CR waits for its LF
	run(mut w, mut c, '\r'.bytes())
	assert c.wbuf.len == 0 && c.reading
	c.rbuf << ('\n' + ok).bytes()
	w.process(mut c)
	assert c.wbuf.bytestr().ends_with('\r\n\r\nok') && c.rbuf.len == 0
	// an HTTP/1.0 request behind an empty line still gets no 100 Continue
	run(mut w, mut c,
		'\r\nPOST /baseline11?a=1&b=2 HTTP/1.0\r\nHost: x\r\nExpect: 100-continue\r\nContent-Length: 2\r\n\r\n'.bytes())
	assert c.wbuf.len == 0
}

fn test_misses_and_missing_host() {
	mut w := new_worker(make_router(), Options{ send_date: false }, 0)
	mut c := new_conn()
	run(mut w, mut c, 'GET /nope HTTP/1.1\r\nHost: x\r\n\r\n'.bytes())
	assert c.wbuf.bytestr().starts_with('HTTP/1.1 404 Not Found\r\n')
	run(mut w, mut c, 'DELETE /pipeline HTTP/1.1\r\nHost: x\r\n\r\n'.bytes())
	assert c.wbuf.bytestr().starts_with('HTTP/1.1 405 Method Not Allowed\r\n')
	run(mut w, mut c, 'GET /pipeline HTTP/1.1\r\n\r\n'.bytes())
	assert c.wbuf.bytestr().starts_with('HTTP/1.1 400 Bad Request\r\n') && c.close_after
	run(mut w, mut c, 'GET /pipeline HTTP/1.0\r\n\r\n'.bytes())
	assert c.wbuf.bytestr().ends_with('ok') && c.close_after
}

fn test_pipelining_pauses_at_max_pending() {
	mut w := new_worker(make_router(), Options{
		send_date:   false
		max_pending: 200
	}, 0)
	mut c := new_conn()
	run(mut w, mut c, shapes['pipelined'].bytes())
	first := c.wbuf.bytestr().count('\r\n\r\nok')
	assert first > 0 && first < 16
	mut total := first
	for total < 16 {
		unsafe {
			c.wbuf.len = 0
		}
		w.process(mut c)
		total += c.wbuf.bytestr().count('\r\n\r\nok')
	}
	assert total == 16 && c.rbuf.len == 0
}

fn test_deferred_response_keeps_pipeline_order() {
	mut w := new_worker(make_router(), Options{ send_date: false }, 0)
	mut c := new_conn()
	run(mut w, mut c,
		'GET /delay/5 HTTP/1.1\r\nHost: x\r\n\r\nGET /pipeline HTTP/1.1\r\nHost: x\r\n\r\n'.bytes())
	assert c.waiting && c.wbuf.len == 0 && c.rbuf.len > 0 && !c.close_after
	assert w.timers.a.len == 1 && w.timers.a[0].fd == c.fd && w.timers.a[0].gen == c.gen
	w.resume(mut c)
	w.process(mut c)
	assert c.wbuf.bytestr() ==
		'HTTP/1.1 200 OK\r\nContent-Type: text/plain; charset=utf-8\r\nContent-Length: 1\r\n\r\n5' +
			'HTTP/1.1 200 OK\r\nContent-Type: text/plain; charset=utf-8\r\nContent-Length: 2\r\n\r\nok'
	assert !c.waiting && c.rbuf.len == 0
}

// Connection: close holds until the deferred response is written, then applies.
fn test_deferred_response_with_close() {
	mut w := new_worker(make_router(), Options{ send_date: false }, 0)
	mut c := new_conn()
	run(mut w, mut c, 'GET /rdelay/7 HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n'.bytes())
	assert c.waiting && !c.close_after
	w.resume(mut c)
	s := c.wbuf.bytestr()
	assert s.contains('Connection: close\r\n') && s.ends_with('\r\n\r\n7') && c.close_after
}

fn test_deferred_zero_answers_at_once() {
	mut w := new_worker(make_router(), Options{ send_date: false }, 0)
	mut c := new_conn()
	run(mut w, mut c, 'GET /delay/0 HTTP/1.1\r\nHost: x\r\n\r\n'.bytes())
	assert !c.waiting && c.wbuf.bytestr().ends_with('\r\n\r\n0') && w.timers.a.len == 0
}

fn test_deferred_response_allocates_nothing() {
	mut w := new_worker(make_router(), Options{}, 0)
	mut c := new_conn()
	req := 'GET /delay/10 HTTP/1.1\r\nHost: x\r\n\r\n'.bytes()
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
	mut r := &router.Router{}
	r.add(.get, '/s/*filepath', [
		http1.Handler(fn [dir] (mut c http1.Ctx) {
			c.static_file(dir, c.param('filepath') or { '' })
		}),
	]) or { panic(err) }
	mut w := new_worker(r, Options{}, 0)
	mut c := new_conn()
	run(mut w, mut c, 'GET /s/a.css HTTP/1.1\r\nHost: x\r\n\r\n'.bytes())
	etag := c.wbuf.bytestr().all_after('ETag: ').all_before('\r\n')
	reqs := {
		'small': 'GET /s/a.css HTTP/1.1\r\nHost: x\r\n\r\n'
		'304':   'GET /s/a.css HTTP/1.1\r\nHost: x\r\nIf-None-Match: ${etag}\r\n\r\n'
		'range': 'GET /s/a.css HTTP/1.1\r\nHost: x\r\nRange: bytes=10-19\r\n\r\n'
		'index': 'GET /s/sub/ HTTP/1.1\r\nHost: x\r\n\r\n'
		'big':   'GET /s/big.bin HTTP/1.1\r\nHost: x\r\n\r\n'
		'404':   'GET /s/missing.txt HTTP/1.1\r\nHost: x\r\n\r\n'
	}
	for name, raw in reqs {
		req := raw.bytes()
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
	run(mut w, mut c, reqs['304'].bytes())
	assert c.wbuf.bytestr().starts_with('HTTP/1.1 304 ')
	run(mut w, mut c, reqs['big'].bytes())
	assert c.file_fd >= 0 && c.file_left == http1.file_inline_max + 1
	c.end_file()
}

// serve_lent is one event as the event loop handles it: buffers lent, the request
// read and served, its response written out, the empty buffers taken back.
fn serve_lent(mut w Worker, mut c Conn, req []u8) string {
	w.lend(mut c)
	unsafe { c.rbuf.push_many(req.data, req.len) }
	w.process(mut c)
	out := c.wbuf.bytestr()
	unsafe {
		c.wbuf.len = 0
	}
	w.settle(mut c)
	return out
}

// A connection holds buffers only while something is in them: once its request is
// answered and out it holds none, and the next event borrows them back.
fn test_quiet_connection_holds_no_buffers() {
	mut w := new_worker(make_router(), Options{ send_date: false }, 0)
	mut c := &Conn{}
	assert c.rbuf.cap == 0 && c.wbuf.cap == 0
	out := serve_lent(mut w, mut c, shapes['get'].bytes())
	assert out.ends_with('\r\n\r\n55')
	assert c.rbuf.cap == 0 && c.wbuf.cap == 0 && w.rpool.n == 1 && w.wpool.n == 1
	// a request cut short keeps its read buffer until the rest comes; the write buffer,
	// empty, goes back
	req := shapes['get'].bytes()
	assert serve_lent(mut w, mut c, req[..10]) == ''
	assert c.rbuf.len == 10 && c.rbuf.cap > 0 && c.wbuf.cap == 0 && w.rpool.n == 0
	assert serve_lent(mut w, mut c, req[10..]).ends_with('\r\n\r\n55')
	assert c.rbuf.cap == 0 && w.rpool.n == 1
	// output the socket has not taken keeps the write buffer
	w.lend(mut c)
	unsafe { c.rbuf.push_many(req.data, req.len) }
	w.process(mut c)
	c.out_armed = true
	w.settle(mut c)
	assert c.wbuf.len > 0 && c.wbuf.cap > 0 && c.rbuf.cap == 0
	// a buffer one response grew past what is worth keeping is not pooled
	c.out_armed = false
	unsafe { c.wbuf.grow_cap(shrink_wbuf_above) }
	unsafe {
		c.wbuf.len = 0
	}
	pooled := w.wpool.n
	w.settle(mut c)
	assert c.wbuf.cap == 0 && w.wpool.n == pooled && w.bpool.n == 0
	// one it grew less is kept apart, a limited number of them, for lend_big
	assert !c.big_out
	for i in 0 .. big_pool_max + 2 {
		c = &Conn{}
		w.lend(mut c)
		unsafe { c.wbuf.grow_cap(4 * write_buf_size) }
		w.settle(mut c)
		assert c.wbuf.cap == 0
		want := if i < big_pool_max { i + 1 } else { big_pool_max }
		assert w.bpool.n == want
	}
	// a connection whose responses grew wbuf gets a grown one the next time
	assert c.big_out
	w.lend(mut c)
	assert c.wbuf.cap > write_buf_size && w.bpool.n == big_pool_max - 1
	w.settle(mut c)
	assert w.bpool.n == big_pool_max
	// any other gets a small one, which lend_big swaps for a grown one
	mut d := &Conn{}
	w.lend(mut d)
	assert d.wbuf.cap == write_buf_size
	small := w.wpool.n
	w.lend_big(mut d)
	assert d.wbuf.cap > write_buf_size && w.bpool.n == big_pool_max - 1 && w.wpool.n == small + 1
	// and with no grown one left, a small one
	for w.bpool.n > 0 {
		_ = w.bpool.take(0)
	}
	w.lend(mut c)
	assert c.wbuf.cap == write_buf_size
}

// Many quiet connections share a few buffers: served one after another, they never
// hold more than one pair between them.
fn test_quiet_connections_share_the_pool() {
	mut w := new_worker(make_router(), Options{ send_date: false }, 0)
	mut conns := []&Conn{}
	for _ in 0 .. 100 {
		conns << &Conn{}
	}
	for _ in 0 .. 3 {
		for mut c in conns {
			assert serve_lent(mut w, mut c, shapes['pipelined'].bytes()).count('\r\n\r\nok') == 16
		}
	}
	assert w.rpool.n == 1 && w.wpool.n == 1
	assert conns.all(it.rbuf.cap == 0 && it.wbuf.cap == 0)
}

// Lending and taking back allocate nothing once the pools hold a buffer of each.
fn test_lent_buffers_allocate_nothing() {
	mut w := new_worker(make_router(), Options{}, 0)
	mut a := &Conn{}
	mut pair := [a, &Conn{}]
	for name, raw in shapes {
		req := raw.bytes()
		for _ in 0 .. 200 {
			serve_lent(mut w, mut a, req)
		}
		before := http1.allocated_bytes()
		for _ in 0 .. 5000 {
			for mut c in pair {
				w.lend(mut c)
				unsafe { c.rbuf.push_many(req.data, req.len) }
				w.process(mut c)
				unsafe {
					c.wbuf.len = 0
				}
				w.settle(mut c)
			}
		}
		assert http1.allocated_bytes() - before == 0, '${name} allocates'
	}
}

// Limits.max_headers is enforced: more fields than that answer 431 and close.
fn test_max_headers_limit() {
	mut w := new_worker(make_router(), Options{
		send_date: false
		limits:    http1.Limits{
			max_headers: 4
		}
	}, 0)
	mut c := new_conn()
	run(mut w, mut c, 'GET /pipeline HTTP/1.1\r\nHost: x\r\nA: 1\r\nB: 2\r\nC: 3\r\n\r\n'.bytes())
	assert c.wbuf.bytestr().ends_with('ok') && !c.close_after
	run(mut w, mut c,
		'GET /pipeline HTTP/1.1\r\nHost: x\r\nA: 1\r\nB: 2\r\nC: 3\r\nD: 4\r\n\r\n'.bytes())
	assert c.wbuf.bytestr().starts_with('HTTP/1.1 431 ') && c.close_after
}

// Streaming responses on the worker, driven through process and process_waiting like
// the HTTP/1.1 tests: requests in through c.rbuf, the stream out of c.wbuf.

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

fn stream_router() &router.Router {
	mut r := &router.Router{}
	r.add(.get, '/sse', [http1.Handler(h_sse)]) or { panic(err) }
	r.add(.get, '/gen', [http1.Handler(h_gen)]) or { panic(err) }
	r.add(.get, '/sub', [http1.Handler(h_sub)]) or { panic(err) }
	r.add(.get, '/p', [http1.Handler(h_plain)]) or { panic(err) }
	return r
}

fn stream_worker(opts Options) &Worker {
	return new_worker(stream_router(), Options{
		...opts
		send_date: false
	}, 0)
}

fn run_stream(mut w Worker, req string) &Conn {
	mut c := new_conn()
	c.rbuf << req.bytes()
	w.process_waiting(mut c)
	return c
}

fn body_after_head(c &Conn) string {
	s := c.wbuf.bytestr()
	return s[s.index('\r\n\r\n') or { panic(s) } + 4..]
}

// An SSE stream: its events as on_open and its timers write them, chunked, then the
// request pipelined behind it.
fn test_sse_stream_then_pipelined_request() {
	mut w := stream_worker(Options{})
	closed := counts.closed
	c := run_stream(mut w, 'GET /sse?n=2 HTTP/1.1\r\nHost: x\r\n\r\nGET /p HTTP/1.1\r\nHost: x\r\n\r\n')
	s := c.wbuf.bytestr()
	assert s.starts_with('HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n'), s
	assert s.contains('Transfer-Encoding: chunked\r\n')
	assert body_after_head(c).starts_with('1f\r\nid: 1\nevent: hello\ndata: /sse\n\n\r\n' +
		'15\r\nevent: tick\ndata: x\n\n\r\n'.repeat(2) + '0\r\n\r\nHTTP/1.1 200 OK\r\n')
	assert s.ends_with('\r\n\r\nafter')
	assert counts.closed == closed + 1 && isnil(c.st) && !c.close_after && c.rbuf.len == 0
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
	assert !d.wbuf.bytestr().contains('Transfer-Encoding')
}

// Connection: close waits for the end of the stream, then applies.
fn test_stream_with_connection_close() {
	mut w := stream_worker(Options{})
	mut c := new_conn()
	c.rbuf << 'GET /sse?n=1 HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n'.bytes()
	w.process(mut c)
	assert !isnil(c.st) && !c.close_after && !c.reading
	for !isnil(c.st) {
		w.st_run_inline(mut c)
	}
	assert c.close_after && c.wbuf.bytestr().ends_with('0\r\n\r\n')
	w.timers = Timers{}
}

// open_sub is a connection on fd 3 whose stream is subscribed to news.
fn open_sub(mut w Worker) (&Conn, []&Conn) {
	mut c := new_conn()
	c.reset(3)
	c.rbuf << 'GET /sub HTTP/1.1\r\nHost: x\r\n\r\n'.bytes()
	w.process(mut c)
	assert !isnil(c.st) && c.subs.len == 1
	unsafe {
		c.wbuf.len = 0
	}
	return c, [unsafe { &Conn(nil) }, unsafe { nil }, unsafe { nil }, c]
}

// Bytes sent to one stream and published to a topic reach it as chunks; what is for
// another stream, or for the topic's WebSocket subscribers, does not.
fn test_send_and_publish_reach_the_stream() {
	mut w := stream_worker(Options{})
	mut c, mut conns := open_sub(mut w)
	me := http1.StreamId{
		worker: 0
		fd:     3
		gen:    c.gen
		stream: c.st_serial
	}
	mut touched := []&Conn{}
	w.deliver(http1.stream_post('', me, http1.StreamId{}, c'one', 3), mut conns, mut touched)
	w.deliver(http1.stream_post('news', http1.StreamId{}, http1.StreamId{}, c'two', 3), mut conns, mut
		touched)
	w.deliver(http1.sse_post('news', http1.StreamId{}, http1.StreamId{}, '', 'e', 'three') or {
		panic('sse_post')
	}, mut conns, mut touched)
	stale := http1.StreamId{
		...me
		stream: me.stream + 1
	}
	w.deliver(http1.stream_post('', stale, http1.StreamId{}, c'no', 2), mut conns, mut touched)
	w.deliver(http1.ws_post('news', http1.WsId{}, http1.WsId{}, http1.ws_text, c'ws', 2), mut
		conns, mut touched)
	assert c.wbuf.bytestr() == '3\r\none\r\n3\r\ntwo\r\n16\r\nevent: e\ndata: three\n\n\r\n'
	assert touched.len == 1 && c.touched
	// the stream that ends leaves its topics
	w.st_end(mut c)
	assert c.subs.len == 0 && w.topics.len == 0 && isnil(c.st)
}

// A client that lets four times max_pending pile up unread is closed.
fn test_slow_stream_is_closed() {
	mut w := stream_worker(Options{ max_pending: 1000 })
	mut c, mut conns := open_sub(mut w)
	mut touched := []&Conn{}
	big := []u8{len: 1500}
	for _ in 0 .. 3 {
		w.deliver(http1.stream_post('news', http1.StreamId{}, http1.StreamId{}, big.data, big.len), mut
			conns, mut touched)
	}
	assert !c.close_after
	w.deliver(http1.stream_post('news', http1.StreamId{}, http1.StreamId{}, big.data, big.len), mut
		conns, mut touched)
	assert c.close_after
}

// A quiet SSE stream gets a comment once its handler's heartbeat passes.
fn test_heartbeat() {
	mut w := stream_worker(Options{})
	mut c, _ := open_sub(mut w)
	assert !w.st_heartbeat(mut c, c.st_last + 14000)
	assert w.st_heartbeat(mut c, c.st_last + 15000)
	assert c.wbuf.bytestr() == '4\r\n: \n\n\r\n'
	assert !w.st_heartbeat(mut c, c.st_last + 1000) // the comment counts as output
}

fn alloc_tick(mut s http1.Stream, arg u64) {
	s.event('tick', 'x')
	s.after(1, alloc_tick, arg)
}

// The zero-allocation gate, for streams: once warm, a timer's event and a send to the
// stream allocate nothing.
fn test_stream_allocates_nothing() {
	mut w := stream_worker(Options{})
	mut c, mut conns := open_sub(mut w)
	me := http1.StreamId{
		fd:     3
		gen:    c.gen
		stream: c.st_serial
	}
	post := http1.stream_post('', me, http1.StreamId{}, c'data: x\n\n', 9)
	mut touched := []&Conn{}
	w.timers.push_tick(0, 3, c.gen, c.st_serial, alloc_tick, 0)
	mut before := u64(0)
	for k in 0 .. 6000 {
		if k == 1000 {
			before = http1.allocated_bytes()
		}
		t := w.timers.pop()
		assert w.st_tick(mut c, t.stream, t.cb(), t.arg)
		w.deliver(post, mut conns, mut touched)
		touched.clear()
		c.touched = false
		unsafe {
			c.wbuf.len = 0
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

fn test_bind_execute_sync() {
	mut x := http1.Ctx.new()
	x.begin([]u8{})
	x.bind_int(7)
	x.bind_null()
	x.bind_str('ab')
	mut b := []u8{}
	pg_put_query(mut b, &x, 12)
	// Bind: portal "", statement "v12", no formats, 3 parameters, no result formats
	mut want := [u8(`B`), 0, 0, 0, 30, 0, `v`, `1`, `2`, 0, 0, 0, 0, 3]
	want << [u8(0), 0, 0, 1, `7`]
	want << [u8(0xff), 0xff, 0xff, 0xff]
	want << [u8(0), 0, 0, 2, `a`, `b`]
	want << [u8(0), 0]
	// Execute: portal "", every row; Sync
	want << [u8(`E`), 0, 0, 0, 9, 0, 0, 0, 0, 0]
	want << [u8(`S`), 0, 0, 0, 4]
	assert b == want
}

fn test_startup_message() {
	spec := new_postgres('postgres://bench:pw@127.0.0.1:5433/hello', PgOptions{}) or { panic(err) }
	assert spec.user == 'bench' && spec.password == 'pw' && spec.database == 'hello'
	assert spec.addr.port() or { 0 } == 5433
	mut b := []u8{}
	pg_put_startup(mut b, &spec)
	assert http1.pg_be32(b, 0) == b.len && http1.pg_be32(b, 4) == 196608
	assert b[8..].bytestr() == 'user\0bench\0database\0hello\0client_encoding\0UTF8\0\0'
	// the database defaults to the user's name
	spec2 := new_postgres('postgresql://ann@localhost', PgOptions{}) or { panic(err) }
	assert spec2.database == 'ann' && spec2.addr.port() or { 0 } == 5432
	if _ := new_postgres('mysql://a@b/c', PgOptions{}) {
		assert false
	}
	if _ := new_postgres('postgres://a@b/c?sslmode=require', PgOptions{}) {
		assert false
	}
	if _ := new_postgres('postgres://127.0.0.1/c', PgOptions{}) {
		assert false
	}
}

// RFC 7677's SCRAM-SHA-256 example: user "user", password "pencil".
fn test_scram_sha_256() {
	mut p := PgPool{
		spec: PgSpec{
			user:     'user'
			password: 'pencil'
		}
	}
	mut peer := PgPeer{
		bare: 'n=user,r=rOprNGfwEbeRWgbNEkqO'
	}
	server_first := 'r=rOprNGfwEbeRWgbNEkqO%hvYDpWUa2RaTCAfuxFIlj)hNlF\$k0,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=4096'
	final := peer.scram_final(mut p, server_first) or { panic(err) }
	assert final == 'c=biws,r=rOprNGfwEbeRWgbNEkqO%hvYDpWUa2RaTCAfuxFIlj)hNlF\$k0,p=dHzbZapWIk4jUhN+Ute9ytag9zjfMHgsqmmiz7AndVQ='
	// the server's proof
	mut body := [u8(0), 0, 0, 12]
	body << 'v=6rriTRBi23WpRR/wtup+mMhUZUn/dB5nLTJRsjl95G4='.bytes()
	assert !(peer.login(mut p, `R`, body) or { panic(err) })
	body[body.len - 2] = `5`
	if _ := peer.login(mut p, `R`, body) {
		assert false
	}
	// a nonce the server did not extend from ours
	if _ := peer.scram_final(mut p, 'r=other,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=4096') {
		assert false
	}
}

fn test_md5_password() {
	mut p := PgPool{
		spec: PgSpec{
			user:     'bench'
			password: 'pw'
		}
	}
	mut peer := PgPeer{}
	assert !(peer.login(mut p, `R`, [u8(0), 0, 0, 5, `s`, `a`, `l`, `t`]) or { panic(err) })
	// md5(md5("pwbench") + "salt"), as Postgres computes it
	assert peer.wbuf[0] == `p` && peer.wbuf[5..8].bytestr() == 'md5' && peer.wbuf.len == 5 + 35 + 1
	assert peer.login(mut p, `Z`, [u8(`I`)]) or { panic(err) }
	mut e := 'Mno such user'.bytes()
	e << [u8(0), 0]
	if _ := peer.login(mut p, `E`, e) {
		assert false
	}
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
}

fn test_new_upstream_refuses() {
	for url in ['https://127.0.0.1', '127.0.0.1:80', 'ftp://127.0.0.1', 'http://', 'http:///',
		'http://127.0.0.1/api', 'http://127.0.0.1?x=1', 'http://127.0.0.1#f', 'http://u@127.0.0.1',
		'http://127.0.0.1 x'] {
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
