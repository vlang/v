module engine

import encoding.binary
import os
import rand
import sync.stdatomic
import time
import viltrum.http1
import viltrum.http2
import viltrum.router

// HTTP/2 on the worker, driven through process like the HTTP/1.1 tests: frames in
// through c.io.rbuf, frames out of c.io.wbuf, decoded by a small client built on http2.

fn h2_sum(mut c http1.Ctx) {
	c.text_int(200, (c.query_int('a') or { 0 }) + (c.query_int('b') or { 0 }))
}

fn h2_echo(mut c http1.Ctx) {
	c.bytes(200, 'application/octet-stream', c.body())
}

fn h2_big(mut c http1.Ctx) {
	c.bytes(200, 'application/octet-stream', big_body)
}

// h2_tr answers as gRPC does: the status in a trailer field after the body
fn h2_tr(mut c http1.Ctx) {
	c.set_trailer('Grpc-Status', '0')
	c.set_trailer('grpc-message', 'ok')
	c.text(200, 'body')
}

fn h2_bigtr(mut c http1.Ctx) {
	c.set_trailer('grpc-status', '0')
	c.bytes(200, 'application/octet-stream', big_body)
}

struct SumRequest {
	a int
	b int
}

struct SumReply {
	result int
}

fn h2_grpc_sum(mut c http1.Ctx) {
	mut req := SumRequest{}
	if !c.grpc_read(mut req) {
		return
	}
	c.grpc_reply(SumReply{ result: req.a + req.b })
}

fn h2_headers_back(mut c http1.Ctx) {
	c.set_header('X-Cookie', c.header('cookie') or { '' })
	c.set_header('Set-Cookie', 'k=v')
	c.text(200, c.header('host') or { '' })
}

fn h2_file(mut c http1.Ctx) {
	c.file(h2_file_path, http1.FileOptions{})
}

fn h2_static(mut c http1.Ctx) {
	c.static_file(os.temp_dir(), 'viltrum_h2_static_test.bin')
}

// h2_defer_cb defers again arg more times, then answers
fn h2_defer_cb(mut c http1.Ctx, arg u64) {
	if arg > 0 {
		c.after(1, h2_defer_cb, arg - 1)
		return
	}
	c.text(200, 'late')
}

fn h2_defer(mut c http1.Ctx) {
	c.set_header('X-Dropped', 'set before after') // dropped, as on HTTP/1.1
	c.after(10, h2_defer_cb, u64(c.query_int('n') or { 0 }))
}

fn h2_status(mut c http1.Ctx) {
	c.text(int(c.param_int('n') or { 200 }), 'x')
}

struct H2Counts {
mut:
	closed int
}

const h2_counts = &H2Counts{}

fn h2_st_closed(mut s http1.Stream) {
	mut k := unsafe { h2_counts }
	k.closed++
}

// h2_tick sends an event, arg more times, then ends the stream
fn h2_tick(mut s http1.Stream, arg u64) {
	if arg == 0 {
		s.end()
		return
	}
	s.event('tick', 'x')
	s.after(1, h2_tick, arg - 1)
}

fn h2_sse_open(mut s http1.Stream, mut c http1.Ctx) {
	s.event_id('1', 'hello', c.path())
	s.after(5, h2_tick, u64(c.query_int('n') or { 2 }))
}

const h2_sse_h = &http1.StreamHandler{
	on_open:  h2_sse_open
	on_close: h2_st_closed
}

// h2_gen_drain writes a piece each time the last one is out, five in all
fn h2_gen_drain(mut s http1.Stream) {
	n := u64(s.data)
	if n == 5 {
		s.end()
		return
	}
	s.write_string('chunk')
	s.data = voidptr(n + 1)
}

const h2_gen_h = &http1.StreamHandler{
	on_drain: h2_gen_drain
	on_close: h2_st_closed
}

fn h2_sub_open(mut s http1.Stream, mut c http1.Ctx) {
	s.subscribe('news')
}

const h2_sub_h = &http1.StreamHandler{
	on_open:   h2_sub_open
	on_close:  h2_st_closed
	heartbeat: 15 * time.second
}

fn h2_now_open(mut s http1.Stream, mut c http1.Ctx) {
	s.write_string('all')
	s.end()
}

const h2_now_h = &http1.StreamHandler{
	on_open:  h2_now_open
	on_close: h2_st_closed
}

fn h2_sse(mut c http1.Ctx) {
	c.sse(h2_sse_h)
}

fn h2_gen(mut c http1.Ctx) {
	c.stream(200, 'text/plain', h2_gen_h)
}

fn h2_sub(mut c http1.Ctx) {
	c.sse(h2_sub_h)
}

fn h2_now(mut c http1.Ctx) {
	c.stream(200, 'text/plain', h2_now_h)
}

const big_body = []u8{len: 100000, init: u8(index * 7)}
const h2_file_path = os.join_path(os.temp_dir(), 'viltrum_h2_file_test.bin')

// Workers share the read-only routes and keep their own match state.
const shared_h2_router = h2_router()

fn h2_router() &router.Router {
	mut r := &router.Router{}
	r.add(.get, '/baseline2', [http1.Handler(h2_sum)]) or { panic(err) }
	r.add(.post, '/echo', [http1.Handler(h2_echo)]) or { panic(err) }
	r.add(.get, '/big', [http1.Handler(h2_big)]) or { panic(err) }
	r.add(.get, '/tr', [http1.Handler(h2_tr)]) or { panic(err) }
	r.add(.get, '/bigtr', [http1.Handler(h2_bigtr)]) or { panic(err) }
	r.add(.post, '/bench.Svc/GetSum', [http1.Handler(h2_grpc_sum)]) or { panic(err) }
	r.add(.get, '/headers', [http1.Handler(h2_headers_back)]) or { panic(err) }
	r.add(.get, '/file', [http1.Handler(h2_file)]) or { panic(err) }
	r.add(.get, '/static', [http1.Handler(h2_static)]) or { panic(err) }
	r.add(.get, '/defer', [http1.Handler(h2_defer)]) or { panic(err) }
	r.add(.get, '/status/:n', [http1.Handler(h2_status)]) or { panic(err) }
	r.add(.get, '/sse', [http1.Handler(h2_sse)]) or { panic(err) }
	r.add(.get, '/gen', [http1.Handler(h2_gen)]) or { panic(err) }
	r.add(.get, '/sub', [http1.Handler(h2_sub)]) or { panic(err) }
	r.add(.get, '/now', [http1.Handler(h2_now)]) or { panic(err) }
	r.add(.get, '/dir/*f', [http1.Handler(h2_dir_file)]) or { panic(err) }
	r.add(.get, '/built/*f', [http1.Handler(h2_dir_build), h2_dir_file]) or { panic(err) }
	r.add(.get, '/build', [http1.Handler(h2_dir_build)]) or { panic(err) }
	r.add(.get, '/later', [http1.Handler(h2_dir_later)]) or { panic(err) }
	r.add(.get, '/ticking', [http1.Handler(h2_dir_ticking)]) or { panic(err) }
	return r
}

struct Frame {
	typ     u8
	flags   u8
	stream  u32
	payload []u8
}

// payload_text borrows the frame payload from the captured output.
fn (f &Frame) payload_text() string {
	return http1.str_view(f.payload, 0, f.payload.len)
}

// Client is the test's side of a connection: its encoder and decoder.
struct Client {
mut:
	enc          &http2.Encoder = http2.new_encoder(http2.default_table_size)
	dec          &http2.Decoder = http2.new_decoder(http2.default_table_size)
	header_block []u8
}

// Reserve room for the first literal fields and about five HPACK bytes per
// stream when the same short request is repeated on one connection.
fn request_headers_capacity(streams int) int {
	return 16 + streams * (http2.frame_header_len + 5)
}

fn frame(typ u8, flags u8, stream u32, payload []u8) []u8 {
	mut out := []u8{cap: http2.frame_header_len + payload.len}
	append_frame(mut out, typ, flags, stream, payload)
	return out
}

fn append_frame(mut out []u8, typ u8, flags u8, stream u32, payload []u8) {
	http2.write_frame_header(mut out, payload.len, typ, flags, stream)
	out << payload
}

const closed_stream_window = [[u32(http2.settings_initial_window_size), 0]!]
const small_stream_window = [[u32(http2.settings_initial_window_size), 1000]!]

fn settings(params [][2]u32) []u8 {
	mut out := []u8{cap: http2.frame_header_len + 6 * params.len}
	append_settings(mut out, params)
	return out
}

fn append_settings(mut out []u8, params [][2]u32) {
	http2.write_frame_header(mut out, 6 * params.len, http2.frame_settings, 0, 0)
	for kv in params {
		out << u8(kv[0] >> 8)
		out << u8(kv[0])
		http2.put_u32(mut out, kv[1])
	}
}

fn window_update(stream u32, n u32) []u8 {
	mut out := []u8{cap: http2.frame_header_len + 4}
	append_window_update(mut out, stream, n)
	return out
}

fn append_window_update(mut out []u8, stream u32, n u32) {
	http2.write_frame_header(mut out, 4, http2.frame_window_update, 0, stream)
	http2.put_u32(mut out, n)
}

// encode_block encodes fields given as 'name: value' strings.
fn encode_block(mut enc http2.Encoder, mut out []u8, fields []string) {
	enc.begin(mut out)
	for f in fields {
		k := f.index(': ') or { panic(f) }
		// The encoder consumes both views before returning.
		enc.field(mut out, f.substr_unsafe(0, k), f.substr_unsafe(k + 2, f.len), .incremental)
	}
}

// block returns a separate buffer for tests that retain or modify it.
fn (mut cl Client) block(fields []string) []u8 {
	mut out := []u8{}
	encode_block(mut cl.enc, mut out, fields)
	return out
}

fn (mut cl Client) append_headers(mut out []u8, stream u32, fields []string) {
	cl.header_block.clear()
	encode_block(mut cl.enc, mut cl.header_block, fields)
	append_frame(mut out, http2.frame_headers, http2.flag_end_headers | http2.flag_end_stream, stream, cl.header_block)
}

fn (mut cl Client) get(stream u32, path string) []u8 {
	mut out := []u8{}
	cl.append_get(mut out, stream, path)
	return out
}

fn (mut cl Client) begin_request(method string, path string) {
	cl.header_block.clear()
	cl.enc.begin(mut cl.header_block)
	cl.enc.field(mut cl.header_block, ':method', method, .incremental)
	cl.enc.field(mut cl.header_block, ':scheme', 'http', .incremental)
	cl.enc.field(mut cl.header_block, ':path', path, .incremental)
	cl.enc.field(mut cl.header_block, ':authority', 'x', .incremental)
}

fn (mut cl Client) append_echo(mut out []u8, stream u32, length string) {
	cl.begin_request('POST', '/echo')
	if length != '' {
		cl.enc.field(mut cl.header_block, 'content-length', length, .incremental)
	}
	append_frame(mut out, http2.frame_headers, http2.flag_end_headers, stream, cl.header_block)
}

fn (mut cl Client) append_get(mut out []u8, stream u32, path string) {
	cl.begin_request('GET', path)
	out.ensure_cap(out.len + http2.frame_header_len + cl.header_block.len)
	append_frame(mut out, http2.frame_headers, http2.flag_end_headers | http2.flag_end_stream, stream, cl.header_block)
}

// For consecutive identical requests starting at index zero, the first block
// populates the HPACK table and the second is fully indexed. Only the stream ID
// changes after that. No other headers may be encoded between requests.
fn (mut cl Client) append_repeated_get(mut out []u8, index int, path string) u32 {
	id := u32(2 * index + 1)
	if index < 2 {
		cl.append_get(mut out, id, path)
	} else {
		append_frame(mut out, http2.frame_headers, http2.flag_end_headers | http2.flag_end_stream, id, cl.header_block)
	}
	return id
}

fn (mut cl Client) append_repeated_echo(mut out []u8, index int, length string) u32 {
	id := u32(2 * index + 1)
	if index < 2 {
		cl.append_echo(mut out, id, length)
	} else {
		append_frame(mut out, http2.frame_headers, http2.flag_end_headers, id, cl.header_block)
	}
	return id
}

fn literal_bytes(s string) []u8 {
	// The literals have static storage and the tests only read these bytes.
	return unsafe { s.str.vbytes(s.len) }
}

const preface_bytes = http2.preface.bytes()

// open is a fresh h2 connection: its preface and SETTINGS already read, our
// SETTINGS and its ACK taken off the output.
fn open(mut w Worker, params [][2]u32) &Conn {
	mut out := []u8{}
	mut fs := []Frame{}
	return open_into(mut w, params, mut out, mut fs)
}

fn open_into(mut w Worker, params [][2]u32, mut out []u8, mut fs []Frame) &Conn {
	mut c := new_conn()
	exchange_settings(mut w, mut c, params, mut out, mut fs)
	return c
}

fn exchange_settings(mut w Worker, mut c Conn, params [][2]u32, mut out []u8, mut fs []Frame) {
	c.h2_ok = true
	c.io.rbuf << preface_bytes
	append_settings(mut c.io.rbuf, params)
	process_pending(mut w, mut c)
	out.clear()
	take_into(mut w, mut c, mut out)
	parse_into(out, mut fs, false)
	assert fs.len >= 2 && fs[0].typ == http2.frame_settings && fs[0].flags == 0
	assert fs.any(it.typ == http2.frame_settings && it.flags == http2.flag_ack)
}

fn feed(mut w Worker, mut c Conn, b []u8) {
	c.io.rbuf << b
	process_pending(mut w, mut c)
}

fn (mut cl Client) feed_get(mut w Worker, mut c Conn, stream u32, path string) {
	cl.append_get(mut c.io.rbuf, stream, path)
	process_pending(mut w, mut c)
}

fn feed_headers(mut w Worker, mut c Conn, stream u32, block []u8) {
	append_frame(mut c.io.rbuf, http2.frame_headers, http2.flag_end_headers | http2.flag_end_stream, stream, block)
	process_pending(mut w, mut c)
}

fn feed_window_update(mut w Worker, mut c Conn, stream u32, increment u32) {
	append_window_update(mut c.io.rbuf, stream, increment)
	process_pending(mut w, mut c)
}

fn process_pending(mut w Worker, mut c Conn) {
	for {
		before := c.io.rbuf.len
		w.process(mut c)
		if c.io.rbuf.len == before || c.close_after {
			break
		}
	}
}

// take is the output so far, as a socket that takes everything would get it: what
// h2_pump stages once wbuf is out included.
fn take(mut w Worker, mut c Conn) []u8 {
	mut out := []u8{cap: c.io.wbuf.len}
	take_into(mut w, mut c, mut out)
	return out
}

fn take_into(mut w Worker, mut c Conn, mut out []u8) {
	for {
		out << c.io.wbuf
		c.io.wbuf.clear()
		if isnil(c.h2) || !w.h2_pump(mut c) {
			break
		}
	}
}

struct FrameBatch {
mut:
	data   []u8
	frames []Frame
}

// Reserve enough space for the SETTINGS exchange and short responses.
fn small_frame_batch() FrameBatch {
	return frame_batch_with_capacity(3, 96)
}

fn frame_batch_with_capacity(frame_count int, byte_count int) FrameBatch {
	return FrameBatch{
		data:   []u8{cap: byte_count}
		frames: []Frame{cap: frame_count}
	}
}

// open keeps the SETTINGS buffers for subsequent reads on this connection.
fn (mut batch FrameBatch) open(mut w Worker, params [][2]u32) &Conn {
	return open_into(mut w, params, mut batch.data, mut batch.frames)
}

// read reuses both buffers. Consume the frames and their payloads before the next read.
fn (mut batch FrameBatch) read(mut w Worker, mut c Conn) {
	batch.data.clear()
	take_into(mut w, mut c, mut batch.data)
	batch.parse_frames()
}

fn (mut batch FrameBatch) parse_frames() {
	// Slice a borrowed view so the payloads do not prevent reuse of the backing array.
	parse_into(http1.view(batch.data, 0, batch.data.len), mut batch.frames, true)
}

// read_final takes the connection's output without copying the first buffer.
// Consume the frames before reusing the batch.
fn (mut batch FrameBatch) read_final(mut w Worker, mut c Conn) {
	batch.data.clear()
	batch.data, c.io.wbuf = c.io.wbuf, batch.data
	take_into(mut w, mut c, mut batch.data)
	batch.parse_frames()
}

// Header-only checks skip payload slices so clearing b can reuse its storage.
fn parse_into(b []u8, mut fs []Frame, keep_payload bool) {
	fs.clear()
	mut p := 0
	for p + 9 <= b.len {
		fh := http2.read_frame_header(unsafe { &u8(b.data) + p })
		assert p + 9 + fh.length <= b.len, 'a frame cut short'
		fs << Frame{
			typ:     fh.typ
			flags:   fh.flags
			stream:  fh.stream
			payload: if keep_payload { b[p + 9..p + 9 + fh.length] } else { []u8{} }
		}
		p += 9 + fh.length
	}
	assert p == b.len
}

struct Response {
mut:
	status  string
	headers map[string]string
	body    []u8
	ended   bool
	reset   u32 = 0xffffffff
}

// body_text borrows the response body until more data is appended.
fn (r &Response) body_text() string {
	return http1.str_view(r.body, 0, r.body.len)
}

// responses decodes the frames per stream, in order.
fn (mut cl Client) responses(fs []Frame, opts ResponseOptions) map[u32]Response {
	mut r := map[u32]Response{}
	cl.collect_responses(fs, mut r, opts)
	return r
}

// response_summaries keeps only the status, end flag and reset code per stream.
fn (mut cl Client) response_summaries(fs []Frame) map[u32]Response {
	return cl.responses(fs, skip_headers: true, skip_body: true)
}

@[params]
struct ResponseOptions {
	skip_headers bool
	skip_body    bool
}

fn (mut cl Client) collect_responses(fs []Frame, mut r map[u32]Response, opts ResponseOptions) {
	mut out := []u8{}
	mut flds := http2.Fields{}
	for f in fs {
		if f.stream == 0 {
			continue
		}
		mut x := r[f.stream] or { Response{} }
		if f.typ == http2.frame_headers {
			out.clear()
			assert cl.dec.decode(f.payload, mut out, mut flds, 1 << 20) == http2.hpack_ok
			for k in 0 .. flds.n {
				h := flds.f[k]
				name := http1.str_view(out, h.name_off, h.name_len)
				if opts.skip_headers && name != ':status' {
					continue
				}
				value := out[h.value_off..h.value_off + h.value_len].bytestr()
				if name == ':status' {
					x.status = value
				} else {
					x.headers[name] = value
				}
			}
			x.ended = f.flags & http2.flag_end_stream != 0
		} else if f.typ == http2.frame_data {
			assert !x.ended, 'DATA after END_STREAM'
			if !opts.skip_body {
				x.body << f.payload
			}
			x.ended = f.flags & http2.flag_end_stream != 0
		} else if f.typ == http2.frame_rst_stream {
			x.reset = unsafe { http2.get_u32(&u8(f.payload.data)) }
		}
		r[f.stream] = x
	}
}

fn goaway_code(fs []Frame) i64 {
	for f in fs {
		if f.typ == http2.frame_goaway {
			return i64(unsafe { http2.get_u32(&u8(f.payload.data) + 4) })
		}
	}
	return -1
}

fn test_prior_knowledge_request() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := small_frame_batch()
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	cl.feed_get(mut w, mut c, 1, '/baseline2?a=13&b=42')
	batch.read_final(mut w, mut c)
	r := cl.responses(batch.frames)
	assert r[1].status == '200' && r[1].body_text() == '55' && r[1].ended
	assert r[1].headers['content-type'] == 'text/plain; charset=utf-8'
	assert r[1].headers['content-length'] == '2'
	assert 'connection' !in r[1].headers
	assert !c.close_after && c.io.rbuf.len == 0
}

// A repeated request is answered from the head h2_block remembered, and the same
// bytes after the table changed are decoded again: they now mean another request.
const repeated_get_fields = [':method: GET', ':scheme: http', ':path: /baseline2?a=1&b=1',
	':authority: x']

fn test_repeated_blocks_follow_the_table() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := frame_batch_with_capacity(4 * 2, 128)
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	first := cl.block(repeated_get_fields) // adds :path and :authority to both tables
	feed_headers(mut w, mut c, 1, first)
	again := cl.block(repeated_get_fields) // all indexed now: decoding it changes nothing
	assert again.len == 4
	for id in [u32(3), 5, 7]! {
		feed_headers(mut w, mut c, id, again)
	}
	batch.read(mut w, mut c)
	mut r := cl.responses(batch.frames, skip_headers: true)
	for id in [u32(1), 3, 5, 7]! {
		assert r[id].status == '200' && r[id].body_text() == '2', 'stream ${id}'
	}
	assert c.h2.memo_bn == again.len // streams 5 and 7 came from it
	// a new :path entry: the same four bytes now name it and :authority
	cl.feed_get(mut w, mut c, 9, '/baseline2?a=20&b=22')
	feed_headers(mut w, mut c, 11, again)
	batch.read(mut w, mut c)
	r = cl.responses(batch.frames, skip_headers: true)
	assert r[9].body_text() == '42'
	assert r[11].status == '200' && r[11].body_text() == '42'
}

// The remembered head is parsed once and kept on its connection: another connection's
// request in between leaves the worker's Ctx with that request's head, not this one's.
fn test_remembered_head_outlives_other_requests() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := FrameBatch{ frames: []Frame{cap: 3 * 2} }
	mut a := batch.open(mut w, [])
	mut b := batch.open(mut w, [])
	mut ca := Client{}
	mut cb := Client{}
	feed_headers(mut w, mut a, 1, ca.block(repeated_get_fields))
	again := ca.block(repeated_get_fields)
	feed_headers(mut w, mut a, 3, again)
	assert a.h2.memo_parsed
	cb.feed_get(mut w, mut b, 1, '/baseline2?a=20&b=22')
	feed_headers(mut w, mut a, 5, again)
	batch.read_final(mut w, mut a)
	ra := ca.responses(batch.frames, skip_headers: true)
	for id in [u32(1), 3, 5]! {
		assert ra[id].status == '200' && ra[id].body_text() == '2', 'stream ${id}'
	}
	batch.read_final(mut w, mut b)
	assert cb.responses(batch.frames, skip_headers: true)[1].body_text() == '42'
}

fn test_http1_on_an_h2_listener() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := FrameBatch{ frames: []Frame{cap: 1} }
	mut c := new_conn()
	c.h2_ok = true
	feed(mut w, mut c, literal_bytes('GET /baseline2?a=1&b=2 HTTP/1.1\r\nHost: x\r\n\r\n'))
	assert isnil(c.h2) && c.io.wbuf.bytestr().ends_with('\r\n\r\n3')
	// a preface that goes wrong after its first line is an HTTP/2 client refused
	mut c2 := new_conn()
	c2.h2_ok = true
	feed(mut w, mut c2, literal_bytes('PRI * HTTP/2.0\r\n\r\nXX\r\n\r\n'))
	batch.read_final(mut w, mut c2)
	assert goaway_code(batch.frames) == http2.err_protocol && c2.close_after
	// on an HTTP/2-only listener anything but the preface is refused the same way
	mut c3 := new_conn()
	c3.h2_ok = true
	c3.h2_only = true
	feed(mut w, mut c3, literal_bytes('INVALID CONNECTION PREFACE\r\n\r\n'))
	batch.read_final(mut w, mut c3)
	assert goaway_code(batch.frames) == http2.err_protocol && c3.close_after
}

fn test_many_streams_in_one_read() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := FrameBatch{ frames: []Frame{cap: 200} }
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	for i in 0 .. 100 {
		cl.append_get(mut c.io.rbuf, u32(2 * i + 1), '/baseline2?a=${i}&b=1')
	}
	process_pending(mut w, mut c)
	batch.read_final(mut w, mut c)
	r := cl.responses(batch.frames, skip_headers: true)
	assert r.len == 100
	for i in 0 .. 100 {
		assert r[u32(2 * i + 1)].body_text() == '${i + 1}'
	}
}

// The low byte of index * step repeats every 256 bytes.
fn patterned_body(size int, step int) []u8 {
	pattern := []u8{len: 256, init: u8(index * step)}
	mut body := pattern.repeat((size + pattern.len - 1) / pattern.len)
	body.trim(size)
	return body
}

fn test_body_across_frames_and_trailers() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := FrameBatch{ frames: []Frame{cap: 5} }
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	body := patterned_body(40000, 1)
	c.io.rbuf.ensure_cap(body.len)
	cl.append_echo(mut c.io.rbuf, 1, '40000')
	append_frame(mut c.io.rbuf, http2.frame_data, 0, 1, body[..15000])
	append_frame(mut c.io.rbuf, http2.frame_data, http2.flag_padded, 1, [u8(3), 0, 0, 0]) // all padding
	process_pending(mut w, mut c)
	assert c.reading
	// The padded DATA payload includes the pad length byte and four trailing zeros.
	middle := body[15000..30000]
	http2.write_frame_header(mut c.io.rbuf, 1 + middle.len + 4, http2.frame_data, http2.flag_padded, 1)
	c.io.rbuf << 4
	c.io.rbuf << middle
	http2.put_u32(mut c.io.rbuf, 0)
	append_frame(mut c.io.rbuf, http2.frame_data, 0, 1, body[30000..])
	// trailers end it
	cl.append_headers(mut c.io.rbuf, 1, ['x-trailer: t'])
	process_pending(mut w, mut c)
	batch.read_final(mut w, mut c)
	r := cl.responses(batch.frames, skip_headers: true)
	assert r[1].status == '200' && r[1].body == body
	assert !c.reading
}

fn test_content_length_must_match() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := small_frame_batch()
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	cl.append_echo(mut c.io.rbuf, 1, '5')
	append_frame(mut c.io.rbuf, http2.frame_data, http2.flag_end_stream, 1, literal_bytes('abc'))
	process_pending(mut w, mut c)
	batch.read(mut w, mut c)
	r := cl.response_summaries(batch.frames)
	assert r[1].reset == http2.err_protocol && r[1].status == ''
	// the connection goes on
	cl.feed_get(mut w, mut c, 3, '/baseline2?a=1&b=1')
	batch.read(mut w, mut c)
	assert cl.responses(batch.frames, skip_headers: true)[3].body_text() == '2'
}

// Uploader sends bodies the way a client must: within the windows the server gives.
struct Uploader {
mut:
	cl       Client
	conn_win i64 = http2.default_window
	init_win i64 = http2.default_window
	win      map[u32]i64
	resp     map[u32]Response
}

// apply takes the server's frames: its initial stream window, window updates and
// responses. True when a window grew.
fn (mut u Uploader) apply(fs []Frame) bool {
	mut grew := false
	for f in fs {
		if f.typ == http2.frame_settings && f.flags == 0 {
			for k := 0; k + 6 <= f.payload.len; k += 6 {
				if (int(f.payload[k]) << 8 | int(f.payload[k + 1])) == http2.settings_initial_window_size {
					u.init_win = i64(unsafe { http2.get_u32(&u8(f.payload.data) + k + 2) })
				}
			}
		} else if f.typ == http2.frame_window_update {
			inc := i64(unsafe { http2.get_u32(&u8(f.payload.data)) })
			if f.stream == 0 {
				u.conn_win += inc
			} else {
				u.win[f.stream] = (u.win[f.stream] or { 0 }) + inc
			}
			grew = true
		}
	}
	u.cl.collect_responses(fs, mut u.resp)
	return grew
}

// Ten bodies near the limit at once on one connection: each finishes. Were the
// connection window given back only as requests finish, they would share it out
// and none would.
fn test_parallel_uploads_finish() {
	mut w := new_worker(h2_router(), Options{ send_date: false }, 0)
	mut c := new_conn()
	c.h2_ok = true
	mut sent := [10]int{}
	n := sent.len
	c.io.rbuf << preface_bytes
	// the echoes come back whole: our windows for them are wide open
	append_settings(mut c.io.rbuf, [[u32(http2.settings_initial_window_size), u32(http2.max_window)]!])
	append_window_update(mut c.io.rbuf, 0, u32(http2.max_window - http2.default_window))
	process_pending(mut w, mut c)
	mut u := Uploader{}
	mut batch := FrameBatch{ frames: []Frame{cap: 64} }
	batch.read(mut w, mut c)
	u.apply(batch.frames)
	size := 900000
	body := patterned_body(size, 31)
	length := size.str()
	for k in 0 .. n {
		id := u.cl.append_repeated_echo(mut c.io.rbuf, k, length)
		u.win[id] = u.init_win
		u.resp[id] = Response{ body: []u8{cap: size} }
	}
	process_pending(mut w, mut c)
	c.io.rbuf.ensure_cap(n * (http2.frame_header_len + http2.default_frame_size))
	for _ in 0 .. 10000 {
		start := c.io.rbuf.len
		for k in 0 .. n {
			id := u32(2 * k + 1)
			mut amount := i64(size - sent[k])
			stream_win := u.win[id] or { 0 }
			for lim in [i64(http2.default_frame_size), stream_win, u.conn_win]! {
				if lim < amount {
					amount = lim
				}
			}
			if amount <= 0 {
				continue
			}
			end := sent[k] + int(amount) == size
			append_frame(mut c.io.rbuf, http2.frame_data, if end {
				http2.flag_end_stream
			} else {
				u8(0)
			}, id, body[sent[k]..sent[k] + int(amount)])
			sent[k] += int(amount)
			u.win[id] = stream_win - amount
			u.conn_win -= amount
		}
		sent_data := c.io.rbuf.len > start
		if sent_data {
			process_pending(mut w, mut c)
		}
		batch.read(mut w, mut c)
		grew := u.apply(batch.frames)
		if !sent_data && !grew {
			break // nothing can move
		}
	}
	for k in 0 .. n {
		id := u32(2 * k + 1)
		assert sent[k] == size, 'stream ${id} stalled at ${sent[k]}'
		assert u.resp[id].status == '200' && u.resp[id].ended && u.resp[id].body == body
	}
	assert c.h2.open == 0 && c.h2.buffered == 0
}

// A body past the limit is answered 413 and its stream reset; others go on.
fn test_body_past_the_limit() {
	mut w := new_worker(shared_h2_router, Options{
		send_date: false
		limits:    http1.Limits{
			max_body_bytes: 1000
		}
	}, 0)
	mut batch := small_frame_batch()
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	cl.append_echo(mut c.io.rbuf, 1, '')
	append_frame(mut c.io.rbuf, http2.frame_data, 0, 1, []u8{len: 1001})
	process_pending(mut w, mut c)
	batch.read(mut w, mut c)
	r := cl.response_summaries(batch.frames)
	assert r[1].status == '413' && r[1].reset == http2.err_no_error
	cl.feed_get(mut w, mut c, 3, '/baseline2?a=1&b=1')
	batch.read(mut w, mut c)
	assert cl.responses(batch.frames, skip_headers: true)[3].body_text() == '2'
	assert c.h2.buffered == 0
}

// Window the client gives a stream while its body is still coming is the response's
// to use.
fn test_window_given_during_the_body_reaches_the_response() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := FrameBatch{ frames: []Frame{cap: 4} }
	mut c := batch.open(mut w, small_stream_window)
	mut cl := Client{}
	body := patterned_body(40000, 1)
	c.io.rbuf.ensure_cap(request_headers_capacity(1) + 4 * http2.frame_header_len + 4 + body.len)
	cl.append_echo(mut c.io.rbuf, 1, '')
	append_window_update(mut c.io.rbuf, 1, 100000)
	append_frame(mut c.io.rbuf, http2.frame_data, 0, 1, body[..16000])
	append_frame(mut c.io.rbuf, http2.frame_data, 0, 1, body[16000..32000])
	append_frame(mut c.io.rbuf, http2.frame_data, http2.flag_end_stream, 1, body[32000..])
	process_pending(mut w, mut c)
	batch.read_final(mut w, mut c)
	r := cl.responses(batch.frames, skip_headers: true)
	assert r[1].ended && r[1].body == body
}

// What waits on the client's windows is bounded like HTTP/1.1 output: past
// max_pending, new streams are refused (and the client may retry them).
fn test_held_output_is_bounded() {
	mut w := new_worker(shared_h2_router, Options{
		send_date: false
	}, 0)
	mut batch := frame_batch_with_capacity(4, 96)
	mut c := batch.open(mut w, closed_stream_window)
	mut cl := Client{}
	for i in 0 .. 4 {
		cl.append_repeated_get(mut c.io.rbuf, i, '/big')
	}
	process_pending(mut w, mut c)
	batch.read(mut w, mut c)
	r := cl.response_summaries(batch.frames)
	// h2_max_held: the first body waits on the closed window, the rest are refused
	assert r[1].status == '200'
	for id in [u32(3), 5, 7]! {
		assert r[id].reset == http2.err_refused_stream
	}
	assert c.h2.held == big_body.len && c.h2.sending == 1
	// a reset gives its share back
	feed_reset(mut w, mut c, 1)
	assert c.h2.held == 0 && c.h2.sending == 0
}

// Rapid Reset: streams opened and reset at once are answered (the request is in the
// same read), so the flood count never grows; past h2_cancels resets that are half of
// what was served, the connection ends. MadeYouReset gets there by making us reset.
fn test_rapid_reset_ends_the_connection() {
	// The last round sends six requests and two resets per cancellation limit.
	mut b := []u8{cap: request_headers_capacity(6 * h2_cancels) + 2 * h2_cancels * (http2.frame_header_len + cancel_payload.len)}
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut c := new_conn()
	mut cl := Client{}
	requests := 6 * h2_cancels
	mut batch := frame_batch_with_capacity(2 * requests, 24 * requests)
	for made in [false, true] {
		exchange_settings(mut w, mut c, [], mut batch.data, mut batch.frames)
		b.clear()
		for i in 0 .. h2_cancels + 1 {
			id := cl.append_repeated_get(mut b, i, '/baseline2?a=1&b=1')
			if made {
				append_window_update(mut b, id, 0)
			} else {
				append_frame(mut b, http2.frame_rst_stream, 0, id, cancel_payload)
			}
		}
		batch.feed_all(mut w, mut c, b)
		assert goaway_code(batch.frames) == http2.err_enhance_your_calm, 'made=${made}'
		// Start the next round with fresh stream and HPACK state.
		w.h2_end_streams(mut c)
		c.h2.close_streams()
		c.reset(-1)
		cl.enc.reset()
		cl.dec.reset()
	}
	// a client that cancels now and then is served
	exchange_settings(mut w, mut c, [], mut batch.data, mut batch.frames)
	b.clear()
	for i in 0 .. requests {
		id := cl.append_repeated_get(mut b, i, '/baseline2?a=1&b=1')
		if i % 3 == 0 {
			append_frame(mut b, http2.frame_rst_stream, 0, id, cancel_payload)
		}
	}
	batch.feed_all(mut w, mut c, b)
	r := cl.response_summaries(batch.frames)
	assert !c.close_after && r.len == 6 * h2_cancels
}

// feed_all feeds b and takes the output a batch at a time until all of b is read.
fn (mut batch FrameBatch) feed_all(mut w Worker, mut c Conn, b []u8) {
	c.io.rbuf << b
	batch.data.clear()
	for _ in 0 .. 10000 {
		w.process(mut c)
		take_into(mut w, mut c, mut batch.data)
		if c.io.rbuf.len == 0 || c.close_after {
			break
		}
	}
	batch.parse_frames()
}

// The answers to one read go out a batch at a time: wbuf stays small enough to go back
// to the pool, and the rest of the read waits in rbuf for the next round.
fn test_one_read_is_answered_a_batch_at_a_time() {
	mut w := new_worker(shared_h2_router, Options{
		send_date: false
	}, 0)
	mut batch := FrameBatch{ frames: []Frame{cap: 8 * 5} }
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	feed_window_update(mut w, mut c, 0, 0x7fff0000)
	take(mut w, mut c)
	for i in 0 .. 8 {
		cl.append_repeated_get(mut c.io.rbuf, i, '/big')
	}
	w.process(mut c)
	assert c.io.rbuf.len > 0, 'the rest of the read waits'
	assert c.io.wbuf.cap <= shrink_wbuf_above
	batch.data.clear()
	// Reserve the eight bodies plus one frame of room for headers.
	batch.data.ensure_cap(8 * big_body.len + http2.default_frame_size)
	for c.io.rbuf.len > 0 {
		take_into(mut w, mut c, mut batch.data)
		w.process(mut c)
	}
	take_into(mut w, mut c, mut batch.data)
	batch.parse_frames()
	r := cl.response_summaries(batch.frames)
	for i in 0 .. 8 {
		assert r[u32(2 * i + 1)].status == '200'
	}
}

// Trailers on a stream we already answered and reset were in flight, not an error.
fn test_frames_after_our_reset_are_ignored() {
	mut w := new_worker(shared_h2_router, Options{
		send_date: false
		limits:    http1.Limits{
			max_body_bytes: 100
		}
	}, 0)
	mut batch := small_frame_batch()
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	cl.append_echo(mut c.io.rbuf, 1, '')
	append_frame(mut c.io.rbuf, http2.frame_data, 0, 1, []u8{len: 200})
	process_pending(mut w, mut c)
	batch.read(mut w, mut c)
	r := cl.response_summaries(batch.frames)
	assert r[1].status == '413' && r[1].reset == http2.err_no_error
	append_frame(mut c.io.rbuf, http2.frame_data, 0, 1, []u8{len: 50})
	cl.append_headers(mut c.io.rbuf, 1, ['x-trailer: t'])
	cl.append_get(mut c.io.rbuf, 3, '/baseline2?a=1&b=2')
	process_pending(mut w, mut c)
	batch.read(mut w, mut c)
	assert goaway_code(batch.frames) == -1 && !c.close_after
	r2 := cl.responses(batch.frames, skip_headers: true)
	assert r2[3].body_text() == '3' && 1 !in r2
}

// A status HTTP/2 cannot carry ends the stream rather than the connection.
fn test_unsendable_status() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := small_frame_batch()
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	cl.append_get(mut c.io.rbuf, 1, '/status/103')
	cl.append_get(mut c.io.rbuf, 3, '/status/1000')
	cl.append_get(mut c.io.rbuf, 5, '/status/204')
	process_pending(mut w, mut c)
	batch.read_final(mut w, mut c)
	r := cl.response_summaries(batch.frames)
	assert r[1].reset == http2.err_internal && r[3].reset == http2.err_internal
	assert r[5].status == '204' && r[5].ended
}

fn test_flow_control_holds_and_releases() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := frame_batch_with_capacity(4, http2.default_window)
	mut c := batch.open(mut w, small_stream_window)
	mut cl := Client{}
	cl.feed_get(mut w, mut c, 1, '/big')
	mut r := map[u32]Response{}
	r[1] = Response{ body: []u8{cap: big_body.len} }
	batch.read(mut w, mut c)
	cl.collect_responses(batch.frames, mut r)
	assert r[1].status == '200' && r[1].body.len == 1000 && !r[1].ended
	// the stream window opens; the connection window (65535) then holds it
	feed_window_update(mut w, mut c, 1, 200000)
	batch.read(mut w, mut c)
	cl.collect_responses(batch.frames, mut r)
	assert r[1].body.len == http2.default_window
	feed_window_update(mut w, mut c, 0, 200000)
	batch.read(mut w, mut c)
	cl.collect_responses(batch.frames, mut r)
	assert r[1].ended && r[1].body == big_body
	assert c.h2.open == 0 && c.h2.sending == 0
}

fn (mut cl Client) feed_grpc(mut w Worker, mut c Conn, stream u32, msg []u8) {
	cl.begin_request('POST', '/bench.Svc/GetSum')
	cl.enc.field(mut cl.header_block, 'content-type', 'application/grpc', .incremental)
	cl.enc.field(mut cl.header_block, 'te', 'trailers', .incremental)
	append_frame(mut c.io.rbuf, http2.frame_headers, http2.flag_end_headers, stream, cl.header_block)
	append_frame(mut c.io.rbuf, http2.frame_data, http2.flag_end_stream, stream, msg)
	process_pending(mut w, mut c)
}

// SumRequest{a: 2, b: -5}
const grpc_sum_request = [u8(0), 0, 0, 0, 13, 0x08, 0x02, 0x10, 0xfb, 0xff, 0xff, 0xff, 0xff, 0xff,
	0xff, 0xff, 0xff, 0x01]
const grpc_compressed = [u8(1), 0, 0, 0, 2, 0x08, 0x02]
const grpc_bad_length = [u8(0), 0, 0, 0, 3, 0x08, 0x02]
const grpc_missing_value = [u8(0), 0, 0, 0, 1, 0x08]
const grpc_empty = [u8(0), 0, 0, 0, 0]

// c.grpc_read and c.grpc_reply: a framed protobuf message in, one out, the status in
// a trailer; a compressed or malformed message answered with its status and no body.
fn test_grpc_call() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := FrameBatch{ frames: []Frame{cap: 12} }
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	cl.feed_grpc(mut w, mut c, 1, grpc_sum_request)
	cl.feed_grpc(mut w, mut c, 3, grpc_compressed)
	cl.feed_grpc(mut w, mut c, 5, grpc_bad_length)
	cl.feed_grpc(mut w, mut c, 7, grpc_missing_value)
	cl.feed_grpc(mut w, mut c, 9, grpc_empty)
	batch.read_final(mut w, mut c)
	r := cl.responses(batch.frames)
	assert r[1].status == '200' && r[1].headers['content-type'] == 'application/grpc'
	// SumReply{result: -3}: ten-byte varint
	assert r[1].body == [u8(0), 0, 0, 0, 11, 0x08, 0xfd, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
		0xff, 0x01]
	assert r[1].headers['grpc-status'] == '0' && r[1].ended
	assert r[3].headers['grpc-status'] == '12' && r[3].body.len == 0
	assert r[5].headers['grpc-status'] == '13' && r[7].headers['grpc-status'] == '13'
	assert r[9].body == [u8(0), 0, 0, 0, 0] && r[9].headers['grpc-status'] == '0'
}

// Trailer fields end the stream in a HEADERS frame after the body, also when flow
// control held the body back.
fn test_trailers_follow_the_body() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := frame_batch_with_capacity(9, big_body.len + 128)
	mut c := batch.open(mut w, small_stream_window)
	mut cl := Client{}
	cl.feed_get(mut w, mut c, 1, '/tr')
	batch.read(mut w, mut c)
	assert batch.frames.map(it.typ) == [http2.frame_headers, http2.frame_data, http2.frame_headers]
	assert batch.frames.map(it.flags & http2.flag_end_stream) == [u8(0), 0, http2.flag_end_stream]
	mut r := cl.responses(batch.frames)
	assert r[1].body_text() == 'body' && r[1].ended
	assert r[1].headers['grpc-status'] == '0' && r[1].headers['grpc-message'] == 'ok'
	// held back: the trailers wait for the last DATA
	cl.feed_get(mut w, mut c, 3, '/bigtr')
	r[3] = Response{ body: []u8{cap: big_body.len} }
	batch.read(mut w, mut c)
	cl.collect_responses(batch.frames, mut r)
	assert r[3].body.len == 1000 && !r[3].ended && 'grpc-status' !in r[3].headers
	feed_window_update(mut w, mut c, 3, 200000)
	batch.read(mut w, mut c)
	cl.collect_responses(batch.frames, mut r)
	assert !r[3].ended && 'grpc-status' !in r[3].headers // the connection window holds it
	feed_window_update(mut w, mut c, 0, 200000)
	batch.read(mut w, mut c)
	cl.collect_responses(batch.frames, mut r)
	assert r[3].body == big_body && r[3].ended && r[3].headers['grpc-status'] == '0'
	assert batch.frames.last().typ == http2.frame_headers
	assert c.h2.open == 0 && c.h2.sending == 0
	// the next response on the stream's slot carries none
	cl.feed_get(mut w, mut c, 5, '/big')
	batch.data.clear()
	take_into(mut w, mut c, mut batch.data)
	feed_window_update(mut w, mut c, 5, 200000)
	take_into(mut w, mut c, mut batch.data)
	batch.parse_frames()
	assert cl.response_summaries(batch.frames)[5].ended
	assert batch.frames.filter(it.stream == 5 && it.typ == http2.frame_headers).len == 1
}

fn test_file_answer_streams() {
	data := patterned_body(150000, 13)
	os.write_file_array(h2_file_path, data) or { panic(err) }
	defer {
		os.rm(h2_file_path) or {}
	}
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := frame_batch_with_capacity(6, data.len - http2.default_window + 6 * http2.frame_header_len)
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	append_window_update(mut c.io.rbuf, 0, 1 << 20)
	cl.append_get(mut c.io.rbuf, 1, '/file')
	process_pending(mut w, mut c)
	mut r := map[u32]Response{}
	r[1] = Response{ body: []u8{cap: data.len} }
	batch.read(mut w, mut c)
	cl.collect_responses(batch.frames, mut r)
	assert r[1].headers['content-length'] == '150000' && !r[1].ended
	append_window_update(mut c.io.rbuf, 1, 1 << 20)
	process_pending(mut w, mut c)
	batch.read(mut w, mut c)
	cl.collect_responses(batch.frames, mut r)
	assert r[1].ended && r[1].body == data
	assert c.h2.open == 0 && c.h2.streams.all(it.file_fd < 0)
}

fn test_continuation() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := small_frame_batch()
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	blk := cl.block([':method: GET', ':scheme: http', ':path: /headers', ':authority: example.org',
		'cookie: a=1', 'cookie: b=2', 'cookie: c=3'])
	append_frame(mut c.io.rbuf, http2.frame_headers, http2.flag_end_stream, 1, blk[..5])
	append_frame(mut c.io.rbuf, http2.frame_continuation, 0, 1, blk[5..9])
	append_frame(mut c.io.rbuf, http2.frame_continuation, http2.flag_end_headers, 1, blk[9..])
	process_pending(mut w, mut c)
	batch.read(mut w, mut c)
	r := cl.responses(batch.frames)
	assert r[1].body_text() == 'example.org'
	assert r[1].headers['x-cookie'] == 'a=1; b=2; c=3'
	assert r[1].headers['set-cookie'] == 'k=v'
	// another frame inside a header block ends the connection
	append_frame(mut c.io.rbuf, http2.frame_headers, http2.flag_end_stream, 3, cl.block([
		':method: GET',
	]))
	append_settings(mut c.io.rbuf, [])
	process_pending(mut w, mut c)
	batch.read(mut w, mut c)
	assert goaway_code(batch.frames) == http2.err_protocol && c.close_after
}

fn test_malformed_requests_reset_the_stream() {
	cases := {
		'no path':            [':method: GET', ':scheme: http', ':authority: x']
		'pseudo after field': [':method: GET', ':scheme: http', 'a: 1', ':path: /baseline2']
		'unknown pseudo':     [':method: GET', ':scheme: http', ':path: /', ':status: 200']
		'connection field':   [':method: GET', ':scheme: http', ':path: /', 'connection: close']
		'te not trailers':    [':method: GET', ':scheme: http', ':path: /', 'te: gzip']
		'two methods':        [':method: GET', ':method: GET', ':scheme: http', ':path: /']
		'value with space':   [':method: GET', ':scheme: http', ':path: /', 'a:  x']
		'relative path':      [':method: GET', ':scheme: http', ':path: baseline2']
	}
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := small_frame_batch()
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	mut id := u32(1)
	for name, fields in cases {
		cl.append_headers(mut c.io.rbuf, id, fields)
		process_pending(mut w, mut c)
		batch.read(mut w, mut c)
		r := cl.responses(batch.frames)
		assert r[id].reset == http2.err_protocol, name
		id += 2
	}
	// an uppercase name, which our encoder would never write: a literal without
	// indexing, its name spelled out
	mut blk := cl.block([':method: GET', ':scheme: http', ':path: /baseline2'])
	blk << [u8(0x00), 4, `X`, `-`, `U`, `p`, 1, `1`]
	feed_headers(mut w, mut c, id, blk)
	batch.read(mut w, mut c)
	assert cl.responses(batch.frames)[id].reset == http2.err_protocol
	id += 2
	cl.feed_get(mut w, mut c, id, '/baseline2?a=2&b=2')
	batch.read(mut w, mut c)
	assert cl.responses(batch.frames, skip_headers: true)[id].body_text() == '4'
}

fn test_stream_limit() {
	mut w := new_worker(shared_h2_router, Options{
		send_date: false
		limits:    http1.Limits{
			max_body_bytes: (h2_max_streams + 1) * 65535 // room for every body at once
		}
	}, 0)
	mut batch := small_frame_batch()
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	for i in 0 .. h2_max_streams + 1 {
		// bodies that never come keep the streams open
		cl.append_repeated_echo(mut c.io.rbuf, i, '')
	}
	process_pending(mut w, mut c)
	batch.read(mut w, mut c)
	r := cl.responses(batch.frames)
	assert r.len == 1 && r[u32(2 * h2_max_streams + 1)].reset == http2.err_refused_stream
	assert c.h2.open == h2_max_streams
	// a reset frees one
	feed_reset(mut w, mut c, 1)
	assert c.h2.open == h2_max_streams - 1
}

const zero_payload = []u8{len: 8}

struct ConnectionErrorCase {
	name string
	data []u8
	code u32
}

fn test_connection_errors() {
	mut cl := Client{}
	cases := [
		ConnectionErrorCase{'first frame not SETTINGS', frame(http2.frame_ping, 0, 0, zero_payload), http2.err_protocol},
		ConnectionErrorCase{'DATA on stream 0', frame(http2.frame_data, 0, 0, []u8{}), http2.err_protocol},
		ConnectionErrorCase{'even stream', cl.get(2, '/baseline2'), http2.err_protocol},
		ConnectionErrorCase{'frame too large', frame(http2.frame_data, 0, 1, []u8{len: http2.default_frame_size + 1}), http2.err_frame_size},
		ConnectionErrorCase{'bad HPACK', frame(http2.frame_headers, http2.flag_end_headers, 1, literal_bytes('\x80')), http2.err_compression},
		ConnectionErrorCase{'window overflow', window_update(0, 0x7fffffff), http2.err_flow_control},
		ConnectionErrorCase{'zero increment', window_update(0, 0), http2.err_protocol},
		ConnectionErrorCase{'push promise', frame(http2.frame_push_promise, 0, 1, zero_payload[..4]), http2.err_protocol},
		ConnectionErrorCase{'DATA on idle stream', frame(http2.frame_data, 0, 9, literal_bytes('x')), http2.err_protocol},
		ConnectionErrorCase{'bad SETTINGS length', frame(http2.frame_settings, 0, 0, zero_payload[..5]), http2.err_frame_size},
		ConnectionErrorCase{'stray CONTINUATION', frame(http2.frame_continuation, http2.flag_end_headers, 1, []u8{}), http2.err_protocol},
	]!
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := small_frame_batch()
	mut c := new_conn()
	for tc in cases {
		c.reset(-1)
		if tc.name == 'first frame not SETTINGS' {
			c.h2_ok = true
			c.io.rbuf << preface_bytes
		} else {
			exchange_settings(mut w, mut c, [], mut batch.data, mut batch.frames)
		}
		feed(mut w, mut c, tc.data)
		batch.read(mut w, mut c)
		assert goaway_code(batch.frames) == tc.code, tc.name
		assert c.close_after, tc.name
		w.h2_end_streams(mut c)
		c.h2.close_streams()
	}
}

fn test_ping_and_flood() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	payload := literal_bytes('abcdefgh')
	ping := frame(http2.frame_ping, 0, 0, payload)
	mut batch := frame_batch_with_capacity(h2_flood + 1, (h2_flood + 1) * ping.len)
	mut c := batch.open(mut w, [])
	feed(mut w, mut c, ping)
	batch.read(mut w, mut c)
	assert batch.frames.len == 1 && batch.frames[0].typ == http2.frame_ping && batch.frames[0].flags == http2.flag_ack
	assert batch.frames[0].payload == payload
	feed(mut w, mut c, ping.repeat(h2_flood + 1))
	batch.read(mut w, mut c)
	assert goaway_code(batch.frames) == http2.err_enhance_your_calm
}

fn test_large_header_list_answers_431() {
	mut w := new_worker(shared_h2_router, Options{
		send_date: false
		limits:    http1.Limits{
			max_header_bytes: 1000
		}
	}, 0)
	mut batch := small_frame_batch()
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	feed_headers(mut w, mut c, 1, cl.block([':method: GET', ':scheme: http', ':path: /baseline2?a=1&b=1',
		':authority: x', 'x-big: ${'y'.repeat(2000)}']))
	batch.read(mut w, mut c)
	r := cl.response_summaries(batch.frames)
	assert r[1].status == '431'
	// the decoder kept the table in step: the client's next block refers to entries
	// the refused one added
	cl.feed_get(mut w, mut c, 3, '/baseline2?a=1&b=1')
	batch.read(mut w, mut c)
	assert cl.responses(batch.frames, skip_headers: true)[3].body_text() == '2'
}

// fire answers every deferred response on c, as the event loop does once each is due,
// without waiting for them; responses deferred again on the way are answered too.
fn fire(mut w Worker, mut c Conn) int {
	mut n := 0
	for w.timers.a.len > 0 {
		t := w.timers.pop()
		assert t.fd == c.fd && t.gen == c.gen && t.stream != 0
		if w.h2_resume(mut c, t.stream) {
			n++
		}
	}
	return n
}

// A deferred response waits on its own stream only: the streams after it are answered
// at once, and it follows when its timer is due, deferred again or not.
fn test_deferred_and_404() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := frame_batch_with_capacity(4, 96)
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	cl.append_get(mut c.io.rbuf, 1, '/defer')
	cl.append_get(mut c.io.rbuf, 3, '/nope')
	cl.append_get(mut c.io.rbuf, 5, '/defer?n=2')
	cl.append_get(mut c.io.rbuf, 7, '/baseline2?a=1&b=2')
	t0 := time.sys_mono_now()
	process_pending(mut w, mut c)
	batch.read(mut w, mut c)
	r := cl.responses(batch.frames, skip_headers: true)
	assert 1 !in r && 5 !in r && r[3].status == '404' && r[7].body_text() == '3'
	assert c.h2.waiting == 2 && c.h2.open == 2 && c.h2_waits() && !c.reading
	assert w.timers.a.len == 2 && w.timers.a[0].due >= t0 + 10 * u64(time.millisecond)
	assert fire(mut w, mut c) == 4 // stream 5 waited three times
	batch.read(mut w, mut c)
	r2 := cl.responses(batch.frames)
	for id in [u32(1), 5] {
		assert r2[id].status == '200' && r2[id].body_text() == 'late' && r2[id].ended
		assert 'x-dropped' !in r2[id].headers
	}
	assert c.h2.open == 0 && c.h2.waiting == 0 && !c.h2_waits() && !c.close_after
}

// The window a waiting stream gets meanwhile, from WINDOW_UPDATE and from a change of
// SETTINGS_INITIAL_WINDOW_SIZE, is the window its response goes out on.
fn test_deferred_follows_window() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := small_frame_batch()
	mut c := batch.open(mut w, closed_stream_window)
	mut cl := Client{}
	cl.feed_get(mut w, mut c, 1, '/defer')
	take(mut w, mut c)
	append_settings(mut c.io.rbuf, [[u32(http2.settings_initial_window_size), 1]!])
	feed_window_update(mut w, mut c, 1, 2)
	take(mut w, mut c)
	fire(mut w, mut c)
	batch.read(mut w, mut c)
	r := cl.responses(batch.frames, skip_headers: true)
	assert r[1].status == '200' && r[1].body_text() == 'lat' && !r[1].ended
	feed_window_update(mut w, mut c, 1, 10)
	batch.read(mut w, mut c)
	assert batch.frames.len == 1 && batch.frames[0].payload_text() == 'e' && batch.frames[0].flags == http2.flag_end_stream
	assert c.h2.open == 0
}

// A stream the client resets while it waits drops its response: the timer finds
// nothing to answer, and the slot is free again.
fn test_deferred_stream_reset() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut c := open(mut w, [])
	mut cl := Client{}
	cl.append_get(mut c.io.rbuf, 1, '/defer')
	append_frame(mut c.io.rbuf, http2.frame_rst_stream, 0, 1, cancel_payload)
	process_pending(mut w, mut c)
	assert c.h2.open == 0 && c.h2.waiting == 0 && !c.h2_waits()
	assert fire(mut w, mut c) == 0
	assert take(mut w, mut c).len == 0
	// a closing connection answers no deferred stream either
	cl.feed_get(mut w, mut c, 3, '/defer')
	w.h2_fail(mut c, http2.err_no_error)
	assert fire(mut w, mut c) == 0
}

// Resetting a stream that waits does not hand its slot to the next request: the
// timer (or fetch) it started is still out, and counts until it is due.
fn test_reset_streams_keep_counting_until_due() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	resets := 150 - h2_max_streams
	mut batch := frame_batch_with_capacity(resets, resets * reset_frame_len)
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	// 150 cancels and refusals in all: under h2_cancels, so the connection stays
	for k in 0 .. 150 {
		id := cl.append_repeated_get(mut c.io.rbuf, k, '/defer')
		append_frame(mut c.io.rbuf, http2.frame_rst_stream, 0, id, cancel_payload)
	}
	process_pending(mut w, mut c)
	assert !c.close_after
	assert c.h2.open == 0 && c.h2.waiting == 0
	assert c.h2.orphans == h2_max_streams
	assert w.timers.a.len == h2_max_streams
	// the streams past the limit were refused
	batch.read(mut w, mut c)
	mut refused := 0
	for f in batch.frames {
		if f.typ == http2.frame_rst_stream {
			refused++
		}
	}
	assert refused == 150 - h2_max_streams
	// once the timers are due the connection takes requests again
	assert fire(mut w, mut c) == 0
	assert c.h2.orphans == 0
	cl.feed_get(mut w, mut c, 601, '/baseline2?a=1&b=2')
	batch.read(mut w, mut c)
	r := cl.responses(batch.frames, skip_headers: true)
	assert r[601].body_text() == '3'
}

const h2_warmup_requests = 200

const h2_request_count = h2_warmup_requests + 5000

struct RequestBatch {
	first   []u8
	indexed []u8
	stride  int
}

fn requests(path string, window bool) RequestBatch {
	mut cl := Client{}
	// The first GET indexes the fields. Later requests differ only in stream IDs.
	mut first := cl.get(1, path)
	mut next := cl.get(3, path)
	update_offset := next.len
	if window {
		append_window_update(mut first, 1, 0x7fff0000)
		append_window_update(mut next, 3, 0x7fff0000)
	}
	mut indexed := next.repeat(h2_request_count - 1)
	// The stream ID occupies the last four bytes of each frame header.
	id_offset := http2.frame_header_len - 4
	for k in 1 .. h2_request_count {
		sid := u32(1 + 2 * k)
		offset := (k - 1) * next.len + id_offset
		binary.big_endian_put_u32_at(mut indexed, sid, offset)
		if window {
			binary.big_endian_put_u32_at(mut indexed, sid, offset + update_offset)
		}
	}
	return RequestBatch{
		first:   first
		indexed: indexed
		stride:  next.len
	}
}

fn (b &RequestBatch) request(k int) []u8 {
	if k == 0 {
		return b.first
	}
	return b.indexed[(k - 1) * b.stride..k * b.stride]
}

// The zero-allocation gate, for HTTP/2: once buffers and tables are warm, a request
// on an open connection allocates nothing, including one whose response flow
// control holds back on its stream.
fn test_h2_allocates_nothing() {
	for path in ['/baseline2?a=1&b=2', '/big', '/tr', '/bigtr'] {
		big := path.starts_with('/big')
		mut w := new_worker(h2_router(), Options{}, 0)
		mut c := open(mut w, [])
		feed_window_update(mut w, mut c, 0, 0x7fff0000)
		take(mut w, mut c)
		reqs := requests(path, big)
		mut before := u64(0)
		for k in 0 .. h2_request_count {
			req := reqs.request(k)
			if k == h2_warmup_requests {
				before = http1.allocated_bytes()
			}
			unsafe { c.io.rbuf.push_many(req.data, req.len) }
			// as Loop.drain: past h2_pump_max of output the rest of rbuf waits a round
			for {
				w.process(mut c)
				for {
					unsafe {
						c.io.wbuf.len = 0
					}
					if !w.h2_pump(mut c) {
						break
					}
				}
				if c.io.rbuf.len == 0 {
					break
				}
			}
			if big {
				// the window update came after the HEADERS: the held rest goes now
				assert c.h2.open == 0
			}
		}
		assert http1.allocated_bytes() - before == 0, '${path} allocates'
	}
}

// A small static file goes out of the worker's file cache (Ctx.file_mem), also when
// flow control holds part of it back, and a rewrite on disk is sent from then on.
fn test_cached_file_answer() {
	path := os.join_path(os.temp_dir(), 'viltrum_h2_static_test.bin')
	defer {
		os.rm(path) or {}
	}
	mut w := new_worker(h2_router(), Options{ send_date: false }, 0)
	mut batch := small_frame_batch()
	mut c := batch.open(mut w, small_stream_window)
	mut cl := Client{}
	for id in [u32(1), 3, 5] {
		data := []u8{len: 5000, init: u8(index * (if id < 5 { 11 } else { 7 }))}
		if id != 3 {
			os.write_file_array(path, data) or { panic(err) }
			time.sleep(30 * time.millisecond) // until a copy of it may be kept
		}
		cl.feed_get(mut w, mut c, id, '/static')
		batch.read(mut w, mut c)
		mut r := cl.responses(batch.frames)
		assert r[id].status == '200' && r[id].body.len == 1000 && !r[id].ended
		mut got := r[id].body.clone()
		feed_window_update(mut w, mut c, id, 200000)
		batch.read(mut w, mut c)
		r = cl.responses(batch.frames)
		got << r[id].body
		assert r[id].ended && got == data, 'stream ${id}'
	}
	assert c.h2.open == 0 && c.h2.sending == 0
}

// A larger one goes out of the cache in pieces, with no file open. A rewrite in the middle
// is for the requests after it: the response under way keeps the bytes it began with.
fn test_large_cached_file_answer() {
	path := os.join_path(os.temp_dir(), 'viltrum_h2_static_test.bin')
	defer {
		os.rm(path) or {}
	}
	first := []u8{len: 150000, init: u8(index * 11)}
	second := []u8{len: 150000, init: u8(index * 7)}
	os.write_file_array(path, first) or { panic(err) }
	time.sleep(30 * time.millisecond) // until a copy of it may be kept
	mut w := new_worker(h2_router(), Options{ send_date: false }, 0)
	mut batch := small_frame_batch()
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	feed_window_update(mut w, mut c, 0, 1 << 20)
	cl.feed_get(mut w, mut c, 1, '/static')
	batch.read(mut w, mut c)
	mut r := cl.responses(batch.frames)
	mut got := r[1].body.clone()
	assert r[1].headers['content-length'] == '150000' && got.len == 65535 && !r[1].ended
	$if !windows {
		assert c.h2.files == 0
	}
	os.write_file_array(path, second) or { panic(err) }
	time.sleep(30 * time.millisecond)
	mut b := cl.get(3, '/static')
	append_window_update(mut b, 3, 1 << 20)
	feed(mut w, mut c, b)
	batch.read(mut w, mut c)
	r = cl.responses(batch.frames)
	assert r[3].ended && r[3].body == second
	$if !windows {
		gc_collect() // the first copy lives on in stream 1 alone
		feed_window_update(mut w, mut c, 1, 1 << 20)
		batch.read(mut w, mut c)
		r = cl.responses(batch.frames)
		got << r[1].body
		assert r[1].ended && got == first
		assert c.h2.open == 0 && c.h2.sending == 0
	}
}

// A range of a large cached file goes out from where it starts. A stream reset while the
// file is going out, or whose connection closes, sends nothing more and lets go of the copy.
fn test_large_cached_file_range_reset_and_close() {
	path := os.join_path(os.temp_dir(), 'viltrum_h2_static_test.bin')
	defer {
		os.rm(path) or {}
	}
	data := []u8{len: 150000, init: u8(index * 13)}
	os.write_file_array(path, data) or { panic(err) }
	time.sleep(30 * time.millisecond) // until a copy of it may be kept
	mut w := new_worker(h2_router(), Options{ send_date: false }, 0)
	mut batch := small_frame_batch()
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	mut b := window_update(0, 1 << 20)
	b << frame(http2.frame_headers, http2.flag_end_headers | http2.flag_end_stream, 1, cl.block([
		':method: GET',
		':scheme: http',
		':path: /static',
		':authority: x',
		'range: bytes=1000-140999',
	]))
	append_window_update(mut b, 1, 1 << 20)
	feed(mut w, mut c, b)
	batch.read(mut w, mut c)
	mut r := cl.responses(batch.frames)
	assert r[1].status == '206' && r[1].headers['content-range'] == 'bytes 1000-140999/150000'
	assert r[1].ended && r[1].body == data[1000..141000]
	for id in [u32(3), 5] {
		cl.feed_get(mut w, mut c, id, '/static')
		batch.read(mut w, mut c)
		r = cl.responses(batch.frames)
		assert r[id].body == data[..65535] && !r[id].ended && c.h2.sending == 1
		$if !windows {
			assert c.h2.streams.any(!isnil(it.file_mem))
		}
		if id == 3 {
			feed_reset(mut w, mut c, id)
			feed_window_update(mut w, mut c, 0, 1 << 20)
			batch.read(mut w, mut c)
			assert cl.responses(batch.frames).len == 0
		} else {
			w.h2_end_streams(mut c) // as Loop.close does
			c.h2.close_streams()
		}
		assert c.h2.open == 0 && c.h2.sending == 0 && c.h2.held == 0 && c.h2.files == 0
		assert c.h2.streams.all(isnil(it.file_mem) && it.file_fd < 0)
	}
}

// and a deferred response: parked on its stream, answered when its timer is due
fn test_h2_deferred_allocates_nothing() {
	mut w := new_worker(shared_h2_router, Options{}, 0)
	mut c := open(mut w, [])
	reqs := requests('/defer', false)
	mut before := u64(0)
	for k in 0 .. h2_request_count {
		req := reqs.request(k)
		if k == h2_warmup_requests {
			before = http1.allocated_bytes()
		}
		unsafe { c.io.rbuf.push_many(req.data, req.len) }
		w.process(mut c)
		t := w.timers.pop()
		assert w.h2_resume(mut c, t.stream)
		unsafe {
			c.io.wbuf.len = 0
		}
	}
	assert http1.allocated_bytes() - before == 0
	assert c.h2.open == 0
}

// random frames and mutated good ones never upset the worker, and what it writes is
// always whole frames
fn test_h2_fuzz() {
	mut data := []u8{cap: 256}
	mut cl := Client{}
	cl.append_get(mut data, 1, '/baseline2?a=1&b=1')
	cl.append_echo(mut data, 3, '3')
	append_frame(mut data, http2.frame_data, http2.flag_end_stream, 3, literal_bytes('abc'))
	append_window_update(mut data, 0, 1000)
	append_frame(mut data, http2.frame_ping, 0, 0, []u8{len: 8})
	append_settings(mut data, [[u32(http2.settings_initial_window_size), 10]!])
	append_frame(mut data, http2.frame_rst_stream, 0, 1, []u8{len: 4})
	cl.append_get(mut data, 5, '/sse')
	cl.append_get(mut data, 7, '/gen')
	cl.append_get(mut data, 9, '/sub')
	// Slice the complete frames only after the buffer has finished growing.
	mut seeds := [][]u8{cap: 10}
	for pos := 0; pos < data.len; {
		header := http2.read_frame_header(data[pos..pos + http2.frame_header_len].data)
		end := pos + http2.frame_header_len + header.length
		seeds << data[pos..end]
		pos = end
	}
	n := os.getenv('VILTRUM_FUZZ_ITERS').int()
	iters := if n > 0 { n / 10 } else { 3000 }
	mut w := new_worker(h2_router(), Options{ send_date: false }, 0)
	mut out := []u8{cap: 256}
	mut fs := []Frame{cap: 8}
	for _ in 0 .. iters {
		mut c := open_into(mut w, [], mut out, mut fs)
		for _ in 0 .. 1 + rand.intn(6) or { 0 } {
			f := seeds[rand.intn(seeds.len) or { 0 }]
			start := c.io.rbuf.len
			c.io.rbuf << f
			for _ in 0 .. rand.intn(3) or { 0 } {
				if f.len > 0 {
					c.io.rbuf[start + (rand.intn(f.len) or { 0 })] = u8(rand.intn(256) or { 0 })
				}
			}
		}
		process_pending(mut w, mut c)
		out.clear()
		flow_into(mut w, mut c, mut out)
		parse_into(out, mut fs, false)
		out.clear()
		ticks_into(mut w, mut c, mut out)
		parse_into(out, mut fs, false)
		if !isnil(c.h2) {
			w.h2_end_streams(mut c)
			c.h2.close_streams()
		}
		assert w.topics.len == 0
	}
}

// --- streams (Ctx.stream) over HTTP/2 ---

// flow is the output so far as Loop.flush writes it to a socket that takes everything:
// held output as the windows allow, then what streams with nothing left to send
// generate, until neither moves.
fn flow(mut w Worker, mut c Conn) []u8 {
	mut out := []u8{cap: c.io.wbuf.len}
	flow_into(mut w, mut c, mut out)
	return out
}

fn flow_into(mut w Worker, mut c Conn, mut out []u8) {
	take_into(mut w, mut c, mut out)
	for !isnil(c.h2) && (w.h2_drain(mut c) > 0 || c.io.wbuf.len > 0) {
		take_into(mut w, mut c, mut out)
	}
}

// ticks runs every stream timer as the event loop does once each is due, without
// waiting, and flows the output after each; timers set on the way run too.
fn ticks(mut w Worker, mut c Conn) []u8 {
	mut out := []u8{}
	ticks_into(mut w, mut c, mut out)
	return out
}

fn ticks_into(mut w Worker, mut c Conn, mut out []u8) {
	for w.timers.a.len > 0 {
		t := w.timers.pop()
		if t.tick != 0 && w.st_tick(mut c, t.stream, t.cb(), t.arg) {
			flow_into(mut w, mut c, mut out)
		}
	}
}

fn (mut batch FrameBatch) read_flow(mut w Worker, mut c Conn) {
	batch.data.clear()
	flow_into(mut w, mut c, mut batch.data)
	batch.parse_frames()
}

fn (mut batch FrameBatch) read_ticks(mut w Worker, mut c Conn) {
	batch.data.clear()
	ticks_into(mut w, mut c, mut batch.data)
	batch.parse_frames()
}

const reset_frame_len = http2.frame_header_len + 4
const goaway_frame_len = http2.frame_header_len + 8
const cancel_payload = [u8(0), 0, 0, 8] // CANCEL

fn feed_reset(mut w Worker, mut c Conn, stream u32) {
	append_frame(mut c.io.rbuf, http2.frame_rst_stream, 0, stream, cancel_payload)
	process_pending(mut w, mut c)
}

// An SSE stream over HTTP/2: the head without END_STREAM, each event as its own DATA
// as on_open and the timers write it, END_STREAM once it ends, and on_close.
fn test_h2_sse_stream() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := frame_batch_with_capacity(3, 128)
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	closed := h2_counts.closed
	cl.feed_get(mut w, mut c, 1, '/sse?n=2')
	batch.read_flow(mut w, mut c)
	r := cl.responses(batch.frames)
	assert r[1].status == '200' && !r[1].ended
	assert r[1].headers['content-type'] == 'text/event-stream'
	assert r[1].headers['cache-control'] == 'no-cache'
	assert 'transfer-encoding' !in r[1].headers && 'content-length' !in r[1].headers
	assert r[1].body_text() == 'id: 1\nevent: hello\ndata: /sse\n\n'
	assert c.h2.streaming == 1 && c.h2.open == 1 && c.h2_waits()
	batch.read_ticks(mut w, mut c)
	assert batch.frames.len == 3 && batch.frames.all(it.typ == http2.frame_data && it.stream == 1)
	assert batch.frames[0].payload_text() == 'event: tick\ndata: x\n\n' && batch.frames[0].flags == 0
	assert batch.frames[2].payload.len == 0 && batch.frames[2].flags == http2.flag_end_stream
	assert c.h2.open == 0 && c.h2.streaming == 0 && !c.h2_waits()
	assert h2_counts.closed == closed + 1 && !c.close_after
}

// Many streams on one connection, each on its own HTTP/2 stream, and requests beside
// them answered at once.
fn test_h2_streams_share_the_connection() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := frame_batch_with_capacity(7, 256)
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	cl.append_get(mut c.io.rbuf, 1, '/sse?n=1')
	cl.append_get(mut c.io.rbuf, 3, '/sub')
	cl.append_get(mut c.io.rbuf, 5, '/baseline2?a=1&b=2')
	cl.append_get(mut c.io.rbuf, 7, '/sse?n=2')
	process_pending(mut w, mut c)
	batch.read_flow(mut w, mut c)
	r := cl.responses(batch.frames, skip_headers: true)
	assert r[5].body_text() == '3' && r[5].ended
	assert !r[1].ended && !r[3].ended && !r[7].ended && r[3].body.len == 0
	assert c.h2.streaming == 3 && c.h2.open == 3
	// a request after them is not held up either
	cl.feed_get(mut w, mut c, 9, '/baseline2?a=2&b=2')
	batch.read_flow(mut w, mut c)
	assert cl.responses(batch.frames, skip_headers: true)[9].body_text() == '4'
	batch.read_ticks(mut w, mut c)
	r2 := cl.responses(batch.frames)
	assert r2[1].ended && r2[1].body_text() == 'event: tick\ndata: x\n\n'
	assert r2[7].ended && r2[7].body_text() == 'event: tick\ndata: x\n\n'.repeat(2)
	assert 3 !in r2 && c.h2.streaming == 1 && c.h2.open == 1
	// the one left ends with its connection, and leaves its topic
	closed := h2_counts.closed
	w.h2_end_streams(mut c)
	c.h2.close_streams()
	assert c.h2.streaming == 0 && w.topics.len == 0 && h2_counts.closed == closed + 1
}

// A body generated as the client takes it: on_drain runs when the stream has nothing
// left to send, so it follows the stream's window.
fn test_h2_generated_stream_follows_the_window() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := frame_batch_with_capacity(5, 64)
	mut c := batch.open(mut w, [[u32(http2.settings_initial_window_size), 7]!])
	mut cl := Client{}
	closed := h2_counts.closed
	cl.feed_get(mut w, mut c, 1, '/gen')
	batch.read_flow(mut w, mut c)
	r := cl.responses(batch.frames, skip_headers: true)
	// a piece, then two bytes of the next; the next waits for the rest to go
	assert r[1].status == '200' && r[1].body_text() == 'chunkch' && !r[1].ended
	assert c.h2.held == 3 && c.h2.sending == 1 && !c.h2_waits()
	assert flow(mut w, mut c).len == 0
	feed_window_update(mut w, mut c, 1, 100)
	batch.read_flow(mut w, mut c)
	expected := 'chunk'.repeat(5)
	mut body := []u8{cap: expected.len}
	body << r[1].body
	for f in batch.frames {
		assert f.typ == http2.frame_data && f.stream == 1
		body << f.payload
	}
	assert http1.str_view(body, 0, body.len) == expected && batch.frames.last().flags == http2.flag_end_stream
	assert c.h2.open == 0 && c.h2.held == 0 && c.h2.sending == 0
	assert h2_counts.closed == closed + 1
}

// A stream that writes and ends in on_open: its body and END_STREAM go at once. A HEAD
// request gets the head alone, with END_STREAM.
fn test_h2_stream_ended_at_once_and_head() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := small_frame_batch()
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	closed := h2_counts.closed
	cl.feed_get(mut w, mut c, 1, '/now')
	feed_headers(mut w, mut c, 3, cl.block([':method: HEAD', ':scheme: http', ':path: /sse',
		':authority: x']))
	batch.read_flow(mut w, mut c)
	r := cl.responses(batch.frames)
	assert r[1].body_text() == 'all' && r[1].ended
	assert r[3].status == '200' && r[3].ended && r[3].body.len == 0
	assert r[3].headers['content-type'] == 'text/event-stream'
	assert c.h2.open == 0 && c.h2.streaming == 0 && h2_counts.closed == closed + 1
	assert w.timers.a.len == 0 // the HEAD request never opened its stream
}

// A RST_STREAM from the client ends the stream as a closed connection does: on_close
// runs, it leaves its topics, and its timers find nothing.
fn test_h2_stream_reset_by_the_client() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut c := open(mut w, [])
	mut cl := Client{}
	closed := h2_counts.closed
	cl.append_get(mut c.io.rbuf, 1, '/sub')
	cl.append_get(mut c.io.rbuf, 3, '/sse')
	process_pending(mut w, mut c)
	flow(mut w, mut c)
	assert c.h2.streaming == 2 && 'news' in w.topics
	append_frame(mut c.io.rbuf, http2.frame_rst_stream, 0, 1, cancel_payload)
	append_frame(mut c.io.rbuf, http2.frame_rst_stream, 0, 3, cancel_payload)
	process_pending(mut w, mut c)
	assert c.h2.streaming == 0 && c.h2.open == 0 && 'news' !in w.topics
	assert h2_counts.closed == closed + 2
	assert ticks(mut w, mut c).len == 0
	assert flow(mut w, mut c).len == 0 && !c.close_after
}

// Bytes sent to one stream and published to a topic reach the HTTP/2 streams they are
// for; a publish skips only the stream it came from, not the others on its connection.
fn test_h2_send_and_publish_reach_streams() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := frame_batch_with_capacity(3, 192)
	mut c := batch.open(mut w, [])
	c.fd = 3
	mut cl := Client{}
	cl.append_get(mut c.io.rbuf, 1, '/sub')
	cl.append_get(mut c.io.rbuf, 3, '/sub')
	cl.append_get(mut c.io.rbuf, 5, '/gen')
	process_pending(mut w, mut c)
	batch.data.clear()
	flow_into(mut w, mut c, mut batch.data)
	mut conns := FdTable{}
	conns.set(3, c)
	one := http1.StreamId{
		worker: 0
		fd:     3
		gen:    c.gen
		stream: 1
	}
	mut touched := []&Conn{}
	posts := [
		http1.stream_post('', one, http1.StreamId{}, c'one', 3),
		http1.stream_post('news', http1.StreamId{}, one, c'two', 3),
		http1.sse_post('news', http1.StreamId{}, http1.StreamId{}, '', 'e', 'three') or {
			panic('sse_post')
		},
		// stream 5 has ended, 9 was never opened
		http1.stream_post('', http1.StreamId{ ...one, stream: 5 }, http1.StreamId{}, c'no', 2),
		http1.stream_post('', http1.StreamId{ ...one, stream: 9 }, http1.StreamId{}, c'no', 2),
		http1.ws_post('news', http1.WsId{}, http1.WsId{}, http1.ws_text, c'ws', 2),
	]
	for p in posts {
		w.deliver(p, &conns, mut touched)
	}
	assert touched.len == 1 && c.touched
	batch.read_flow(mut w, mut c)
	r := cl.responses(batch.frames, skip_headers: true)
	assert r[1].body_text() == 'oneevent: e\ndata: three\n\n'
	assert r[3].body_text() == 'twoevent: e\ndata: three\n\n'
	assert 5 !in r && !r[1].ended && !r[3].ended
}

// A stream whose client lets four times max_pending pile up behind its window is
// reset (CANCEL); the other streams on the connection, and in the topic, go on.
fn test_h2_slow_stream_is_reset() {
	mut w := new_worker(shared_h2_router, Options{
		send_date:   false
		max_pending: 1000
	}, 0)
	big := []u8{len: 1500}
	mut batch := frame_batch_with_capacity(3 * 2 + 1, 6 * (http2.frame_header_len + big.len) + reset_frame_len)
	mut c := batch.open(mut w, closed_stream_window)
	mut cl := Client{}
	closed := h2_counts.closed
	cl.append_get(mut c.io.rbuf, 1, '/sub')
	cl.append_get(mut c.io.rbuf, 3, '/sub')
	cl.append_get(mut c.io.rbuf, 5, '/sub')
	append_window_update(mut c.io.rbuf, 1, 1 << 20)
	append_window_update(mut c.io.rbuf, 5, 1 << 20)
	process_pending(mut w, mut c)
	flow(mut w, mut c)
	mut conns := FdTable{}
	conns.set(0, c)
	mut touched := []&Conn{}
	batch.data.clear()
	for _ in 0 .. 3 {
		w.deliver(http1.stream_post('news', http1.StreamId{}, http1.StreamId{}, big.data, big.len), &conns, mut touched)
		flow_into(mut w, mut c, mut batch.data)
	}
	batch.parse_frames()
	r := cl.responses(batch.frames)
	assert r[3].reset == http2.err_cancel && r[3].body.len == 0
	assert r[1].body.len == 4500 && r[5].body.len == 4500 && r[1].reset == 0xffffffff
	assert c.h2.streaming == 2 && h2_counts.closed == closed + 1 && !c.close_after
	assert (w.topics['news'] or { panic('no topic') }).conns.len == 2
}

// A quiet SSE stream gets a comment once its handler's heartbeat passes.
fn test_h2_heartbeat() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := small_frame_batch()
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	cl.feed_get(mut w, mut c, 1, '/sub')
	batch.data.clear()
	flow_into(mut w, mut c, mut batch.data)
	last := c.h2.streams[c.h2.find(1)].st_last
	assert !w.h2_heartbeats(mut c, last + 14000)
	assert w.h2_heartbeats(mut c, last + 15000)
	batch.read_flow(mut w, mut c)
	assert batch.frames.len == 1 && batch.frames[0].stream == 1 && batch.frames[0].payload_text() == ': \n\n'
	assert !w.h2_heartbeats(mut c, last + 16000) // the comment counts as output
}

fn h2_alloc_tick(mut s http1.Stream, arg u64) {
	s.event('tick', 'x')
	s.after(1, h2_alloc_tick, arg)
}

// The zero-allocation gate, for streams over HTTP/2: once warm, a timer's event and a
// send to the stream allocate nothing.
fn test_h2_stream_allocates_nothing() {
	mut w := new_worker(h2_router(), Options{ send_date: false }, 0)
	mut c := open(mut w, [])
	c.fd = 0
	mut cl := Client{}
	cl.append_get(mut c.io.rbuf, 1, '/sub')
	append_window_update(mut c.io.rbuf, 0, 0x7fff0000)
	append_window_update(mut c.io.rbuf, 1, 0x7fff0000)
	process_pending(mut w, mut c)
	flow(mut w, mut c)
	mut conns := FdTable{}
	conns.set(0, c)
	me := http1.StreamId{
		fd:     0
		gen:    c.gen
		stream: 1
	}
	post := http1.stream_post('', me, http1.StreamId{}, c'data: x\n\n', 9)
	mut touched := []&Conn{}
	w.timers.push_tick(0, 0, c.gen, 1, h2_alloc_tick, 0)
	mut before := u64(0)
	for k in 0 .. 6000 {
		if k == 1000 {
			before = http1.allocated_bytes()
		}
		t := w.timers.pop()
		assert w.st_tick(mut c, t.stream, t.cb(), t.arg)
		w.deliver(post, &conns, mut touched)
		touched.clear()
		c.touched = false
		for {
			unsafe {
				c.io.wbuf.len = 0
			}
			if !w.h2_pump(mut c) {
				break
			}
		}
	}
	assert http1.allocated_bytes() - before == 0
	assert c.h2.held == 0 && c.h2.streaming == 1
}

// Requests with bodies are refused once the streams receiving them could, with the
// windows they started with, hold more than max_body_bytes between them: a client
// cannot park 128 bodies of 64 KiB on one connection.
fn test_bodies_at_once_are_bounded() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut batch := small_frame_batch()
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	fit := int(c.h2.budget / c.h2.stream_win) // 16 at the defaults
	for i in 0 .. fit + 1 {
		cl.append_repeated_echo(mut c.io.rbuf, i, '')
	}
	process_pending(mut w, mut c)
	batch.read(mut w, mut c)
	r := cl.responses(batch.frames)
	assert r.len == 1 && r[u32(2 * fit + 1)].reset == http2.err_refused_stream
	assert c.h2.bodies == fit && c.h2.open == fit
	// a GET beside them is served, and a reset body makes room for one more
	cl.feed_get(mut w, mut c, u32(2 * fit + 3), '/baseline2')
	batch.read(mut w, mut c)
	assert cl.response_summaries(batch.frames)[u32(2 * fit + 3)].status == '200'
	feed_reset(mut w, mut c, 1)
	assert c.h2.bodies == fit - 1
	cl.append_echo(mut c.io.rbuf, u32(2 * fit + 5), '')
	process_pending(mut w, mut c)
	assert take(mut w, mut c).len == 0 && c.h2.bodies == fit
}

// A body with a content-length below the window reserves only that much of the
// budget: a gRPC client opens 100 streams, each with its 9-byte message to come, and
// every one is served. DATA past the content-length resets the stream when it comes.
fn test_small_bodies_at_once_are_served() {
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	n := 100
	mut batch := frame_batch_with_capacity(2 * n, 32 * n)
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	payload := literal_bytes('ninebytes')
	for i in 0 .. n {
		cl.append_repeated_echo(mut c.io.rbuf, i, '9')
	}
	for i in 0 .. n {
		append_frame(mut c.io.rbuf, http2.frame_data, http2.flag_end_stream, u32(2 * i + 1), payload)
	}
	process_pending(mut w, mut c)
	batch.read(mut w, mut c)
	r := cl.responses(batch.frames, skip_headers: true)
	assert r.len == n
	for _, x in r {
		assert x.status == '200' && x.body == payload && x.ended
	}
	assert c.h2.bodies == 0 && c.h2.reserved == 0 && c.h2.open == 0
	// more than it said: reset at the frame that goes past, not at the end
	cl.append_echo(mut c.io.rbuf, u32(2 * n + 1), '4')
	append_frame(mut c.io.rbuf, http2.frame_data, 0, u32(2 * n + 1), literal_bytes('abcde'))
	process_pending(mut w, mut c)
	batch.read(mut w, mut c)
	assert cl.responses(batch.frames)[u32(2 * n + 1)].reset == http2.err_protocol
	assert c.h2.bodies == 0 && c.h2.reserved == 0
}

// Frames that answer nothing count toward the flood limit whichever kind they are:
// PING ACKs, SETTINGS ACKs, GOAWAYs and WINDOW_UPDATEs on closed streams included.
fn test_flood_counts_every_idle_frame() {
	kinds := {
		'ping ack':               frame(http2.frame_ping, http2.flag_ack, 0, zero_payload)
		'settings ack':           frame(http2.frame_settings, http2.flag_ack, 0, []u8{})
		'goaway':                 frame(http2.frame_goaway, 0, 0, zero_payload)
		'window update, closed':  window_update(1, 1)
		'priority, wrong length': frame(http2.frame_priority, 0, 3, zero_payload[..4])
		'data, closed stream':    frame(http2.frame_data, 0, 1, literal_bytes('x'))
	}
	// A priority flood can trigger h2_cancels + 1 resets followed by GOAWAY.
	mut batch := frame_batch_with_capacity(h2_cancels + 2, (h2_cancels + 1) * reset_frame_len + goaway_frame_len)
	mut w := new_worker(shared_h2_router, Options{ send_date: false }, 0)
	mut c := new_conn()
	mut cl := Client{}
	mut responses := map[u32]Response{}
	// Each connection starts with the same GET and an empty HPACK table.
	request := cl.get(1, '/baseline2')
	for name, f in kinds {
		c.reset(-1)
		exchange_settings(mut w, mut c, [], mut batch.data, mut batch.frames)
		cl.dec.reset()
		feed(mut w, mut c, request) // stream 1 is closed from here on
		batch.read(mut w, mut c)
		responses.clear()
		cl.collect_responses(batch.frames, mut responses)
		assert responses[1].status == '200', name
		b := f.repeat(h2_flood + 1)
		feed(mut w, mut c, b)
		batch.read(mut w, mut c)
		assert goaway_code(batch.frames) == http2.err_enhance_your_calm, name
		w.h2_end_streams(mut c)
		c.h2.close_streams()
	}
}

// --- a stat shared by the static_files requests of one read (http1/file_cache.v) ---

const h2_dir = os.join_path(os.temp_dir(), 'viltrum_h2_dir_${os.getpid()}')

// h2_dir_file is what App.static_files registers.
fn h2_dir_file(mut c http1.Ctx) {
	c.share_stats()
	c.static_file(h2_dir, c.param('f') or { '' }, precompressed: true)
}

// h2_grow makes built.txt one byte longer: a handler or middleware (h2_dir_build), a
// deferred response's callback (h2_dir_later) and a stream's (h2_dir_ticking) call it.
fn h2_grow() {
	path := os.join_path(h2_dir, 'built.txt')
	os.write_file(path, (os.read_file(path) or { '' }) + 'b') or { panic(err) }
}

fn h2_dir_later(mut c http1.Ctx) {
	c.after(1, fn (mut c http1.Ctx, _ u64) {
		h2_grow()
		c.text(200, 'ok')
	}, 0)
}

const h2_ticking_h = &http1.StreamHandler{
	on_open: fn (mut s http1.Stream, mut _ http1.Ctx) {
		s.after(1, fn (mut s http1.Stream, _ u64) {
			h2_grow()
			s.end()
		}, 0)
	}
}

fn h2_dir_ticking(mut c http1.Ctx) {
	c.stream(200, 'text/plain', h2_ticking_h)
}

fn h2_dir_build(mut c http1.Ctx) {
	h2_grow()
	c.next()
	if !c.responded {
		c.text(200, 'ok')
	}
}

// h2_put replaces a file of h2_dir as a deploy does, by a rename.
fn h2_put(name string, text string) {
	path := os.join_path(h2_dir, name)
	$if windows {
		os.write_file(path, text) or { panic(err) }
	} $else {
		os.write_file(path + '.new', text) or { panic(err) }
		os.rename(path + '.new', path) or { panic(err) }
	}
}

// h2_settle lets a file grow old enough for the cache to keep a copy, which is what a
// stale stat would bring back.
fn h2_settle() {
	time.sleep(30 * time.millisecond)
}

fn h2_dir_reset() {
	os.rmdir_all(h2_dir) or {}
	os.mkdir_all(h2_dir) or { panic(err) }
}

// The first request after a change gets the new file, whatever was stat'ed before it: on
// the same connection or another, alone or one of many in a read, whether the file was
// replaced, or its compressed copy came or went.
fn test_a_changed_file_is_in_the_next_answer() {
	h2_dir_reset()
	defer {
		os.rmdir_all(h2_dir) or {}
	}
	mut w := new_worker(h2_router(), Options{ send_date: false }, 0)
	mut batch := small_frame_batch()
	mut conns := [batch.open(mut w, []), batch.open(mut w, [])]
	mut cls := [Client{}, Client{}]
	mut id := u32(1)
	for round in 0 .. 24 {
		text := 'x'.repeat(round + 1) // sizes differ: no waiting for the clock to tick
		h2_put('a.txt', text)
		want := if round % 3 == 0 {
			h2_put('a.txt.br', 'br' + text)
			'br' + text
		} else {
			os.rm(os.join_path(h2_dir, 'a.txt.br')) or {}
			text
		}
		if round % 2 == 0 {
			h2_settle()
		}
		k := round / 2 % 2
		mut b := []u8{}
		n := if round % 4 == 0 { 1 } else { 8 }
		for i in 0 .. n {
			b << frame(http2.frame_headers, http2.flag_end_headers | http2.flag_end_stream, id +
				u32(2 * i), cls[k].block([':method: GET', ':scheme: http', ':path: /dir/a.txt',
				':authority: x', 'accept-encoding: br']))
		}
		mut c := conns[k]
		feed(mut w, mut c, b)
		batch.read(mut w, mut c)
		r := cls[k].responses(batch.frames)
		for i in 0 .. n {
			assert r[id + u32(2 * i)].body_text() == want, 'round ${round}, request ${i}'
		}
		id += u32(2 * n)
	}
}

// Requests that had arrived before the change share the stat made for the first of them,
// also when they wait in rbuf; a request that comes in behind them does not, nor does one
// whose frame was only half there.
fn test_a_stat_is_shared_only_by_requests_already_read() {
	h2_dir_reset()
	defer {
		os.rmdir_all(h2_dir) or {}
	}
	old := 'o'.repeat(20000)
	new := 'n'.repeat(20001)
	for late in [false, true] {
		h2_put('a.txt', old)
		h2_settle()
		mut w := new_worker(h2_router(), Options{ send_date: false }, 0)
		mut batch := small_frame_batch()
		mut c := batch.open(mut w, [])
		mut cl := Client{}
		feed_window_update(mut w, mut c, 0, 1 << 20)
		for i in 0 .. 4 {
			cl.append_get(mut c.io.rbuf, u32(2 * i + 1), '/dir/a.txt')
		}
		last := cl.get(9, '/dir/a.txt')
		c.io.rbuf << last[..last.len / 2]
		w.process(mut c)
		batch.read(mut w, mut c)
		mut r := cl.responses(batch.frames)
		assert c.io.rbuf.len > last.len, 'some of the read waits'
		h2_put('a.txt', new)
		if late {
			c.io.rbuf << last[last.len / 2..]
		}
		batch.feed_all(mut w, mut c, [])
		cl.collect_responses(batch.frames, mut r)
		if !late {
			$if !windows { // nothing is cached there, so the file is opened again
				assert r[7].body_text() == old // from the shared stat
			}
			continue
		}
		assert r[1].body_text() == old
		assert r[9].body_text() == new
	}
}

// TLS hands out what one recv brought record by record: read_ahead tells process so. A
// connection's first bytes never count as read ahead, since nothing noted that recv.
fn test_a_stat_is_shared_by_the_records_of_one_recv() {
	h2_dir_reset()
	defer {
		os.rmdir_all(h2_dir) or {}
	}
	mut w := new_worker(h2_router(), Options{ send_date: false }, 0)
	mut batch := small_frame_batch()
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	mut want := ['1', '1', '333', '4444']
	$if windows {
		want[1] = '22' // nothing is cached there, so the file is opened again
	}
	for i in 0 .. 3 {
		h2_put('a.txt', '${i + 1}'.repeat(i + 1))
		h2_settle()
		c.h2.read_ahead = i == 1
		id := u32(2 * i + 1)
		cl.feed_get(mut w, mut c, id, '/dir/a.txt')
		batch.read(mut w, mut c)
		assert cl.responses(batch.frames)[id].body_text() == want[i]
	}
	h2_put('a.txt', '4444')
	mut c2 := new_conn()
	w.h2_open(mut c2) // as after ALPN
	c2.h2.read_ahead = true
	mut cl2 := Client{}
	mut b := preface_bytes.clone()
	append_settings(mut b, [])
	cl2.append_get(mut b, 1, '/dir/a.txt')
	feed(mut w, mut c2, b)
	batch.read(mut w, mut c2)
	assert cl2.responses(batch.frames)[1].body_text() == want[3]
}

// A handler, or middleware before static_files, may write a file: what follows it in the
// same read sees that.
fn test_no_stat_is_shared_across_a_handler() {
	h2_dir_reset()
	defer {
		os.rmdir_all(h2_dir) or {}
	}
	h2_put('built.txt', 'b')
	h2_settle()
	mut w := new_worker(h2_router(), Options{ send_date: false }, 0)
	mut batch := small_frame_batch()
	mut c := batch.open(mut w, [])
	mut cl := Client{}
	mut b := []u8{}
	for i, path in ['/dir/built.txt', '/build', '/dir/built.txt', '/built/built.txt', '/built/built.txt',
		'/dir/built.txt'] {
		cl.append_get(mut b, u32(2 * i + 1), path)
	}
	feed(mut w, mut c, b)
	batch.read(mut w, mut c)
	r := cl.responses(batch.frames)
	assert [u32(1), 5, 7, 9, 11].map(r[it].body.len) == [1, 2, 3, 4, 4]
}

// Nor across what runs while requests already read wait in rbuf: a deferred response's
// callback, a stream's, or a handler of another connection of the worker.
fn test_no_stat_is_shared_across_a_callback() {
	defer {
		os.rmdir_all(h2_dir) or {}
	}
	for path in ['/later', '/ticking', '/build'] {
		for other in [false, true] {
			if path == '/build' && !other {
				continue // it would run before the files are asked for
			}
			h2_dir_reset()
			h2_put('built.txt', 'b'.repeat(20000))
			h2_settle()
			mut w := new_worker(h2_router(), Options{ send_date: false }, 0)
			mut batch := small_frame_batch()
			mut c := batch.open(mut w, [])
			mut c1 := new_conn() // speaks HTTP/1.1
			mut cl := Client{}
			feed_window_update(mut w, mut c, 0, 1 << 20)
			c1.io.rbuf << 'GET ${path} HTTP/1.1\r\nHost: x\r\n\r\n'.bytes()
			if !other {
				cl.append_get(mut c.io.rbuf, 1, path)
			} else if path != '/build' {
				w.process(mut c1) // only its callback is still to come
			}
			for id in [u32(3), 5, 7, 9] {
				cl.append_get(mut c.io.rbuf, id, '/dir/built.txt')
			}
			w.process(mut c)
			batch.read(mut w, mut c)
			mut r := cl.responses(batch.frames)
			assert c.io.rbuf.len > 0, 'some of the read waits'
			if path == '/build' {
				w.process(mut c1)
			}
			for w.timers.a.len > 0 {
				t := w.timers.pop()
				if t.tick != 0 {
					mut on := if other { c1 } else { c }
					assert w.st_tick(mut on, t.stream, t.cb(), t.arg)
				} else if other {
					w.resume(mut c1)
				} else {
					assert w.h2_resume(mut c, t.stream)
				}
			}
			batch.feed_all(mut w, mut c, [])
			cl.collect_responses(batch.frames, mut r)
			assert r[3].body.len == 20000 && r[9].body.len == 20001, '${path}, other connection: ${other}'
			turn := w.ctx.stat_turn
			w.ws_lend(mut c1) // before every WebSocket callback
			assert w.ctx.stat_turn > turn
		}
	}
}

// h2_dir_reader asks for v.txt in batches on two connections of its own worker until the
// writer is done, and returns how often an answer was older than what was on disk when its
// batch was sent, or -1 when it got no batch in.
fn h2_dir_reader(r &router.Router, version &u64, last u64) int {
	mut w := new_worker(r, Options{ send_date: false }, 0)
	mut batch := small_frame_batch()
	mut conns := [batch.open(mut w, []), batch.open(mut w, [])]
	mut cls := [Client{}, Client{}]
	mut stale := -1
	for id := u32(1); true; id += 16 {
		for k in 0 .. 2 {
			on_disk := stdatomic.load_u64(version)
			if on_disk == last {
				return stale
			}
			mut b := window_update(0, 640) // about what a batch takes
			for i in 0 .. 8 {
				cls[k].append_get(mut b, id + u32(2 * i), '/dir/v.txt')
			}
			mut c := conns[k]
			feed(mut w, mut c, b)
			batch.read(mut w, mut c)
			rs := cls[k].responses(batch.frames)
			stale = if stale < 0 { 0 } else { stale }
			for i in 0 .. 8 {
				if rs[id + u32(2 * i)].body.bytestr().all_before(' ').u64() < on_disk {
					stale++
				}
			}
		}
	}
	return stale
}

// The same with a file replaced all the time while three workers answer batches: no answer
// is older than what was on disk when its request was sent. Not on Windows, where a file
// being read cannot be replaced.
fn test_no_stale_answer_while_a_file_is_replaced() {
	$if windows {
		return
	}
	h2_dir_reset()
	defer {
		os.rmdir_all(h2_dir) or {}
	}
	h2_put('v.txt', '0 ')
	version := unsafe { &u64(malloc(8)) }
	stdatomic.store_u64(version, 0)
	last := u64(200)
	r := h2_router()
	mut readers := []thread int{}
	for _ in 0 .. 3 {
		readers << spawn h2_dir_reader(r, version, last)
	}
	for v in u64(1) .. last + 1 {
		// the size differs from that of the last 60: an inode number may come back
		h2_put('v.txt', '${v} ' + 'x'.repeat(int(v % 61)))
		stdatomic.store_u64(version, v)
		if v % 5 == 0 {
			h2_settle()
		} else {
			time.sleep(time.millisecond)
		}
	}
	assert readers.wait() == [0, 0, 0]
}
