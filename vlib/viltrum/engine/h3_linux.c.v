module engine

import viltrum.http1
import viltrum.http2

// HTTP/3 (RFC 9114) on the QUIC streams of quic_conn_linux.c.v. A request stream's
// HEADERS frame is decoded with QPACK (http2/qpack.v) into the fields HTTP/2 decodes
// into, and h2_head turns them into an HTTP/1.1 head, so the same checks, router and
// Ctx serve it; the response the handler wrote goes back as a HEADERS frame and a
// DATA frame, a file answer read into the stream as the client takes it.
//
// shortcut: deferred responses (Ctx.after, suspend, fetch), streamed responses and
// WebSocket are answered 501 over HTTP/3; they need a timer and a park keyed by
// stream rather than by socket.

const h3_err_frame_unexpected = u64(0x105)
const h3_err_frame = u64(0x106)
const h3_err_qpack = u64(0x200)

const h3_memo_slots = 32
const h3_memo_text = 512
const h3_memo_block = 384

// H3Memo is a response head encoded once: the same head text gets the same QPACK
// block, as the encoder keeps no state.
struct H3Memo {
mut:
	tn   int
	bn   int
	text [h3_memo_text]u8
	blk  [h3_memo_block]u8
}

// h3_open opens our control stream (id 3) with an empty SETTINGS frame: no dynamic
// table, no limits beyond the defaults.
fn (mut q Quic) h3_open(mut c QuicConn) {
	if c.peer_max_uni == 0 || !isnil(c.ctl) {
		return
	}
	mut st := if q.pool.len > 0 { q.pool.pop() } else { &QStream{} } // cold: once per connection
	st.reuse(3)
	st.served = true
	st.rx_fin = true
	st.tx_max = c.peer_uni
	st.tx << u8(0x00) // stream type: control
	st.tx << u8(0x04) // SETTINGS
	st.tx << u8(0x00) // length 0
	c.unsent += 3
	c.ctl = st
	q.enqueue(mut c, mut st)
}

// h3_request serves the request on a stream whose bytes have all come.
fn (mut q Quic) h3_request(mut c QuicConn, mut st QStream) {
	p := st.rx.data
	n := st.rx.len
	mut i := 0
	mut hs := -1 // the HEADERS frame's payload
	mut hl := 0
	mut ds := -1 // the first DATA payload
	mut dl := 0
	mut parts := 0
	for i < n {
		t, j := qv_get(p, n, i)
		l, k := qv_get(p, n, j)
		if j < 0 || k < 0 || u64(n - k) < l {
			q.close(mut c, h3_err_frame, true)
			return
		}
		match t {
			0x01 {
				if hs < 0 {
					hs = k
					hl = int(l)
				} else if ds >= 0 || parts > 0 {
					// trailers: not passed on
				} else {
					q.close(mut c, h3_err_frame_unexpected, true)
					return
				}
			}
			0x00 {
				if hs < 0 {
					q.close(mut c, h3_err_frame_unexpected, true)
					return
				}
				if ds < 0 {
					ds = k
					dl = int(l)
				}
				parts++
			}
			0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08, 0x09, 0x0d {
				q.close(mut c, h3_err_frame_unexpected, true)
				return
			}
			else {} // unknown and reserved types are skipped
		}

		i = k + int(l)
	}
	if hs < 0 {
		q.close(mut c, h3_err_frame, true) // no HEADERS: a malformed request (RFC 9114 4.1.2)
		return
	}
	mut w := q.w
	mut body := http1.view(w.h2req, 0, 0)
	if parts == 1 {
		body = http1.view(st.rx, ds, dl)
	} else if parts > 1 {
		// several DATA frames: their payloads joined
		unsafe {
			w.h2body.len = 0
		}
		mut x := hs + hl
		for x < n {
			t, j := qv_get(p, n, x)
			l, k := qv_get(p, n, j)
			if t == 0x00 {
				unsafe { w.h2body.push_many(&u8(p) + k, int(l)) }
			}
			x = k + int(l)
		}
		body = http1.view(w.h2body, 0, w.h2body.len)
	}
	unsafe {
		w.h2dec.len = 0 // the decoder appends: each request starts it empty, as h2_block does
	}
	r := http2.qpack_decode(http1.view(st.rx, hs, hl), mut w.h2dec, mut w.h2fs,
		w.opts.limits.max_header_bytes)
	if r == http2.qpack_bad {
		q.close(mut c, h3_err_qpack, true)
		return
	}
	if r == http2.qpack_too_large {
		q.h3_error(mut c, mut st, 431, 'request header fields too large')
		return
	}
	length := w.h2_head()
	if length < -1 || (length >= 0 && length != i64(body.len)) {
		q.h3_error(mut c, mut st, 400, 'malformed request') // H3_MESSAGE_ERROR, answered
		return
	}
	if body.len > w.opts.limits.max_body_bytes {
		q.h3_error(mut c, mut st, 413, 'request body too large')
		return
	}
	mut x := &w.ctx
	msg := http1.view(w.h2req, 0, w.h2req.len)
	http1.parse_head(msg, msg.len, mut x.head) or {
		q.h3_error(mut c, mut st, if err.code() >= 400 { err.code() } else { 400 }, err.msg())
		return
	}
	if x.head.nfields > w.opts.limits.max_headers {
		q.h3_error(mut c, mut st, 431, 'too many header fields')
		return
	}
	if w.opts.require_host && !x.head.host_seen {
		q.h3_error(mut c, mut st, 400, 'missing host header')
		return
	}
	unsafe {
		w.h2out.len = 0
	}
	x.out = w.h2out
	x.begin(msg)
	x.set_body(body)
	idx := w.run_chain(mut x)
	w.requests++
	w.h2out = x.out
	if x.deferred || !isnil(x.ws) || !isnil(x.st) {
		x.deferred = false
		x.fetching = false
		x.query_done()
		x.ws = unsafe { nil }
		x.st = unsafe { nil }
		q.h3_error(mut c, mut st, 501, 'not served over HTTP/3')
		return
	}
	w.answer_default(idx)
	w.h2out = x.out
	file_fd := x.file_fd
	x.file_fd = -1
	q.h3_respond(mut c, mut st, file_fd, x.file_off, x.file_left)
	if w.h2out.cap > shrink_wbuf_above {
		w.h2out = []u8{cap: write_buf_size} // cold: a large response
	}
}

// h3_error answers the stream with status and a short text.
fn (mut q Quic) h3_error(mut c QuicConn, mut st QStream, status int, reason string) {
	mut w := q.w
	mut x := &w.ctx
	x.head.method = .get
	x.head.minor = 1
	x.head.keep_alive = true
	x.head.nfields = 0
	unsafe {
		w.h2out.len = 0
	}
	x.out = w.h2out
	x.begin(http1.view(w.h2req, 0, 0))
	x.text(status, reason)
	w.h2out = x.out
	q.h3_respond(mut c, mut st, -1, 0, 0)
}

// h3_respond turns the HTTP/1.1 response in w.h2out into the stream's frames: the head
// as a QPACK HEADERS frame, the body (and the file after it, when file_fd >= 0) as one
// DATA frame, then the FIN.
fn (mut q Quic) h3_respond(mut c QuicConn, mut st QStream, file_fd int, file_off i64, file_left i64) {
	w := q.w
	out := w.h2out
	has_file := file_fd >= 0 && file_left > 0
	if file_fd >= 0 && !has_file {
		http1.close_file(file_fd)
	}
	// "HTTP/1.1 NNN Reason\r\n" ... "\r\n\r\n": a status HTTP/3 cannot carry (not three
	// digits, 1xx) or a head our writer did not make is the handler's fault
	mut hend := 9
	for hend + 3 < out.len && !(out[hend] == `\r` && out[hend + 1] == `\n` && out[hend + 2] == `\r`
		&& out[hend + 3] == `\n`) {
		hend++
	}
	if out.len < 13 || out[12] != ` ` || out[9] < `2` || out[9] > `9` || hend + 3 >= out.len {
		if has_file {
			http1.close_file(file_fd)
		}
		st.reset = true
		q.enqueue(mut c, mut st)
		return
	}
	blk, bn := q.h3_block(out, hend)
	body := hend + 4
	body_len := out.len - body
	q.take_buf(mut st, 1 + 8 + bn + 1 + 8 + body_len)
	unsafe {
		st.tx.len = 0
	}
	st.tx << u8(0x01)
	h3_varint(mut st.tx, u64(bn))
	unsafe { st.tx.push_many(blk, bn) }
	total := i64(body_len) + if has_file { file_left } else { 0 }
	if total > 0 {
		st.tx << u8(0x00)
		h3_varint(mut st.tx, u64(total))
		unsafe { st.tx.push_many(&u8(out.data) + body, body_len) }
	}
	if has_file {
		st.file_fd = file_fd
		st.file_off = file_off
		st.file_left = file_left
	}
	st.tx_fin = true
	c.unsent += i64(st.tx.len) + if has_file { file_left } else { 0 }
	q.enqueue(mut c, mut st)
}

fn h3_varint(mut b []u8, v u64) {
	mut t := [8]u8{}
	n := qv_put(&t[0], v)
	unsafe { b.push_many(&t[0], n) }
}

// h3_block is the QPACK block for the head in out[9..hend] (from the status code to
// the last field), from the memo when the same text was encoded before.
fn (mut q Quic) h3_block(out []u8, hend int) (&u8, int) {
	tn := hend - 9
	text := unsafe { &u8(out.data) + 9 }
	mut hsh := u32(2166136261)
	for k in 0 .. tn {
		hsh = (hsh ^ u32(unsafe { text[k] })) * 16777619
	}
	mut m := &q.memo[int(hsh % h3_memo_slots)]
	if m.tn == tn && m.bn > 0 && unsafe { vmemcmp(&m.text[0], text, tn) } == 0 {
		return &m.blk[0], m.bn
	}
	unsafe {
		q.blk.len = 0
	}
	http2.qpack_begin(mut q.blk)
	http2.qpack_field(mut q.blk, ':status', http1.str_view(out, 9, 3))
	mut p := 12
	for p + 1 < out.len && !(out[p] == `\r` && out[p + 1] == `\n`) {
		p++
	}
	p += 2
	for p < hend + 2 {
		ns := p
		for out[p] != `:` {
			p++
		}
		name := http1.str_view(out, ns, p - ns)
		p += 2 // ": "
		vs := p
		for out[p] != `\r` {
			p++
		}
		value := http1.str_view(out, vs, p - vs)
		p += 2
		if !h2_hop_by_hop(name) {
			http2.qpack_field(mut q.blk, name, value)
		}
	}
	if tn <= h3_memo_text && q.blk.len <= h3_memo_block {
		unsafe {
			vmemcpy(&m.text[0], text, tn)
			vmemcpy(&m.blk[0], q.blk.data, q.blk.len)
		}
		m.tn = tn
		m.bn = q.blk.len
	}
	return q.blk.data, q.blk.len
}
