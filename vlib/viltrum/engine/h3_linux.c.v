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

const h3_err_qpack_decoder = u64(0x202)

const h3_memo_slots = 32
const h3_memo_text = 512
const h3_memo_block = 384

// the dynamic table: at most h3_table_cap bytes of it, none below h3_table_min; the
// content-type values a worker keeps an entry for
const h3_table_cap = u32(4096)
const h3_table_min = u32(128)
const h3_ct_max = 8
const h3_entry_overhead = 32 // RFC 9204 3.2.1
const h3_name_date = 6 // static table names
const h3_name_content_type = 44

// what a client's unidirectional stream is (QuicConn.uni_kind): 0 until its type came
const h3_uni_control = u8(1)
const h3_uni_decoder = u8(2)
const h3_uni_other = u8(3)

// H3Memo is a response head encoded once with literals and the static table:
// blk[2..sn] holds :status and the plain fields, blk[sn..dn] content-type and
// blk[dn..bn] Date when a dynamic table entry can stand for them (ct >= 0, date_seq
// set). A connection without one sends blk whole.
struct H3Memo {
mut:
	tn       int
	bn       int
	sn       int
	dn       int
	ct       int = -1 // Quic.cts index
	dt       int // where the Date value is in text
	date_seq u32
	text     [h3_memo_text]u8
	blk      [h3_memo_block]u8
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
	x.proto = 3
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
	mem := x.file_mem
	x.file_mem = unsafe { nil }
	q.h3_respond(mut c, mut st, file_fd, x.file_off, x.file_left, mem)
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
	q.h3_respond(mut c, mut st, -1, 0, 0, unsafe { nil })
}

// h3_respond turns the HTTP/1.1 response in w.h2out into the stream's frames: the head
// as a QPACK HEADERS frame, the body (and the file after it, when file_fd >= 0) as one
// DATA frame, then the FIN. A body in the file cache (Ctx.file_mem) comes from mem.
fn (mut q Quic) h3_respond(mut c QuicConn, mut st QStream, file_fd int, file_off i64, file_left i64, mem &u8) {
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
	blk, bn := q.h3_block(mut c, out, hend)
	mut bp := unsafe { &u8(out.data) + hend + 4 }
	mut body_len := out.len - hend - 4
	if !isnil(mem) {
		bp = unsafe { mem }
		body_len = int(file_left)
	}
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
		unsafe { st.tx.push_many(bp, body_len) }
	}
	if has_file {
		st.file_fd = file_fd
		st.file_off = file_off
		st.file_left = file_left
	}
	st.tx_fin = true
	if c.unsent == 0 {
		c.out_ns = q.now // the write timeout runs from here
	}
	c.unsent += i64(st.tx.len) + if has_file { file_left } else { 0 }
	q.enqueue(mut c, mut st)
}

fn h3_varint(mut b []u8, v u64) {
	mut t := [8]u8{}
	n := qv_put(&t[0], v)
	unsafe { b.push_many(&t[0], n) }
}

// h3_block is the QPACK block for the head in out[9..hend] (from the status code to
// the last field), from the memo when the same text was encoded before. On a
// connection with a dynamic table, content-type and Date become one-byte references
// once the client has acknowledged their entries.
fn (mut q Quic) h3_block(mut c QuicConn, out []u8, hend int) (&u8, int) {
	tn := hend - 9
	text := unsafe { &u8(out.data) + 9 }
	mut hsh := u32(2166136261)
	for k in 0 .. tn {
		hsh = (hsh ^ u32(unsafe { text[k] })) * 16777619
	}
	mut m := &q.memo[int(hsh % h3_memo_slots)]
	hit := m.tn == tn && m.bn > 0 && unsafe { vmemcmp(&m.text[0], text, tn) } == 0
	if !hit && !q.h3_memo(mut m, out, hend) {
		return q.blk.data, q.blk.len // too long to keep: literals
	}
	if (m.ct < 0 && m.date_seq == 0) || (c.qp_cap == 0 && !q.h3_table(mut c)) {
		return &m.blk[0], m.bn
	}
	// an entry the table lacks is inserted for the heads after this one: this one
	// refers only to entries the client has acknowledged, so its stream never blocks
	mut ct_abs := -1
	if m.ct >= 0 {
		e := c.qp_ct[m.ct]
		if e == 0 {
			v := q.cts[m.ct]
			if q.h3_insert(mut c, h3_name_content_type, 12, v.str, v.len) {
				c.qp_ct[m.ct] = c.qp_ins
			}
		} else if e - 1 < c.qp_krc {
			ct_abs = int(e - 1)
		}
	}
	mut date_abs := -1
	if m.date_seq != 0 {
		if m.date_seq == c.qp_date_seq {
			if c.qp_date_abs < c.qp_krc {
				date_abs = int(c.qp_date_abs)
			}
		} else if m.date_seq > c.qp_date_seq {
			// shortcut: entries are never evicted, so once the table is full (about a
			// minute of dates at 4 KiB) Date goes as a literal again; evicting needs
			// the client's Section Acknowledgments counted per entry
			if q.h3_insert(mut c, h3_name_date, 4, &m.text[m.dt], 29) {
				c.qp_date_seq = m.date_seq
				c.qp_date_abs = c.qp_ins - 1
			}
		}
	}
	if ct_abs < 0 && date_abs < 0 {
		return &m.blk[0], m.bn
	}
	ric := if ct_abs > date_abs { ct_abs + 1 } else { date_abs + 1 }
	unsafe {
		q.blk.len = 0
	}
	// Required Insert Count (RFC 9204 4.5.1.1), and a Base equal to it
	http2.qpack_int(mut q.blk, 0, 8, ric % (2 * int(c.qp_peer_cap / 32)) + 1)
	q.blk << u8(0)
	unsafe { q.blk.push_many(&m.blk[2], m.sn - 2) }
	if ct_abs >= 0 {
		http2.qpack_int(mut q.blk, 0x80, 6, ric - 1 - ct_abs)
	} else {
		unsafe { q.blk.push_many(&m.blk[m.sn], m.dn - m.sn) }
	}
	if date_abs >= 0 {
		http2.qpack_int(mut q.blk, 0x80, 6, ric - 1 - date_abs)
	} else {
		unsafe { q.blk.push_many(&m.blk[m.dn], m.bn - m.dn) }
	}
	return q.blk.data, q.blk.len
}

// h3_memo encodes the head in out[9..hend] into m, in the layout H3Memo describes;
// false when it is too long to keep, the block then in q.blk.
fn (mut q Quic) h3_memo(mut m H3Memo, out []u8, hend int) bool {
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
	mut ct := ''
	mut date := -1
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
		if name.len == 12 && eq_lower(name, 'content-type') && ct.len == 0 {
			ct = value
		} else if name.len == 4 && eq_lower(name, 'date') && value.len == 29 && date < 0 {
			date = vs
		} else if !h2_hop_by_hop(name) {
			http2.qpack_field(mut q.blk, name, value)
		}
	}
	m.ct = -1
	if ct != '' {
		at := q.blk.len
		http2.qpack_field(mut q.blk, 'content-type', ct)
		if q.blk.len - at > 1 { // not a static entry already
			m.ct = q.h3_ct(ct)
		}
		m.sn = if m.ct >= 0 { at } else { q.blk.len }
	} else {
		m.sn = q.blk.len
	}
	m.dn = q.blk.len
	m.date_seq = 0
	if date >= 0 {
		d := unsafe { &u8(out.data) + date }
		if unsafe { vmemcmp(&q.last_date[0], d, 29) } != 0 {
			unsafe { vmemcpy(&q.last_date[0], d, 29) }
			q.date_seq++
		}
		m.date_seq = q.date_seq
		m.dt = date - 9
		http2.qpack_field(mut q.blk, 'date', http1.str_view(out, date, 29))
	}
	tn := hend - 9
	if tn > h3_memo_text || q.blk.len > h3_memo_block {
		m.bn = 0
		return false
	}
	unsafe {
		vmemcpy(&m.text[0], &u8(out.data) + 9, tn)
		vmemcpy(&m.blk[0], q.blk.data, q.blk.len)
	}
	m.tn = tn
	m.bn = q.blk.len
	return true
}

// h3_ct is the index in q.cts of a content-type value, kept the first time it is
// seen; -1 once h3_ct_max are kept.
fn (mut q Quic) h3_ct(v string) int {
	for k in 0 .. q.ncts {
		if q.cts[k] == v {
			return k
		}
	}
	if q.ncts == h3_ct_max {
		return -1
	}
	q.cts[q.ncts] = v.clone() // cold: once per value a worker serves
	q.ncts++
	return q.ncts - 1
}

// h3_table opens our QPACK encoder stream and sets the dynamic table's capacity, once
// the client's SETTINGS allow a table; false while they do not.
fn (mut q Quic) h3_table(mut c QuicConn) bool {
	if c.qp_peer_cap < h3_table_min || c.peer_max_uni < 2 || isnil(c.ctl) || !isnil(c.qenc) {
		return false
	}
	tcap := if c.qp_peer_cap < h3_table_cap { c.qp_peer_cap } else { h3_table_cap }
	mut st := if q.pool.len > 0 { q.pool.pop() } else { &QStream{} } // cold: once per connection
	st.reuse(7)
	st.served = true
	st.rx_fin = true
	st.tx_max = c.peer_uni
	st.tx << u8(0x02) // stream type: QPACK encoder
	http2.qpack_int(mut st.tx, 0x20, 5, int(tcap)) // Set Dynamic Table Capacity
	c.qenc = st
	c.qp_cap = tcap
	q.enqueue(mut c, mut st)
	return true
}

// h3_insert sends an Insert with Name Reference (a static table name) on the encoder
// stream; false when the entry does not fit in what is left of the table.
fn (mut q Quic) h3_insert(mut c QuicConn, name_idx int, name_len int, v &u8, vl int) bool {
	size := u32(name_len + vl + h3_entry_overhead)
	if c.qp_used + size > c.qp_cap {
		return false
	}
	mut st := c.qenc
	http2.qpack_int(mut st.tx, 0xc0, 6, name_idx)
	http2.qpack_int(mut st.tx, 0, 7, vl)
	unsafe { st.tx.push_many(v, vl) }
	c.qp_used += size
	c.qp_ins++
	q.enqueue(mut c, mut st)
	return true
}

// h3_uni reads what came on one of the client's unidirectional streams (RFC 9114
// 6.2): the SETTINGS on its control stream and the instructions on its QPACK decoder
// stream; the rest is dropped. What is cut short stays in st.rx for the next STREAM
// frame. False when it closed the connection.
fn (mut q Quic) h3_uni(mut c QuicConn, k int, mut st QStream) bool {
	n := st.rx.len
	mut i := 0
	if c.uni_kind[k] == 0 {
		if n == 0 {
			return true
		}
		t, j := qv_get(st.rx.data, n, 0)
		if j < 0 {
			return true
		}
		c.uni_kind[k] = match t {
			0x00 { h3_uni_control }
			0x03 { h3_uni_decoder }
			else { h3_uni_other }
		}

		i = j
	}
	kind := c.uni_kind[k]
	i = if kind == h3_uni_control {
		q.h3_control(mut c, k, st.rx, i)
	} else if kind == h3_uni_decoder {
		q.h3_decoder(mut c, st.rx, i)
	} else {
		n
	}
	if i < 0 {
		return false
	}
	drop_front(mut st.rx, i)
	return true
}

// h3_control reads the client's control stream frames in b from at: the SETTINGS
// whole, the others skipped as they come. Where it stopped.
fn (mut q Quic) h3_control(mut c QuicConn, k int, b []u8, at int) int {
	mut i := at
	for i < b.len {
		if c.uni_skip[k] > 0 {
			d := if u64(b.len - i) < c.uni_skip[k] { b.len - i } else { int(c.uni_skip[k]) }
			c.uni_skip[k] -= u64(d)
			i += d
			continue
		}
		t, j := qv_get(b.data, b.len, i)
		if j < 0 {
			break
		}
		l, x := qv_get(b.data, b.len, j)
		if x < 0 {
			break
		}
		if t == 0x04 && l <= 1024 {
			if u64(b.len - x) < l {
				break
			}
			q.h3_settings(mut c, b, x, x + int(l))
			i = x + int(l)
		} else {
			c.uni_skip[k] = l
			i = x
		}
	}
	return i
}

// h3_settings takes the client's SETTINGS in b[from..to]: the dynamic table it lets
// us fill.
fn (mut q Quic) h3_settings(mut c QuicConn, b []u8, from int, to int) {
	mut i := from
	for i < to {
		id, j := qv_get(b.data, to, i)
		if j < 0 {
			return
		}
		v, x := qv_get(b.data, to, j)
		if x < 0 {
			return
		}
		if id == 0x01 { // SETTINGS_QPACK_MAX_TABLE_CAPACITY
			c.qp_peer_cap = if v > u64(1) << 30 { u32(1) << 30 } else { u32(v) }
		}
		i = x
	}
}

// h3_decoder reads the client's QPACK decoder stream instructions in b from at (RFC
// 9204 4.4). An Insert Count Increment moves the Known Received Count; the others need
// nothing, as entries are never evicted. Where it stopped, -1 when it closed the
// connection.
fn (mut q Quic) h3_decoder(mut c QuicConn, b []u8, at int) int {
	mut i := at
	for i < b.len {
		x := b[i]
		if x & 0x80 != 0 {
			_, j := http2.qpack_read_int(b, i, 7) // Section Acknowledgment
			if j < 0 {
				break
			}
			i = j
		} else if x & 0x40 != 0 {
			_, j := http2.qpack_read_int(b, i, 6) // Stream Cancellation
			if j < 0 {
				break
			}
			i = j
		} else {
			v, j := http2.qpack_read_int(b, i, 6) // Insert Count Increment
			if j < 0 {
				break
			}
			if v == 0 || u64(c.qp_krc) + u64(v) > u64(c.qp_ins) {
				q.close(mut c, h3_err_qpack_decoder, true)
				return -1
			}
			c.qp_krc += u32(v)
			i = j
		}
	}
	return i
}
