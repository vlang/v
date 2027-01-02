module engine

import time
import viltrum.http1
import viltrum.http2
import viltrum.router
import viltrum.driver

pub const read_buf_size = 8 * 1024
pub const write_buf_size = 16 * 1024

// buffers one large request or response grew past these are given back when done
const shrink_rbuf_above = 64 * 1024
const shrink_wbuf_above = 256 * 1024
// Write buffers grown past write_buf_size a worker keeps for output that needs one
// (HTTP/2 answers a read's requests into one), apart from the rest: every connection
// takes a write buffer at some point, the handshake's read-ahead included, so a pool
// of grown buffers would end up a grown buffer per connection ever busy at once.
const big_pool_max = 32

// Conn is one client connection. A worker keeps the Conn after the connection closes and
// reuses it for its next accepted connection. Most open connections wait for their client,
// so what only a connection being served needs is lent to it (Io).
@[heap]
pub struct Conn {
pub mut:
	// What every event reads or writes comes first, together: with many connections held
	// each request finds its Conn out of the cache, and pays for every line it touches.
	fd          int = -1
	deadline_ms i64
	gen         u32 // per worker, unique per connection, so a stale timer cannot answer a newer one
	close_after bool
	out_armed   bool // EPOLLOUT registered: output pending, reading paused
	reading     bool // part of a request is buffered
	waiting     bool // a deferred response is pending; requests behind it wait
	big_out     bool // a response grew wbuf: lend gives it a grown one from bpool first
	hs_queued   bool // its next handshake step waits in the worker's queue (Loop.next_handshake)
	sending     bool // its output waits in the worker's batch of sends; Loop.send_batch finishes the flush
	h2_ok       bool // HTTP/2 is allowed and the first bytes may be its preface
	h2_only     bool // with h2_ok: the first bytes must be the preface, HTTP/1.1 is refused
	// closing: the client may still be sending (a refused request, input dropped
	// behind a close), so the engine drains it before closing (Loop.linger)
	linger    bool
	lingering bool
	counted   bool // holds a max_conns slot
	io        &Io                  = idle_io      // its own while it is being served, else idle_io, which nothing may write
	tls       &TlsConn             = unsafe { nil } // the TLS session while this connection is TLS
	h2        &H2Conn              = unsafe { nil } // HTTP/2, once the connection speaks it (h2.v)
	st        &http1.StreamHandler = unsafe { nil } // a streaming response (Ctx.stream), from its head until it ends (stream.v)
	ws        &http1.WsHandler     = unsafe { nil } // WebSocket, once the connection is upgraded
	// one word together
	wait_serial u32  // the timer that answers the deferred response; a kick moves it on
	touched     bool // in the worker's list of connections to flush
	ws_closing  bool // our Close went out
	ws_frag     u8   // the opcode of the message in live.ws_msg, 0 when none is in progress
	// The rest only some requests touch.
	send_slot i16 // where in the batch of sends, below ring_entries
	ws_proto  i16 // the subprotocol's index, -1 for none
	tls_keep  &TlsConn = unsafe { nil } // kept across connections so mbedtls' buffers are reused
	h2_keep   &H2Conn  = unsafe { nil } // kept across connections, tables and buffers included
	live      &Live    = unsafe { nil } // not nil while st or ws is set, and kept across connections
	data      voidptr // the callbacks' own, for st or ws
}

// Io is what a connection needs only while it is being served: from the first byte of a
// request until its response is out, a deferred response and a file included. The worker
// lends it from a pool, its buffers in it (lend, settle).
@[heap]
pub struct Io {
pub mut:
	rbuf       []u8
	wbuf       []u8
	woff       int // bytes of wbuf already sent
	file_fd    int = -1 // a file answer being streamed after wbuf: the open file
	frame      http1.Frame
	pending    Pending
	file_off   i64 // where file_fd is, and what is left of it
	file_left  i64
	linger_end i64
}

// idle_io is the Io of every connection that holds none, shared by all workers: its empty
// buffers and absent file read as what a quiet connection has. Take one of its own with
// lend or hold before writing.
const idle_io = &Io{}

// Live is what a connection needs only as a stream or a WebSocket. It is made when a Conn
// first becomes one, so that a connection that never does (most of the open ones) costs
// less: see test_conn_size.
@[heap]
struct Live {
mut:
	st_chunked bool
	st_sse     bool
	st_close   bool     // the connection closes when the stream ends
	st_serial  u32      // counts the connection's streams, so a timer cannot reach a later one
	st_last    i64      // when the stream last wrote, in time.ticks() ms, for the heartbeat
	ws_msg     []u8     // a fragmented message being put back together
	ws_code    int      // the code on_close reports
	subs       []&Topic // topics this connection is subscribed to
}

// go_live makes c.live for a stream or a WebSocket. cold: once per Conn that ever is one.
fn (mut c Conn) go_live() {
	if isnil(c.live) {
		c.live = &Live{}
	}
}

// Pending is what survives of a request whose response was deferred (Ctx.after).
struct Pending {
mut:
	cb         http1.Resume = nil
	arg        u64
	token      u64          // App.wake; 0 when this wait is only a timer
	driver_val u64          // what c.resumed() gives its callback
	due        u64          // time.sys_mono_now() ns
	method     http1.Method // before the one-byte fields: they share its word
	driver_err driver.ResumedErr
	parking    bool // Ctx.park: a driver's resume or the timer answers it
	close      bool
	minor      u8
}

pub fn new_conn() &Conn {
	return &Conn{
		io: &Io{
			rbuf: []u8{cap: read_buf_size}
			wbuf: []u8{cap: write_buf_size}
		}
	}
}

// reset prepares a reused Conn for a new connection on fd.
pub fn (mut c Conn) reset(fd int) {
	c.fd = fd
	if !c.idle() {
		c.io.clear()
	}
	c.close_after = false
	c.out_armed = false
	c.reading = false
	c.counted = false
	c.waiting = false
	c.big_out = false
	c.tls = unsafe { nil }
	c.hs_queued = false
	c.h2 = unsafe { nil }
	c.h2_ok = false
	c.h2_only = false
	c.st = unsafe { nil }
	c.ws = unsafe { nil }
	c.ws_closing = false
	c.data = nil
	c.linger = false
	c.lingering = false
}

// idle reports whether c holds no Io of its own.
@[inline]
fn (c &Conn) idle() bool {
	return voidptr(c.io) == voidptr(idle_io)
}

// clear drops what is buffered and the framing state.
fn (mut o Io) clear() {
	unsafe {
		o.rbuf.len = 0
		o.wbuf.len = 0
	}
	o.woff = 0
	o.frame.reset()
}

// Worker serves the requests of one event loop. It owns the Ctx, the Date cache
// and the gzip state, so requests share nothing across threads.
@[heap]
pub struct Worker {
pub mut:
	ctx http1.Ctx
	// what every turn or request touches, together (see http1.Context)
	r        &router.Router
	hub      &Hub = unsafe { nil } // where publish and send go; nil drops them (handle_raw)
	requests u64
	timers   Timers // deferred responses, earliest first
	// what no connection holds (lend, settle): Ios with both their buffers, Ios without, and
	// buffers without an Io
	ios   IoPool
	bare  IoPool
	rpool BufPool
	wpool BufPool
	ready []&Peer // the HTTP client's peers to connect or write on this turn (client.v)
	fails []Fail  // and its fetches to answer at once
	opts  Options
	m     router.Match
	// the rest only some of them do
	gen     u32 // last Conn.gen handed out
	ws      http1.Ws
	ws_held int // bytes of fragmented WebSocket messages being joined, all connections
	st      http1.Stream
	topics  map[string]&Topic // this worker's subscribers per topic
	bpool   BufPool           // grown write buffers, at most big_pool_max (lend_big)
	// TLS 1.3 record buffers no connection holds (tls13_linux.c.v)
	tin_pool  BufPool
	tout_pool BufPool
	// HTTP/2 scratch (h2.v), sized on the first HTTP/2 connection: decoded fields, the
	// request as an HTTP/1.1 head and its body, the response the handler wrote, and
	// its header block, and its trailer fields as lines
	h2dec  []u8
	h2fs   http2.Fields
	h2req  []u8
	h2body []u8
	h2out  []u8
	h2blk  []u8
	h2tr   []u8
	// the HTTP client (client.v): a pool per upstream, and closed peers kept for reuse
	pools     []Pool
	peer_free []&Peer
	refused   http1.HttpError // why frame_fast_n refused the last request
}

pub fn new_worker(r &router.Router, opts Options, index int) &Worker {
	mut w := &Worker{
		ctx:  http1.Ctx.new()
		r:    r
		opts: opts
	}
	w.ctx.send_date = opts.send_date
	w.ctx.server = opts.server_header
	w.ctx.deflater = http1.new_deflater()
	w.ctx.worker = index
	w.ws.worker = index
	w.st.worker = index
	for spec in opts.upstreams {
		w.pools << Pool{
			spec: spec
		}
	}
	return w
}

// A connection holds an Io, and buffers in it, only while there is something in them. The
// event loop lends a connection both from the worker's pools before it reads from or
// writes to it, and takes them back once the event is handled, or only a buffer left empty
// when the connection still needs the rest. A connection waiting on its client or a topic
// then costs its Conn alone, one waiting on a timer or a driver an Io without buffers, and
// under keep-alive load the pools stay at a few of each per worker. Requests are parsed
// and answered within one event, so nothing points into a buffer across events but what
// is still in it.

// IoPool is a stack of free Ios, written through a pointer as BufPool is.
struct IoPool {
mut:
	slots []&Io // the first n are free; slots only grows, on the cold path
	n     int
}

@[inline]
fn (mut p IoPool) take() &Io {
	if p.n == 0 {
		return &Io{} // cold: past the most connections ever served at once
	}
	p.n--
	return unsafe { *(&&Io(p.slots.data) + p.n) }
}

@[inline]
fn (mut p IoPool) put(o &Io) {
	if p.n == p.slots.len {
		p.slots << unsafe { o } // cold: grows to the most connections ever served at once
	} else {
		unsafe {
			*(&&Io(p.slots.data) + p.n) = o
		}
	}
	p.n++
}

// BufPool is a stack of free buffers. Lend and settle run on every event, and V's
// array pop, push, element store and empty literal each go through runtime calls and
// a memcpy of the array header, so the slots are written through a pointer: a move
// is a plain struct copy.
struct BufPool {
mut:
	slots []BufSlot // the first n hold free buffers; slots only grows, on the cold path
	n     int
	empty []u8 // what a connection holds without a buffer
}

struct BufSlot {
mut:
	b []u8
}

// take is a free buffer, or a new one of cap size when none is.
@[inline]
fn (mut p BufPool) take(size int) []u8 {
	if p.n == 0 {
		return []u8{cap: size} // cold: past the most connections ever busy at once
	}
	p.n--
	mut s := unsafe { &BufSlot(p.slots.data) + p.n }
	b := s.b
	s.b = p.empty // the pool no longer holds what a connection does
	return b
}

// put keeps b, which the caller emptied, for the next take.
@[inline]
fn (mut p BufPool) put(b []u8) {
	if p.n == p.slots.len {
		p.slots << BufSlot{
			b: unsafe { b }
		} // cold: grows to the most connections ever busy at once
	} else {
		mut s := unsafe { &BufSlot(p.slots.data) + p.n }
		s.b = unsafe { b }
	}
	p.n++
}

// hold gives c an Io of its own, if it has none.
@[inline]
fn (mut w Worker) hold(mut c Conn) {
	if c.idle() {
		c.io = if w.ios.n > 0 { w.ios.take() } else { w.bare.take() }
	}
}

// spare_buffers moves the buffers of a free Io to the pools lend takes single ones from. A
// connection that waited holds an Io without buffers: a new pair for it each time, while
// free Ios keep theirs, would end as a pair for every connection that ever waits.
fn (mut w Worker) spare_buffers() {
	if w.ios.n > 0 {
		mut o := w.ios.take()
		w.rpool.put(o.rbuf)
		w.wpool.put(o.wbuf)
		o.rbuf = w.rpool.empty
		o.wbuf = w.wpool.empty
		w.bare.put(o)
	}
}

// lend gives c an Io with a read and a write buffer, if it has none. Inlined, like settle
// and give_back: all three run on every event.
@[inline]
pub fn (mut w Worker) lend(mut c Conn) {
	w.hold(mut c)
	if c.io.rbuf.cap == 0 {
		if w.rpool.n == 0 {
			w.spare_buffers()
		}
		c.io.rbuf = w.rpool.take(read_buf_size)
	}
	if _unlikely_(c.big_out) {
		// a connection whose responses outgrow write_buf_size (a large page, from a
		// deferred callback too) would grow a fresh one every time
		w.lend_big(mut c)
	}
	if c.io.wbuf.cap == 0 {
		if w.wpool.n == 0 {
			w.spare_buffers()
		}
		c.io.wbuf = w.wpool.take(write_buf_size)
	}
	if !isnil(c.tls) {
		mut t := c.tls
		w.tls_lend(mut t)
	}
}

// settle takes back c's Io once nothing is in it, or else its buffers that are empty: rbuf
// with no request in part, wbuf with nothing left in it, even while the socket is full
// (what waits then is in the TLS session's records, or a file, which do not need wbuf;
// flush lends it again).
@[inline]
pub fn (mut w Worker) settle(mut c Conn) {
	if c.io.rbuf.len == 0 && c.io.wbuf.len == 0 && !c.waiting && c.io.file_fd < 0 && !c.lingering {
		if !c.idle() {
			w.release(mut c)
		}
	} else {
		if c.io.rbuf.len == 0 && c.io.rbuf.cap > 0 {
			w.give_back(mut c, true)
		}
		if c.io.wbuf.len == 0 && c.io.wbuf.cap > 0 {
			w.give_back(mut c, false)
		}
	}
	if !isnil(c.tls) {
		mut t := c.tls
		w.tls_settle(mut t, false)
	}
	$if viltrum_debug ? {
		if idle_io.rbuf.cap != 0 || idle_io.wbuf.cap != 0 || idle_io.woff != 0
			|| idle_io.file_fd != -1 || idle_io.file_left != 0 || idle_io.linger_end != 0
			|| idle_io.pending.token != 0 || idle_io.frame.head_end != 0 {
			panic('viltrum: a connection without an Io was written to')
		}
	}
}

// release returns c's Io, which holds nothing any more, to the pool with its buffers. One
// that grew is not left in it (give_back), and an Io without both goes to bare.
@[inline]
fn (mut w Worker) release(mut c Conn) {
	c.io.woff = 0
	if _unlikely_(c.io.rbuf.cap != read_buf_size || c.io.wbuf.cap != write_buf_size) {
		if c.io.rbuf.cap > 0 {
			w.give_back(mut c, true)
		}
		if c.io.wbuf.cap > 0 {
			w.give_back(mut c, false)
		}
		w.bare.put(c.io)
	} else {
		w.ios.put(c.io)
	}
	c.io = idle_io
}

// give_back returns c's read (or write) buffer to the pool, emptied: a grown write
// buffer to bpool while it has room. One that a large request or response grew past
// what is worth keeping goes to the GC instead.
@[inline]
fn (mut w Worker) give_back(mut c Conn, read bool) {
	if read {
		if c.io.rbuf.cap <= shrink_rbuf_above {
			unsafe {
				c.io.rbuf.len = 0
			}
			w.rpool.put(c.io.rbuf)
		}
		c.io.rbuf = w.rpool.empty
	} else {
		unsafe {
			c.io.wbuf.len = 0
		}
		if c.io.wbuf.cap <= write_buf_size {
			w.wpool.put(c.io.wbuf)
		} else if c.io.wbuf.cap <= shrink_wbuf_above {
			c.big_out = true
			if w.bpool.n < big_pool_max {
				w.bpool.put(c.io.wbuf)
			}
		}
		c.io.wbuf = w.wpool.empty
		c.io.woff = 0
	}
}

// lend_big swaps c's empty write buffer for a grown one, if bpool has one: for output
// that would grow it (HTTP/2), so it is not grown again for every read.
@[inline]
fn (mut w Worker) lend_big(mut c Conn) {
	if c.io.wbuf.len == 0 && c.io.wbuf.cap <= write_buf_size && w.bpool.n > 0 {
		if c.io.wbuf.cap > 0 {
			w.wpool.put(c.io.wbuf)
		}
		c.io.wbuf = w.bpool.take(0)
	}
}

// is_http10 reports whether the request line at buf[off..] ends in HTTP/1.0; HTTP/1.0
// clients do not understand 100 Continue.
fn is_http10(buf []u8, off int) bool {
	mut i := off
	for i < buf.len && buf[i] != `\r` {
		i++
	}
	return i > off && i < buf.len && buf[i - 1] == `0`
}

// process serves every complete request buffered in c.io.rbuf, appending responses to
// c.io.wbuf, and compacts what is left. It never touches the socket.
pub fn (mut w Worker) process(mut c Conn) {
	if !isnil(c.ws) {
		w.ws_process(mut c)
		return
	}
	if !isnil(c.h2) {
		w.h2_process(mut c)
		return
	}
	if c.h2_ok {
		// the first bytes on a listener that also speaks HTTP/2 with prior knowledge
		match h2_preface_state(c.io.rbuf) {
			1 {
				w.h2_open(mut c)
				w.h2_process(mut c)
				return
			}
			0 {
				c.reading = true // a preface cut short runs under the read timeout
				return
			}
			-2 {
				// an HTTP/2 preface gone wrong (RFC 9113 3.4)
				w.h2_open(mut c)
				w.h2_fail(mut c, http2.err_protocol)
				return
			}
			else {
				if c.h2_only {
					// not HTTP/2, on a listener that speaks nothing else (RFC 9113 3.4)
					w.h2_open(mut c)
					w.h2_fail(mut c, http2.err_protocol)
					return
				}
				c.h2_ok = false
			}
		}
	}
	mut off := 0
	// requests behind a deferred response, a file being sent or a stream wait their turn
	for !c.close_after && !c.waiting && c.io.file_fd < 0 && isnil(c.st) && off < c.io.rbuf.len
		&& c.io.wbuf.len < w.opts.max_pending {
		if c.io.frame.head_end == 0 {
			// empty lines before a request line are ignored (RFC 9112 2.2): some
			// clients send a CRLF after a POST body
			for off + 1 < c.io.rbuf.len && c.io.rbuf[off] == `\r` && c.io.rbuf[off + 1] == `\n` {
				off += 2
			}
			if off == c.io.rbuf.len {
				break
			}
		}
		msg := http1.view(c.io.rbuf, off, c.io.rbuf.len - off)
		resumed := c.io.frame.head_end != 0
		n := http1.frame_fast_n(msg, mut c.io.frame, mut w.ctx.head, w.opts.limits, mut w.refused)
		if _unlikely_(n == -2) {
			w.refuse(mut c, w.refused)
			off = c.io.rbuf.len
			break
		}
		if n < 0 {
			if c.io.frame.expect_continue && !c.io.frame.continue_sent && !is_http10(c.io.rbuf, off) {
				http1.append_str(mut c.io.wbuf, 'HTTP/1.1 100 Continue\r\n\r\n')
				c.io.frame.continue_sent = true
			}
			break
		}
		if _unlikely_(resumed) {
			http1.parse_head(msg, c.io.frame.head_end, mut w.ctx.head) or {
				w.refuse(mut c, err)
				off = c.io.rbuf.len
				break
			}
		}
		w.serve(mut c, http1.view(msg, 0, n))
		off += n
		c.io.frame.reset()
		if !isnil(c.ws) {
			break // what follows the upgrade is WebSocket frames
		}
	}
	if _unlikely_(c.close_after) {
		c.linger = c.linger || off < c.io.rbuf.len
		off = c.io.rbuf.len
	}
	c.reading = off < c.io.rbuf.len && isnil(c.ws) && isnil(c.st)
	if off > 0 {
		rest := c.io.rbuf.len - off
		if rest > 0 {
			unsafe { C.memmove(c.io.rbuf.data, &u8(c.io.rbuf.data) + off, rest) }
		}
		unsafe {
			c.io.rbuf.len = rest
		}
	}
}

fn (mut w Worker) serve(mut c Conn, msg []u8) {
	mut x := &w.ctx
	w.park_names(mut c)
	// head already parsed by frame_fast in the caller, do not re-parse
	if _unlikely_(x.head.nfields > w.opts.limits.max_headers) {
		w.refuse(mut c, http1.HttpError{
			status: 431
			reason: 'too many header fields'
		})
		return
	}
	if _unlikely_(w.opts.require_host && x.head.minor == 1 && !x.head.host_seen) {
		w.refuse(mut c, http1.HttpError{
			status: 400
			reason: 'missing host header'
		})
		return
	}
	x.out = c.io.wbuf
	x.begin(msg)
	if _unlikely_(c.io.frame.chunked) {
		x.set_chunked_body(c.io.frame.head_end)
	} else {
		x.set_body(http1.view(msg, c.io.frame.head_end, c.io.frame.content_length))
	}
	idx := w.run_chain(mut x)
	w.finish(mut c, idx)
	w.requests++
	$if viltrum_debug ? {
		// Poison the request so a handler that kept a view reads garbage in tests.
		unsafe { C.memset(msg.data, 0xA5, msg.len) }
	}
}

// run_chain routes the request in x and runs its chain; the route lookup's result
// (an index, or router.not_found / method_not_allowed) picks the default answer.
fn (mut w Worker) run_chain(mut x http1.Ctx) int {
	idx := w.r.find(x.head.method, x.path(), mut w.m)
	if idx >= 0 {
		x.chain = w.r.routes[idx].chain
		x.nparams = w.m.n
		if w.m.n > 0 {
			x.param_names = w.r.routes[idx].param_names
		}
		for k in 0 .. w.m.n {
			x.params[k] = http1.Span{
				start: x.head.path.start + w.m.spans[k].start
				len:   w.m.spans[k].len
			}
		}
	} else if idx == router.method_not_allowed {
		x.chain = w.r.on_405
		x.allow = w.r.allowed(x.path())
	} else if x.head.method == .options && x.path() == '*' {
		// OPTIONS * asks about the server, not a resource (RFC 9110 9.3.7); the parser
		// lets "*" through only with OPTIONS
		x.no_content(200)
		return idx
	} else {
		x.chain = w.r.on_404
	}
	if x.chain.len > 0 {
		x.chain[0](mut x)
	}
	if !x.stat_share {
		x.stat_turn++ // any handler but static_files may have changed a file
	}
	x.stat_share = false
	return idx
}

// resume writes the response deferred on c; the caller then serves what was
// pipelined behind it (process).
pub fn (mut w Worker) resume(mut c Conn) {
	token := c.io.pending.token
	c.io.pending.token = 0
	if token != 0 && !isnil(w.hub) {
		w.hub.clear(token)
	}
	c.waiting = false
	mut x := &w.ctx
	x.out = c.io.wbuf
	x.begin_resumed(c.io.pending.method, int(c.io.pending.minor), !c.io.pending.close)
	x.park_resumed = driver.Resumed{
		err: c.io.pending.driver_err
		val: c.io.pending.driver_val
	}
	w.park_names(mut c) // cb may park again
	c.io.pending.cb(mut x, c.io.pending.arg)
	w.reply_done()
	w.finish(mut c, 0)
}

// next_serial is the serial after s; 0 is never one.
@[inline]
fn next_serial(s u32) u32 {
	return if s == u32(0xffffffff) { u32(1) } else { s + 1 }
}

// park_names tells the Ctx which HTTP/1.1 request it runs, and the serial finish
// gives the connection's next wait, so that Ctx.park's ticket names exactly that wait.
@[inline]
fn (mut w Worker) park_names(mut c Conn) {
	w.ctx.fd = c.fd
	w.ctx.gen = c.gen
	w.ctx.stream_id = 0
	w.ctx.proto = 0
	w.ctx.park_serial = next_serial(c.wait_serial)
}

// process_waiting is process that sleeps out deferred responses in place. For
// handle_raw and tests only: the event loop never blocks a worker like this.
pub fn (mut w Worker) process_waiting(mut c Conn) {
	for {
		before := c.io.rbuf.len
		w.process(mut c)
		for c.waiting || c.io.file_fd >= 0 || !isnil(c.st) {
			if c.io.file_fd >= 0 {
				w.inline_file(mut c)
			} else if !isnil(c.st) {
				w.st_run_inline(mut c)
			} else {
				// a sleep can end early (Windows rounds it down to whole milliseconds)
				for {
					now := time.sys_mono_now()
					if now >= c.io.pending.due {
						break
					}
					time.sleep(time.Duration(i64(c.io.pending.due - now)))
				}
				w.resume(mut c)
			}
			w.process(mut c)
		}
		// after an upgrade the rest of the input is WebSocket frames
		if c.close_after || c.io.rbuf.len == 0 || c.io.rbuf.len == before {
			break
		}
	}
	w.timers = Timers{}
	// no event loop here to reach an upstream: a fetch is answered .timeout at once
	w.ready.clear()
	w.fails.clear()
}

// inline_file appends what is left of a streamed file to wbuf, for process_waiting:
// handle_raw and tests have no socket to stream it to.
fn (mut w Worker) inline_file(mut c Conn) {
	n := c.io.file_left
	if c.io.wbuf.cap - c.io.wbuf.len < n {
		c.io.wbuf.grow_cap(int(n)) // cold: tests only
	}
	got := http1.read_at(c.io.file_fd, unsafe { &u8(c.io.wbuf.data) + c.io.wbuf.len }, n, c.io.file_off)
	if got > 0 {
		unsafe {
			c.io.wbuf.len += int(got)
		}
	}
	c.end_file()
	if got != n {
		c.close_after = true // the head promised more than the file has now
	}
}

// end_file closes the file being streamed, if any.
pub fn (mut c Conn) end_file() {
	if c.io.file_fd >= 0 {
		http1.close_file(c.io.file_fd)
		c.io.file_fd = -1
		c.io.file_left = 0
	}
}

// finish takes the Ctx's response, or its deferral, back into c. idx is the route
// lookup result, which picks the answer for a handler that wrote nothing.
fn (mut w Worker) finish(mut c Conn, idx int) {
	mut x := &w.ctx
	if x.deferred {
		// the connection stays open until the deferred response is out
		c.waiting = true
		c.io.pending.cb = x.defer_cb
		c.io.pending.arg = x.defer_arg
		// a park's timer answers it with .timeout unless its driver answers first
		c.io.pending.parking = x.parking
		c.io.pending.driver_val = 0
		c.io.pending.driver_err = if x.parking { driver.ResumedErr.timeout } else { .none }
		c.io.pending.method = x.head.method
		c.io.pending.minor = u8(x.head.minor)
		c.io.pending.close = x.close_after
		// park_names gave a park's ticket this same serial
		c.wait_serial = next_serial(c.wait_serial)
		c.io.pending.token = x.defer_token
		if x.parking && x.defer_ms < 0 {
			c.io.pending.due = 0 // no timer: only the driver answers it, and no clock is read
			c.io.wbuf = x.out
			return
		}
		c.io.pending.due = time.sys_mono_now() +
			u64(if x.defer_ms > 0 { x.defer_ms } else { 0 }) * 1_000_000
		if x.defer_token != 0 && !isnil(w.hub) {
			if w.hub.note(x.defer_token, w.ctx.worker, c.fd, c.gen, c.wait_serial) {
				c.io.pending.due = time.sys_mono_now() // wake already arrived
			}
		}
		c.io.wbuf = x.out
		if x.fetching {
			// the reply, or the peer's timeout, answers it (Loop.answer); no timer
			w.fetch_start(Waiter{
				fd:  c.fd
				gen: c.gen
			})
			return
		}
		w.timers.push_serial(c.io.pending.due, c.fd, c.gen, 0, c.wait_serial)
		return
	}
	w.answer_default(idx)
	c.io.wbuf = x.out
	c.close_after = x.close_after
	if x.file_fd >= 0 {
		// the head is in wbuf; the engine sends the file after it
		c.io.file_fd = x.file_fd
		c.io.file_off = x.file_off
		c.io.file_left = x.file_left
		x.file_fd = -1
	}
	if !isnil(x.ws) && x.status == 101 && !c.close_after {
		w.ws_open(mut c)
	} else if !isnil(x.st) {
		w.st_open(mut c)
	}
}

// answer_default answers a request whose chain wrote no response: 404 or 405 when
// no route took it, 500 (and close) when one did and wrote nothing.
fn (mut w Worker) answer_default(idx int) {
	mut x := &w.ctx
	if x.responded {
		return
	}
	if idx == router.not_found {
		x.text(404, 'not found')
	} else if idx == router.method_not_allowed {
		x.set_allow()
		x.text(405, 'method not allowed')
	} else {
		x.close()
		x.text(500, 'internal error')
	}
}

// refuse answers a framing or parse error after any earlier pipelined responses and
// marks the connection to close.
fn (mut w Worker) refuse(mut c Conn, err IError) {
	status := if err.code() >= 400 { err.code() } else { 400 }
	mut x := &w.ctx
	x.head.method = .get
	x.head.minor = 1
	x.head.keep_alive = false
	x.out = c.io.wbuf
	x.begin(http1.view(c.io.rbuf, 0, 0))
	x.text(status, err.msg())
	c.io.wbuf = x.out
	c.close_after = true
	c.linger = true // the rest of the request may still be on its way
}

// gc_headroom grows the GC heap by half when it is three quarters full. Boehm grows it
// 8 MiB at a time and, with nothing to free, marks the whole heap before each step:
// pooled connections are all live, so at hundreds of thousands of them every few
// thousand connects stopped every worker for a mark that grew with the heap, and at
// ~250K TLS connections (2.6 KB each) it gave up ("Too many retries in GC_allocobj").
// Grown by half, the collections stay logarithmic in the connection count.
fn gc_headroom() {
	$if gcboehm ? {
		heap := C.GC_get_heap_size()
		if C.GC_get_free_bytes() < heap / 4 {
			_ = C.GC_expand_hp(heap / 2)
		}
	}
}
