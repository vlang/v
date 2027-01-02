module pg

import time
import viltrum.driver
import viltrum.engine
import viltrum.http1

// The client without its sockets (client_linux.c.v): pools, picking a connection,
// queueing, and the results handed to callbacks. One Client per database per worker;
// the worker calls it on its own thread.

const read_buf_size = engine.read_buf_size
const shrink_rbuf_above = 64 * 1024 // a read buffer grown past this goes to the GC once empty
const keep_wbuf = 64 * 1024 // a write buffer grown past this goes to the GC once sent
const queue_max_bytes = 16 * 1024 * 1024 // queued queries' bytes; past it they answer .busy
const queue_keep_bytes = 64 * 1024
const slot_mask = u64(0xffff_ffff_ffff) // Client.tag sits above it

enum State {
	connecting // TCP connect in progress
	asking     // TLS to a Postgres: the SSLRequest is out, its answer is one byte
	handshake  // TLS
	login      // authenticating, until the server's first ReadyForQuery
	open       // statements prepared (or being prepared): takes queries
	closed     // out of the pool; kept for the next connection (Client.free)
}

// Wait is a query in flight on a connection. t.fd < 0 is a statement being prepared,
// or Redis's AUTH or SELECT: its result answers no request.
struct Wait {
	t           driver.Ticket
	deadline_ms i64
}

// Queued is a query waiting for room on a connection, its bytes in Client.q.
struct Queued {
	t           driver.Ticket
	off         int
	len         int
	deadline_ms i64
}

// Reply is a result a callback reads (Client.queried): a view of a connection's read
// buffer, or how the query failed. A callback reads it in the turn that filled it; the
// next tick (the next query sent, or the check once a second) empties the table.
struct Reply {
	buf []u8
	err http1.QueryError
}

// Peer is one connection to the database. Its queries are answered in the order they
// were sent: waits is a ring of them, oldest at whead.
@[heap]
struct Peer {
mut:
	fd          int = -1
	state       State
	rbuf        []u8
	scan        int // the backend messages before it are read
	qstart      int // where the oldest query's messages start
	wbuf        []u8
	woff        int
	waits       []Wait
	whead       int
	nwait       int
	out_armed   bool
	flagged     bool // in Client.ready
	tls         &engine.PeerTls = unsafe { nil } // from the handshake to close
	deadline_ms i64 // the login's, until the connection is open
	// SCRAM-SHA-256, while logging in (login.v)
	bare   string
	auth   string
	salted []u8
}

// Client is one worker's connections to one database: a driver (docs/driver.md), and
// the http1.Querier that Ctx.db_query and Ctx.redis reach it through.
@[heap]
pub struct Client {
mut:
	io      driver.DriverIo
	spec    &Spec = unsafe { nil }
	tag     u64     // (Spec.id + 1) << 48, in every value it resumes with: how Ctx.queried finds it
	peers   []&Peer // open, logging in or connecting
	by_fd   []&Peer
	ready   []&Peer // to connect, write or free in this turn's tick
	free    []&Peer
	replies []Reply
	// queries waiting for room, encoded, back to back
	q     []u8
	items []Queued
	qhead int
	// SCRAM: the salted password for salt_of, so it is derived once
	salted  []u8
	salt_of string
	warned  bool // a failed login or statement was reported
	sweep   i64  // mono_ms() of the next timeout check
}

// query sends statement idx with the parameters c bound, or queues it; t is the
// request Ctx.db_query parked. The connection writes in tick, once per turn for every
// query of the turn.
pub fn (mut cl Client) query(mut c http1.Context, idx int, t driver.Ticket) {
	if c.nq > http1.pg_max_params || !cl.takes(idx, c.nq) {
		cl.fail(t, .invalid)
		return
	}
	deadline := mono_ms() + cl.spec.opts.timeout.milliseconds()
	mut peer := cl.pick()
	busy := isnil(peer) || peer.nwait > 0
	if !isnil(peer) {
		cl.put(mut peer.wbuf, c, idx)
		peer.push(t, deadline)
		cl.flag(mut peer)
	} else if cl.queued() >= cl.spec.opts.max_queue
		|| (cl.q.len > 0 && cl.q.len + c.qparams.len > queue_max_bytes) {
		cl.fail(t, .busy)
	} else {
		off := cl.q.len
		cl.put(mut cl.q, c, idx)
		cl.items << Queued{
			t:           t
			off:         off
			len:         cl.q.len - off
			deadline_ms: deadline
		} // cold: grows to the most queries ever queued at once
	}
	// every connection has queries in flight: open one more while the pool may
	if busy && cl.peers.len < cl.spec.opts.max_conns {
		cl.open()
	}
}

// queried is the result a resume with val carries (Ctx.queried).
pub fn (cl &Client) queried(val u64) http1.Queried {
	i := int(val & slot_mask)
	if i >= cl.replies.len {
		return http1.Queried{
			err: .closed
		}
	}
	r := cl.replies[i]
	if r.err != .none {
		return http1.Queried{
			err: r.err
		}
	}
	return if cl.spec.redis { http1.replied_from(r.buf) } else { http1.queried_from(r.buf) }
}

// answer resumes t with a result: a view of a connection's buffer, or an error.
fn (mut cl Client) answer(t driver.Ticket, buf []u8, err http1.QueryError) {
	cl.replies << Reply{
		buf: buf
		err: err
	}
	cl.io.resume(t, cl.tag | u64(cl.replies.len - 1))
}

fn (mut cl Client) fail(t driver.Ticket, err http1.QueryError) {
	if t.fd >= 0 {
		cl.io.wake_at(0) // no connection may be left to ask for the tick that empties the table
		cl.answer(t, []u8{}, err)
	}
}

// mono_ms is the clock of every deadline here: tick's now, in milliseconds.
fn mono_ms() i64 {
	return i64(time.sys_mono_now() / 1_000_000)
}

fn (cl &Client) ring_len() int {
	return cl.spec.opts.max_pipeline + cl.spec.stmts.len + 2 // Redis: AUTH and SELECT
}

fn (cl &Client) queued() int {
	return cl.items.len - cl.qhead
}

// takes is whether statement idx with nq parameters is something the database can
// run: a prepared statement on a Postgres, a command of at least its name on a Redis
// (idx -1).
fn (cl &Client) takes(idx int, nq int) bool {
	if cl.spec.redis {
		return idx == -1 && nq > 0
	}
	return idx >= 0 && idx < cl.spec.stmts.len
}

// put appends the command or query c asks for; idx is its statement (Postgres).
fn (cl &Client) put(mut b []u8, c &http1.Ctx, idx int) {
	if cl.spec.redis {
		rd_put_cmd(mut b, c)
	} else {
		pg_put_query(mut b, c, idx)
	}
}

// pick is the open connection with the fewest queries in flight and room for one
// more, nil when there is none.
fn (cl &Client) pick() &Peer {
	mut best := unsafe { &Peer(nil) }
	for i in 0 .. cl.peers.len {
		peer := cl.peers[i]
		if peer.state == .open && peer.nwait < cl.spec.opts.max_pipeline && !peer.worn()
			&& (isnil(best) || peer.nwait < best.nwait) {
			best = cl.peers[i]
		}
	}
	return best
}

// open adds a connection to the pool; tick connects it.
fn (mut cl Client) open() {
	mut peer := if cl.free.len > 0 {
		cl.free.pop()
	} else {
		&Peer{
			rbuf: []u8{cap: read_buf_size}
			wbuf: []u8{cap: 2048}
		} // cold: past the most database connections this worker ever had open
	}
	n := cl.ring_len()
	if peer.waits.len != n {
		peer.waits = []Wait{len: n} // cold: a new connection
	}
	peer.state = .connecting
	peer.deadline_ms = mono_ms() + cl.spec.opts.timeout.milliseconds()
	cl.peers << peer // cold: grows to max_conns once
	cl.flag(mut peer)
}

// worn is whether peer's TLS session should take no more queries (engine.PeerTls.worn).
fn (peer &Peer) worn() bool {
	return !isnil(peer.tls) && peer.tls.worn()
}

// flag puts peer in the list tick connects, writes or frees, and asks for that tick.
fn (mut cl Client) flag(mut peer Peer) {
	if !peer.flagged {
		peer.flagged = true
		cl.ready << peer
		cl.io.wake_at(0)
	}
}

fn (mut peer Peer) push(t driver.Ticket, deadline_ms i64) {
	peer.waits[(peer.whead + peer.nwait) % peer.waits.len] = Wait{t, deadline_ms}
	peer.nwait++
}

fn (mut peer Peer) pop() Wait {
	wt := peer.waits[peer.whead]
	peer.whead = (peer.whead + 1) % peer.waits.len
	peer.nwait--
	return wt
}

// fill moves queued queries onto peer while it has room.
fn (mut cl Client) fill(mut peer Peer) {
	for cl.queued() > 0 && peer.nwait < cl.spec.opts.max_pipeline && !peer.worn() {
		it := cl.items[cl.qhead]
		cl.qhead++
		http1.put(mut peer.wbuf, unsafe { &u8(cl.q.data) + it.off }, it.len)
		peer.push(it.t, it.deadline_ms)
	}
	cl.compact()
}

// compact drops the queue's front once half of it is taken, so the queue's bytes
// stay bounded however long it never empties.
fn (mut cl Client) compact() {
	if cl.qhead == cl.items.len {
		unsafe {
			cl.q.len = 0
			cl.items.len = 0
		}
		cl.qhead = 0
		if cl.q.cap > queue_keep_bytes {
			cl.q = []u8{} // cold: a burst of large queries, given back
		}
		return
	}
	if cl.qhead * 2 < cl.items.len {
		return
	}
	cut := cl.items[cl.qhead].off
	rest := cl.q.len - cut
	unsafe {
		C.memmove(cl.q.data, &u8(cl.q.data) + cut, rest)
		cl.q.len = rest
	}
	n := cl.items.len - cl.qhead
	for i in 0 .. n {
		it := cl.items[cl.qhead + i]
		cl.items[i] = Queued{
			...it
			off: it.off - cut
		}
	}
	unsafe {
		cl.items.len = n
	}
	cl.qhead = 0
}

// prepare writes a Parse for every statement, each on its own Sync so that one the
// server refuses does not take the others with it. A Redis connection is open once
// connected: AUTH and SELECT go first in its pipeline.
fn (mut cl Client) prepare(mut peer Peer) {
	deadline := mono_ms() + cl.spec.opts.timeout.milliseconds()
	none_t := driver.Ticket{
		fd: -1
	}
	if cl.spec.redis {
		if cl.spec.password != '' {
			rd_put_len(mut peer.wbuf, `*`, if cl.spec.user != '' { 3 } else { 2 })
			rd_put_arg(mut peer.wbuf, 'AUTH')
			if cl.spec.user != '' {
				rd_put_arg(mut peer.wbuf, cl.spec.user)
			}
			rd_put_arg(mut peer.wbuf, cl.spec.password)
			peer.push(none_t, deadline)
		}
		if cl.spec.database != '' {
			rd_put_len(mut peer.wbuf, `*`, 2)
			rd_put_arg(mut peer.wbuf, 'SELECT')
			rd_put_arg(mut peer.wbuf, cl.spec.database)
			peer.push(none_t, deadline)
		}
		return
	}
	for i, text in cl.spec.stmts {
		at := pg_msg(mut peer.wbuf, `P`)
		pg_put_name(mut peer.wbuf, i)
		http1.append_str(mut peer.wbuf, text)
		peer.wbuf << 0
		pg_put16(mut peer.wbuf, 0)
		pg_seal(mut peer.wbuf, at)
		pg_seal(mut peer.wbuf, pg_msg(mut peer.wbuf, `S`))
		peer.push(none_t, deadline)
	}
}
