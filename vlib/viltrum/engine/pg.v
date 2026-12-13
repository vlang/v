module engine

import time
import viltrum.http1

// The Postgres client (Ctx.db_query): connections to a database on the worker's own
// event loop, pooled per worker, with queries pipelined on each connection. The design
// is docs/design/2.x-postgres.md. This file touches no socket: pools, picking a
// connection, writing protocol messages. The event loop drives the sockets
// (pg_linux.c.v); declaring a database and logging in is pg_setup.v.
//
// Redis (Ctx.redis) runs on the same pools and peers: only the bytes differ. A command
// is RESP instead of Bind/Execute/Sync, AUTH and SELECT take the place of the login and
// the prepared statements, and a reply is one RESP value instead of messages up to a
// ReadyForQuery (Loop.rd_frames).

enum PgState {
	connecting // TCP connect in progress; the StartupMessage waits in wbuf
	login      // authenticating, until the server's first ReadyForQuery
	open       // statements prepared (or being prepared): takes queries
	closed     // out of its pool; kept for the next connection (Worker.pg_free)
}

// PgWait is a query in flight on a connection. waiter.fd < 0 is a statement being
// prepared: its result answers no request.
struct PgWait {
	waiter      Waiter
	deadline_ms i64
}

struct PgFail {
	waiter Waiter
	err    http1.QueryError
}

// PgPeer is one connection to a database. Its queries are answered in the order they
// were sent: waits is a ring of them, oldest at whead.
@[heap]
struct PgPeer {
mut:
	fd          int = -1
	pool        int
	state       PgState
	rbuf        []u8
	scan        int // the backend messages before it are read
	qstart      int // where the oldest query's messages start
	wbuf        []u8
	woff        int
	waits       []PgWait
	whead       int
	nwait       int
	out_armed   bool
	flagged     bool // in Worker.pg_ready
	deadline_ms i64  // the login's, until the connection is open
	// SCRAM-SHA-256, while logging in (pg_setup.v)
	bare   string
	auth   string
	salted []u8
}

// PgPool is one worker's connections to one database, and the queries waiting for
// room on one of them.
struct PgPool {
	Queue
mut:
	spec    PgSpec
	peers   []&PgPeer // open, logging in or connecting
	salted  []u8      // SCRAM: the salted password for salt_of, so it is derived once
	salt_of string
	warned  bool // a failed login or statement was reported
}

fn (p &PgPool) ring_len() int {
	return p.spec.opts.max_pipeline + p.spec.stmts.len + 2 // Redis: AUTH and SELECT
}

// takes is whether statement idx with nq parameters is something p can run: a
// prepared statement on a Postgres, a command of at least its name on a Redis (idx -1).
fn (p &PgPool) takes(idx int, nq int) bool {
	if p.spec.redis {
		return idx == -1 && nq > 0
	}
	return idx >= 0 && idx < p.spec.stmts.len
}

// put appends the command or query x asks for; idx is its statement (Postgres).
fn (p &PgPool) put(mut b []u8, x &http1.Ctx, idx int) {
	if p.spec.redis {
		rd_put_cmd(mut b, x)
	} else {
		pg_put_query(mut b, x, idx)
	}
}

// pick is the open connection with the fewest queries in flight and room for one
// more, nil when there is none.
fn (p &PgPool) pick() &PgPeer {
	mut best := unsafe { &PgPeer(nil) }
	for i in 0 .. p.peers.len {
		peer := p.peers[i]
		if peer.state == .open && peer.nwait < p.spec.opts.max_pipeline
			&& (isnil(best) || peer.nwait < best.nwait) {
			best = p.peers[i]
		}
	}
	return best
}

// pg_start sends the query the Ctx asked for, or queues it; wt is the request or
// stream that waits for its result. The event loop writes, connects or answers at
// once on this turn (Loop.kick).
fn (mut w Worker) pg_start(wt Waiter) {
	mut x := &w.ctx
	st := x.query_stmt
	if st.db < 0 || st.db >= w.pgpools.len || x.nq > http1.pg_max_params
		|| !w.pgpools[st.db].takes(st.idx, x.nq) {
		x.query_done()
		w.pg_fails << PgFail{wt, .invalid}
		return
	}
	mut p := &w.pgpools[st.db]
	deadline := time.ticks() + p.spec.opts.timeout.milliseconds()
	mut peer := p.pick()
	busy := isnil(peer) || peer.nwait > 0
	if !isnil(peer) {
		p.put(mut peer.wbuf, x, st.idx)
		peer.push(wt, deadline)
		w.pg_flag(mut peer)
	} else if p.queued() >= p.spec.opts.max_queue
		|| (p.q.len > 0 && p.q.len + x.qparams.len > queue_max_bytes) {
		w.pg_fails << PgFail{wt, .busy}
	} else {
		off := p.q.len
		p.put(mut p.q, x, st.idx)
		p.items << Queued{
			waiter:      wt
			off:         off
			len:         p.q.len - off
			deadline_ms: deadline
		} // cold: grows to the most queries ever queued at once
	}
	x.query_done()
	// every connection has queries in flight: open one more while the pool may
	if busy && p.peers.len < p.spec.opts.max_conns {
		w.pg_open(mut p, st.db)
	}
}

// pg_open adds a connection to pool p; the event loop connects it (Loop.kick).
fn (mut w Worker) pg_open(mut p PgPool, id int) {
	mut peer := if w.pg_free.len > 0 {
		w.pg_free.pop()
	} else {
		&PgPeer{
			rbuf: []u8{cap: read_buf_size}
			wbuf: []u8{cap: 2048}
		} // cold: past the most database connections this worker ever had open
	}
	n := p.ring_len()
	if peer.waits.len != n {
		peer.waits = []PgWait{len: n} // cold: a new connection
	}
	peer.pool = id
	peer.state = .connecting
	peer.deadline_ms = time.ticks() + p.spec.opts.timeout.milliseconds()
	if !p.spec.redis {
		pg_put_startup(mut peer.wbuf, &p.spec)
	}
	p.peers << peer // cold: grows to max_conns once
	w.pg_flag(mut peer)
}

// pg_flag puts peer in the list the event loop writes or connects at the end of the turn.
fn (mut w Worker) pg_flag(mut peer PgPeer) {
	if !peer.flagged {
		peer.flagged = true
		w.pg_ready << peer
	}
}

fn (mut peer PgPeer) push(wt Waiter, deadline_ms i64) {
	peer.waits[(peer.whead + peer.nwait) % peer.waits.len] = PgWait{wt, deadline_ms}
	peer.nwait++
}

fn (mut peer PgPeer) pop() PgWait {
	wt := peer.waits[peer.whead]
	peer.whead = (peer.whead + 1) % peer.waits.len
	peer.nwait--
	return wt
}

// pg_fill moves queued queries onto peer while it has room.
fn (mut p PgPool) fill(mut peer PgPeer) {
	for p.queued() > 0 && peer.nwait < p.spec.opts.max_pipeline {
		it := p.items[p.qhead]
		p.qhead++
		http1.put(mut peer.wbuf, unsafe { &u8(p.q.data) + it.off }, it.len)
		peer.push(it.waiter, it.deadline_ms)
	}
	p.compact()
}

// pg_prepare writes a Parse for every statement, each on its own Sync so that one
// the server refuses does not take the others with it.
fn (mut p PgPool) prepare(mut peer PgPeer) {
	deadline := time.ticks() + p.spec.opts.timeout.milliseconds()
	if p.spec.redis {
		// a Redis connection is open once connected: AUTH and SELECT go first in its pipeline
		if p.spec.password != '' {
			rd_put_len(mut peer.wbuf, `*`, if p.spec.user != '' { 3 } else { 2 })
			rd_put_arg(mut peer.wbuf, 'AUTH')
			if p.spec.user != '' {
				rd_put_arg(mut peer.wbuf, p.spec.user)
			}
			rd_put_arg(mut peer.wbuf, p.spec.password)
			peer.push(Waiter{}, deadline)
		}
		if p.spec.database != '' {
			rd_put_len(mut peer.wbuf, `*`, 2)
			rd_put_arg(mut peer.wbuf, 'SELECT')
			rd_put_arg(mut peer.wbuf, p.spec.database)
			peer.push(Waiter{}, deadline)
		}
		return
	}
	for i, text in p.spec.stmts {
		at := pg_msg(mut peer.wbuf, `P`)
		pg_put_name(mut peer.wbuf, i)
		http1.append_str(mut peer.wbuf, text)
		peer.wbuf << 0
		pg_put16(mut peer.wbuf, 0)
		pg_seal(mut peer.wbuf, at)
		pg_seal(mut peer.wbuf, pg_msg(mut peer.wbuf, `S`))
		peer.push(Waiter{}, deadline)
	}
}

// --- protocol messages ---

// pg_msg starts a frontend message of type t; pg_seal writes its length.
fn pg_msg(mut b []u8, t u8) int {
	b << t
	at := b.len
	pg_put32(mut b, 0)
	return at
}

fn pg_seal(mut b []u8, at int) {
	n := b.len - at
	b[at] = u8(n >> 24)
	b[at + 1] = u8(n >> 16)
	b[at + 2] = u8(n >> 8)
	b[at + 3] = u8(n)
}

fn pg_put32(mut b []u8, v int) {
	b << u8(v >> 24)
	b << u8(v >> 16)
	b << u8(v >> 8)
	b << u8(v)
}

fn pg_put16(mut b []u8, v int) {
	b << u8(v >> 8)
	b << u8(v)
}

// pg_put_name writes statement i's name, NUL-terminated: v0, v1, ...
fn pg_put_name(mut b []u8, i int) {
	b << `v`
	http1.append_int(mut b, i)
	b << 0
}

fn pg_put_cstr(mut b []u8, s string) {
	http1.append_str(mut b, s)
	b << 0
}

fn pg_put_startup(mut b []u8, s &PgSpec) {
	at := b.len
	pg_put32(mut b, 0)
	pg_put32(mut b, 196608) // protocol 3.0
	pg_put_cstr(mut b, 'user')
	pg_put_cstr(mut b, s.user)
	pg_put_cstr(mut b, 'database')
	pg_put_cstr(mut b, s.database)
	pg_put_cstr(mut b, 'client_encoding')
	pg_put_cstr(mut b, 'UTF8')
	b << 0
	pg_seal(mut b, at)
}

// pg_put_query appends Bind, Execute and Sync for statement idx with the parameters
// x bound, all in text.
fn pg_put_query(mut b []u8, x &http1.Ctx, idx int) {
	mut at := pg_msg(mut b, `B`)
	b << 0 // the unnamed portal
	pg_put_name(mut b, idx)
	pg_put16(mut b, 0) // parameters in text
	pg_put16(mut b, x.nq)
	mut off := 0
	for i in 0 .. x.nq {
		l := x.qlens[i]
		pg_put32(mut b, l)
		if l > 0 {
			http1.put(mut b, unsafe { &u8(x.qparams.data) + off }, l)
			off += l
		}
	}
	pg_put16(mut b, 0) // results in text
	pg_seal(mut b, at)
	at = pg_msg(mut b, `E`)
	b << 0
	pg_put32(mut b, 0) // every row
	pg_seal(mut b, at)
	pg_seal(mut b, pg_msg(mut b, `S`))
}

// rd_put_cmd appends the command x bound as a RESP array of bulk strings; a NULL
// argument goes as an empty string.
fn rd_put_cmd(mut b []u8, x &http1.Ctx) {
	rd_put_len(mut b, `*`, x.nq)
	mut off := 0
	for i in 0 .. x.nq {
		l := if x.qlens[i] < 0 { 0 } else { x.qlens[i] }
		rd_put_len(mut b, `$`, l)
		if l > 0 {
			http1.put(mut b, unsafe { &u8(x.qparams.data) + off }, l)
			off += l
		}
		b << `\r`
		b << `\n`
	}
}

// rd_put_len appends a RESP type line: `*` and an array's length, or `$` and a string's.
fn rd_put_len(mut b []u8, t u8, n int) {
	b << t
	http1.append_int(mut b, n)
	b << `\r`
	b << `\n`
}

fn rd_put_arg(mut b []u8, s string) {
	rd_put_len(mut b, `$`, s.len)
	http1.append_str(mut b, s)
	b << `\r`
	b << `\n`
}
