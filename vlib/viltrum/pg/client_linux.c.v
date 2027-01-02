module pg

import time
import viltrum.driver
import viltrum.engine
import viltrum.http1

// The client's sockets, and the driver.Driver methods the worker calls: connections
// sit in the worker's epoll set beside its own (DriverIo.watch). Results come back in
// the order the queries went out; each one resumes the request that waits for it, with
// a view of the read buffer. The buffer stays put until the connection is read again, or
// until tick: both come after every callback of the turn.

fn new_client(spec &Spec, mut io driver.DriverIo) !driver.Driver {
	cl := &Client{
		io:    io
		spec:  unsafe { spec }
		tag:   u64(spec.id + 1) << 48
		sweep: mono_ms() + 1000
	} // cold: once per database and worker
	return cl
}

// readable reads what a connection got, or finds it closed.
pub fn (mut cl Client) readable(mut io driver.DriverIo, fd int) {
	if fd < 0 || fd >= cl.by_fd.len || isnil(cl.by_fd[fd]) {
		return
	}
	mut peer := cl.by_fd[fd]
	if peer.state == .connecting {
		if so_error(fd) != 0 {
			cl.lost(mut peer, .connect)
		}
		return
	}
	if peer.state == .asking {
		cl.tls_answer(mut peer)
	} else if peer.state == .handshake {
		cl.tls_step(mut peer)
	} else {
		cl.read(mut peer)
	}
}

// writable sends what a connection had left, or logs in once it is connected.
pub fn (mut cl Client) writable(mut io driver.DriverIo, fd int) {
	if fd < 0 || fd >= cl.by_fd.len || isnil(cl.by_fd[fd]) {
		return
	}
	mut peer := cl.by_fd[fd]
	if peer.state == .handshake {
		if peer.out_armed {
			cl.tls_step(mut peer)
		}
		return
	}
	if peer.state != .connecting {
		if peer.out_armed {
			cl.send(mut peer)
		}
		return
	}
	if so_error(fd) != 0 {
		cl.lost(mut peer, .connect)
		return
	}
	if isnil(cl.spec.tls) {
		cl.begin(mut peer)
	} else if cl.spec.redis {
		cl.tls_start(mut peer)
	} else {
		peer.state = .asking
		pg_put_ssl_request(mut peer.wbuf)
		cl.send(mut peer)
	}
}

// begin speaks the database's own protocol, once the connection is up and TLS, if any, on.
fn (mut cl Client) begin(mut peer Peer) {
	if cl.spec.redis {
		peer.state = .open
		cl.prepare(mut peer)
		cl.fill(mut peer)
	} else {
		peer.state = .login
		pg_put_startup(mut peer.wbuf, cl.spec)
	}
	cl.send(mut peer) // the StartupMessage, or AUTH, SELECT and the first commands
}

// tls_answer reads the answer to the SSLRequest: one byte and no more, so that whatever
// someone on the way put behind it in the clear meets the handshake, not the login. A server
// without TLS is refused: the URL asked for it.
fn (mut cl Client) tls_answer(mut peer Peer) {
	mut b := u8(0)
	r := int(C.recv(peer.fd, &b, 1, 0))
	if r < 0 && (C.errno == C.EAGAIN || C.errno == C.EWOULDBLOCK || C.errno == C.EINTR) {
		return
	}
	if r == 1 && b == `S` {
		cl.tls_start(mut peer)
		return
	}
	if r == 1 && !cl.warned {
		cl.warned = true
		eprintln('[viltrum] postgres: the server does not take TLS, which sslmode asks for') // cold: once per worker and database
	}
	cl.lost(mut peer, .connect)
}

fn (mut cl Client) tls_start(mut peer Peer) {
	peer.tls = cl.spec.tls.session(&peer.fd)
	if isnil(peer.tls) {
		cl.lost(mut peer, .connect)
		return
	}
	peer.state = .handshake
	cl.tls_step(mut peer)
}

// tls_step advances the handshake as far as the socket allows.
// shortcut: on the loop at once, where a fetch's waits its turn (Loop.next_handshake): a
// pool has a few connections, not 64. Queue them if max_conns in the dozens is common.
fn (mut cl Client) tls_step(mut peer Peer) {
	r := peer.tls.handshake()
	if r == engine.hs_done {
		cl.begin(mut peer)
	} else if r == engine.hs_failed {
		cl.lost(mut peer, .connect) // PeerTls said why
	} else if peer.out_armed != (r == engine.hs_want_write) {
		peer.out_armed = !peer.out_armed
		cl.io.watch(peer.fd, true, peer.out_armed)
	}
}

// tick runs after every handler and callback of the turn: the results they read may
// go, the queries they sent are written, one send per connection, and new connections
// dial. Once a second it times out late queries and logins.
pub fn (mut cl Client) tick(mut io driver.DriverIo, now u64) {
	cl.replies.clear()
	for i := 0; i < cl.ready.len; i++ {
		mut peer := cl.ready[i]
		cl.ready[i] = unsafe { nil }
		peer.flagged = false
		if peer.state == .closed {
			cl.free << peer // cold: grows to the most connections ever open at once
		} else if peer.fd >= 0 {
			cl.tail(mut peer)
			if peer.state != .connecting && peer.fd >= 0 {
				cl.send(mut peer)
			}
		} else if peer.state == .connecting {
			cl.connect(mut peer)
		}
	}
	cl.ready.clear()
	ms := i64(now / 1_000_000)
	if ms >= cl.sweep {
		cl.sweep = ms + 1000
		cl.sweep_late(ms)
	}
	if cl.ready.len > 0 || cl.replies.len > 0 {
		io.wake_at(0) // a sweep failed some, or lost a connection: next turn
	} else if cl.peers.len > 0 || cl.queued() > 0 {
		io.wake_at(now + u64(time.second))
	}
}

// close closes every connection when the worker stops.
pub fn (mut cl Client) close(mut io driver.DriverIo) {
	for i in 0 .. cl.by_fd.len {
		if !isnil(cl.by_fd[i]) {
			cl.by_fd[i].tls_end()
			C.close(cl.by_fd[i].fd)
			cl.by_fd[i] = unsafe { nil }
		}
	}
}

fn (mut peer Peer) tls_end() {
	if !isnil(peer.tls) {
		peer.tls.close()
		peer.tls = unsafe { nil }
	}
}

fn so_error(fd int) int {
	mut so_err := i32(0)
	mut n := u32(sizeof(i32))
	C.getsockopt(i32(fd), C.SOL_SOCKET, C.SO_ERROR, &so_err, &n)
	return so_err
}

fn (mut cl Client) connect(mut peer Peer) {
	mut host := cl.spec.host
	addr := host.get()
	fd := int(C.socket(i32(addr.family()), i32(C.SOCK_STREAM | C.SOCK_NONBLOCK | C.SOCK_CLOEXEC), 0))
	if fd < 0 {
		cl.lost(mut peer, .connect)
		return
	}
	one := i32(1)
	C.setsockopt(fd, C.IPPROTO_TCP, C.TCP_NODELAY, &one, sizeof(i32))
	if C.connect(i32(fd), voidptr(&addr), addr.len()) != 0 && C.errno != C.EINPROGRESS {
		C.close(fd)
		cl.lost(mut peer, .connect)
		return
	}
	for cl.by_fd.len <= fd {
		cl.by_fd << unsafe { &Peer(nil) } // cold: once per new highest fd
	}
	cl.by_fd[fd] = peer
	peer.fd = fd
	peer.out_armed = true
	cl.io.watch(fd, true, true)
}

// put is send over peer's transport: bytes taken, -1 when the socket is full, -2 on error.
fn (mut peer Peer) put(buf &u8, n int) int {
	if !isnil(peer.tls) {
		return peer.tls.write(buf, n)
	}
	for {
		r := int(C.send(peer.fd, buf, n, C.MSG_NOSIGNAL))
		if r >= 0 {
			return r
		}
		if C.errno != C.EINTR {
			break
		}
	}
	return if C.errno == C.EAGAIN || C.errno == C.EWOULDBLOCK { -1 } else { -2 }
}

// take is recv over peer's transport: bytes read, 0 or less than -1 when the connection is
// over, -1 when nothing is available now.
fn (mut peer Peer) take(buf &u8, n int) int {
	if !isnil(peer.tls) {
		return peer.tls.read(buf, n)
	}
	for {
		r := int(C.recv(peer.fd, buf, n, 0))
		if r >= 0 {
			return r
		}
		if C.errno != C.EINTR {
			break
		}
	}
	return if C.errno == C.EAGAIN || C.errno == C.EWOULDBLOCK { -1 } else { -2 }
}

// send writes what peer has to send; the rest goes when the socket takes it.
fn (mut cl Client) send(mut peer Peer) {
	for peer.woff < peer.wbuf.len {
		r := peer.put(unsafe { &u8(peer.wbuf.data) + peer.woff }, peer.wbuf.len - peer.woff)
		if r >= 0 {
			peer.woff += r
			continue
		}
		if r == -1 {
			if !peer.out_armed {
				peer.out_armed = true
				cl.io.watch(peer.fd, true, true)
			}
			return
		}
		cl.lost(mut peer, if peer.state == .open { .closed } else { .connect })
		return
	}
	if peer.wbuf.cap > keep_wbuf {
		peer.wbuf = []u8{cap: 2048} // cold: a burst of large queries
	}
	unsafe {
		peer.wbuf.len = 0
	}
	peer.woff = 0
	if peer.out_armed {
		peer.out_armed = false
		cl.io.watch(peer.fd, true, false)
	}
}

fn (mut cl Client) read(mut peer Peer) {
	// what the last read answered was used in its own turn. Doing this here and not in a
	// tick of its own saves the loop a second tick per round trip.
	cl.tail(mut peer)
	limit := cl.spec.opts.max_result + 64 * 1024
	mut eof := false
	for {
		if peer.rbuf.len == peer.rbuf.cap {
			if peer.rbuf.len - peer.qstart > limit {
				if isnil(peer.tls) {
					break // frames ends the query
				}
				peer.tls.last_reads() // at most a read-ahead and a record more
			}
			// cold: a result larger than the buffer. Results this turn already handed out
			// keep viewing the old block, which the GC holds while they do.
			unsafe { peer.rbuf.grow_cap(peer.rbuf.cap) }
		}
		spare := peer.rbuf.cap - peer.rbuf.len
		r := peer.take(unsafe { &u8(peer.rbuf.data) + peer.rbuf.len }, spare)
		if r > 0 {
			unsafe {
				peer.rbuf.len += r
			}
			// a TLS read is one record at most: read on, epoll does not see what TLS holds
			if r < spare && isnil(peer.tls) {
				break
			}
			continue
		}
		eof = r != -1 // closed, or reset
		break
	}
	cl.frames(mut peer)
	if peer.fd >= 0 && eof {
		cl.lost(mut peer, if peer.state == .open { .closed } else { .connect })
	}
}

// frames reads the whole backend messages in rbuf. A ReadyForQuery ends the oldest
// query in flight: everything since the one before is its result.
fn (mut cl Client) frames(mut peer Peer) {
	if cl.spec.redis {
		cl.rd_frames(mut peer)
		return
	}
	for peer.fd >= 0 && peer.scan + 5 <= peer.rbuf.len {
		p := peer.scan
		n := http1.pg_be32(peer.rbuf, p + 1)
		end := p + 1 + n
		if n < 4 {
			cl.lost(mut peer, .closed) // not the protocol: nothing on it can be trusted
			return
		}
		if end > peer.rbuf.len {
			break
		}
		t := peer.rbuf[p]
		peer.scan = end
		if peer.state == .login {
			if !cl.login_msg(mut peer, t, p, end) {
				return
			}
			continue
		}
		if t == `Z` && peer.nwait == 0 {
			peer.qstart = end // not asked for: nothing waits on it
		} else if t == `Z` {
			start := peer.qstart
			peer.qstart = end
			cl.result(mut peer, start, p)
		}
	}
	cl.read_done(mut peer)
}

// rd_frames reads the whole Redis replies in rbuf: each answers the oldest command in
// flight.
fn (mut cl Client) rd_frames(mut peer Peer) {
	for peer.fd >= 0 && peer.scan < peer.rbuf.len {
		end := http1.resp_end(peer.rbuf, peer.scan)
		if end == -1 {
			break
		}
		if end < 0 || peer.nwait == 0 {
			cl.lost(mut peer, .closed) // not RESP, or a reply nobody asked for
			return
		}
		start := peer.qstart
		peer.scan = end
		peer.qstart = end
		cl.result(mut peer, start, end)
	}
	cl.read_done(mut peer)
}

// result answers the oldest query in flight on peer with its result, rbuf[start..end].
fn (mut cl Client) result(mut peer Peer, start int, end int) {
	w := peer.pop()
	// a result that came whole in one read is checked against max_result here
	err := if end - start > cl.spec.opts.max_result {
		http1.QueryError.too_big
	} else {
		http1.QueryError.none
	}
	if w.t.fd >= 0 {
		cl.answer(w.t, http1.view(peer.rbuf, start, end - start), err)
	} else if !cl.internal(mut peer, start, end, err) {
		return
	}
	// room for one more: the oldest queued query takes it
	if cl.queued() > 0 && peer.fd >= 0 {
		cl.fill(mut peer)
		cl.flag(mut peer)
	}
}

// internal checks the result of a query the client sent itself: a statement being
// prepared, or AUTH or SELECT. false when the connection is lost over it. Kept out of
// result: a Queried in its scope would make every call there walk it for the GC.
@[noinline]
fn (mut cl Client) internal(mut peer Peer, start int, end int, err http1.QueryError) bool {
	view := http1.view(peer.rbuf, start, end - start)
	q := if err != .none {
		http1.Queried{
			err: err
		}
	} else if cl.spec.redis {
		http1.replied_from(view)
	} else {
		http1.queried_from(view)
	}
	if q.err != .none {
		if !cl.warned {
			cl.warned = true
			what := if cl.spec.redis {
				'redis: AUTH or SELECT was refused: '
			} else {
				'postgres: a statement did not prepare: '
			}
			eprintln('[viltrum] ' + what + q.message) // cold: once per worker and database
		}
		if cl.spec.redis {
			// every command after it would be refused too
			cl.lost(mut peer, .connect)
			return false
		}
	}
	return true
}

// read_done ends a read: a result past max_result before it is whole fails its query.
// The results stay in rbuf for the turn's callbacks; the next read drops them, or this
// turn's tick when they grew it, so that an idle connection does not hold a large block.
fn (mut cl Client) read_done(mut peer Peer) {
	// the oldest query's result so far, unanswered, past what it may take
	if peer.fd >= 0 && peer.state == .open && peer.rbuf.len - peer.qstart > cl.spec.opts.max_result {
		cl.lost_front(mut peer, .too_big, .closed)
		return
	}
	if peer.fd >= 0 && peer.state == .open && peer.nwait == 0 && peer.worn() {
		cl.lost(mut peer, .closed) // nothing waits on it: a new connection takes the next query
		return
	}
	if peer.fd >= 0 && peer.qstart > 0 && peer.rbuf.cap > shrink_rbuf_above {
		cl.flag(mut peer)
	}
}

// tail moves what is left of rbuf past the results read to its start.
fn (mut cl Client) tail(mut peer Peer) {
	if peer.qstart == 0 {
		return
	}
	rest := peer.rbuf.len - peer.qstart
	unsafe {
		C.memmove(peer.rbuf.data, &u8(peer.rbuf.data) + peer.qstart, rest)
		peer.rbuf.len = rest
	}
	peer.scan -= peer.qstart
	peer.qstart = 0
	if rest == 0 && peer.rbuf.cap > shrink_rbuf_above {
		peer.rbuf = []u8{cap: read_buf_size} // cold: a large result
	}
}

// login_msg handles the login message at rbuf[p..end]; false when it failed and peer
// is closed. Once per connection: off the request path.
fn (mut cl Client) login_msg(mut peer Peer, t u8, p int, end int) bool {
	ready := peer.login(mut cl, t, http1.view(peer.rbuf, p + 5, end - p - 5)) or {
		if !cl.warned {
			cl.warned = true
			eprintln('[viltrum] ${err.msg()}') // cold: once per worker and database
		}
		cl.lost(mut peer, .connect)
		return false
	}
	peer.qstart = end
	if ready {
		peer.state = .open
		peer.bare = ''
		peer.auth = ''
		cl.prepare(mut peer)
		cl.fill(mut peer)
	}
	cl.flag(mut peer)
	return true
}

// lost closes peer and answers every query in flight on it with err.
fn (mut cl Client) lost(mut peer Peer, err http1.QueryError) {
	cl.lost_front(mut peer, err, err)
}

// lost_front closes peer: its oldest query answers first, the others rest. A database
// that cannot be reached also fails the queries queued for it.
fn (mut cl Client) lost_front(mut peer Peer, first http1.QueryError, rest http1.QueryError) {
	if peer.fd >= 0 {
		cl.io.unwatch(peer.fd)
		peer.tls_end()
		C.close(peer.fd)
		cl.by_fd[peer.fd] = unsafe { nil }
		peer.fd = -1
	}
	mut host := cl.spec.host
	host.refresh() // the database may have moved: the next connection dials the new address
	for i in 0 .. cl.peers.len {
		if voidptr(cl.peers[i]) == voidptr(peer) {
			cl.peers.delete(i)
			break
		}
	}
	mut err := first
	for peer.nwait > 0 {
		wt := peer.pop()
		if wt.t.fd >= 0 {
			cl.fail(wt.t, err)
			err = rest
		}
	}
	peer.whead = 0
	peer.state = .closed
	peer.out_armed = false
	peer.scan = 0
	peer.qstart = 0
	peer.woff = 0
	unsafe {
		peer.rbuf.len = 0
		peer.wbuf.len = 0
	}
	if peer.rbuf.cap > shrink_rbuf_above {
		peer.rbuf = []u8{cap: read_buf_size} // cold: a large result
	}
	if !peer.flagged {
		cl.free << peer // cold: grows to the most connections ever open at once
	}
	// a flagged one goes there once tick reaches it
	if cl.queued() > 0 && cl.peers.len == 0 {
		if first == .connect {
			// nothing to wait for: the next query tries to connect again
			for cl.queued() > 0 {
				cl.fail(cl.items[cl.qhead].t, .connect)
				cl.qhead++
			}
			cl.compact()
		} else {
			cl.open()
		}
	}
}

// sweep_late closes connections whose oldest query or login is past its timeout, and
// answers queued queries that waited it out. The request itself was answered .timeout
// by its park; a connection that late is not trusted with more.
fn (mut cl Client) sweep_late(ms i64) {
	for i := cl.peers.len - 1; i >= 0; i-- {
		if i >= cl.peers.len {
			continue
		}
		mut peer := cl.peers[i]
		if peer.fd < 0 {
			continue
		}
		if peer.state != .open && ms > peer.deadline_ms {
			cl.lost(mut peer, .connect)
		} else if peer.nwait > 0 && ms > peer.waits[peer.whead].deadline_ms {
			cl.lost(mut peer, .timeout)
		}
	}
	for cl.queued() > 0 && cl.items[cl.qhead].deadline_ms < ms {
		cl.fail(cl.items[cl.qhead].t, .timeout)
		cl.qhead++
	}
	cl.compact()
}
