module engine

import viltrum.http1

// The Postgres client's sockets (pg.v has the rest): database connections sit in the
// worker's epoll set beside its connections and its HTTP peers. Results come back in
// the order the queries went out; each one resumes the request that waits for it.

// kick_pg connects or writes the database connections queries used on this turn, and
// answers the queries that ended before reaching one.
fn (mut l Loop) kick_pg() {
	for i := 0; i < l.w.pg_fails.len; i++ {
		f := l.w.pg_fails[i]
		l.w.ctx.qres = http1.Queried{
			err: f.err
		}
		l.pg_answer(f.waiter)
	}
	l.w.pg_fails.clear()
	for i := 0; i < l.w.pg_ready.len; i++ {
		mut peer := l.w.pg_ready[i]
		l.w.pg_ready[i] = unsafe { nil }
		peer.flagged = false
		if peer.state == .closed {
			l.w.pg_free << peer // cold: grows to the most connections ever open at once
		} else if peer.fd >= 0 {
			if peer.state != .connecting {
				l.pg_send(mut peer)
			}
		} else if peer.state == .connecting {
			l.pg_connect(mut peer)
		}
	}
	l.w.pg_ready.clear()
}

// pg_answer resumes the request wt names with the result in w.ctx.qres, and forgets
// the result once its callback returned. The result goes there directly rather than
// as an argument: a Queried in scope would pin the GC around every call (gcpin_check).
fn (mut l Loop) pg_answer(wt Waiter) {
	l.answer(wt)
	l.w.ctx.qres = http1.Queried{}
}

fn (mut l Loop) pg_connect(mut peer PgPeer) {
	mut host := l.w.pgpools[peer.pool].spec.host
	addr := host.get()
	fd := int(C.socket(i32(addr.family()), i32(C.SOCK_STREAM | C.SOCK_NONBLOCK | C.SOCK_CLOEXEC), 0))
	if fd < 0 {
		l.pg_lost(mut peer, .connect)
		return
	}
	one := i32(1)
	C.setsockopt(fd, C.IPPROTO_TCP, C.TCP_NODELAY, &one, sizeof(i32))
	if C.connect(i32(fd), voidptr(&addr), addr.len()) != 0 && C.errno != C.EINPROGRESS {
		C.close(fd)
		l.pg_lost(mut peer, .connect)
		return
	}
	for l.pgpeers.len <= fd {
		l.pgpeers << unsafe { &PgPeer(nil) } // cold: once per new highest fd
	}
	l.pgpeers[fd] = peer
	peer.fd = fd
	peer.out_armed = true
	if !l.ctl(C.EPOLL_CTL_ADD, fd, peer_out) {
		l.pg_lost(mut peer, .connect) // cold: epoll out of room
	}
}

fn (mut l Loop) on_pgpeer(mut peer PgPeer, ev u32) {
	if peer.state == .connecting {
		mut so_err := i32(0)
		mut n := u32(sizeof(i32))
		C.getsockopt(i32(peer.fd), C.SOL_SOCKET, C.SO_ERROR, &so_err, &n)
		if so_err != 0 || ev & (u32(C.EPOLLERR) | u32(C.EPOLLHUP)) != 0 {
			l.pg_lost(mut peer, .connect)
			return
		}
		if ev & u32(C.EPOLLOUT) == 0 {
			return
		}
		mut pool := &l.w.pgpools[peer.pool]
		if pool.spec.redis {
			peer.state = .open
			pool.prepare(mut peer)
			pool.fill(mut peer)
		} else {
			peer.state = .login
		}
		l.pg_send(mut peer) // the StartupMessage, or AUTH, SELECT and the first commands
		return
	}
	if peer.out_armed && ev & u32(C.EPOLLOUT) != 0 {
		l.pg_send(mut peer)
		if peer.fd < 0 {
			return
		}
	}
	if ev & (peer_in | u32(C.EPOLLHUP) | u32(C.EPOLLERR)) != 0 {
		l.pg_read(mut peer)
	}
}

// pg_send writes what peer has to send; the rest goes when the socket takes it.
fn (mut l Loop) pg_send(mut peer PgPeer) {
	for peer.woff < peer.wbuf.len {
		r := int(C.send(peer.fd, unsafe { &u8(peer.wbuf.data) + peer.woff },
			peer.wbuf.len - peer.woff, C.MSG_NOSIGNAL))
		if r >= 0 {
			peer.woff += r
			continue
		}
		if C.errno == C.EINTR {
			continue
		}
		if C.errno == C.EAGAIN || C.errno == C.EWOULDBLOCK {
			if !peer.out_armed {
				peer.out_armed = true
				l.ctl(C.EPOLL_CTL_MOD, peer.fd, peer_out)
			}
			return
		}
		l.pg_lost(mut peer, if peer.state == .open { .closed } else { .connect })
		return
	}
	if peer.wbuf.cap > peer_keep_wbuf {
		peer.wbuf = []u8{cap: 2048} // cold: a burst of large queries
	}
	unsafe {
		peer.wbuf.len = 0
	}
	peer.woff = 0
	if peer.out_armed {
		peer.out_armed = false
		l.ctl(C.EPOLL_CTL_MOD, peer.fd, peer_in)
	}
}

fn (mut l Loop) pg_read(mut peer PgPeer) {
	limit := l.w.pgpools[peer.pool].spec.opts.max_result + 64 * 1024
	mut eof := false
	for {
		if peer.rbuf.len == peer.rbuf.cap {
			if peer.rbuf.len - peer.qstart > limit {
				break // pg_frames ends the query
			}
			unsafe { peer.rbuf.grow_cap(peer.rbuf.cap) } // cold: a result larger than the buffer
		}
		spare := peer.rbuf.cap - peer.rbuf.len
		r := int(C.recv(peer.fd, unsafe { &u8(peer.rbuf.data) + peer.rbuf.len }, spare, 0))
		if r > 0 {
			unsafe {
				peer.rbuf.len += r
			}
			if r < spare {
				break
			}
			continue
		}
		if r < 0 && C.errno == C.EINTR {
			continue
		}
		if r < 0 && (C.errno == C.EAGAIN || C.errno == C.EWOULDBLOCK) {
			break
		}
		eof = true // closed, or reset
		break
	}
	l.pg_frames(mut peer)
	if peer.fd >= 0 && eof {
		l.pg_lost(mut peer, if peer.state == .open { .closed } else { .connect })
	}
}

// pg_frames reads the whole backend messages in rbuf. A ReadyForQuery ends the oldest
// query in flight: everything since the one before is its result.
fn (mut l Loop) pg_frames(mut peer PgPeer) {
	if l.w.pgpools[peer.pool].spec.redis {
		l.rd_frames(mut peer)
		return
	}
	for peer.fd >= 0 && peer.scan + 5 <= peer.rbuf.len {
		p := peer.scan
		n := http1.pg_be32(peer.rbuf, p + 1)
		end := p + 1 + n
		if n < 4 {
			l.pg_lost(mut peer, .closed) // not the protocol: nothing on it can be trusted
			return
		}
		if end > peer.rbuf.len {
			break
		}
		t := peer.rbuf[p]
		peer.scan = end
		if peer.state == .login {
			if !l.pg_login(mut peer, t, p, end) {
				return
			}
			continue
		}
		if t == `Z` && peer.nwait == 0 {
			peer.qstart = end // not asked for: nothing waits on it
		} else if t == `Z` {
			start := peer.qstart
			peer.qstart = end
			l.pg_result(mut peer, start, p)
		}
	}
	l.pg_tail(mut peer)
}

// rd_frames reads the whole Redis replies in rbuf: each answers the oldest command in
// flight.
fn (mut l Loop) rd_frames(mut peer PgPeer) {
	for peer.fd >= 0 && peer.scan < peer.rbuf.len {
		end := http1.resp_end(peer.rbuf, peer.scan)
		if end == -1 {
			break
		}
		if end < 0 || peer.nwait == 0 {
			l.pg_lost(mut peer, .closed) // not RESP, or a reply nobody asked for
			return
		}
		start := peer.qstart
		peer.scan = end
		peer.qstart = end
		l.pg_result(mut peer, start, end)
	}
	l.pg_tail(mut peer)
}

// pg_result answers the oldest query in flight on peer with its result, rbuf[start..end].
fn (mut l Loop) pg_result(mut peer PgPeer, start int, end int) {
	wt := peer.pop()
	mut pool := &l.w.pgpools[peer.pool]
	// a result that came whole in one read is checked against max_result here
	if end - start > pool.spec.opts.max_result {
		l.w.ctx.qres = http1.Queried{
			err: .too_big
		}
	} else if pool.spec.redis {
		l.w.ctx.qres = http1.replied_from(http1.view(peer.rbuf, start, end - start))
	} else {
		l.w.ctx.qres = http1.queried_from(http1.view(peer.rbuf, start, end - start))
	}
	if wt.waiter.fd >= 0 {
		l.pg_answer(wt.waiter)
	} else if l.w.ctx.qres.err != .none {
		if !pool.warned {
			pool.warned = true
			what := if pool.spec.redis {
				'redis: AUTH or SELECT was refused: '
			} else {
				'postgres: a statement did not prepare: '
			}
			eprintln('[viltrum] ' + what + l.w.ctx.qres.message) // cold: once per worker and database
		}
		l.w.ctx.qres = http1.Queried{}
		if pool.spec.redis {
			// every command after it would be refused too
			l.pg_lost(mut peer, .connect)
			return
		}
	} else {
		l.w.ctx.qres = http1.Queried{}
	}
	// room for one more: the oldest queued query takes it
	if pool.queued() > 0 && peer.fd >= 0 {
		pool.fill(mut peer)
		l.w.pg_flag(mut peer)
	}
}

// pg_tail ends the read: a result past max_result before it is whole fails its query,
// and what was read is moved to the start of rbuf.
fn (mut l Loop) pg_tail(mut peer PgPeer) {
	// the oldest query's result so far, unanswered, past what it may take
	if peer.fd >= 0 && peer.state == .open
		&& peer.rbuf.len - peer.qstart > l.w.pgpools[peer.pool].spec.opts.max_result {
		l.pg_lost_front(mut peer, .too_big, .closed)
		return
	}
	if peer.fd >= 0 && peer.qstart > 0 {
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
}

// pg_login handles the login message at rbuf[p..end]; false when it failed and peer
// is closed. Once per connection: off the request path.
fn (mut l Loop) pg_login(mut peer PgPeer, t u8, p int, end int) bool {
	mut pool := &l.w.pgpools[peer.pool]
	ready := peer.login(mut pool, t, http1.view(peer.rbuf, p + 5, end - p - 5)) or {
		if !pool.warned {
			pool.warned = true
			eprintln('[viltrum] ${err.msg()}') // cold: once per worker and database
		}
		l.pg_lost(mut peer, .connect)
		return false
	}
	peer.qstart = end
	if ready {
		peer.state = .open
		peer.bare = ''
		peer.auth = ''
		pool.prepare(mut peer)
		pool.fill(mut peer)
	}
	l.w.pg_flag(mut peer)
	return true
}

// pg_lost closes peer and answers every query in flight on it with err.
fn (mut l Loop) pg_lost(mut peer PgPeer, err http1.QueryError) {
	l.pg_lost_front(mut peer, err, err)
}

// pg_lost_front closes peer: its oldest query answers first, the others rest. A
// database that cannot be reached also fails the queries queued for it.
fn (mut l Loop) pg_lost_front(mut peer PgPeer, first http1.QueryError, rest http1.QueryError) {
	if peer.fd >= 0 {
		l.ctl(C.EPOLL_CTL_DEL, peer.fd, 0)
		C.close(peer.fd)
		l.pgpeers[peer.fd] = unsafe { nil }
		peer.fd = -1
	}
	id := peer.pool
	mut p := &l.w.pgpools[id]
	mut host := p.spec.host
	host.refresh() // the database may have moved: the next connection dials the new address
	for i in 0 .. p.peers.len {
		if voidptr(p.peers[i]) == voidptr(peer) {
			p.peers.delete(i)
			break
		}
	}
	mut err := first
	for peer.nwait > 0 {
		wt := peer.pop()
		if wt.waiter.fd >= 0 {
			l.w.pg_fails << PgFail{wt.waiter, err}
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
		l.w.pg_free << peer // cold: grows to the most connections ever open at once
	}
	// a flagged one goes there once Loop.kick_pg reaches it
	if p.queued() > 0 && p.peers.len == 0 {
		if first == .connect {
			// nothing to wait for: the next query tries to connect again
			for p.queued() > 0 {
				l.w.pg_fails << PgFail{p.items[p.qhead].waiter, .connect}
				p.qhead++
			}
			p.compact()
		} else {
			l.w.pg_open(mut p, id)
		}
	}
}

// sweep_pg times out queries whose result is late and logins that take too long, and
// answers queued queries that waited out their timeout. It runs once a second.
fn (mut l Loop) sweep_pg() {
	for i in 0 .. l.pgpeers.len {
		if isnil(l.pgpeers[i]) {
			continue
		}
		mut peer := l.pgpeers[i]
		if peer.state != .open && l.now > peer.deadline_ms {
			l.pg_lost(mut peer, .connect)
		} else if peer.nwait > 0 && l.now > peer.waits[peer.whead].deadline_ms {
			l.pg_lost(mut peer, .timeout)
		}
	}
	for id in 0 .. l.w.pgpools.len {
		mut p := &l.w.pgpools[id]
		for p.queued() > 0 && p.items[p.qhead].deadline_ms < l.now {
			l.w.pg_fails << PgFail{p.items[p.qhead].waiter, .timeout}
			p.qhead++
		}
		p.compact()
	}
}

// close_pg closes every database connection when the worker stops.
fn (mut l Loop) close_pg() {
	for i in 0 .. l.pgpeers.len {
		if !isnil(l.pgpeers[i]) {
			C.close(l.pgpeers[i].fd)
			l.pgpeers[i] = unsafe { nil }
		}
	}
}
