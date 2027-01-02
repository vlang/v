module pg

import crypto.md5
import net
import net.mbedtls
import os
import sync.stdatomic
import time
import viltrum.engine
import viltrum.http1
import viltrum.router

// Ctx.db_query over real sockets: a viltrum server whose handlers query a scripted
// Postgres (fake_pg). The fake answers by statement name: v0 echoes its parameters as
// one row, v1 fails, v2 returns $1 rows, v3 never answers.

// --- the fake Postgres: protocol 3.0, trust or MD5, no allocation once a connection is up ---

struct FakePg {
mut:
	fd    int
	ssl   &mbedtls.SSLConn = unsafe { nil } // set: the connection is TLS (fake_tls)
	rbuf  []u8
	wbuf  []u8
	pbuf  []u8 // the last Bind's parameters, back to back
	plens [16]int
	np    int
	stmt  u8   // the last Bind's statement: `0` + its number
	skip  bool // an error was sent: the rest up to Sync is ignored
}

fn fake_pg(password string) string {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0') or { panic(err) }
	addr := (l.addr() or { panic(err) }).str()
	spawn fn [l, password] () {
		mut ln := l
		for {
			conn := ln.accept() or { return }
			spawn fake_pg_conn(conn, password)
		}
	}()
	return addr
}

fn be32_at(b []u8, at int) int {
	return int(i32(u32(b[at]) << 24 | u32(b[at + 1]) << 16 | u32(b[at + 2]) << 8 | u32(b[at + 3])))
}

// recv and send block, so a signal can interrupt them: the GC's stop-the-world signal
// does on V master (#178). EINTR is not the connection closing; try again.
fn (mut f FakePg) recv_more() bool {
	if !isnil(f.ssl) {
		k := f.ssl.socket_read_into_ptr(unsafe { &u8(f.rbuf.data) + f.rbuf.len }, f.rbuf.cap - f.rbuf.len) or {
			return false
		}
		unsafe {
			f.rbuf.len += k
		}
		return k > 0
	}
	mut n := 0
	for {
		n = int(C.recv(f.fd, unsafe { &u8(f.rbuf.data) + f.rbuf.len }, f.rbuf.cap - f.rbuf.len, 0))
		if n >= 0 || C.errno != C.EINTR {
			break
		}
	}
	if n <= 0 {
		return false
	}
	unsafe {
		f.rbuf.len += n
	}
	return true
}

fn (mut f FakePg) flush() {
	if !isnil(f.ssl) {
		f.ssl.write_ptr(f.wbuf.data, f.wbuf.len) or {}
		unsafe {
			f.wbuf.len = 0
		}
		return
	}
	mut off := 0
	for off < f.wbuf.len {
		n := int(C.send(f.fd, unsafe { &u8(f.wbuf.data) + off }, f.wbuf.len - off, C.MSG_NOSIGNAL))
		if n < 0 && C.errno == C.EINTR {
			continue
		}
		if n <= 0 {
			break
		}
		off += n
	}
	unsafe {
		f.wbuf.len = 0
	}
}

fn (mut f FakePg) msg(t u8) int {
	return pg_msg(mut f.wbuf, t)
}

fn (mut f FakePg) ready() {
	at := f.msg(`Z`)
	f.wbuf << `I`
	pg_seal(mut f.wbuf, at)
}

fn (mut f FakePg) error(message string) {
	at := f.msg(`E`)
	f.wbuf << `S`
	pg_put_cstr(mut f.wbuf, 'ERROR')
	f.wbuf << `M`
	pg_put_cstr(mut f.wbuf, message)
	f.wbuf << 0
	pg_seal(mut f.wbuf, at)
}

fn (mut f FakePg) complete(n int) {
	at := f.msg(`C`)
	http1.append_str(mut f.wbuf, 'SELECT ')
	http1.append_int(mut f.wbuf, n)
	f.wbuf << 0
	pg_seal(mut f.wbuf, at)
}

fn fake_pg_conn(conn &net.TcpConn, password string) {
	mut c := unsafe { conn }
	mut f := new_fake(c.sock.handle)
	defer {
		c.close() or {}
	}
	f.serve_pg(password)
}

fn new_fake(fd int) FakePg {
	return FakePg{
		fd:   fd
		rbuf: []u8{cap: 1 << 20}
		wbuf: []u8{cap: 1 << 20}
		pbuf: []u8{cap: 4096}
	}
}

fn (mut f FakePg) serve_pg(password string) {
	// StartupMessage: length, protocol, then name/value pairs
	for f.rbuf.len < 4 || f.rbuf.len < be32_at(f.rbuf, 0) {
		if !f.recv_more() {
			return
		}
	}
	n := be32_at(f.rbuf, 0)
	assert be32_at(f.rbuf, 4) == 196608
	mut user := ''
	mut p := 8
	for p < n && f.rbuf[p] != 0 {
		mut e := p
		for f.rbuf[e] != 0 {
			e++
		}
		mut e2 := e + 1
		for f.rbuf[e2] != 0 {
			e2++
		}
		if f.rbuf[p..e].bytestr() == 'user' {
			user = f.rbuf[e + 1..e2].bytestr()
		}
		p = e2 + 1
	}
	f.rbuf = f.rbuf[n..].clone()
	f.rbuf.ensure_cap(1 << 20)
	if password != '' {
		at := f.msg(`R`)
		pg_put32(mut f.wbuf, 5)
		http1.append_str(mut f.wbuf, 'salt')
		pg_seal(mut f.wbuf, at)
		f.flush()
		for f.rbuf.len < 5 || f.rbuf.len < 1 + be32_at(f.rbuf, 1) {
			if !f.recv_more() {
				return
			}
		}
		m := be32_at(f.rbuf, 1)
		got := f.rbuf[5..m].bytestr()
		f.rbuf = f.rbuf[1 + m..].clone()
		f.rbuf.ensure_cap(1 << 20)
		inner := md5.hexhash(password + user)
		mut b := inner.bytes()
		b << 'salt'.bytes()
		if got != 'md5' + md5.sum(b).hex() {
			at2 := f.msg(`E`)
			f.wbuf << `M`
			pg_put_cstr(mut f.wbuf, 'password authentication failed for user "${user}"')
			f.wbuf << 0
			pg_seal(mut f.wbuf, at2)
			f.flush()
			return
		}
	}
	at := f.msg(`R`)
	pg_put32(mut f.wbuf, 0)
	pg_seal(mut f.wbuf, at)
	f.ready()
	f.flush()
	for {
		mut q := 0
		for q + 5 <= f.rbuf.len {
			m := be32_at(f.rbuf, q + 1)
			if q + 1 + m > f.rbuf.len {
				break
			}
			f.handle(f.rbuf[q], q + 5, q + 1 + m)
			q += 1 + m
		}
		if f.wbuf.len > 0 {
			f.flush()
		}
		rest := f.rbuf.len - q
		unsafe {
			C.memmove(f.rbuf.data, &u8(f.rbuf.data) + q, rest)
			f.rbuf.len = rest
		}
		if !f.recv_more() {
			return
		}
	}
}

// handle answers the frontend message t whose body is rbuf[p..end].
fn (mut f FakePg) handle(t u8, p int, end int) {
	match t {
		`P` {
			if !f.skip {
				f.wbuf << `1`
				pg_put32(mut f.wbuf, 4)
			}
		}
		`B` {
			if f.skip {
				return
			}
			mut i := p + 1 // the portal's name is empty
			f.stmt = f.rbuf[i + 1] // v<n>
			for f.rbuf[i] != 0 {
				i++
			}
			i += 3 // NUL, then no parameter formats
			f.np = int(u32(f.rbuf[i]) << 8 | u32(f.rbuf[i + 1]))
			i += 2
			unsafe {
				f.pbuf.len = 0
			}
			for k in 0 .. f.np {
				l := be32_at(f.rbuf, i)
				i += 4
				f.plens[k] = l
				if l > 0 {
					http1.put(mut f.pbuf, unsafe { &u8(f.rbuf.data) + i }, l)
					i += l
				}
			}
			f.wbuf << `2`
			pg_put32(mut f.wbuf, 4)
		}
		`E` {
			if f.skip {
				return
			}
			match f.stmt {
				`0` {
					at := f.msg(`D`)
					pg_put16(mut f.wbuf, f.np)
					mut off := 0
					for k in 0 .. f.np {
						l := f.plens[k]
						pg_put32(mut f.wbuf, l)
						if l > 0 {
							http1.put(mut f.wbuf, unsafe { &u8(f.pbuf.data) + off }, l)
							off += l
						}
					}
					pg_seal(mut f.wbuf, at)
					f.complete(1)
				}
				`1` {
					f.error('boom')
					f.skip = true
				}
				`2` {
					rows := int(http1.parse_i64(f.pbuf.bytestr()) or { 0 })
					for k in 0 .. rows {
						at := f.msg(`D`)
						pg_put16(mut f.wbuf, 2)
						pg_put32(mut f.wbuf, 0) // the value's length, set once it is written
						l0 := f.wbuf.len
						http1.append_int(mut f.wbuf, k)
						f.wbuf[l0 - 1] = u8(f.wbuf.len - l0)
						pg_put32(mut f.wbuf, 3)
						http1.append_str(mut f.wbuf, 'row')
						pg_seal(mut f.wbuf, at)
					}
					f.complete(rows)
				}
				else {
					f.skip = true // v3: no answer, ever
					f.stmt = `3`
				}
			}
		}
		`S` {
			if f.stmt != `3` {
				f.ready()
			}
			f.skip = f.stmt == `3`
		}
		else {}
	}
}

// --- the server: handlers that query ---

const st_echo = http1.Statement{
	db:  0
	idx: 0
}
const st_fail = http1.Statement{
	db:  0
	idx: 1
}
const st_rows = http1.Statement{
	db:  0
	idx: 2
}
const st_hang = http1.Statement{
	db:  0
	idx: 3
}

// q_answer writes the result: the row's columns joined by |, NULL as ~, or 599 and the
// error's name (and the server's message).
fn q_answer(mut c http1.Ctx, arg u64) {
	mut r := c.queried()
	if r.err != .none {
		c.text(599, '${r.err}:${r.message}')
		return
	}
	mut out := []string{}
	for r.next() {
		for i in 0 .. r.cols() {
			out << if r.is_null(i) { '~' } else { r.col_text(i) }
		}
	}
	c.text(200, out.join('|'))
}

// q_one answers the first column alone, so the request allocates nothing.
fn q_one(mut c http1.Ctx, arg u64) {
	mut r := c.queried()
	if r.err == .none && r.next() {
		c.text(200, r.col_text(0))
		return
	}
	c.text(599, 'none')
}

fn q_echo(mut c http1.Ctx) {
	c.bind_int(c.param_int('a') or { -1 })
	c.bind_str(c.param('b') or { '' })
	c.bind_null()
	c.db_query(st_echo, q_answer, 0)
}

fn q_fast(mut c http1.Ctx) {
	c.bind_int(c.param_int('a') or { -1 })
	c.db_query(st_echo, q_one, 0)
}

struct RowPair {
	n    int
	text string
}

fn q_rows_done(mut c http1.Ctx, arg u64) {
	mut r := c.queried()
	if r.err != .none {
		c.text(599, '${r.err}')
		return
	}
	mut sum := 0
	mut rows := 0
	for r.next() {
		mut p := RowPair{}
		r.decode(mut p)
		assert p.text == 'row'
		sum += p.n
		rows++
	}
	c.text(200, '${rows} ${sum} ${r.affected}')
}

fn q_rows(mut c http1.Ctx) {
	c.bind_str(c.param('n') or { '0' })
	c.db_query(st_rows, q_rows_done, 0)
}

fn q_fail(mut c http1.Ctx) {
	c.db_query(st_fail, q_answer, 0)
}

fn q_hang(mut c http1.Ctx) {
	c.db_query(st_hang, q_answer, 0)
}

// q_chain queries twice in a row: the second from the first one's callback.
fn q_chain(mut c http1.Ctx) {
	c.bind_int(1)
	c.db_query(st_echo, q_chain_2, 0)
}

fn q_chain_2(mut c http1.Ctx, arg u64) {
	mut r := c.queried()
	if r.err != .none || !r.next() {
		c.text(599, 'first')
		return
	}
	c.bind_int(r.col_i64(0) + 1)
	c.db_query(st_echo, q_answer, 0)
}

fn q_router() &router.Router {
	mut r := &router.Router{}
	r.add(.get, '/q/:a/:b', [http1.Handler(q_echo)]) or { panic(err) }
	r.add(.get, '/fast/:a', [http1.Handler(q_fast)]) or { panic(err) }
	r.add(.get, '/rows/:n', [http1.Handler(q_rows)]) or { panic(err) }
	r.add(.get, '/fail', [http1.Handler(q_fail)]) or { panic(err) }
	r.add(.get, '/hang', [http1.Handler(q_hang)]) or { panic(err) }
	r.add(.get, '/chain', [http1.Handler(q_chain)]) or { panic(err) }
	return r
}

fn start_q(pg_addr string, password string, po Options, h2 bool) (string, &engine.Stop) {
	mut spec := new_postgres('postgres://bench:${password}@${pg_addr}/bench', po) or { panic(err) }
	spec.stmts << ['SELECT $1, $2, $3', 'FAIL', 'ROWS', 'HANG']
	return start_db(spec, q_router(), h2)
}

fn start_db(spec &Spec, r &router.Router, h2 bool) (string, &engine.Stop) {
	addr := free_addr()
	mut stop := engine.new_stop()
	unsafe {
		spec.id = 0 // the only driver: Statement.db and Redis.id 0
	}
	o := engine.Options{
		workers:          2
		handle_signals:   false
		stop:             stop
		send_date:        false
		driver_factories: [factory(spec)]
	}
	ls := [engine.Listener{
		addr:  addr
		http2: h2
	}]
	spawn fn [ls, r, o] () {
		engine.serve_listeners(ls, r, o) or { eprintln(err) }
	}()
	for _ in 0 .. 100 {
		mut c := net.dial_tcp(addr) or {
			time.sleep(20 * time.millisecond)
			continue
		}
		c.close() or {}
		break
	}
	time.sleep(50 * time.millisecond)
	return addr, stop
}

fn free_addr() string {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0') or { panic(err) }
	a := l.addr() or { panic(err) }
	s := a.str()
	l.close() or {}
	return s
}

fn dial(addr string) &net.TcpConn {
	mut c := net.dial_tcp(addr) or { panic(err) }
	c.set_read_timeout(5 * time.second)
	c.set_write_timeout(5 * time.second)
	return c
}

fn head_end(b []u8) int {
	for i := 0; i + 3 < b.len; i++ {
		if b[i] == `\r` && b[i + 1] == `\n` && b[i + 2] == `\r` && b[i + 3] == `\n` {
			return i + 4
		}
	}
	return -1
}

struct Reader {
mut:
	buf []u8
}

fn (mut r Reader) response(mut conn net.TcpConn) !(int, string) {
	mut tmp := []u8{len: 64 * 1024}
	for {
		end := head_end(r.buf)
		if end >= 0 {
			cl := http1.header_value(r.buf[..end], 'content-length')
			n := if cl.found() { r.buf[cl.start..cl.start + cl.len].bytestr().int() } else { 0 }
			if r.buf.len >= end + n {
				status := r.buf[9..12].bytestr().int()
				body := r.buf[end..end + n].bytestr()
				r.buf = r.buf[end + n..].clone()
				return status, body
			}
		}
		k := conn.read(mut tmp)!
		if k <= 0 {
			return error('eof')
		}
		r.buf << tmp[..k]
	}
	return error('unreachable')
}

fn get(mut c net.TcpConn, mut r Reader, path string) (int, string) {
	c.write_string('GET ${path} HTTP/1.1\r\nHost: x\r\n\r\n') or { panic(err) }
	return r.response(mut c) or { panic(err) }
}

// roundtrip sends req on fd and reads one response of want bytes into buf. The GC's
// stop-the-world signal can interrupt the blocking calls on V master (#178): EINTR is
// tried again, not the connection closing.
fn roundtrip(fd int, req string, mut buf []u8, want int) {
	for {
		if C.send(fd, req.str, req.len, 0) >= 0 || C.errno != C.EINTR {
			break
		}
	}
	mut got := 0
	for got < want {
		n := int(C.recv(fd, unsafe { &u8(buf.data) + got }, buf.len - got, 0))
		if n < 0 && C.errno == C.EINTR {
			continue
		}
		assert n > 0
		got += n
	}
	assert got == want
}

// The zero-allocation gate for queries: once the pool is warm, a request that binds a
// parameter, queries and answers from the row allocates nothing (the fake Postgres,
// in this process too, allocates nothing per query either). First in the file, so no
// earlier test's server is still shutting down.
fn test_query_allocates_nothing() {
	front, mut stop := start_q(fake_pg(''), '', Options{}, false)
	defer {
		stop.request()
	}
	// the same over TLS: mbedtls keeps its records outside the GC heap
	tls_front, mut tls_stop := start_q_tls(fake_pg_tls('up', '', unsafe { nil }), '', Options{
		ca_file: tls_ca
	})
	defer {
		tls_stop.request()
	}
	fast_allocates_nothing(front)
	fast_allocates_nothing(tls_front)
}

// fast_allocates_nothing asks front for /fast/7 thousands of times.
fn fast_allocates_nothing(front string) {
	mut c := dial(front)
	mut r := Reader{}
	st, body := get(mut c, mut r, '/fast/7')
	assert st == 200 && body == '7'
	want := 'HTTP/1.1 200 OK\r\nContent-Type: ${http1.ct_text}\r\nContent-Length: 1\r\n\r\n7'.len
	req := 'GET /fast/7 HTTP/1.1\r\nHost: x\r\n\r\n'
	mut buf := []u8{len: 4096}
	fd := c.sock.handle
	for _ in 0 .. 500 {
		roundtrip(fd, req, mut buf, want)
	}
	before := http1.allocated_bytes()
	for _ in 0 .. 3000 {
		roundtrip(fd, req, mut buf, want)
	}
	assert http1.allocated_bytes() - before == 0
	c.close() or {}
}

fn test_query_parameters_rows_and_errors() {
	fake := fake_pg('pw')
	front, mut stop := start_q(fake, 'pw', Options{}, false)
	defer {
		stop.request()
	}
	mut c := dial(front)
	mut r := Reader{}
	// parameters arrive in order, as text; NULL stays NULL
	st, body := get(mut c, mut r, '/q/42/hello')
	assert st == 200 && body == '42|hello|~', body
	st2, body2 := get(mut c, mut r, '/q/-3/x_y')
	assert st2 == 200 && body2 == '-3|x_y|~', body2
	// many rows, decoded into a struct; the count from CommandComplete
	st3, body3 := get(mut c, mut r, '/rows/100')
	assert st3 == 200 && body3 == '100 4950 100', body3
	st4, body4 := get(mut c, mut r, '/rows/0')
	assert st4 == 200 && body4 == '0 0 0', body4
	// a refused query ends alone: the connection goes on
	st5, body5 := get(mut c, mut r, '/fail')
	assert st5 == 599 && body5 == 'query:boom', body5
	st6, body6 := get(mut c, mut r, '/q/1/after')
	assert st6 == 200 && body6 == '1|after|~', body6
	// a query from a query's callback
	st7, body7 := get(mut c, mut r, '/chain')
	assert st7 == 200 && body7 == '2', body7
	c.close() or {}
}

// Queries from many clients at once share a single connection per worker: they are
// pipelined, and each result reaches the request that asked for it.
fn test_queries_are_pipelined() {
	fake := fake_pg('')
	front, mut stop := start_q(fake, '', Options{
		max_conns:    1
		max_pipeline: 4
	}, false)
	defer {
		stop.request()
	}
	mut threads := []thread{}
	for t in 0 .. 16 {
		threads << spawn fn [front, t] () {
			mut c := dial(front)
			mut r := Reader{}
			// several requests written at once: they wait in the pool's queue for room
			mut reqs := ''
			for i in 0 .. 20 {
				reqs += 'GET /q/${t * 100 + i}/t${t} HTTP/1.1\r\nHost: x\r\n\r\n'
			}
			c.write_string(reqs) or { panic(err) }
			for i in 0 .. 20 {
				st, body := r.response(mut c) or { panic(err) }
				assert st == 200 && body == '${t * 100 + i}|t${t}|~', body
			}
			c.close() or {}
		}()
	}
	threads.wait()
}

fn test_query_failures() {
	fake := fake_pg('')
	// timeout: checked once a second, so 1 s answers within about 2
	front, mut stop := start_q(fake, '', Options{
		timeout:    time.second
		max_result: 1000
	}, false)
	defer {
		stop.request()
	}
	mut c := dial(front)
	mut r := Reader{}
	t0 := time.sys_mono_now()
	st, body := get(mut c, mut r, '/hang')
	assert st == 599 && body == 'timeout:', body
	assert time.sys_mono_now() - t0 < 3500 * u64(time.millisecond)
	// the connection that timed out is closed; the next query gets a new one
	st2, body2 := get(mut c, mut r, '/q/5/ok')
	assert st2 == 200 && body2 == '5|ok|~', body2
	st3, body3 := get(mut c, mut r, '/rows/1000')
	assert st3 == 599 && body3 == 'too_big', body3
	st4, body4 := get(mut c, mut r, '/q/6/again')
	assert st4 == 200 && body4 == '6|again|~', body4
	c.close() or {}
	// nobody listening
	front2, mut stop2 := start_q(free_addr(), '', Options{}, false)
	defer {
		stop2.request()
	}
	mut c2 := dial(front2)
	mut r2 := Reader{}
	st5, body5 := get(mut c2, mut r2, '/q/1/x')
	assert st5 == 599 && body5 == 'connect:', body5
	c2.close() or {}
	// a wrong password
	pg3 := fake_pg('right')
	front3, mut stop3 := start_q(pg3, 'wrong', Options{}, false)
	defer {
		stop3.request()
	}
	mut c3 := dial(front3)
	mut r3 := Reader{}
	st6, body6 := get(mut c3, mut r3, '/q/1/x')
	assert st6 == 599 && body6 == 'connect:', body6
	c3.close() or {}
}

fn test_h2c_query() {
	v := os.exec(['curl', '--version'])
	if v.exit_code != 0 || !v.output.contains('HTTP2') {
		eprintln('skip: curl with HTTP/2 not found')
		return
	}
	fake := fake_pg('')
	front, mut stop := start_q(fake, '', Options{}, true)
	defer {
		stop.request()
	}
	r := os.exec(['curl', '-s', '--http2-prior-knowledge', 'http://${front}/q/9/h2',
		'http://${front}/rows/3'])
	assert r.output == '9|h2|~3 3 3', r.output
}

// --- Ctx.redis against a scripted Redis (fake_redis): RESP2, AUTH and SELECT, no
// allocation per command for ECHO ---

fn fake_redis(password string) string {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0') or { panic(err) }
	addr := (l.addr() or { panic(err) }).str()
	spawn fn [l, password] () {
		mut ln := l
		for {
			conn := ln.accept() or { return }
			spawn fake_redis_conn(conn, password)
		}
	}()
	return addr
}

// fake_redis_conn answers ECHO, SET, GET, INCR, SELECT, AUTH and a few made up for the
// tests: DB (the database SELECT picked), LIST n (n integers), PAIRS n (n arrays of a
// key and a number), BIG n (a string of n bytes), ERR, and HANG (never answers).
fn fake_redis_conn(conn &net.TcpConn, password string) {
	mut c := unsafe { conn }
	mut f := new_fake(c.sock.handle)
	defer {
		c.close() or {}
	}
	f.serve_redis(password)
}

fn (mut f FakePg) serve_redis(password string) {
	mut authed := password == ''
	mut db := 0
	mut counter := 0
	mut store := map[string]string{}
	// one per connection: V master moves a local Queried a method mutates to the heap,
	// once per command, which the zero-allocation test would count against the client
	mut q := &http1.Queried{}
	for {
		mut p := 0
		for {
			end := http1.resp_end(f.rbuf, p)
			if end < 0 {
				assert end == -1
				break
			}
			unsafe {
				*q = http1.replied_from(http1.view(f.rbuf, p, end - p))
			}
			mut args := [4]string{}
			mut n := 0
			for q.next() && n < 4 {
				args[n] = q.col_text(0)
				n++
			}
			p = end
			if !authed && args[0] != 'AUTH' {
				http1.append_str(mut f.wbuf, '-NOAUTH Authentication required.\r\n')
				continue
			}
			match args[0] {
				'ECHO' {
					rd_put_arg(mut f.wbuf, args[1])
				}
				'AUTH' {
					if args[n - 1] == password {
						authed = true
						http1.append_str(mut f.wbuf, '+OK\r\n')
					} else {
						http1.append_str(mut f.wbuf,
							'-WRONGPASS invalid username-password pair\r\n')
					}
				}
				'SELECT' {
					db = args[1].int()
					http1.append_str(mut f.wbuf, '+OK\r\n')
				}
				'DB' {
					rd_put_len(mut f.wbuf, `:`, db)
				}
				'SET' {
					store[args[1].clone()] = args[2].clone()
					http1.append_str(mut f.wbuf, '+OK\r\n')
				}
				'GET' {
					if v := store[args[1]] {
						rd_put_arg(mut f.wbuf, v)
					} else {
						http1.append_str(mut f.wbuf, '$-1\r\n')
					}
				}
				'INCR' {
					counter++
					rd_put_len(mut f.wbuf, `:`, counter)
				}
				'LIST' {
					k := args[1].int()
					rd_put_len(mut f.wbuf, `*`, k)
					for i in 0 .. k {
						rd_put_len(mut f.wbuf, `:`, i)
					}
				}
				'PAIRS' {
					k := args[1].int()
					rd_put_len(mut f.wbuf, `*`, k)
					for i in 0 .. k {
						rd_put_len(mut f.wbuf, `*`, 2)
						rd_put_arg(mut f.wbuf, 'k')
						rd_put_len(mut f.wbuf, `:`, i)
					}
				}
				'BIG' {
					k := args[1].int()
					rd_put_len(mut f.wbuf, `$`, k)
					for _ in 0 .. k {
						f.wbuf << `x`
					}
					http1.append_str(mut f.wbuf, '\r\n')
				}
				'ERR' {
					http1.append_str(mut f.wbuf, '-ERR boom\r\n')
				}
				'HANG' {}
				else {
					http1.append_str(mut f.wbuf, '-ERR unknown command\r\n')
				}
			}
		}
		f.flush()
		rest := f.rbuf.len - p
		unsafe {
			C.memmove(f.rbuf.data, &u8(f.rbuf.data) + p, rest)
			f.rbuf.len = rest
		}
		if !f.recv_more() {
			return
		}
	}
}

const rd = http1.Redis{
	id: 0
}

// r_cmd sends the command named by the path, its arguments the path's other segments.
fn r_cmd(mut c http1.Ctx) {
	c.bind_str(c.param('cmd') or { '' })
	if a := c.param('a') {
		c.bind_str(a)
	}
	if b := c.param('b') {
		c.bind_str(b)
	}
	c.redis(rd, q_answer, 0)
}

fn r_fast(mut c http1.Ctx) {
	c.bind_str('ECHO')
	c.bind_str(c.param('v') or { '' })
	c.redis(rd, q_one, 0)
}

fn r_pairs_done(mut c http1.Ctx, arg u64) {
	mut r := c.queried()
	if r.err != .none {
		c.text(599, '${r.err}')
		return
	}
	mut sum := 0
	mut rows := 0
	for r.next() {
		mut p := RowPair{}
		r.decode(mut p) // fields in order: n takes the key 'k' (0), text the number
		sum += p.text.int()
		rows++
	}
	c.text(200, '${rows} ${sum}')
}

fn r_pairs(mut c http1.Ctx) {
	c.bind_str('PAIRS')
	c.bind_str(c.param('n') or { '0' })
	c.redis(rd, r_pairs_done, 0)
}

// r_incr answers the integer reply's affected, then a second command from the callback.
fn r_incr(mut c http1.Ctx) {
	c.bind_str('INCR')
	c.redis(rd, r_incr_2, 0)
}

fn r_incr_2(mut c http1.Ctx, arg u64) {
	r := c.queried()
	if r.err != .none {
		c.text(599, 'first')
		return
	}
	c.bind_str('ECHO')
	c.bind_int(r.affected * 10)
	c.redis(rd, q_answer, 0)
}

fn r_empty(mut c http1.Ctx) {
	c.redis(rd, q_answer, 0)
}

fn r_router() &router.Router {
	mut r := &router.Router{}
	r.add(.get, '/r/:cmd', [http1.Handler(r_cmd)]) or { panic(err) }
	r.add(.get, '/r/:cmd/:a', [http1.Handler(r_cmd)]) or { panic(err) }
	r.add(.get, '/r/:cmd/:a/:b', [http1.Handler(r_cmd)]) or { panic(err) }
	r.add(.get, '/fast/:v', [http1.Handler(r_fast)]) or { panic(err) }
	r.add(.get, '/pairs/:n', [http1.Handler(r_pairs)]) or { panic(err) }
	r.add(.get, '/incr', [http1.Handler(r_incr)]) or { panic(err) }
	r.add(.get, '/empty', [http1.Handler(r_empty)]) or { panic(err) }
	return r
}

fn start_r(url string, po Options, h2 bool) (string, &engine.Stop) {
	spec := new_redis(url, po) or { panic(err) }
	return start_db(spec, r_router(), h2)
}

fn test_redis_allocates_nothing() {
	front, mut stop := start_r('redis://${fake_redis('')}', Options{}, false)
	defer {
		stop.request()
	}
	fast_allocates_nothing(front)
}

fn test_redis_commands() {
	redis_commands('redis://:pw@${fake_redis('pw')}/3', Options{})
}

fn test_redis_commands_over_tls() {
	redis_commands('rediss://:pw@${fake_tls('up', 'pw', serve_redis_fn)}/3', Options{
		ca_file: tls_ca
	})
}

fn redis_commands(url string, po Options) {
	front, mut stop := start_r(url, po, false)
	defer {
		stop.request()
	}
	mut c := dial(front)
	mut r := Reader{}
	// AUTH and SELECT went first
	st, body := get(mut c, mut r, '/r/DB')
	assert st == 200 && body == '3', body
	st2, body2 := get(mut c, mut r, '/r/SET/k/hello')
	assert st2 == 200 && body2 == 'OK', body2
	st3, body3 := get(mut c, mut r, '/r/GET/k')
	assert st3 == 200 && body3 == 'hello', body3
	// a nil reply has no rows
	st4, body4 := get(mut c, mut r, '/r/GET/missing')
	assert st4 == 200 && body4 == '', body4
	st5, body5 := get(mut c, mut r, '/r/LIST/4')
	assert st5 == 200 && body5 == '0|1|2|3', body5
	st6, body6 := get(mut c, mut r, '/pairs/100')
	assert st6 == 200 && body6 == '100 4950', body6
	// an error reply ends that command alone
	st7, body7 := get(mut c, mut r, '/r/ERR')
	assert st7 == 599 && body7 == 'query:ERR boom', body7
	st8, body8 := get(mut c, mut r, '/incr')
	assert st8 == 200 && body8 == '10', body8
	st9, body9 := get(mut c, mut r, '/incr')
	assert st9 == 200 && body9 == '20', body9
	// no command at all
	st10, body10 := get(mut c, mut r, '/empty')
	assert st10 == 599 && body10 == 'invalid:', body10
	c.close() or {}
}

fn test_redis_pipelined() {
	front, mut stop := start_r('redis://${fake_redis('')}', Options{
		max_conns:    1
		max_pipeline: 4
	}, false)
	defer {
		stop.request()
	}
	mut threads := []thread{}
	for t in 0 .. 16 {
		threads << spawn fn [front, t] () {
			mut c := dial(front)
			mut r := Reader{}
			mut reqs := ''
			for i in 0 .. 20 {
				reqs += 'GET /r/ECHO/${t * 100 + i} HTTP/1.1\r\nHost: x\r\n\r\n'
			}
			c.write_string(reqs) or { panic(err) }
			for i in 0 .. 20 {
				st, body := r.response(mut c) or { panic(err) }
				assert st == 200 && body == '${t * 100 + i}', body
			}
			c.close() or {}
		}()
	}
	threads.wait()
}

fn test_redis_failures() {
	front, mut stop := start_r('redis://${fake_redis('')}', Options{
		timeout:    time.second
		max_result: 1000
	}, false)
	defer {
		stop.request()
	}
	mut c := dial(front)
	mut r := Reader{}
	st, body := get(mut c, mut r, '/r/HANG')
	assert st == 599 && body == 'timeout:', body
	st2, body2 := get(mut c, mut r, '/r/ECHO/ok')
	assert st2 == 200 && body2 == 'ok', body2
	st3, body3 := get(mut c, mut r, '/r/BIG/2000')
	assert st3 == 599 && body3 == 'too_big:', body3
	st4, body4 := get(mut c, mut r, '/r/BIG/10')
	assert st4 == 200 && body4 == 'xxxxxxxxxx', body4
	c.close() or {}
	// nobody listening
	front2, mut stop2 := start_r('redis://${free_addr()}', Options{}, false)
	defer {
		stop2.request()
	}
	mut c2 := dial(front2)
	mut r2 := Reader{}
	st5, body5 := get(mut c2, mut r2, '/r/ECHO/x')
	assert st5 == 599 && body5 == 'connect:', body5
	c2.close() or {}
	// a wrong password
	front3, mut stop3 := start_r('redis://:wrong@${fake_redis('right')}', Options{}, false)
	defer {
		stop3.request()
	}
	mut c3 := dial(front3)
	mut r3 := Reader{}
	st6, body6 := get(mut c3, mut r3, '/r/ECHO/x')
	assert st6 == 599 && body6 == 'connect:', body6
	c3.close() or {}
}

fn test_redis_url() {
	s := new_redis('redis://u:p@127.0.0.1:7000/2', Options{}) or { panic(err) }
	assert s.redis && s.user == 'u' && s.password == 'p' && s.database == '2'
	s2 := new_redis('redis://127.0.0.1', Options{}) or { panic(err) }
	assert s2.password == '' && s2.database == ''
	assert isnil(s2.tls)
	s3 := new_redis('rediss://127.0.0.1:7000', Options{ ca_file: tls_ca }) or { panic(err) }
	assert !isnil(s3.tls)
	for bad in ['/nowhere.pem', tls_key] {
		if _ := new_redis('rediss://127.0.0.1', Options{ ca_file: bad }) {
			assert false, bad
		}
	}
	// CA certificates for a connection that would go out in the clear
	if _ := new_redis('redis://127.0.0.1', Options{ ca_file: tls_ca }) {
		assert false
	}
	if _ := new_redis('redis://127.0.0.1/x', Options{}) {
		assert false
	}
}

// A Redis that moves (a failover, a managed service's new address): the connection that
// cannot reach the old address has the name resolved again, off the event loop, and a
// later connection reaches the new one.
fn test_redis_resolves_its_host_again_after_a_lost_connection() {
	addr := fake_redis('')
	port := addr.all_after_last(':')
	good := new_redis('redis://${addr}', Options{ max_conns: 1 }) or { panic(err) }
	// as if the name had pointed at 127.0.0.2 at startup: nothing listens there
	spec := &Spec{
		...*good
		host: engine.new_host_addr(addr, (net.resolve_addrs('127.0.0.2:${port}', .ip, .tcp) or {
			panic(err)
		})[0])
	}
	srv, mut stop := start_db(spec, r_router(), false)
	defer {
		stop.request()
	}
	mut c := dial(srv)
	mut r := Reader{}
	st, body := get(mut c, mut r, '/r/ECHO/a')
	assert st == 599 && body.starts_with('connect'), body
	mut last := ''
	for _ in 0 .. 50 {
		time.sleep(20 * time.millisecond)
		st2, body2 := get(mut c, mut r, '/r/ECHO/b')
		last = '${st2} ${body2}'
		if st2 == 200 {
			break
		}
	}
	assert last == '200 b', last
}

// --- TLS to the database: certificates from engine/testdata/tls (gen.sh says what each is) ---

const tls_testdata = os.join_path(os.dir(os.dir(@FILE)), 'engine', 'testdata', 'tls')
const tls_ca = os.join_path(tls_testdata, 'ca.crt')
const tls_key = os.join_path(tls_testdata, 'up.key')

type ServeFn = fn (mut f FakePg, password string)

fn serve_pg_fn(mut f FakePg, password string) {
	f.serve_pg(password)
}

fn serve_redis_fn(mut f FakePg, password string) {
	f.serve_redis(password)
}

// fake_tls serves a fake database over TLS with testdata's certificate name.
fn fake_tls(name string, password string, serve ServeFn) string {
	addr := free_addr()
	mut l := mbedtls.new_ssl_listener(addr, mbedtls.SSLConnectConfig{
		cert:     os.join_path(tls_testdata, '${name}.crt')
		cert_key: tls_key
		validate: false
	}) or { panic(err) }
	spawn fn [password, serve] (mut l mbedtls.SSLListener) {
		for {
			mut conn := l.accept() or { continue }
			spawn fn [password, serve] (mut c mbedtls.SSLConn) {
				mut f := new_fake(-1)
				f.ssl = c
				serve(mut f, password)
				c.shutdown() or {}
			}(mut conn)
		}
	}(mut l)
	return addr
}

@[heap]
struct Count {
mut:
	n u64
}

// fake_pg_tls is a Postgres with TLS on: it answers the SSLRequest in the clear with S, and
// the connection goes on as TLS. conns, unless nil, counts the connections.
fn fake_pg_tls(name string, password string, conns &Count) string {
	return ssl_request_front('S'.bytes(), fake_tls(name, password, serve_pg_fn), conns)
}

// ssl_request_front reads each connection's SSLRequest, answers it, and passes what follows
// to the server at inner, both ways.
fn ssl_request_front(answer []u8, inner string, conns &Count) string {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0') or { panic(err) }
	addr := (l.addr() or { panic(err) }).str()
	spawn fn [l, answer, inner, conns] () {
		mut ln := l
		for {
			mut a := ln.accept() or { return }
			if !isnil(conns) {
				stdatomic.add_u64(&conns.n, 1)
			}
			mut head := []u8{cap: 8}
			for head.len < 8 {
				mut b := []u8{len: 8 - head.len}
				k := a.read(mut b) or { break }
				head << b[..k]
			}
			assert head == [u8(0), 0, 0, 8, 4, 210, 22, 47]
			a.write(answer) or {}
			mut b := net.dial_tcp(inner) or { panic(err) }
			spawn pump(a, b)
			spawn pump(b, a)
		}
	}()
	return addr
}

// pump copies what from sends to to, until it ends. Allocates nothing once it runs.
fn pump(from &net.TcpConn, to &net.TcpConn) {
	mut buf := []u8{len: 256 * 1024}
	for {
		n := int(C.recv(from.sock.handle, buf.data, buf.len, 0))
		if n < 0 && C.errno == C.EINTR {
			continue
		}
		if n <= 0 {
			break
		}
		mut off := 0
		for off < n {
			k := int(C.send(to.sock.handle, unsafe { &u8(buf.data) + off }, n - off, C.MSG_NOSIGNAL))
			if k < 0 && C.errno == C.EINTR {
				continue
			}
			if k <= 0 {
				break
			}
			off += k
		}
	}
	C.shutdown(to.sock.handle, C.SHUT_WR)
}

fn start_q_tls(pg_addr string, password string, po Options) (string, &engine.Stop) {
	mut spec := new_postgres('postgres://bench:${password}@${pg_addr}/bench?sslmode=require',
		po) or { panic(err) }
	spec.stmts << ['SELECT $1, $2, $3', 'FAIL', 'ROWS', 'HANG']
	return start_db(spec, q_router(), false)
}

// get_once is the answer front gives to one GET, on a connection of its own.
fn get_once(front string, path string) string {
	mut c := dial(front)
	mut r := Reader{}
	st, body := get(mut c, mut r, path)
	c.close() or {}
	return '${st} ${body}'
}

fn test_postgres_over_tls() {
	front, mut stop := start_q_tls(fake_pg_tls('up', 'pw', unsafe { nil }), 'pw', Options{
		ca_file: tls_ca
	})
	defer {
		stop.request()
	}
	assert get_once(front, '/q/5/ok') == '200 5|ok|~'
	assert get_once(front, '/fail') == '599 query:boom'
	assert get_once(front, '/chain') == '200 2'
	// a result of many records, larger than the read buffer
	assert get_once(front, '/rows/20000') == '200 20000 199990000 20000'
}

// No query, and no password, reaches a database whose certificate does not check out.
fn test_postgres_refuses_an_untrusted_server() {
	other_ca := os.join_path(tls_testdata, 'a.crt') // a CA that did not sign it
	for name, ca in {
		'expired': tls_ca
		'other':   tls_ca // another host's
		'up':      other_ca
	} {
		front, mut stop := start_q_tls(fake_pg_tls(name, '', unsafe { nil }), '', Options{
			ca_file: ca
		})
		assert get_once(front, '/q/1/x') == '599 connect:', name
		stop.request()
		front2, mut stop2 := start_r('rediss://${fake_tls(name, '', serve_redis_fn)}', Options{
			ca_file: ca
		}, false)
		assert get_once(front2, '/r/ECHO/x') == '599 connect:', name
		stop2.request()
	}
}

// A server with TLS off is refused, not talked to in the clear; so is one whose answer
// comes with bytes behind it, put there in the clear by someone on the way (CVE-2021-23222).
fn test_postgres_never_falls_back_to_cleartext() {
	mut clear := 'S'.bytes()
	clear << [u8(`R`), 0, 0, 0, 8, 0, 0, 0, 0, `Z`, 0, 0, 0, 5, `I`]
	for answer in ['N'.bytes(), 'E'.bytes(), clear] {
		// behind the front a Postgres that would take anyone
		inner := if answer.len == 1 { fake_pg('') } else { fake_tls('up', '', serve_pg_fn) }
		front, mut stop := start_q_tls(ssl_request_front(answer, inner, unsafe { nil }), '',
			Options{
				ca_file: tls_ca
			})
		assert get_once(front, '/q/1/x') == '599 connect:', answer.str()
		stop.request()
	}
}

// Results that together pass what one read takes: epoll does not see what TLS has read
// ahead, so the client must not leave any of it there.
fn test_many_large_results_over_tls() {
	front, mut stop := start_q_tls(fake_pg_tls('up', '', unsafe { nil }), '', Options{
		ca_file:    tls_ca
		max_conns:  1
		max_result: 32 * 1024
	})
	defer {
		stop.request()
	}
	for _ in 0 .. 3 {
		mut threads := []thread string{}
		for _ in 0 .. 48 {
			threads << spawn get_once(front, '/rows/1200') // about 28 KB
		}
		for got in threads.wait() {
			assert got == '200 1200 719400 1200'
		}
	}
}

// A session that sealed as many records as one key should takes no more queries: the ones
// it has are answered, and a new connection takes the rest.
fn test_tls_connection_wears_out() {
	os.setenv('VILTRUM_TEST_REKEY_AT', '12', true)
	mut conns := &Count{}
	front, mut stop := start_q_tls(fake_pg_tls('up', '', conns), '', Options{
		ca_file:   tls_ca
		max_conns: 1
	})
	os.unsetenv('VILTRUM_TEST_REKEY_AT')
	defer {
		stop.request()
	}
	mut c := dial(front)
	mut r := Reader{}
	for i in 0 .. 60 {
		st, body := get(mut c, mut r, '/q/${i}/x')
		assert st == 200 && body == '${i}|x|~', body
	}
	c.close() or {}
	n := stdatomic.load_u64(&conns.n)
	assert n >= 5 && n <= 10, n.str()
}

fn test_postgres_sslmode() {
	base := 'postgres://a@127.0.0.1/c'
	for q in ['', '?sslmode=disable', '?sslmode=prefer'] {
		s := new_postgres(base + q, Options{}) or { panic(err) }
		assert isnil(s.tls), q
		// CA certificates for a connection that would go out in the clear
		if _ := new_postgres(base + q, Options{ ca_file: tls_ca }) {
			assert false, q
		}
	}
	for mode in ['require', 'verify-ca', 'verify-full'] {
		s := new_postgres('${base}?sslmode=${mode}', Options{ ca_file: tls_ca }) or { panic(err) }
		assert !isnil(s.tls), mode
	}
	if _ := new_postgres('${base}?sslmode=require', Options{ ca_file: '/nowhere.pem' }) {
		assert false
	}
}
