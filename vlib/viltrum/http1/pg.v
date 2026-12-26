module http1

import viltrum.driver

// The Postgres client's request side (Ctx.db_query): statements declared at startup
// (App.postgres, App.prepare), parameters bound per request, and the rows a query
// callback reads. Each database is a driver on the worker's event loop (viltrum.pg),
// reached through Querier, so this module does not import it; the design is
// docs/design/2.x-postgres.md.

pub const pg_max_params = 16 // parameters one query binds
pub const pg_max_cols = 32 // columns a row exposes; the rest read as NULL

// QueryError is how a query ended (Ctx.queried).
pub enum QueryError {
	none    // the query ran: its rows follow
	connect // the database could not be reached, or refused the login
	timeout // no whole result within the database's timeout
	closed  // the connection closed before the result was whole
	query   // the server refused the query; Queried.message says why
	too_big // the result is past max_result
	busy    // every connection and the queue were taken
	invalid // an unknown statement, or more than pg_max_params parameters
}

// Querier is a database's driver as Ctx.db_query and Ctx.redis reach it (viltrum.pg).
// db_query parks the request without a timer and hands query the ticket: the driver
// times queries out itself and resumes it with a value its queried turns into the
// callback's result.
pub interface Querier {
	queried(val u64) Queried
mut:
	query(mut c Context, idx int, t driver.Ticket)
}

// Postgres names a database (App.postgres); pass it to App.prepare.
pub struct Postgres {
pub:
	id int
}

// Statement is a query prepared on every connection to its database (App.prepare);
// pass it to Ctx.db_query.
pub struct Statement {
pub:
	db  int
	idx int
}

// Queried is a query's result in its callback: err, the server's message when it
// refused the query, the row count CommandComplete gave, and a cursor over the rows.
// Values are text, read in place: strings are views valid until the callback returns.
pub struct Queried {
pub:
	err      QueryError = .timeout
	message  string // err .query: the server's message (a view)
	affected i64    // rows the command returned or changed
mut:
	buf   []u8 // the query's messages, a view of the connection's buffer
	pos   int
	resp  bool // a Redis reply (redis.v): buf is RESP, left its rows not read yet
	left  int
	ncols int
	off   [pg_max_cols]int
	len   [pg_max_cols]int // -1 is NULL
}

// queried_from reads a query's result: msgs is every backend message it got before
// its ReadyForQuery.
pub fn queried_from(msgs []u8) Queried {
	mut err := QueryError.none
	mut message := ''
	mut affected := i64(0)
	mut p := 0
	for p + 5 <= msgs.len {
		n := pg_be32(msgs, p + 1)
		end := p + 1 + n
		if n < 4 || end > msgs.len {
			break
		}
		t := msgs[p]
		if t == `E` && err == .none {
			err = .query
			message = pg_field(msgs, p + 5, end, `M`)
		} else if t == `C` {
			affected = pg_tag_count(msgs, p + 5, end)
		}
		p = end
	}
	return Queried{
		err:      err
		message:  message
		affected: affected
		buf:      msgs
	}
}

// pg_be32 is the signed big-endian 32-bit integer at b[at].
@[inline]
pub fn pg_be32(b []u8, at int) int {
	return int(i32(u32(b[at]) << 24 | u32(b[at + 1]) << 16 | u32(b[at + 2]) << 8 | u32(b[at + 3])))
}

// pg_field is the field of type t in the ErrorResponse body b[p..end], a view.
pub fn pg_field(b []u8, p int, end int, t u8) string {
	mut i := p
	for i < end && b[i] != 0 {
		ft := b[i]
		mut j := i + 1
		for j < end && b[j] != 0 {
			j++
		}
		if ft == t {
			return str_view(b, i + 1, j - i - 1)
		}
		i = j + 1
	}
	return ''
}

// pg_tag_count is the last number of a CommandComplete tag ("SELECT 3", "INSERT 0 1").
fn pg_tag_count(b []u8, p int, end int) i64 {
	mut j := end
	for j > p && b[j - 1] == 0 {
		j--
	}
	mut i := j
	for i > p && b[i - 1] >= `0` && b[i - 1] <= `9` {
		i--
	}
	mut n := i64(0)
	for k in i .. j {
		n = n * 10 + i64(b[k] - `0`)
	}
	return n
}

// next moves to the next row; false past the last one.
pub fn (mut r Queried) next() bool {
	if r.resp {
		return r.resp_next()
	}
	for r.pos + 5 <= r.buf.len {
		n := pg_be32(r.buf, r.pos + 1)
		end := r.pos + 1 + n
		if n < 4 || end > r.buf.len {
			break
		}
		t := r.buf[r.pos]
		mut p := r.pos + 5
		r.pos = end
		if t != `D` || p + 2 > end {
			continue
		}
		cols := int(u32(r.buf[p]) << 8 | u32(r.buf[p + 1]))
		p += 2
		mut k := 0
		for k < cols && p + 4 <= end {
			l := pg_be32(r.buf, p)
			p += 4
			if l > 0 && p + l > end {
				break
			}
			if k < pg_max_cols {
				r.off[k] = p
				r.len[k] = l
			}
			if l > 0 {
				p += l
			}
			k++
		}
		r.ncols = if k < pg_max_cols { k } else { pg_max_cols }
		return true
	}
	r.pos = r.buf.len
	r.ncols = 0
	return false
}

// cols is how many columns the current row has (at most pg_max_cols).
pub fn (r &Queried) cols() int {
	return r.ncols
}

// is_null is whether column i of the current row is NULL, or past its last column.
pub fn (r &Queried) is_null(i int) bool {
	return i < 0 || i >= r.ncols || r.len[i] < 0
}

// col_text is column i as text, a view; '' for NULL.
pub fn (r &Queried) col_text(i int) string {
	if r.is_null(i) {
		return ''
	}
	return str_view(r.buf, r.off[i], r.len[i])
}

// col_bytes is column i's text as bytes, a view.
pub fn (r &Queried) col_bytes(i int) []u8 {
	if r.is_null(i) {
		return view(r.buf, 0, 0)
	}
	return view(r.buf, r.off[i], r.len[i])
}

// col_i64 is column i as an integer; 0 for NULL or text that is not one.
pub fn (r &Queried) col_i64(i int) i64 {
	return parse_i64(r.col_text(i)) or { 0 }
}

pub fn (r &Queried) col_int(i int) int {
	return int(r.col_i64(i))
}

// col_f64 is column i as a number (float, numeric); 0 for NULL.
pub fn (r &Queried) col_f64(i int) f64 {
	return r.col_text(i).f64()
}

// col_bool is column i as a boolean: Postgres writes true as t.
pub fn (r &Queried) col_bool(i int) bool {
	return !r.is_null(i) && r.len[i] > 0 && r.buf[r.off[i]] == `t`
}

// decode writes the current row into v: its fields take the columns in order (the
// first field the first column). Strings are views; fields of other types than
// string, bool, integers and floats are left as they are.
pub fn (r &Queried) decode[T](mut v T) {
	mut i := 0
	$for field in T.fields {
		mut x := v.$(field.name)
		// an assignment, not a call statement: V would pin the GC around one (gcpin_check)
		_ = r.decode_col(i, mut x)
		v.$(field.name) = x
		i++
	}
}

fn (r &Queried) decode_col[T](i int, mut x T) bool {
	$if T.unaliased_typ is string {
		x = r.col_text(i)
	} $else $if T.unaliased_typ is bool {
		x = r.col_bool(i)
	} $else $if T.unaliased_typ is f64 || T.unaliased_typ is f32 {
		x = T(r.col_f64(i))
	} $else $if T.unaliased_typ is $int {
		x = T(r.col_i64(i))
	} $else {
		return false
	}
	return true
}

// bind_int binds the query's next parameter ($1, $2, ...) to n.
pub fn (mut c Context) bind_int(n i64) {
	at := c.bind_start()
	if at >= 0 {
		append_int(mut c.qparams, n)
		c.bind_end(at)
	}
}

// bind_str binds the next parameter to s, which is copied: a view of the request is fine.
pub fn (mut c Context) bind_str(s string) {
	at := c.bind_start()
	if at >= 0 {
		append_str(mut c.qparams, s)
		c.bind_end(at)
	}
}

pub fn (mut c Context) bind_bool(b bool) {
	c.bind_str(if b { 'true' } else { 'false' })
}

// bind_null binds the next parameter to NULL.
pub fn (mut c Context) bind_null() {
	if c.nq < pg_max_params {
		c.qlens[c.nq] = -1
	}
	c.nq++
}

fn (mut c Context) bind_start() int {
	if c.nq >= pg_max_params {
		c.nq++ // query answers .invalid
		return -1
	}
	return c.qparams.len
}

fn (mut c Context) bind_end(at int) {
	c.qlens[c.nq] = c.qparams.len - at
	c.nq++
}

// db_query answers this request once stmt has run on its database, without holding the
// worker: bind its parameters first (bind_int, bind_str, ...), then the handler
// returns, and cb(mut c, arg) runs on this worker with the result in c.queried(). As
// with after, the request is gone by then: pass what cb needs in arg. cb may answer,
// query again, fetch or call after.
pub fn (mut c Context) db_query(stmt Statement, cb Resume, arg u64) {
	if c.responded || c.deferred {
		$if viltrum_debug ? {
			panic('viltrum: db_query() on a request that already has a response')
		}
		return
	}
	if stmt.db >= 0 && stmt.db < c.drivers.len {
		d := c.drivers[stmt.db]
		// as, not `if mut d is`: V 0.5.3 puts that cast on the heap at every call
		if d is Querier {
			mut q := d as Querier
			t := c.park(-1, cb, arg)
			q.query(mut c, stmt.idx, t)
			c.query_done()
			return
		}
	}
	// cold: not a database App.postgres or App.redis declared
	c.query_done()
	c.qres = Queried{
		err: .invalid
	}
	c.after(0, cb, arg)
}

// queried is the result in a query callback.
pub fn (c &Context) queried() Queried {
	r := c.park_resumed
	if r.err != .none {
		return Queried{
			err: if r.err == .closed { QueryError.closed } else { QueryError.timeout }
		}
	}
	// a database's driver resumed it: the driver's number is above the value's 48 bits
	at := int(r.val >> 48) - 1
	if at >= 0 && at < c.drivers.len {
		d := c.drivers[at]
		if d is Querier {
			mut q := d as Querier
			return q.queried(r.val)
		}
	}
	return c.qres
}

// query_done forgets the bound parameters once a query is sent.
pub fn (mut c Context) query_done() {
	c.nq = 0
	unsafe {
		c.qparams.len = 0
	}
	c.qres = Queried{}
}

// set_queried sets what the next resumed query callback reads.
pub fn (mut c Context) set_queried(r Queried) {
	c.qres = r
}
