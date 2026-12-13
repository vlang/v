module http1

// The Redis client's request side (Ctx.redis): a command is its bound arguments
// (bind_str, bind_int, ...), and its reply is read through the same Queried a Postgres
// query gives. The engine sends commands and frames replies on the worker's event loop
// beside the Postgres client (engine/pg.v); the design is docs/design/2.x-postgres.md.

const resp_max_depth = 8 // arrays nested deeper are not RESP the client accepts
const resp_max_line = 64 * 1024 // a type line longer than this is not RESP
const resp_max_bulk = 512 * 1024 * 1024 // the largest string Redis itself allows

// Redis names a Redis server (App.redis); pass it to Ctx.redis.
pub struct Redis {
pub:
	id int
}

// redis answers this request once Redis has run the command made of the arguments
// bound before it (bind_str, bind_int, ...: the first is the command's name), without
// holding the worker. cb(mut c, arg) then runs on this worker with the reply in
// c.queried(), as for db_query: each element of an array reply is a row, any other
// reply is one row of one column, and a nil reply has no rows.
pub fn (mut c Context) redis(db Redis, cb Resume, arg u64) {
	c.db_query(Statement{ db: db.id, idx: -1 }, cb, arg)
}

// replied_from reads a whole RESP2 reply: an error reply is err .query with its
// message, an integer reply is also in affected.
pub fn replied_from(b []u8) Queried {
	mut r := Queried{
		err:  .none
		resp: true
		buf:  b
	}
	le := resp_line(b, 1)
	if b.len == 0 || le < 0 {
		return r
	}
	match b[0] {
		`-` {
			return Queried{
				err:     .query
				message: str_view(b, 1, le - 1)
				resp:    true
			}
		}
		`:` {
			r = Queried{
				err:      .none
				affected: parse_i64(str_view(b, 1, le - 1)) or { 0 }
				resp:     true
				buf:      b
				left:     1
			}
		}
		`*` {
			r.left = int(parse_i64(str_view(b, 1, le - 1)) or { 0 })
			r.pos = le + 2
		}
		`$` {
			r.left = if b.len > 1 && b[1] == `-` { 0 } else { 1 }
		}
		else {
			r.left = 1
		}
	}

	return r
}

// resp_end is where the RESP2 reply starting at b[p] ends: -1 while it is not whole
// yet, -2 when it is not RESP.
pub fn resp_end(b []u8, p int) int {
	return resp_end_at(b, p, 0)
}

fn resp_end_at(b []u8, p int, depth int) int {
	if p >= b.len {
		return -1
	}
	le := resp_line(b, p + 1)
	if le == -1 {
		return if b.len - p > resp_max_line { -2 } else { -1 }
	}
	if le < 0 {
		return -2
	}
	match b[p] {
		`+`, `-`, `:` {
			return le + 2
		}
		`$` {
			n := parse_i64(str_view(b, p + 1, le - p - 1)) or { return -2 }
			if n < 0 {
				return le + 2
			}
			if n > resp_max_bulk {
				return -2
			}
			end := le + 2 + int(n) + 2
			if end > b.len {
				return -1
			}
			if b[end - 2] != `\r` || b[end - 1] != `\n` {
				return -2
			}
			return end
		}
		`*` {
			n := parse_i64(str_view(b, p + 1, le - p - 1)) or { return -2 }
			if n < 0 {
				return le + 2
			}
			if depth >= resp_max_depth {
				return -2
			}
			// shortcut: a reply that arrives in many reads is scanned again from its start on
			// each one; fine for replies under max_result, revisit for huge arrays
			mut q := le + 2
			for _ in 0 .. n {
				q = resp_end_at(b, q, depth + 1)
				if q < 0 {
					return q
				}
			}
			return q
		}
		else {
			return -2
		}
	}
}

// resp_line is where the line starting at b[p] has its \r: -1 when the line is not
// whole yet, -2 when a \r is not followed by \n.
fn resp_line(b []u8, p int) int {
	for i := p; i < b.len; i++ {
		if b[i] == `\r` {
			if i + 1 >= b.len {
				return -1
			}
			return if b[i + 1] == `\n` { i } else { -2 }
		}
	}
	return -1
}

// resp_next moves to the next element of the reply (Queried.next).
fn (mut r Queried) resp_next() bool {
	if r.left <= 0 || r.pos >= r.buf.len {
		r.left = 0
		r.ncols = 0
		return false
	}
	r.left--
	if r.buf[r.pos] != `*` {
		r.pos = r.resp_col(0, r.pos)
		r.ncols = 1
		if r.pos < 0 {
			r.pos = r.buf.len
		}
		return true
	}
	// an array inside the array: a row with a column per element
	le := resp_line(r.buf, r.pos + 1)
	n := if le < 0 {
		0
	} else {
		int(parse_i64(str_view(r.buf, r.pos + 1, le - r.pos - 1)) or { 0 })
	}
	mut q := if le < 0 { r.buf.len } else { le + 2 }
	mut k := 0
	for k < n && q >= 0 && q < r.buf.len {
		q = if k < pg_max_cols { r.resp_col(k, q) } else { resp_end(r.buf, q) }
		k++
	}
	r.ncols = if k < pg_max_cols { k } else { pg_max_cols }
	r.pos = if q < 0 { r.buf.len } else { q }
	return true
}

// resp_col reads the value at buf[p] into column k and returns where it ends. A nil
// is NULL, and so is an array (its elements are not columns).
fn (mut r Queried) resp_col(k int, p int) int {
	le := resp_line(r.buf, p + 1)
	if le < 0 {
		return -1
	}
	match r.buf[p] {
		`$` {
			n := int(parse_i64(str_view(r.buf, p + 1, le - p - 1)) or { -1 })
			if n < 0 || le + 2 + n > r.buf.len {
				r.len[k] = -1
				return le + 2
			}
			r.off[k] = le + 2
			r.len[k] = n
			return le + 2 + n + 2
		}
		`*` {
			r.len[k] = -1
			return resp_end(r.buf, p)
		}
		else {
			r.off[k] = p + 1
			r.len[k] = le - p - 1
			return le + 2
		}
	}
}
