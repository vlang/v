module http1

fn rows_of(reply string) (Queried, string) {
	mut r := replied_from(reply.bytes())
	mut out := []string{}
	for r.next() {
		mut row := []string{}
		for i in 0 .. r.cols() {
			row << if r.is_null(i) { '~' } else { r.col_text(i) }
		}
		out << row.join(',')
	}
	return r, out.join('|')
}

fn test_resp_end() {
	whole := ['+OK\r\n', '-ERR no\r\n', ':42\r\n', '$3\r\nabc\r\n', '$0\r\n\r\n', '$-1\r\n', '*-1\r\n',
		'*0\r\n', '*2\r\n$1\r\na\r\n:7\r\n', '*2\r\n*1\r\n+x\r\n$-1\r\n']
	for s in whole {
		b := s.bytes()
		assert resp_end(b, 0) == b.len, s
		// every prefix is not whole yet
		for n in 0 .. b.len {
			assert resp_end(b[..n], 0) == -1, '${s} [..${n}]'
		}
	}
	// two replies back to back: the first ends where the second starts
	two := '+OK\r\n:1\r\n'.bytes()
	assert resp_end(two, 0) == 5
	assert resp_end(two, 5) == two.len
	// not RESP
	for s in ['?x\r\n', '+a\rb\r\n', '$x\r\n', '$3\r\nabcde', '*z\r\n'] {
		assert resp_end(s.bytes(), 0) == -2, s
	}
	mut deep := ''
	for _ in 0 .. 12 {
		deep += '*1\r\n'
	}
	assert resp_end((deep + ':1\r\n').bytes(), 0) == -2
}

fn test_replies_as_rows() {
	r1, s1 := rows_of('+OK\r\n')
	assert r1.err == .none && s1 == 'OK'
	r2, s2 := rows_of(':42\r\n')
	assert r2.affected == 42 && s2 == '42'
	_, s3 := rows_of('$5\r\nhe\r\no\r\n')
	assert s3 == 'he\r\no'
	_, s4 := rows_of('$-1\r\n')
	assert s4 == ''
	_, s5 := rows_of('*-1\r\n')
	assert s5 == ''
	// MGET with a missing key: a NULL column
	_, s6 := rows_of('*3\r\n$1\r\na\r\n$-1\r\n:5\r\n')
	assert s6 == 'a|~|5'
	// arrays inside the array are rows with a column each
	_, s7 := rows_of('*2\r\n*2\r\n$2\r\nk1\r\n$2\r\nv1\r\n*3\r\n+k2\r\n*1\r\n:0\r\n$-1\r\n')
	assert s7 == 'k1,v1|k2,~,~'
	r8, s8 := rows_of('-WRONGTYPE wrong kind of value\r\n')
	assert r8.err == .query && r8.message == 'WRONGTYPE wrong kind of value' && s8 == ''
	// columns read as numbers too
	mut r := replied_from('*1\r\n*2\r\n:7\r\n$4\r\n2.50\r\n'.bytes())
	assert r.next()
	assert r.col_int(0) == 7 && r.col_f64(1) == 2.5
	assert !r.next()
}

struct KV {
	key   string
	value int
}

fn test_reply_decode() {
	mut r := replied_from('*2\r\n*2\r\n$1\r\na\r\n:1\r\n*2\r\n$1\r\nb\r\n$2\r\n22\r\n'.bytes())
	mut got := []KV{}
	for r.next() {
		mut kv := KV{}
		r.decode(mut kv)
		got << KV{kv.key.clone(), kv.value}
	}
	assert got == [KV{'a', 1}, KV{'b', 22}]
}

// A reply cut short is read as far as it goes, never past its end.
fn test_reply_truncated() {
	for s in ['*3\r\n$1\r\na\r\n', '*1\r\n*2\r\n$10\r\nab', '$9\r\nabc'] {
		mut r := replied_from(s.bytes())
		mut n := 0
		for r.next() && n < 10 {
			for i in 0 .. r.cols() {
				_ = r.col_text(i)
			}
			n++
		}
		assert n < 10, s
	}
}

fn test_redis_binds_a_command() {
	mut c := Ctx.new()
	c.begin([]u8{})
	c.bind_str('SET')
	c.bind_str('k')
	c.bind_int(5)
	c.redis(Redis{ id: 3 }, fn (mut c Context, arg u64) {}, 9)
	assert c.querying && c.deferred
	assert c.query_stmt.db == 3 && c.query_stmt.idx == -1
	assert c.nq == 3 && c.qparams.bytestr() == 'SETk5'
}
