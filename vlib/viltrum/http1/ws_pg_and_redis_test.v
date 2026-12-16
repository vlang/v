module http1

import crypto.sha1 as vsha1

fn noise(n int, seed u32) []u8 {
	mut out := []u8{len: n}
	mut x := seed
	for i in 0 .. n {
		x = x * 1664525 + 1013904223
		out[i] = u8(x >> 16)
	}
	return out
}

fn test_sha1_matches_the_standard_library() {
	for n in 0 .. 120 {
		src := noise(n, u32(n + 1))
		mut d := [20]u8{}
		sha1(src.data, n, mut d)
		assert d[..] == vsha1.sum(src), 'length ${n}'
	}
}

fn test_ws_accept_rfc_example() {
	mut out := [28]u8{}
	ws_accept('dGhlIHNhbXBsZSBub25jZQ==', mut out)
	assert out[..].bytestr() == 's3pPLMBiTxaQ9kYGzzhZRbK+xOo='
}

fn test_ws_key_shape() {
	assert valid_ws_key('dGhlIHNhbXBsZSBub25jZQ==')
	assert !valid_ws_key('dGhlIHNhbXBsZSBub25jZQ=')
	assert !valid_ws_key('dGhlIHNhbXBsZSBub25jZQ=x')
	assert !valid_ws_key('dGhlIHNhbXBsZSBub25jZ!==')
}

// encode is a reference UTF-8 encoder for one scalar value.
fn encode(r u32) []u8 {
	if r < 0x80 {
		return [u8(r)]
	}
	if r < 0x800 {
		return [u8(0xc0 | r >> 6), u8(0x80 | r & 0x3f)]
	}
	if r < 0x10000 {
		return [u8(0xe0 | r >> 12), u8(0x80 | (r >> 6) & 0x3f), u8(0x80 | r & 0x3f)]
	}
	return [u8(0xf0 | r >> 18), u8(0x80 | (r >> 12) & 0x3f), u8(0x80 | (r >> 6) & 0x3f),
		u8(0x80 | r & 0x3f)]
}

fn utf8_ok(b []u8) bool {
	return valid_utf8(b.data, b.len)
}

fn test_valid_utf8_every_scalar_value() {
	for r := u32(0); r <= 0x10ffff; r++ {
		b := encode(r)
		surrogate := r >= 0xd800 && r <= 0xdfff
		assert utf8_ok(b) == !surrogate, 'U+${r:04X}'
		// also inside an ASCII run, so the 8-byte path hands over correctly
		if r % 4099 == 0 {
			mut s := 'abcdefghij'.bytes()
			s << b
			s << 'klmnopqrstuv'.bytes()
			assert utf8_ok(s) == !surrogate
		}
	}
}

fn test_valid_utf8_rejects_malformed() {
	bad := [
		[u8(0x80)], // lone continuation
		[u8(0xc0), 0x80], // overlong NUL
		[u8(0xc1), 0xbf],
		[u8(0xe0), 0x80, 0x80], // overlong
		[u8(0xf0), 0x80, 0x80, 0x80],
		[u8(0xf4), 0x90, 0x80, 0x80], // past U+10FFFF
		[u8(0xf5), 0x80, 0x80, 0x80],
		[u8(0xff)],
		[u8(0xc3)], // truncated
		[u8(0xe2), 0x82],
		[u8(0xf0), 0x9f, 0x98],
		[u8(0xe2), 0x28, 0xa1], // bad continuation
	]
	for b in bad {
		assert !utf8_ok(b), b.hex()
	}
	// truncated after an 8-byte ASCII run
	mut s := '01234567'.bytes()
	s << [u8(0xce), 0xba, 0xe1, 0xbd, 0xb9, 0xcf]
	assert !utf8_ok(s)
	assert utf8_ok([]u8{})
	assert utf8_ok('κόσμε, ascii and 😀'.bytes())
}

fn test_unmask_round_trips_every_length() {
	mask := [u8(0x12), 0x34, 0x56, 0x78]
	for n in 0 .. 40 {
		src := noise(n, u32(n + 7))
		mut b := src.clone()
		ws_unmask(b.data, n, mask.data)
		for i in 0 .. n {
			assert b[i] == src[i] ^ mask[i & 3]
		}
		ws_unmask(b.data, n, mask.data)
		assert b == src
	}
}

fn test_frame_header_lengths() {
	for n in [0, 125, 126, 65535, 65536] {
		mut out := []u8{}
		p := []u8{len: n, init: u8(index)}
		ws_frame(mut out, ws_binary, p.data, n)
		assert out[0] == 0x82
		h := if n < 126 {
			2
		} else if n < 65536 {
			4
		} else {
			10
		}
		assert out.len == h + n, 'length ${n}'
		assert out[h..] == p
	}
	mut out := []u8{}
	ws_close_frame(mut out, 1000, 'r'.repeat(200))
	assert out[1] == 125 && out[2] == 0x03 && out[3] == 0xe8
	out.clear()
	ws_close_frame(mut out, 0, 'ignored')
	assert out == [u8(0x88), 0]
}

// msg is a backend message: type, length, body.
fn msg(t u8, body []u8) []u8 {
	n := body.len + 4
	mut b := [t, u8(n >> 24), u8(n >> 16), u8(n >> 8), u8(n)]
	b << body
	return b
}

fn cstr(s string) []u8 {
	mut b := s.bytes()
	b << 0
	return b
}

// data_row is a DataRow; none is NULL.
fn data_row(cols []?string) []u8 {
	mut b := [u8(cols.len >> 8), u8(cols.len)]
	for c in cols {
		if v := c {
			n := v.len
			b << [u8(n >> 24), u8(n >> 16), u8(n >> 8), u8(n)]
			b << v.bytes()
		} else {
			b << [u8(0xff), 0xff, 0xff, 0xff]
		}
	}
	return msg(`D`, b)
}

struct Person {
	id     int
	name   string
	score  f64
	active bool
	big    i64
}

fn test_rows_and_columns() {
	mut msgs := msg(`2`, [])
	msgs << data_row([?string('1'), 'ann', '2.5', 't', '9000000000'])
	msgs << data_row([?string('2'), none, '-1', 'f', none])
	msgs << msg(`C`, cstr('SELECT 2'))
	mut r := queried_from(msgs)
	assert r.err == .none && r.affected == 2 && r.message == ''
	assert r.next()
	assert r.cols() == 5
	assert r.col_int(0) == 1 && r.col_text(1) == 'ann' && r.col_f64(2) == 2.5 && r.col_bool(3)
	assert r.col_i64(4) == 9000000000 && !r.is_null(1)
	mut p := Person{}
	r.decode(mut p)
	assert p == Person{1, 'ann', 2.5, true, 9000000000}
	assert r.next()
	assert r.is_null(1) && r.col_text(1) == '' && r.col_int(2) == -1 && !r.col_bool(3)
	assert r.is_null(4) && r.col_i64(4) == 0 && r.is_null(5) && r.is_null(-1)
	r.decode(mut p)
	assert p == Person{2, '', -1, false, 0}
	assert !r.next()
	assert !r.next()
}

fn test_a_refused_query() {
	mut body := 'SERROR'.bytes()
	body << 0
	body << 'Mrelation "x" does not exist'.bytes()
	body << [u8(0), 0]
	mut r := queried_from(msg(`E`, body))
	assert r.err == .query && r.message == 'relation "x" does not exist'
	assert !r.next()
}

fn test_command_tags() {
	assert queried_from(msg(`C`, cstr('INSERT 0 7'))).affected == 7
	assert queried_from(msg(`C`, cstr('UPDATE 12'))).affected == 12
	assert queried_from(msg(`C`, cstr('CREATE TABLE'))).affected == 0
}

fn test_truncated_messages_end_the_rows() {
	mut msgs := data_row([?string('1')])
	msgs << data_row([?string('22')])
	// cut inside the second row
	mut r := queried_from(msgs[..msgs.len - 1])
	assert r.next() && r.col_int(0) == 1
	assert !r.next()
	// a column length past its message
	mut bad := msg(`D`, [u8(0), 1, 0, 0, 0, 50, `x`])
	mut r2 := queried_from(bad)
	assert r2.next() && r2.cols() == 0
}

fn test_binds() {
	mut c := Ctx.new()
	c.begin([]u8{})
	c.bind_int(-42)
	c.bind_str('hi')
	c.bind_null()
	c.bind_bool(true)
	assert c.nq == 4 && c.qparams.bytestr() == '-42hitrue'
	assert c.qlens[0] == 3 && c.qlens[1] == 2 && c.qlens[2] == -1 && c.qlens[3] == 4
	c.db_query(Statement{0, 1}, fn (mut c Ctx, arg u64) {}, 0)
	assert c.deferred && c.querying && c.query_stmt.idx == 1
	// too many parameters: counted, not stored
	c.begin([]u8{})
	for i in 0 .. pg_max_params + 2 {
		c.bind_int(i)
	}
	assert c.nq == pg_max_params + 2
	c.begin([]u8{})
	assert c.nq == 0 && c.qparams.len == 0 && !c.querying
}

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
