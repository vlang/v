module http1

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
