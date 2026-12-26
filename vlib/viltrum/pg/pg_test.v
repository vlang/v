module pg

import viltrum.driver
import viltrum.http1

// NoIo stands in for the worker in tests that drive a Client by hand.
struct NoIo {}

fn (mut n NoIo) resume(t driver.Ticket, val u64) {}

fn (mut n NoIo) watch(fd int, read bool, write bool) {}

fn (mut n NoIo) unwatch(fd int) {}

fn (mut n NoIo) wake_at(ns u64) {}

fn (mut n NoIo) resume_err(t driver.Ticket, err driver.ResumedErr) {}

fn new_test_client(user string, password string) Client {
	return Client{
		io:   &NoIo{}
		spec: &Spec{
			user:     user
			password: password
		}
	}
}

fn test_bind_execute_sync() {
	mut x := http1.Ctx.new()
	x.begin([]u8{})
	x.bind_int(7)
	x.bind_null()
	x.bind_str('ab')
	// Bind: portal "", statement "v12", no formats, 3 parameters, no result formats
	// vfmt off
	want := [
		u8(`B`), 0, 0, 0, 30, 0, `v`, `1`, `2`, 0, 0, 0, 0, 3,
		0, 0, 0, 1, `7`,
		0xff, 0xff, 0xff, 0xff,
		0, 0, 0, 2, `a`, `b`,
		0, 0,
		// Execute: portal "", every row; Sync
		`E`, 0, 0, 0, 9, 0, 0, 0, 0, 0,
		`S`, 0, 0, 0, 4,
	]
	// vfmt on
	mut b := []u8{cap: want.len}
	pg_put_query(mut b, &x, 12)
	assert b == want
}

// One-digit names, counts and lengths are written as one block, longer ones digit by digit.
fn test_short_and_long_numbers() {
	mut x := http1.Ctx.new()
	x.begin([]u8{})
	mut b := []u8{}
	pg_put_query(mut b, &x, 0)
	mut want := [u8(`B`), 0, 0, 0, 14, 0, `v`, `0`, 0, 0, 0, 0, 0, 0, 0]
	want << [u8(`E`), 0, 0, 0, 9, 0, 0, 0, 0, 0, `S`, 0, 0, 0, 4]
	assert b == want

	x.bind_str('SET')
	x.bind_str('0123456789')
	x.bind_null()
	b.clear()
	rd_put_cmd(mut b, &x)
	assert b.bytestr() == '*3\r\n\$3\r\nSET\r\n\$10\r\n0123456789\r\n\$0\r\n\r\n'
	b.clear()
	rd_put_len(mut b, `:`, -7)
	assert b.bytestr() == ':-7\r\n'
}

fn test_startup_message() {
	spec := new_postgres('postgres://bench:pw@127.0.0.1:5433/hello', Options{}) or { panic(err) }
	assert spec.user == 'bench' && spec.password == 'pw' && spec.database == 'hello'
	assert spec.addr.port() or { 0 } == 5433
	want := 'user\0bench\0database\0hello\0client_encoding\0UTF8\0\0'
	mut b := []u8{cap: 8 + want.len}
	pg_put_startup(mut b, spec)
	assert http1.pg_be32(b, 0) == b.len && http1.pg_be32(b, 4) == 196608
	assert b[8..].bytestr() == want
	// the database defaults to the user's name
	spec2 := new_postgres('postgresql://ann@localhost', Options{}) or { panic(err) }
	assert spec2.database == 'ann' && spec2.addr.port() or { 0 } == 5432
	if _ := new_postgres('mysql://a@b/c', Options{}) {
		assert false
	}
	if _ := new_postgres('postgres://a@b/c?sslmode=require', Options{}) {
		assert false
	}
	if _ := new_postgres('postgres://127.0.0.1/c', Options{}) {
		assert false
	}
}

// RFC 7677's SCRAM-SHA-256 example: user "user", password "pencil".
fn test_scram_sha_256() {
	mut p := new_test_client('user', 'pencil')
	mut peer := Peer{
		bare: 'n=user,r=rOprNGfwEbeRWgbNEkqO'
	}
	server_first := 'r=rOprNGfwEbeRWgbNEkqO%hvYDpWUa2RaTCAfuxFIlj)hNlF\$k0,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=4096'
	final := peer.scram_final(mut p, server_first) or { panic(err) }
	assert final == 'c=biws,r=rOprNGfwEbeRWgbNEkqO%hvYDpWUa2RaTCAfuxFIlj)hNlF\$k0,p=dHzbZapWIk4jUhN+Ute9ytag9zjfMHgsqmmiz7AndVQ='
	// the server's proof
	mut body := [u8(0), 0, 0, 12]
	body << 'v=6rriTRBi23WpRR/wtup+mMhUZUn/dB5nLTJRsjl95G4='.bytes()
	assert !(peer.login(mut p, `R`, body) or { panic(err) })
	body[body.len - 2] = `5`
	if _ := peer.login(mut p, `R`, body) {
		assert false
	}
	// a nonce the server did not extend from ours
	if _ := peer.scram_final(mut p, 'r=other,s=W22ZaJ0SNY7soEsUEjb6gQ==,i=4096') {
		assert false
	}
}

fn test_md5_password() {
	mut p := new_test_client('bench', 'pw')
	mut peer := Peer{}
	assert !(peer.login(mut p, `R`, [u8(0), 0, 0, 5, `s`, `a`, `l`, `t`]) or { panic(err) })
	// md5(md5("pwbench") + "salt"), as Postgres computes it
	assert peer.wbuf.len == 5 + 35 + 1 && peer.wbuf[0] == `p`
		&& peer.wbuf[5] == `m` && peer.wbuf[6] == `d` && peer.wbuf[7] == `5`
	assert peer.login(mut p, `Z`, [u8(`I`)]) or { panic(err) }
	e := 'Mno such user\0\0'.bytes()
	if _ := peer.login(mut p, `E`, e) {
		assert false
	}
}
