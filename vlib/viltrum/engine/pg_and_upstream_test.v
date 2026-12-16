module engine

import viltrum.http1

fn test_bind_execute_sync() {
	mut x := http1.Ctx.new()
	x.begin([]u8{})
	x.bind_int(7)
	x.bind_null()
	x.bind_str('ab')
	mut b := []u8{}
	pg_put_query(mut b, &x, 12)
	// Bind: portal "", statement "v12", no formats, 3 parameters, no result formats
	mut want := [u8(`B`), 0, 0, 0, 30, 0, `v`, `1`, `2`, 0, 0, 0, 0, 3]
	want << [u8(0), 0, 0, 1, `7`]
	want << [u8(0xff), 0xff, 0xff, 0xff]
	want << [u8(0), 0, 0, 2, `a`, `b`]
	want << [u8(0), 0]
	// Execute: portal "", every row; Sync
	want << [u8(`E`), 0, 0, 0, 9, 0, 0, 0, 0, 0]
	want << [u8(`S`), 0, 0, 0, 4]
	assert b == want
}

fn test_startup_message() {
	spec := new_postgres('postgres://bench:pw@127.0.0.1:5433/hello', PgOptions{}) or { panic(err) }
	assert spec.user == 'bench' && spec.password == 'pw' && spec.database == 'hello'
	assert spec.addr.port() or { 0 } == 5433
	mut b := []u8{}
	pg_put_startup(mut b, &spec)
	assert http1.pg_be32(b, 0) == b.len && http1.pg_be32(b, 4) == 196608
	assert b[8..].bytestr() == 'user\0bench\0database\0hello\0client_encoding\0UTF8\0\0'
	// the database defaults to the user's name
	spec2 := new_postgres('postgresql://ann@localhost', PgOptions{}) or { panic(err) }
	assert spec2.database == 'ann' && spec2.addr.port() or { 0 } == 5432
	if _ := new_postgres('mysql://a@b/c', PgOptions{}) {
		assert false
	}
	if _ := new_postgres('postgres://a@b/c?sslmode=require', PgOptions{}) {
		assert false
	}
	if _ := new_postgres('postgres://127.0.0.1/c', PgOptions{}) {
		assert false
	}
}

// RFC 7677's SCRAM-SHA-256 example: user "user", password "pencil".
fn test_scram_sha_256() {
	mut p := PgPool{
		spec: PgSpec{
			user:     'user'
			password: 'pencil'
		}
	}
	mut peer := PgPeer{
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
	mut p := PgPool{
		spec: PgSpec{
			user:     'bench'
			password: 'pw'
		}
	}
	mut peer := PgPeer{}
	assert !(peer.login(mut p, `R`, [u8(0), 0, 0, 5, `s`, `a`, `l`, `t`]) or { panic(err) })
	// md5(md5("pwbench") + "salt"), as Postgres computes it
	assert peer.wbuf[0] == `p` && peer.wbuf[5..8].bytestr() == 'md5' && peer.wbuf.len == 5 + 35 + 1
	assert peer.login(mut p, `Z`, [u8(`I`)]) or { panic(err) }
	mut e := 'Mno such user'.bytes()
	e << [u8(0), 0]
	if _ := peer.login(mut p, `E`, e) {
		assert false
	}
}

// Literal addresses only: nothing here asks DNS.

fn test_new_upstream_accepts() {
	a := new_upstream('http://127.0.0.1:9', UpstreamOptions{})!
	assert a.host == '127.0.0.1:9'
	// no port: 80 is dialled, and Host stays as the URL gave it
	b := new_upstream('http://127.0.0.1/', UpstreamOptions{})!
	assert b.host == '127.0.0.1'
	c := new_upstream('http://127.0.0.1:9', UpstreamOptions{ max_queue: 0 })!
	assert c.opts.max_queue == 0
}

fn test_new_upstream_refuses() {
	for url in ['https://127.0.0.1', '127.0.0.1:80', 'ftp://127.0.0.1', 'http://', 'http:///',
		'http://127.0.0.1/api', 'http://127.0.0.1?x=1', 'http://127.0.0.1#f', 'http://u@127.0.0.1',
		'http://127.0.0.1 x'] {
		new_upstream(url, UpstreamOptions{}) or { continue }
		assert false, url
	}
	for o in [UpstreamOptions{
		max_conns: 0
	}, UpstreamOptions{
		max_queue: -1
	}, UpstreamOptions{
		max_reply: 0
	}] {
		new_upstream('http://127.0.0.1:9', o) or { continue }
		assert false, '${o}'
	}
}
