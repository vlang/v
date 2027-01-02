module pg

import viltrum.http1

// The bytes on the wire: Postgres frontend messages and RESP commands. They go out through
// http1.put, several at once: V's `<<` costs about 50 instructions a byte, and a query has
// some 35 bytes of framing.

// pg_run is Execute (the unnamed portal, every row) and Sync: the end of every query.
const pg_run = [u8(`E`), 0, 0, 0, 9, 0, 0, 0, 0, 0, `S`, 0, 0, 0, 4]!

// pg_msg starts a frontend message of type t; pg_seal writes its length.
fn pg_msg(mut b []u8, t u8) int {
	head := [t, 0, 0, 0, 0]!
	http1.put(mut b, &head[0], 5)
	return b.len - 4
}

@[direct_array_access]
fn pg_seal(mut b []u8, at int) {
	n := b.len - at
	b[at] = u8(n >> 24)
	b[at + 1] = u8(n >> 16)
	b[at + 2] = u8(n >> 8)
	b[at + 3] = u8(n)
}

fn pg_put32(mut b []u8, v int) {
	x := [u8(v >> 24), u8(v >> 16), u8(v >> 8), u8(v)]!
	http1.put(mut b, &x[0], 4)
}

fn pg_put16(mut b []u8, v int) {
	x := [u8(v >> 8), u8(v)]!
	http1.put(mut b, &x[0], 2)
}

// pg_put_name writes statement i's name, NUL-terminated: v0, v1, ...
fn pg_put_name(mut b []u8, i int) {
	if i < 10 {
		x := [u8(`v`), u8(`0` + i), 0]!
		http1.put(mut b, &x[0], 3)
		return
	}
	b << `v`
	http1.append_int(mut b, i)
	b << 0
}

fn pg_put_cstr(mut b []u8, s string) {
	http1.append_str(mut b, s)
	b << 0
}

// pg_put_ssl_request asks for TLS: a length and a code in place of a protocol version. The
// server answers one byte, S for yes.
fn pg_put_ssl_request(mut b []u8) {
	pg_put32(mut b, 8)
	pg_put32(mut b, 80877103)
}

fn pg_put_startup(mut b []u8, s &Spec) {
	at := b.len
	pg_put32(mut b, 0)
	pg_put32(mut b, 196608) // protocol 3.0
	pg_put_cstr(mut b, 'user')
	pg_put_cstr(mut b, s.user)
	pg_put_cstr(mut b, 'database')
	pg_put_cstr(mut b, s.database)
	pg_put_cstr(mut b, 'client_encoding')
	pg_put_cstr(mut b, 'UTF8')
	b << 0
	pg_seal(mut b, at)
}

// pg_put_query appends Bind, Execute and Sync for statement idx with the parameters
// x bound, all in text.
fn pg_put_query(mut b []u8, x &http1.Ctx, idx int) {
	at := pg_msg(mut b, `B`)
	http1.append_str(mut b, '\0') // the unnamed portal
	pg_put_name(mut b, idx)
	pg_put32(mut b, x.nq) // two 16-bit counts: 0 formats (all in text), nq parameters
	mut off := 0
	for i in 0 .. x.nq {
		l := x.qlens[i]
		pg_put32(mut b, l)
		if l > 0 {
			http1.put(mut b, unsafe { &u8(x.qparams.data) + off }, l)
			off += l
		}
	}
	pg_put16(mut b, 0) // results in text
	pg_seal(mut b, at)
	http1.put(mut b, &pg_run[0], pg_run.len)
}

// rd_put_cmd appends the command x bound as a RESP array of bulk strings; a NULL
// argument goes as an empty string.
fn rd_put_cmd(mut b []u8, x &http1.Ctx) {
	rd_put_len(mut b, `*`, x.nq)
	mut off := 0
	for i in 0 .. x.nq {
		l := if x.qlens[i] < 0 { 0 } else { x.qlens[i] }
		rd_put_len(mut b, `$`, l)
		if l > 0 {
			http1.put(mut b, unsafe { &u8(x.qparams.data) + off }, l)
			off += l
		}
		http1.append_str(mut b, '\r\n')
	}
}

// rd_put_len appends a RESP type line: `*` and an array's length, or `$` and a string's.
fn rd_put_len(mut b []u8, t u8, n int) {
	if n >= 0 && n < 10 {
		x := [t, u8(`0` + n), `\r`, `\n`]!
		http1.put(mut b, &x[0], 4)
		return
	}
	b << t
	http1.append_int(mut b, n)
	http1.append_str(mut b, '\r\n')
}

fn rd_put_arg(mut b []u8, s string) {
	rd_put_len(mut b, `$`, s.len)
	http1.append_str(mut b, s)
	http1.append_str(mut b, '\r\n')
}
