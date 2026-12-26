module main

import os
import time
import viltrum

fn hello(mut c viltrum.Ctx) {
	c.text(200, 'hello')
}

fn user(mut c viltrum.Ctx) {
	c.text(200, c.param('id') or { '' })
}

fn tag(mut c viltrum.Ctx) {
	c.set_header('X-Tag', 'g')
	c.next()
}

fn redirect(mut c viltrum.Ctx) {
	c.set_header('Location', c.query_param('next') or { '/' })
	c.no_content(302)
}

struct Msg {
	message string
}

// generic method through viltrum.Ctx: V master copied its receiver (#148)
fn json_msg(mut c viltrum.Ctx) {
	c.json(200, Msg{ message: 'hi' })
}

fn silent(mut c viltrum.Ctx) {}

fn big(mut c viltrum.Ctx) {
	c.text(200, 'z'.repeat(1000))
}

fn waited(mut c viltrum.Ctx, ms u64) {
	c.set_header('X-Waited', 'yes')
	c.text(200, 'waited ${ms}')
}

fn wait(mut c viltrum.Ctx) {
	ms := c.param_int('ms') or { 0 }
	c.after(int(ms), waited, u64(ms))
}

fn build_app() &viltrum.App {
	mut a := viltrum.new()
	a.use(viltrum.cors('*'))
	a.get('/', hello)
	mut api := a.group('/api', tag)
	api.get('/users/:id', user)
	a.get('/r', redirect)
	a.get('/j', json_msg)
	a.get('/silent', viltrum.recover, silent)
	a.get('/big', viltrum.gzip, big)
	a.get('/wait/:ms', viltrum.recover, wait)
	return a
}

fn test_routes_groups_and_global_middleware() {
	a := build_app()
	r1 := a.handle_raw('GET / HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert r1.contains('Access-Control-Allow-Origin: *\r\n') && r1.ends_with('hello')
	r2 := a.handle_raw('GET /api/users/7 HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert r2.contains('X-Tag: g\r\n') && r2.ends_with('\r\n\r\n7')
	r3 := a.handle_raw('GET /nope HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert r3.starts_with('HTTP/1.1 404 ') && r3.contains('Access-Control-Allow-Origin')
	r4 :=
		a.handle_raw('OPTIONS /api/users/7 HTTP/1.1\r\nHost: x\r\nAccess-Control-Request-Method: PUT\r\n\r\n')!
	assert r4.starts_with('HTTP/1.1 204 ') && r4.contains('Access-Control-Allow-Methods')
	// not a preflight: the routes answer it
	r4b := a.handle_raw('OPTIONS /api/users/7 HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert r4b.starts_with('HTTP/1.1 405 ') && r4b.contains('\r\nAllow: GET, HEAD\r\n')
	assert !r4b.contains('Access-Control-Allow-Methods')
	r5 := a.handle_raw('GET /silent HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert r5.starts_with('HTTP/1.1 500 ') && r5.contains('Connection: close\r\n')
	r6 := a.handle_raw('GET /big HTTP/1.1\r\nHost: x\r\nAccept-Encoding: gzip\r\n\r\n')!
	assert r6.contains('Content-Encoding: gzip\r\n')
	r7 := a.handle_raw('GET /j HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert r7.starts_with('HTTP/1.1 200 ') && r7.ends_with('\r\n\r\n{"message":"hi"}')
}

fn test_header_injection_is_dropped() {
	a := build_app()
	r := a.handle_raw('GET /r?next=%2Fa%0d%0aSet-Cookie:%20x=1 HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert r.starts_with('HTTP/1.1 302 ') && !r.contains('Set-Cookie') && !r.contains('Location')
	r2 := a.handle_raw('GET /r?next=%2Fok HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert r2.contains('Location: /ok\r\n')
}

fn test_bad_pattern_is_reported() {
	mut a := viltrum.new()
	a.get('/x/*rest/y', hello)
	a.handle_raw('GET / HTTP/1.1\r\nHost: x\r\n\r\n') or {
		assert err.msg().contains('wildcard')
		return
	}
	assert false, 'bad pattern accepted'
}

// recover leaves a deferred response alone, and handle_raw waits it out.
fn test_deferred_response() {
	app := build_app()
	// the monotonic clock: time.ticks moves in ~16 ms steps on Windows
	t0 := time.sys_mono_now()
	res := app.handle_raw('GET /wait/30 HTTP/1.1\r\nHost: x\r\n\r\n') or { panic(err) }
	assert time.sys_mono_now() - t0 >= 30_000_000
	assert res.starts_with('HTTP/1.1 200 OK\r\n') && res.contains('X-Waited: yes\r\n')
	assert res.ends_with('waited 30') && !res.contains('Connection: close')
}

fn need_token(mut c viltrum.Ctx) {
	if (c.query_param('token') or { '' }) != 'k' {
		c.text(401, 'no token')
		return
	}
	c.next()
}

const ws_up = 'Host: x\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\n\r\n'

// masked is a one-frame client text message with an all-zero mask.
fn masked(s string) string {
	return [u8(0x81), u8(0x80 | s.len), 0, 0, 0, 0].bytestr() + s
}

fn test_websocket_route_with_middleware() {
	mut a := viltrum.new()
	a.use(viltrum.cors('*'))
	mut api := a.group('/api', tag)
	api.ws('/chat/:room', viltrum.WsHandler{
		on_open:    fn (mut s viltrum.Ws, mut c viltrum.Ctx) {
			s.send_text('joined ' + (c.param('room') or { '' }))
		}
		on_message: fn (mut s viltrum.Ws, m viltrum.WsMessage) {
			s.send_text(m.text().to_upper())
		}
	}, need_token)
	r := a.handle_raw('GET /api/chat/blue?token=k HTTP/1.1\r\n' + ws_up + masked('hey'))!
	assert r.starts_with('HTTP/1.1 101 Switching Protocols\r\n')
	assert r.contains('X-Tag: g\r\n') && r.contains('Access-Control-Allow-Origin: *\r\n')
	assert r.contains('Sec-WebSocket-Accept: s3pPLMBiTxaQ9kYGzzhZRbK+xOo=\r\n')
	assert r.ends_with('\r\n\r\n\x81\x0bjoined blue\x81\x03HEY')
	refused := a.handle_raw('GET /api/chat/blue HTTP/1.1\r\n' + ws_up + masked('hey'))!
	assert refused.starts_with('HTTP/1.1 401 ') && !refused.contains('\x81')
	plain := a.handle_raw('GET /api/chat/blue?token=k HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert plain.starts_with('HTTP/1.1 426 ') && plain.contains('Upgrade: websocket\r\n')
}

// gzip middleware in front of a WebSocket route leaves the 101 alone.
fn test_websocket_behind_gzip() {
	mut a := viltrum.new()
	a.use(viltrum.gzip)
	a.ws('/ws', viltrum.WsHandler{
		on_message: fn (mut s viltrum.Ws, m viltrum.WsMessage) {
			s.send_text(m.text())
		}
	})
	r := a.handle_raw('GET /ws HTTP/1.1\r\nAccept-Encoding: gzip\r\n' + ws_up +
		masked('x'.repeat(100)))!
	assert r.starts_with('HTTP/1.1 101 ') && r.count('HTTP/1.1') == 1
	assert !r.contains('Content-Encoding') && r.ends_with('x'.repeat(100))
}

fn upload(mut c viltrum.Ctx) {
	f := c.form_file('doc') or {
		c.text(400, 'no file')
		return
	}
	note := c.form_value('note') or { '' }
	name := f.safe_filename() or { '' }
	c.text(200, '${note}|${name}|${f.content_type}|${f.data.bytestr()}')
}

fn test_form_upload_through_the_app() {
	mut a := viltrum.new()
	a.post('/up', upload)
	body := '--b\r\nContent-Disposition: form-data; name="note"\r\n\r\nhi there\r\n--b\r\nContent-Disposition: form-data; name="doc"; filename="../x.txt"\r\nContent-Type: text/plain\r\n\r\nfile\r\nbody\r\n--b--\r\n'
	r :=
		a.handle_raw('POST /up HTTP/1.1\r\nHost: x\r\nContent-Type: multipart/form-data; boundary=b\r\nContent-Length: ${body.len}\r\n\r\n${body}')!
	assert r.starts_with('HTTP/1.1 200 ')
		&& r.ends_with('\r\n\r\nhi there|x.txt|text/plain|file\r\nbody')
	r2 :=
		a.handle_raw('POST /up HTTP/1.1\r\nHost: x\r\nContent-Type: application/x-www-form-urlencoded\r\nContent-Length: 6\r\n\r\ndoc=no')!
	assert r2.starts_with('HTTP/1.1 400 ')
}

// publish and ws_send need a running server; without one they are dropped quietly.
fn test_publish_without_a_server_is_dropped() {
	mut a := viltrum.new()
	a.ws('/room', viltrum.WsHandler{
		on_message: fn (mut s viltrum.Ws, m viltrum.WsMessage) {
			s.subscribe('r')
			s.publish('r', m.text())
			s.send_text('ok')
		}
	})
	a.publish('r', 'nobody hears this')
	a.ws_send(viltrum.WsId{}, 'nor this')
	r := a.handle_raw('GET /room HTTP/1.1\r\n' + ws_up + masked('hi'))!
	assert r.starts_with('HTTP/1.1 101 ') && r.ends_with('\x81\x02ok')
}

fn dx_page(mut c viltrum.Ctx) {
	visits := (c.cookie('visits') or { '0' }).int()
	c.set_cookie(name: 'visits', value: '${visits + 1}', max_age: 60)
	c.html(200, '<b>${c.method_name()}</b>')
}

fn dx_done(mut c viltrum.Ctx) {
	c.redirect(303, '/page')
}

// The handler conveniences through a real app, and 405s that say what is allowed,
// with and without global middleware (the two ways a 405 is answered).
fn test_dx_helpers_and_allow_on_405() {
	for global in [false, true] {
		mut a := viltrum.new()
		if global {
			a.use(viltrum.recover)
		}
		a.get('/page', dx_page)
		a.post('/page', dx_done)
		mut g := a.group('/g')
		g.head('/h', hello)
		g.options('/h', hello)
		r1 := a.handle_raw('GET /page HTTP/1.1\r\nHost: x\r\nCookie: visits=41\r\n\r\n')!
		assert r1.contains('Content-Type: text/html; charset=utf-8\r\n')
		assert r1.contains('Set-Cookie: visits=42; Path=/; Max-Age=60; HttpOnly; SameSite=Lax\r\n')
		assert r1.ends_with('<b>GET</b>')
		r2 := a.handle_raw('POST /page HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\n\r\n')!
		assert r2.starts_with('HTTP/1.1 303 ') && r2.contains('Location: /page\r\n')
		r3 := a.handle_raw('DELETE /page HTTP/1.1\r\nHost: x\r\n\r\n')!
		assert r3.starts_with('HTTP/1.1 405 '), 'global=${global}'
		assert r3.contains('\r\nAllow: GET, HEAD, POST\r\n'), 'global=${global}'
		r4 := a.handle_raw('OPTIONS /g/h HTTP/1.1\r\nHost: x\r\n\r\n')!
		assert r4.starts_with('HTTP/1.1 200 ')
		r5 := a.handle_raw('GET /g/h HTTP/1.1\r\nHost: x\r\n\r\n')!
		assert r5.contains('\r\nAllow: HEAD, OPTIONS\r\n'), 'global=${global}'
	}
}

// Streams through the public API: an SSE route with its timers slept out by
// handle_raw, behind gzip, which leaves a stream alone.

fn countdown(mut s viltrum.Stream, n u64) {
	if n == 0 {
		s.event('done', '')
		s.end()
		return
	}
	s.event_id('${n}', '', 'n=${n}')
	s.after(1, countdown, n - 1)
}

fn countdown_open(mut s viltrum.Stream, mut c viltrum.Ctx) {
	s.retry(2000)
	if id := c.header('last-event-id') {
		s.comment('resumed after ${id}')
	}
	s.after(1, countdown, u64(c.query_int('from') or { 2 }))
}

const countdown_h = &viltrum.StreamHandler{
	on_open: countdown_open
}

fn events(mut c viltrum.Ctx) {
	c.sse(countdown_h)
}

fn test_sse_through_the_app() {
	mut a := viltrum.new()
	a.get('/events', viltrum.gzip, events)
	r := a.handle_raw('GET /events?from=2 HTTP/1.1\r\nHost: x\r\nAccept-Encoding: gzip\r\nLast-Event-ID: 5\r\n\r\n') or {
		panic(err)
	}
	head := r.all_before('\r\n\r\n')
	assert head.contains('Content-Type: text/event-stream\r\n')
		&& !head.contains('Content-Encoding')
	mut body := []string{}
	mut rest := r.all_after('\r\n\r\n')
	// undo the chunk framing
	for rest.len > 0 {
		n := ('0x' + rest.all_before('\r\n')).int()
		rest = rest.all_after('\r\n')
		if n == 0 {
			break
		}
		body << rest[..n]
		rest = rest[n + 2..]
	}
	assert body == ['retry: 2000\n\n', ': resumed after 5\n\n', 'id: 2\ndata: n=2\n\n',
		'id: 1\ndata: n=1\n\n', 'event: done\ndata: \n\n']
}

// A served tree:
//   root/hello.txt, root/app.css, root/big.bin (past file_inline_max), root/.env,
//   root/docs/index.html, root/empty/ (no index), root/z.txt (empty)
// and outside it: secret.txt, which no URL may reach.
fn make_tree() (string, string) {
	base := os.join_path(os.temp_dir(), 'viltrum-static-${os.getpid()}')
	root := os.join_path(base, 'root')
	os.rmdir_all(base) or {}
	os.mkdir_all(os.join_path(root, 'docs')) or { panic(err) }
	os.mkdir_all(os.join_path(root, 'empty')) or { panic(err) }
	os.write_file(os.join_path(root, 'hello.txt'), 'hello, static\n') or { panic(err) }
	os.write_file(os.join_path(root, 'app.css'), 'body{margin:0}'.repeat(100)) or { panic(err) }
	os.write_file(os.join_path(root, 'big.bin'), big_body()) or { panic(err) }
	os.write_file(os.join_path(root, '.env'), 'SECRET=1') or { panic(err) }
	os.write_file(os.join_path(root, 'docs', 'index.html'), '<h1>docs</h1>') or { panic(err) }
	os.write_file(os.join_path(root, 'z.txt'), '') or { panic(err) }
	os.write_file(os.join_path(base, 'secret.txt'), 'top secret') or { panic(err) }
	return base, root
}

fn big_body() string {
	mut b := []u8{len: 200 * 1024 + 7}
	for i in 0 .. b.len {
		b[i] = u8(`a` + i % 26)
	}
	return b.bytestr()
}

fn get(a &viltrum.App, path string, extra string) string {
	return a.handle_raw('GET ${path} HTTP/1.1\r\nHost: x\r\n${extra}\r\n') or { panic(err) }
}

fn header(resp string, name string) string {
	for line in resp.all_before('\r\n\r\n').split('\r\n') {
		if line.to_lower().starts_with(name.to_lower() + ': ') {
			return line.all_after(': ')
		}
	}
	return ''
}

fn body(resp string) string {
	return resp.all_after('\r\n\r\n')
}

fn status(resp string) int {
	return resp.all_after('HTTP/1.1 ').all_before(' ').int()
}

fn static_app(root string, opts viltrum.StaticOptions) &viltrum.App {
	mut a := viltrum.new()
	a.use(viltrum.gzip)
	a.static_files('/assets', root, opts)
	a.get('/report', fn [root] (mut c viltrum.Ctx) {
		c.file(os.join_path(root, 'hello.txt'), content_type: 'text/x-report', max_age: 60)
	})
	return a
}

fn test_get_and_head() {
	base, root := make_tree()
	defer {
		os.rmdir_all(base) or {}
	}
	a := static_app(root, viltrum.StaticOptions{})
	r := get(a, '/assets/hello.txt', '')
	assert status(r) == 200
	assert body(r) == 'hello, static\n'
	assert header(r, 'content-type') == 'text/plain; charset=utf-8'
	assert header(r, 'content-length') == '14'
	assert header(r, 'accept-ranges') == 'bytes'
	assert header(r, 'etag').starts_with('"') && header(r, 'etag').ends_with('"')
	assert header(r, 'last-modified').ends_with(' GMT')
	assert header(r, 'cache-control') == ''
	h := a.handle_raw('HEAD /assets/hello.txt HTTP/1.1\r\nHost: x\r\n\r\n')!
	assert status(h) == 200 && header(h, 'content-length') == '14' && body(h) == ''
	assert header(h, 'etag') == header(r, 'etag')
	// an empty file
	z := get(a, '/assets/z.txt', '')
	assert status(z) == 200 && header(z, 'content-length') == '0' && body(z) == ''
	// gzip is registered, but a file answer is never captured or compressed
	css := get(a, '/assets/app.css', 'Accept-Encoding: gzip\r\n')
	assert status(css) == 200 && header(css, 'content-encoding') == ''
	assert header(css, 'content-type') == 'text/css; charset=utf-8' && body(css).len == 1400
	// Ctx.file from a handler, with its options
	rep := get(a, '/report', '')
	assert body(rep) == 'hello, static\n' && header(rep, 'content-type') == 'text/x-report'
	assert header(rep, 'cache-control') == 'max-age=60'
	// what the router does not match, and methods a file route does not take
	assert status(get(a, '/assets/nope.txt', '')) == 404
	p := a.handle_raw('POST /assets/hello.txt HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\n\r\n')!
	assert status(p) == 405
}

fn test_conditional_requests() {
	base, root := make_tree()
	defer {
		os.rmdir_all(base) or {}
	}
	a := static_app(root, viltrum.StaticOptions{})
	first := get(a, '/assets/hello.txt', '')
	etag := header(first, 'etag')
	lm := header(first, 'last-modified')
	for inm in [etag, 'W/${etag}', '"other", ${etag}', '*'] {
		r := get(a, '/assets/hello.txt', 'If-None-Match: ${inm}\r\n')
		assert status(r) == 304, inm
		assert body(r) == '' && header(r, 'content-length') == ''
		assert header(r, 'etag') == etag
	}
	assert status(get(a, '/assets/hello.txt', 'If-None-Match: "other"\r\n')) == 200
	assert status(get(a, '/assets/hello.txt', 'If-Modified-Since: ${lm}\r\n')) == 304
	epoch := 'If-Modified-Since: Thu, 01 Jan 1970 00:00:00 GMT\r\n'
	assert status(get(a, '/assets/hello.txt', epoch)) == 200
	assert status(get(a, '/assets/hello.txt', 'If-Modified-Since: yesterday\r\n')) == 200
	// If-None-Match decides when both are sent
	both := 'If-None-Match: "other"\r\nIf-Modified-Since: ${lm}\r\n'
	assert status(get(a, '/assets/hello.txt', both)) == 200
}

fn test_ranges() {
	base, root := make_tree()
	defer {
		os.rmdir_all(base) or {}
	}
	a := static_app(root, viltrum.StaticOptions{})
	cases := {
		'bytes=0-4':   'hello'
		'bytes=7-':    'static\n'
		'bytes=-7':    'static\n'
		'bytes=7-999': 'static\n'
		'bytes=-999':  'hello, static\n'
	}
	for rng, want in cases {
		r := get(a, '/assets/hello.txt', 'Range: ${rng}\r\n')
		assert status(r) == 206, rng
		assert body(r) == want, rng
		assert header(r, 'content-length') == want.len.str()
		assert header(r, 'content-range').ends_with('/14')
	}
	assert header(get(a, '/assets/hello.txt', 'Range: bytes=0-4\r\n'), 'content-range') == 'bytes 0-4/14'
	for rng in ['bytes=14-', 'bytes=100-200', 'bytes=-0'] {
		r := get(a, '/assets/hello.txt', 'Range: ${rng}\r\n')
		assert status(r) == 416, rng
		assert header(r, 'content-range') == 'bytes */14' && body(r) == ''
	}
	// served whole: several ranges, malformed ones, another unit
	for rng in ['bytes=0-1,3-4', 'bytes=5-2', 'bytes=x-1', 'items=0-1', 'bytes=1-2 junk'] {
		r := get(a, '/assets/hello.txt', 'Range: ${rng}\r\n')
		assert status(r) == 200 && body(r) == 'hello, static\n', rng
	}
	// If-Range: honored for the current ETag or date, ignored once the file changed
	etag := header(get(a, '/assets/hello.txt', ''), 'etag')
	lm := header(get(a, '/assets/hello.txt', ''), 'last-modified')
	assert status(get(a, '/assets/hello.txt', 'Range: bytes=0-4\r\nIf-Range: ${etag}\r\n')) == 206
	assert status(get(a, '/assets/hello.txt', 'Range: bytes=0-4\r\nIf-Range: ${lm}\r\n')) == 206
	assert status(get(a, '/assets/hello.txt', 'Range: bytes=0-4\r\nIf-Range: "old"\r\n')) == 200
	assert status(get(a, '/assets/hello.txt', 'Range: bytes=0-4\r\nIf-Range: W/${etag}\r\n')) == 200
	// HEAD never gets a partial answer
	h := a.handle_raw('HEAD /assets/hello.txt HTTP/1.1\r\nHost: x\r\nRange: bytes=0-4\r\n\r\n')!
	assert status(h) == 200 && header(h, 'content-length') == '14'
}

fn test_large_file_is_streamed_whole() {
	base, root := make_tree()
	defer {
		os.rmdir_all(base) or {}
	}
	a := static_app(root, viltrum.StaticOptions{})
	want := big_body()
	r := get(a, '/assets/big.bin', '')
	assert status(r) == 200 && header(r, 'content-length') == want.len.str()
	assert header(r, 'content-type') == 'application/octet-stream'
	assert body(r) == want
	part := get(a, '/assets/big.bin', 'Range: bytes=100000-\r\n')
	assert status(part) == 206 && body(part) == want[100000..]
	// a request pipelined behind the streamed file is answered after all of it
	req := 'GET /assets/big.bin HTTP/1.1\r\nHost: x\r\n\r\n'
	two := a.handle_raw(req + 'GET /assets/hello.txt HTTP/1.1\r\nHost: x\r\n\r\n')!
	idx := two.index(want) or { -1 }
	assert idx > 0
	rest := two[idx + want.len..]
	assert rest.starts_with('HTTP/1.1 200 ') && rest.ends_with('hello, static\n')
}

fn test_directories_and_index() {
	base, root := make_tree()
	defer {
		os.rmdir_all(base) or {}
	}
	a := static_app(root, viltrum.StaticOptions{})
	r := get(a, '/assets/docs/', '')
	assert status(r) == 200 && body(r) == '<h1>docs</h1>'
	assert header(r, 'content-type') == 'text/html; charset=utf-8'
	d := get(a, '/assets/docs?x=1', '')
	assert status(d) == 301 && header(d, 'location') == '/assets/docs/?x=1'
	top := get(a, '/assets', '')
	assert status(top) == 301 && header(top, 'location') == '/assets/'
	assert status(get(a, '/assets/empty/', '')) == 404
	assert status(get(a, '/assets//docs//index.html', '')) == 200
	no_index := static_app(root, viltrum.StaticOptions{ index: '' })
	assert status(get(no_index, '/assets/docs/', '')) == 404
}

fn test_nothing_outside_the_root() {
	base, root := make_tree()
	defer {
		os.rmdir_all(base) or {}
	}
	a := static_app(root, viltrum.StaticOptions{})
	for path in ['/assets/../secret.txt', '/assets/%2e%2e/secret.txt',
		'/assets/docs/%2e%2e%2f..%2fsecret.txt', '/assets/docs/..%2f..%2fsecret.txt',
		'/assets/%2E%2E/secret.txt', '/assets/./hello.txt', '/assets/hello.txt%00.png',
		'/assets/..%5csecret.txt', '/assets/%zz', '/assets/a%2', '/assets/.env', '/assets/%2eenv'] {
		r := get(a, path, '')
		assert status(r) in [400, 404], path
		assert !r.contains('top secret') && !r.contains('SECRET'), path
	}
	dot := static_app(root, viltrum.StaticOptions{ dotfiles: true })
	assert body(get(dot, '/assets/.env', '')) == 'SECRET=1'
	assert status(get(dot, '/assets/%2e%2e/secret.txt', '')) == 404
	// percent-encoded names that are fine
	os.write_file(os.join_path(root, 'a b.txt'), 'spaced') or { panic(err) }
	assert body(get(a, '/assets/a%20b.txt', '')) == 'spaced'
}

fn test_group_static_behind_middleware() {
	base, root := make_tree()
	defer {
		os.rmdir_all(base) or {}
	}
	mut a := viltrum.new()
	mut g := a.group('/v1', fn (mut c viltrum.Ctx) {
		c.set_header('X-Group', 'yes')
		c.next()
	})
	g.static_files('/files', root, max_age: 3600)
	r := get(a, '/v1/files/hello.txt', '')
	assert status(r) == 200 && header(r, 'x-group') == 'yes'
	assert header(r, 'cache-control') == 'max-age=3600'
}

// precompressed: name.br or name.gz from disk to a client that accepts it, with the
// file's own Content-Type and Vary; the file itself to everyone else.
fn test_precompressed_variants() {
	base, root := make_tree()
	defer {
		os.rmdir_all(base) or {}
	}
	os.write_file(os.join_path(root, 'app.css.br'), 'BROTLI-BYTES') or { panic(err) }
	os.write_file(os.join_path(root, 'app.css.gz'), 'GZIP-BYTES!') or { panic(err) }
	os.write_file(os.join_path(root, 'hello.txt.gz'), 'GZ-HELLO') or { panic(err) }
	a := static_app(root, precompressed: true)
	br := get(a, '/assets/app.css', 'Accept-Encoding: br;q=1, gzip;q=0.8\r\n')
	assert status(br) == 200 && body(br) == 'BROTLI-BYTES'
	assert header(br, 'content-encoding') == 'br'
	assert header(br, 'content-type') == 'text/css; charset=utf-8'
	assert header(br, 'vary') == 'Accept-Encoding'
	gz := get(a, '/assets/app.css', 'Accept-Encoding: gzip, deflate\r\n')
	assert body(gz) == 'GZIP-BYTES!' && header(gz, 'content-encoding') == 'gzip'
	assert header(gz, 'etag') != header(br, 'etag') // each representation its own tag
	identity := get(a, '/assets/app.css', '')
	assert body(identity).len == 1400 && header(identity, 'content-encoding') == ''
	assert header(identity, 'vary') == 'Accept-Encoding'
	refused := get(a, '/assets/app.css', 'Accept-Encoding: br;q=0, gzip;q=0\r\n')
	assert body(refused).len == 1400
	// a file without a .br copy falls back to the .gz one, then to itself
	h := get(a, '/assets/hello.txt', 'Accept-Encoding: br, gzip\r\n')
	assert body(h) == 'GZ-HELLO' && header(h, 'content-encoding') == 'gzip'
	plain := get(a, '/assets/docs/index.html', 'Accept-Encoding: br, gzip\r\n')
	assert body(plain) == '<h1>docs</h1>' && header(plain, 'content-encoding') == ''
	// the copies follow the disk like the files do
	os.write_file(os.join_path(root, 'app.css.br'), 'NEW-BROTLI') or { panic(err) }
	again := get(a, '/assets/app.css', 'Accept-Encoding: br\r\n')
	assert body(again) == 'NEW-BROTLI'
	// HEAD names the coding too
	hd := a.handle_raw('HEAD /assets/app.css HTTP/1.1\r\nHost: x\r\nAccept-Encoding: br\r\n\r\n')!
	assert header(hd, 'content-encoding') == 'br' && header(hd, 'content-length') == '10'
	// off by default: no Vary, no variants
	off := static_app(root, viltrum.StaticOptions{})
	o := get(off, '/assets/app.css', 'Accept-Encoding: br\r\n')
	assert body(o).len == 1400 && header(o, 'vary') == '' && header(o, 'content-encoding') == ''
	// the copy is looked for first: one whose file is gone still serves, as gzip_static's
	os.rm(os.join_path(root, 'app.css')) or { panic(err) }
	assert body(get(a, '/assets/app.css', 'Accept-Encoding: br\r\n')) == 'NEW-BROTLI'
	assert status(get(a, '/assets/app.css', '')) == 404
	// a directory asked without its slash is still redirected, past its missing copies
	assert status(get(a, '/assets/docs', 'Accept-Encoding: br, gzip\r\n')) == 301
}
