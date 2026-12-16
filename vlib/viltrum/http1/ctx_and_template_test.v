module http1

struct Msg {
	message string
}

fn out_of(c Ctx) string {
	return c.out.bytestr()
}

fn test_request_accessors() {
	mut c :=
		test_ctx('POST /u/42/files?name=a%20b&flag&x=1+2&k%65y=v HTTP/1.1\r\nHost: h\r\nX-A: 1\r\nx-a: 2\r\nContent-Length: 3\r\n\r\n 7 ')!
	assert c.method() == .post
	assert c.path() == '/u/42/files'
	assert c.query() == 'name=a%20b&flag&x=1+2&k%65y=v'
	assert c.header('host')? == 'h'
	assert c.header('X-A')? == '1'
	mut it := c.header_values('x-a')
	mut vals := []string{}
	for {
		v := it.next() or { break }
		vals << v
	}
	assert vals == ['1', '2']
	assert c.query_param('name')? == 'a b'
	assert c.query_param('flag')? == ''
	assert c.query_param('x')? == '1 2'
	assert c.query_param('key')? == 'v'
	if _ := c.query_param('missing') {
		assert false
	}
	if _ := c.header('nope') {
		assert false
	}
	assert c.body_int()? == 7
	assert c.body().bytestr() == ' 7 '
	assert test_ctx('GET HTTP://h HTTP/1.1\r\nHost: h\r\n\r\n')!.path() == '/'
}

fn test_params() {
	mut c := test_ctx('GET /u/42 HTTP/1.1\r\nHost: h\r\n\r\n')!
	c.param_names = ['id']
	c.params[0] = Span{
		start: c.head.path.start + 3
		len:   2
	}
	c.nparams = 1
	assert c.param('id')? == '42'
	assert c.param_int('id')? == 42
	if _ := c.param('other') {
		assert false
	}
}

// Review Focus 5: a decoded value stays correct after later decodes, even when the
// decode buffer has to grow.
fn test_decoded_values_survive_later_decodes() {
	long := '%41'.repeat(3000)
	mut c := test_ctx('GET /?a=%C3%A9t%C3%A9&b=${long} HTTP/1.1\r\nHost: h\r\n\r\n')!
	a := c.query_param('a')?
	b := c.query_param('b')?
	assert a == 'été'
	assert b == 'A'.repeat(3000)
	assert a == 'été'
	assert c.query_param('a')? == 'été'
}

fn test_chunked_body() {
	c :=
		test_ctx('POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n2\r\n20\r\n0\r\n\r\n')!
	assert c.body_int()? == 20
}

fn test_text_response() {
	mut c := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	c.text(200, 'hi')
	assert out_of(c) == 'HTTP/1.1 200 OK\r\nContent-Type: text/plain; charset=utf-8\r\nContent-Length: 2\r\n\r\nhi'
	assert c.status == 200 && c.responded
	c.text(500, 'again')
	assert out_of(c).ends_with('\r\n\r\nhi')
}

fn test_head_keeps_length_drops_body() {
	mut c := test_ctx('HEAD / HTTP/1.1\r\nHost: h\r\n\r\n')!
	c.text(200, 'hi')
	assert out_of(c).ends_with('Content-Length: 2\r\n\r\n')
}

fn test_connection_headers() {
	mut a := test_ctx('GET / HTTP/1.0\r\nConnection: keep-alive\r\n\r\n')!
	a.text(200, 'x')
	assert out_of(a).contains('Connection: keep-alive\r\n')
	mut b := test_ctx('GET / HTTP/1.1\r\nHost: h\r\nConnection: close\r\n\r\n')!
	b.text(200, 'x')
	assert out_of(b).contains('Connection: close\r\n') && b.close_after
	mut d := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	d.close()
	d.text(200, 'x')
	assert out_of(d).contains('Connection: close\r\n') && d.close_after
	mut e := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	e.text(200, 'x')
	assert !out_of(e).contains('Connection:')
}

fn test_extra_headers_date_and_server() {
	mut c := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	c.send_date = true
	c.server = 'viltrum'
	c.set_header('X-Id', '7')
	assert c.has_header('x-id') && !c.has_header('vary')
	c.no_content(204)
	s := out_of(c)
	assert s.starts_with('HTTP/1.1 204 No Content\r\nX-Id: 7\r\nDate: ')
	assert s.ends_with(' GMT\r\nServer: viltrum\r\n\r\n')
	assert !s.contains('Content-Length')
}

fn test_text_int_json_bytes() {
	mut a := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	a.text_int(200, -42)
	assert out_of(a).ends_with('Content-Length: 3\r\n\r\n-42')
	mut b := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	b.json(200, Msg{ message: 'Hello, World!' })
	assert out_of(b) == 'HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: 27\r\n\r\n{"message":"Hello, World!"}'
	mut d := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	d.bytes(201, 'application/octet-stream', [u8(1), 2])
	assert out_of(d).starts_with('HTTP/1.1 201 Created\r\nContent-Type: application/octet-stream\r\nContent-Length: 2\r\n')
}

fn late_cb(mut c Ctx, arg u64) {
	c.text(200, 'late')
}

// A request handed to after() or fetch() is answered by its callback alone: a
// response written meanwhile would be a second one on the wire.
fn test_no_response_once_deferred() {
	mut c := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	c.after(50, late_cb, 0)
	c.text(200, 'early')
	c.json(200, Msg{ message: 'early' })
	assert out_of(c) == ''
	assert c.deferred && !c.responded
	mut d := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	d.fetch(Upstream{ id: 0 }, .get, '/x', late_cb, 0)
	d.text(200, 'early')
	assert out_of(d) == ''
}

fn test_invalid_headers_are_dropped() {
	mut c := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	c.set_header('X-A', 'v\r\nSet-Cookie: x=1')
	c.set_header('X B', 'v')
	c.set_header('X:B', 'v')
	c.set_header('', 'v')
	c.set_header('X-Ok', 'fine')
	c.bytes(200, 'text/plain\r\nX-Evil: 1', [u8(`a`)])
	o := out_of(c)
	assert !o.contains('Set-Cookie') && !o.contains('X B') && !o.contains('X:B')
		&& !o.contains('X-Evil')
	assert o.contains('X-Ok: fine\r\n') && o.contains('Content-Type: application/octet-stream\r\n')
}

fn test_capture_holds_the_response() {
	mut c := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	c.capture = true
	c.text(201, 'captured')
	assert c.out.len == 0
	assert c.captured_body().bytestr() == 'captured'
	c.capture = false
	c.send_captured(c.captured_body(), 'x-test')
	s := out_of(c)
	assert s.starts_with('HTTP/1.1 201 Created\r\n')
	assert s.contains('Content-Encoding: x-test\r\n') && s.ends_with('\r\n\r\ncaptured')
}

fn mw_one(mut c Ctx) {
	c.set_header('X-1', 'a')
	c.next()
}

fn mw_two(mut c Ctx) {
	c.set_header('X-2', 'b')
	c.next()
}

fn final_handler(mut c Ctx) {
	c.text(200, 'done')
}

fn test_chain_runs_in_order() {
	mut c := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	c.chain = [Handler(mw_one), Handler(mw_two), Handler(final_handler)]
	c.chain[0](mut c)
	s := out_of(c)
	assert s.index('X-1')? < s.index('X-2')?
	assert s.ends_with('done')
}

fn baseline_handler(mut c Ctx) {
	sum := (c.query_int('a') or { 0 }) + (c.query_int('b') or { 0 }) + (c.body_int() or { 0 })
	c.text_int(200, sum)
}

fn json_handler(mut c Ctx) {
	c.json(200, Msg{ message: 'Hello, World!' })
}

fn serve_once(mut c Ctx, raw []u8, f Frame, n int) {
	unsafe {
		c.out.len = 0
	}
	parse_head(raw, f.head_end, mut c.head) or { panic(err) }
	c.begin(view(raw, 0, n))
	c.set_body(view(raw, f.head_end, f.content_length))
	c.chain[0](mut c)
}

fn test_handler_path_allocates_nothing() {
	raw := 'POST /baseline11?a=1%33&b=42 HTTP/1.1\r\nHost: h\r\nContent-Length: 2\r\n\r\n20'.bytes()
	mut f := Frame{}
	n := frame(raw, mut f, Limits{})!
	mut c := Ctx.new()
	c.out = []u8{cap: 4096}
	for h in [Handler(baseline_handler), Handler(json_handler)] {
		c.chain = [h]
		for _ in 0 .. 100 {
			serve_once(mut c, raw, f, n)
		}
		before := allocated_bytes()
		for _ in 0 .. 10000 {
			serve_once(mut c, raw, f, n)
		}
		assert allocated_bytes() - before == 0
	}
	assert c.out.bytestr().ends_with('{"message":"Hello, World!"}')
}

// A seventeenth response header is dropped, not a panic: a panic would take the
// process down, and recover cannot catch it.
fn test_seventeenth_header_is_dropped() {
	mut c := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	for i in 0 .. 17 {
		c.set_header('X-N${i}', 'v')
	}
	c.text(200, 'ok')
	out := out_of(c)
	assert out.contains('X-N15: v\r\n')
	assert !out.contains('X-N16')
}

// Content-Range of a file past 10 GB has three numbers of up to 20 digits: the
// buffer it is written in holds the widest one.
fn test_content_range_of_a_huge_file() {
	mut c := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	size := i64(18446744073709551) // 17 digits, each number
	s := c.content_range(size - 2, size - 1, size)
	assert s == 'bytes 18446744073709549-18446744073709550/18446744073709551'
	assert c.content_range(-1, 0, size) == 'bytes */18446744073709551'
	assert c.crange.len >= 24 + 6 + 20 + 1 + 20 + 1 + 20
}

fn dx_out(c Ctx) string {
	return c.out.bytestr()
}

fn get_with(headers string) !Ctx {
	return test_ctx('GET /p HTTP/1.1\r\nHost: h\r\n${headers}\r\n')!
}

fn test_method_names() {
	assert Method.get.name() == 'GET'
	assert Method.options.name() == 'OPTIONS'
	assert Method.other.name() == 'OTHER'
	c := test_ctx('PROPFIND /p HTTP/1.1\r\nHost: h\r\n\r\n')!
	assert c.method() == .other
	assert c.method_name() == 'PROPFIND'
	assert get_with('')!.method_name() == 'GET'
}

fn test_body_text_is_a_view() {
	c := test_ctx('POST /p HTTP/1.1\r\nHost: h\r\nContent-Length: 13\r\n\r\n{"name":"Ad"}')!
	assert c.body_text() == '{"name":"Ad"}'
	assert c.body_text().str == unsafe { &u8(c.body_bytes.data) }
	assert get_with('')!.body_text() == ''
}

fn test_html() {
	mut c := get_with('')!
	c.html(200, '<p>hi</p>')
	assert dx_out(c) == 'HTTP/1.1 200 OK\r\nContent-Type: text/html; charset=utf-8\r\nContent-Length: 9\r\n\r\n<p>hi</p>'
}

fn test_redirect() {
	mut c := get_with('')!
	c.redirect(303, '/items?flash=saved')
	assert dx_out(c) == 'HTTP/1.1 303 See Other\r\nContent-Length: 0\r\nLocation: /items?flash=saved\r\n\r\n'
	// a Location that would split the response is dropped, the redirect still answers
	mut bad := get_with('')!
	bad.redirect(302, '/x\r\nSet-Cookie: a=b')
	assert !dx_out(bad).contains('Set-Cookie') && dx_out(bad).starts_with('HTTP/1.1 302 ')
}

fn test_cookie_reads_every_cookie_header() {
	c := get_with('Cookie: theme=dark; session=abc123 ;  empty=\r\nCookie: q="quoted v"; flag\r\n')!
	assert c.cookie('theme')? == 'dark'
	assert c.cookie('session')? == 'abc123'
	assert c.cookie('empty')? == ''
	assert c.cookie('q')? == 'quoted v'
	assert c.cookie('flag')? == ''
	for miss in ['sess', 'session2', 'Theme', 'dark'] {
		if v := c.cookie(miss) {
			assert false, '${miss} -> ${v}'
		}
	}
	if _ := get_with('')!.cookie('a') {
		assert false
	}
}

fn test_set_cookie_defaults_are_the_safe_ones() {
	mut c := get_with('')!
	c.set_cookie(name: 'session', value: 'vt_1')
	c.no_content(204)
	assert dx_out(c).contains('\r\nSet-Cookie: session=vt_1; Path=/; HttpOnly; SameSite=Lax\r\n')
}

fn test_set_cookie_attributes() {
	mut c := get_with('')!
	c.set_cookie(
		name:      'pref'
		value:     'a-b'
		path:      '/app'
		domain:    'example.com'
		max_age:   3600
		secure:    true
		http_only: false
		same_site: .strict
	)
	c.set_cookie(name: 'embed', value: '1', same_site: .cross_site)
	c.set_cookie(name: 'plain', value: '1', same_site: .unset, path: '')
	c.clear_cookie(name: 'session')
	c.no_content(204)
	out := dx_out(c)
	assert out.contains('\r\nSet-Cookie: pref=a-b; Path=/app; Domain=example.com; Max-Age=3600; Secure; SameSite=Strict\r\n')
	// SameSite=None only works with Secure, so it always carries it
	assert out.contains('\r\nSet-Cookie: embed=1; Path=/; Secure; HttpOnly; SameSite=None\r\n')
	assert out.contains('\r\nSet-Cookie: plain=1; HttpOnly\r\n')
	assert out.contains('\r\nSet-Cookie: session=; Path=/; Max-Age=0; HttpOnly; SameSite=Lax\r\n')
}

fn test_invalid_cookies_are_dropped() {
	mut c := get_with('')!
	c.set_cookie(name: 'a b', value: '1')
	c.set_cookie(name: 'a', value: 'x;y')
	c.set_cookie(name: 'a', value: 'x y')
	c.set_cookie(name: 'a', value: '1', path: '/;Domain=evil')
	c.set_cookie(name: 'a', value: '1', domain: 'x\r\ny')
	c.set_cookie(name: 'big', value: 'v'.repeat(600)) // over the in-place buffer
	c.set_cookie(name: 'ok', value: '1')
	c.no_content(204)
	out := dx_out(c)
	assert out.count('Set-Cookie') == 1 && out.contains('Set-Cookie: ok=1;')
}

fn test_header_buffer_is_reused_across_requests() {
	mut c := get_with('')!
	for i in 0 .. 3 {
		buf := 'GET /p HTTP/1.1\r\nHost: h\r\n\r\n'.bytes()
		c.begin(view(buf, 0, buf.len))
		unsafe {
			c.out.len = 0
		}
		c.set_cookie(name: 'n', value: '${i}')
		c.set_cookie(name: 'm', value: 'x${i}')
		c.no_content(204)
		out := dx_out(c)
		assert out.contains('Set-Cookie: n=${i};') && out.contains('Set-Cookie: m=x${i};')
		assert c.nhval < 100 // started over, did not pile up
	}
}

fn test_set_allow() {
	mut c := test_ctx('DELETE /p HTTP/1.1\r\nHost: h\r\n\r\n')!
	c.allow = u16(1) << int(Method.get) | u16(1) << int(Method.head) | u16(1) << int(Method.post)
	c.set_allow()
	c.text(405, 'method not allowed')
	assert dx_out(c).contains('\r\nAllow: GET, HEAD, POST\r\n')
	mut none_set := test_ctx('DELETE /p HTTP/1.1\r\nHost: h\r\n\r\n')!
	none_set.set_allow()
	none_set.text(405, 'x')
	assert !dx_out(none_set).contains('\r\nAllow:')
}

fn test_helpers_allocate_nothing() {
	mut c := get_with('Cookie: theme=dark; session=abc123\r\n')!
	for _ in 0 .. 100 {
		run_helpers(mut c)
	}
	before := allocated_bytes()
	for _ in 0 .. 10000 {
		run_helpers(mut c)
	}
	assert allocated_bytes() - before == 0
}

fn run_helpers(mut c Ctx) {
	c.responded = false
	c.nextra = 0
	unsafe {
		c.out.len = 0
	}
	assert (c.cookie('session') or { '' }).len == 6
	assert c.method_name().len == 3
	assert c.body_text().len == 0
	c.set_cookie(name: 'session', value: 'abc123', max_age: 604800)
	c.allow = 7
	c.set_allow()
	c.redirect(303, '/items')
	assert c.out.len > 100
}

struct TRow {
	id      int
	message string
}

struct TPage {
	title string
	rows  []TRow
	admin bool
	tags  []string
	owner TRow
	count u8
}

fn page_of(src string, p TPage) string {
	t := parse_template(src) or { panic(err) }
	mut out := []u8{}
	t.render(mut out, p)
	return out.bytestr()
}

const tricky = '<b>"Tom" & \'Jerry\'</b>'

fn test_fields_are_escaped_unless_raw() {
	p := TPage{
		title: tricky
	}
	assert page_of('{{title}}', p) == '&lt;b&gt;&#34;Tom&#34; &amp; &#39;Jerry&#39;&lt;/b&gt;'
	assert page_of('{{{title}}}|{{& title}}', p) == tricky + '|' + tricky
	assert page_of('a{{! not shown }}b{{ missing }}c', p) == 'abc'
}

fn test_sections_loop_and_test() {
	p := TPage{
		rows:  [TRow{1, 'x<y'}, TRow{2, 'z'}]
		admin: true
		tags:  ['a', 'b&c']
		owner: TRow{7, 'me'}
		count: 3
	}
	src := '<ul>
{{#rows}}
  <li>{{id}}: {{message}}</li>
{{/rows}}
</ul>
{{#admin}}admin{{/admin}}{{^admin}}user{{/admin}}
{{#tags}}[{{.}}]{{/tags}}{{^rows}}none{{/rows}}
{{#owner}}{{id}}={{message}}{{/owner}} {{count}}'
	assert page_of(src, p) == '<ul>
  <li>1: x&lt;y</li>
  <li>2: z</li>
</ul>
admin
[a][b&amp;c]
7=me 3'
	assert page_of('{{^rows}}none{{/rows}}{{#admin}}x{{/admin}}', TPage{}) == 'none'
}

fn test_bad_templates_fail_to_parse() {
	for src in ['{{#rows}}', '{{/rows}}', '{{#a}}{{/b}}', '{{title', '{{}}'] {
		if _ := parse_template(src) {
			assert false, src
		}
	}
}

// A page renders without allocating once the buffer has grown.
fn test_render_does_not_allocate() {
	t := parse_template('{{#rows}}<tr><td>{{id}}</td><td>{{message}}</td></tr>{{/rows}}') or {
		panic(err)
	}
	mut rows := []TRow{}
	for k in 0 .. 200 {
		rows << TRow{k, 'a & b < "c"'}
	}
	p := TPage{
		rows: rows
	}
	mut out := []u8{cap: 64 * 1024}
	t.render(mut out, p)
	before := gc_heap_usage().bytes_since_gc
	for _ in 0 .. 100 {
		unsafe {
			out.len = 0
		}
		t.render(mut out, p)
	}
	assert gc_heap_usage().bytes_since_gc == before
	assert out.len > 200 * 40
}
