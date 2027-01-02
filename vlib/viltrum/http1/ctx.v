module http1

import viltrum.jsonenc
import viltrum.jsondoc
import viltrum.driver

pub type Handler = fn (mut c Ctx)

// Resume writes a deferred response; see Ctx.after.
pub type Resume = fn (mut c Ctx, arg u64)

pub const ct_text = 'text/plain; charset=utf-8'
pub const ct_json = 'application/json'

struct HeaderPair {
	name  string
	value string
}

// Ctx is one request and its response. A worker owns a single Ctx and reuses it
// for every request, so nothing in here is allocated per request.
//
// Every string or slice a Ctx returns about the request points into connection
// buffers and is valid only until the handler returns. Clone it to keep it.
//
// The struct is named Context and Ctx is an alias because V master copies the
// receiver of generic methods (c.json) called through an alias named like its
// struct (viltrum.Ctx = http1.Ctx), so the response went to a copy and the engine
// answered 500 (#148, vlang/v#32402).
pub type Ctx = Context

pub struct Context {
pub mut:
	// Fields only some requests touch come first, and what every request reads or resets
	// after them, together, up to jbuf. At a low rate a worker wakes with its caches
	// empty and waits for every cache line it touches.
	params   [8]Span // absolute offsets into buf
	cap_type string
	allow    u16 // methods with a route for this path, one bit per Method; the engine sets it only
	// before a 405 chain runs (see set_allow)
	worker   int // per worker, as deflater and drivers
	deflater &Deflater = unsafe { nil } // set by the worker; gzip passes through while nil
	// a file answer's body, streamed by the engine after the head: fd (file_fd, below),
	// offset, bytes
	file_off  i64
	file_left i64
	// deferred response (after): the engine reads these once the chain returns
	defer_ms  int
	defer_cb  Resume = nil
	defer_arg u64
	// fetch: a deferred response that the upstream's reply ends, not a timer
	fetch_up     int
	fetch_method Method
	fetch_target string
	fetch_body   []u8
	fetch_hdrs   [8]HeaderPair
	nfetch_hdrs  int
	// the reply a fetch callback reads (fetched), and its head (fetched_header)
	reply      Fetched
	reply_head []u8
	// query (pg.v): the parameters bound for the next db_query or redis, back to back
	// in qparams, their lengths in qlens (-1 is NULL); qres is what set_queried left
	qlens [16]int // pg_max_params
	qres  Queried
	// WebSocket upgrade (ws_upgrade) and streaming (stream, sse): see ws and st
	ws_proto int
	st_sse   bool
	// App.driver: this worker's drivers
	drivers      []driver.Driver
	park_resumed driver.Resumed
	// request
	head        Head
	buf         []u8 // the whole message
	body_bytes  []u8
	param_names []string
	nparams     int
	// response
	status      int // 0 until a response is written
	close_after bool
	responded   bool
	capture     bool // gzip and other body-rewriting middleware set this around next()
	wrote       bool // the response went straight to out, past capture (file answers)
	deferred    bool
	fetching    bool
	parking     bool
	stat_share  bool // the request being served may use, and leave, a stat of this turn
	send_date   bool = true
	proto       u8 // 0 HTTP/1.x, 2 HTTP/2, 3 HTTP/3: what protocol() reports
	file_fd     int = -1
	defer_token u64 // App.wake resumes this request; 0 is after() with only its timer
	// or, over HTTP/2 and HTTP/3 (proto 2, 3), its file_left bytes in the file cache,
	// which their engines frame from there: one copy less than through out
	file_mem &u8            = unsafe { nil }
	ws       &WsHandler     = unsafe { nil } // the engine takes the connection over after a 101
	st       &StreamHandler = unsafe { nil } // the engine runs the handler once the head is out
	// chain
	chain []Handler
	idx   int
	nq    int // past pg_max_params when too many were bound
	// what park needs to name the request; the worker sets them before each handler or
	// callback
	fd          int
	gen         u32
	stream_id   u32 // 0 for HTTP/1.1, else the HTTP/2 stream
	park_serial u32 // the serial this request's wait gets if it parks
	// one turn is a run of requests that had all been read before its first stat; the
	// engine starts the next one, and clears stat_share after each request
	stat_turn u64
	out       []u8 // the connection's write buffer, lent for one batch
	server    string
	date      DateCache
	qparams   []u8
mut:
	nextra int
	// right after nextra: begin zeroes both in one store, so a request pays nothing
	// for locals it does not use (the #123 gate counts instructions)
	nlocals   int
	ntrailers int
	nhval     int
	hval_full bool
	qbuf      []u8 // percent-decoded query values
	jbuf      []u8 // JSON bodies and captured bodies
	// the rest only some requests touch
	extra [16]HeaderPair
	// values middleware leaves for the handlers after it (set_local, locals.v)
	locals [8]HeaderPair
	cbuf   []u8        // decoded chunked bodies
	jdoc   jsondoc.Doc // the body body_json parsed
	ws_acc [28]u8      // Sec-WebSocket-Accept until the 101 is written
	// trailer fields (set_trailer), sent after the body on HTTP/2
	trailers [4]HeaderPair
	// header values composed in place (Set-Cookie, Allow); see dx.v
	hval [512]u8
	// file answers: the path being opened, and header values until they are written
	pbuf    []u8
	etag    [56]u8
	lastmod [29]u8
	// max-age (24 bytes) then "bytes start-end/size" with three 20-digit numbers
	crange [96]u8
	// what stat said of the file being answered and of a compressed copy of it; kept
	// here rather than in locals, which V -prod would pin around every call
	finfo [2]C.viltrum_file_info
	// small files static_file_at has read, by path (file_cache.v)
	fcache       []CachedFile
	fcache_idx   map[string]int // slot + 1
	fcache_bytes int
	// what stat said of the paths static_files looked at last (share_stats)
	stats []PathStat
}

pub fn Ctx.new() Ctx {
	return Ctx{
		qbuf:    []u8{cap: 2048}
		cbuf:    []u8{cap: 8 * 1024}
		jbuf:    []u8{cap: 16 * 1024}
		pbuf:    []u8{cap: 512}
		qparams: []u8{cap: 512}
	}
}

// begin resets per-request state for msg; c.head must already hold its parsed head.
pub fn (mut c Context) begin(msg []u8) {
	c.buf = msg
	c.body_bytes = view(msg, 0, 0)
	c.nparams = 0
	c.status = 0
	c.responded = false
	c.deferred = false
	c.defer_token = 0
	c.fetching = false
	c.parking = false
	c.nq = 0
	unsafe {
		c.qparams.len = 0
	}
	c.ws = unsafe { nil }
	c.st = unsafe { nil }
	c.capture = false
	c.wrote = false
	c.file_fd = -1
	c.file_mem = unsafe { nil }
	c.close_after = !c.head.keep_alive
	c.idx = 0
	c.nextra = 0
	c.nlocals = 0
	c.ntrailers = 0
	unsafe {
		c.qbuf.len = 0
		c.jbuf.len = 0
	}
}

pub fn (mut c Context) set_body(b []u8) {
	c.body_bytes = b
}

// set_chunked_body decodes the chunked body that starts at buf[start].
pub fn (mut c Context) set_chunked_body(start int) {
	unsafe {
		c.cbuf.len = 0
	}
	decode_chunked(c.buf, start, mut c.cbuf)
	c.body_bytes = view(c.cbuf, 0, c.cbuf.len)
}

// --- request ---

pub fn (c &Context) method() Method {
	return c.head.method
}

pub fn (c &Context) path() string {
	if c.head.path.len == 0 {
		return '/'
	}
	return str_view(c.buf, c.head.path.start, c.head.path.len)
}

pub fn (c &Context) query() string {
	return str_view(c.buf, c.head.query.start, c.head.query.len)
}

// header returns the first request field named name (any case).
pub fn (c &Context) header(name string) ?string {
	for k in 0 .. c.head.nfields {
		f := c.head.fields[k]
		if eq_ci_span(c.buf, f.name, name) {
			return str_view(c.buf, f.value.start, f.value.len)
		}
	}
	return none
}

pub struct HeaderValues {
	c    &Ctx
	name string
mut:
	i int
}

// header_values iterates every request field named name (repeated fields are not joined).
pub fn (c &Context) header_values(name string) HeaderValues {
	return HeaderValues{
		c:    c
		name: name
	}
}

pub fn (mut it HeaderValues) next() ?string {
	for it.i < it.c.head.nfields {
		f := it.c.head.fields[it.i]
		it.i++
		if eq_ci_span(it.c.buf, f.name, it.name) {
			return str_view(it.c.buf, f.value.start, f.value.len)
		}
	}
	return none
}

pub fn (c &Context) param(name string) ?string {
	for k in 0 .. c.nparams {
		if c.param_names[k] == name {
			s := c.params[k]
			return str_view(c.buf, s.start, s.len)
		}
	}
	return none
}

pub fn (c &Context) param_int(name string) ?i64 {
	return parse_i64(c.param(name)?)
}

// query_param returns the first value of name in the query string with %XX and '+'
// decoded. A value without escapes is a view into the request; a decoded one lives
// in a per-request buffer. Both are valid until the handler returns.
pub fn (mut c Context) query_param(name string) ?string {
	return c.pair_value(c.buf, c.head.query.start, c.head.query.start + c.head.query.len, name)
}

// pair_value finds name among the urlencoded pairs of src[start..end] (a query string
// or a form body) and returns its value decoded. Callers pass a range inside src.
fn (mut c Context) pair_value(src []u8, start int, end int, name string) ?string {
	vs, ve := c.pair_span(src, start, end, name)
	if vs < 0 {
		return none
	}
	return c.decoded(src, vs, ve)
}

// pair_span is pair_value's search: the raw value's bounds in src, or -1, -1.
@[direct_array_access]
fn (mut c Context) pair_span(src []u8, start int, end int, name string) (int, int) {
	mut i := start
	for i < end {
		ks := i
		for i < end && src[i] != `&` && src[i] != `=` {
			i++
		}
		ke := i
		mut vs := i
		mut ve := i
		if i < end && src[i] == `=` {
			i++
			vs = i
			for i < end && src[i] != `&` {
				i++
			}
			ve = i
		}
		if i < end {
			i++
		}
		if ke > ks && c.key_is(src, ks, ke, name) {
			return vs, ve
		}
	}
	return -1, -1
}

pub fn (mut c Context) query_int(name string) ?i64 {
	vs, ve := c.pair_span(c.buf, c.head.query.start, c.head.query.start + c.head.query.len, name)
	if vs < 0 {
		return none
	}
	// decoded is a view anyway when nothing is escaped; this skips building the option
	return parse_i64(c.decoded(c.buf, vs, ve))
}

pub fn (c &Context) body() []u8 {
	return c.body_bytes
}

pub fn (c &Context) body_int() ?i64 {
	b := c.body_bytes
	if b.len == 0 {
		return none
	}
	return parse_i64(unsafe { tos(&u8(b.data), b.len) })
}

// body_json parses the body into the worker's JSON document (viltrum.jsondoc); none when
// it is not JSON. The value is valid until the handler returns, as the body is.
pub fn (mut c Context) body_json() ?jsondoc.Value {
	return c.jdoc.parse(c.body_bytes)
}

// worker_id is the index of the worker serving this request (0 .. workers-1), for
// per-worker state that must not be shared between threads.
pub fn (c &Context) worker_id() int {
	return c.worker
}

// protocol is the HTTP version the request came over: 'HTTP/1.0', 'HTTP/1.1', 'HTTP/2'
// or 'HTTP/3'. Handlers see every request as an HTTP/1.1 head, so this is how to tell.
pub fn (c &Context) protocol() string {
	if c.proto == 2 {
		return 'HTTP/2'
	}
	if c.proto == 3 {
		return 'HTTP/3'
	}
	return if c.head.minor == 0 { 'HTTP/1.0' } else { 'HTTP/1.1' }
}

fn (mut c Context) key_is(src []u8, s int, e int, name string) bool {
	if !needs_decode(src, s, e) {
		return str_view(src, s, e - s) == name
	}
	mark := c.qbuf.len
	ok := c.decoded(src, s, e) == name
	unsafe {
		c.qbuf.len = mark
	}
	return ok
}

@[direct_array_access]
fn needs_decode(buf []u8, s int, e int) bool {
	for k in s .. e {
		if buf[k] == `%` || buf[k] == `+` {
			return true
		}
	}
	return false
}

@[direct_array_access]
fn (mut c Context) decoded(src []u8, s int, e int) string {
	if !needs_decode(src, s, e) {
		return str_view(src, s, e - s)
	}
	start := c.qbuf.len
	mut k := s
	for k < e {
		ch := src[k]
		if ch == `+` {
			c.qbuf << ` `
			k++
			continue
		}
		if ch == `%` && k + 2 < e {
			hi := hex_value(src[k + 1])
			lo := hex_value(src[k + 2])
			if hi >= 0 && lo >= 0 {
				c.qbuf << u8(hi * 16 + lo)
				k += 3
				continue
			}
		}
		c.qbuf << ch
		k++
	}
	return str_view(c.qbuf, start, c.qbuf.len - start)
}

// begin_resumed resets the Ctx for a response written after its request is gone
// (see after). Only the request's method, version and keep-alive survive.
pub fn (mut c Context) begin_resumed(method Method, minor int, keep_alive bool) {
	c.head.method = method
	c.head.minor = minor
	c.head.keep_alive = keep_alive
	c.head.method_raw = Span{}
	c.head.target = Span{}
	c.head.path = Span{}
	c.head.query = Span{}
	c.head.nfields = 0
	c.stat_turn++ // the callback may change a file, as a handler may
	c.begin(view(c.buf, 0, 0))
}

// --- chain ---

// next runs the rest of the chain. Middleware calls it; the final handler does not.
pub fn (mut c Context) next() {
	c.idx++
	if c.idx < c.chain.len {
		c.chain[c.idx](mut c)
	}
}

// --- response ---

// after answers this request later without holding the worker: the handler returns
// at once, and no sooner than ms milliseconds on, cb(mut c, arg) runs on the same
// worker to write the response (it may call after again). By then the request is
// gone: path, params, headers and body read empty, and headers set before after
// are dropped, so pass what cb needs in arg. Requests pipelined behind this one
// wait their turn; over HTTP/2 only this request's stream waits. Middleware that runs after next() sees no response yet, so a
// deferred response is not gzipped. ms <= 0 calls cb right away.
pub fn (mut c Context) after(ms int, cb Resume, arg u64) {
	if c.responded || c.deferred {
		$if viltrum_debug ? {
			panic('viltrum: after() on a request that already has a response')
		}
		return
	}
	c.defer_token = 0
	if ms <= 0 {
		cb(mut c, arg)
		return
	}
	c.deferred = true
	c.defer_ms = ms
	c.defer_cb = cb
	c.defer_arg = arg
}

// suspend is after, plus App.wake(token): cb runs on this worker when wake is
// called, or after timeout_ms, whichever comes first. token is chosen by the
// caller (0 is not wakeable). The request is gone when cb runs, as with after,
// and cb may suspend again. Over HTTP/2 only the timeout applies; wake answers
// an HTTP/1.1 request.
pub fn (mut c Context) suspend(token u64, timeout_ms int, cb Resume, arg u64) {
	c.after(timeout_ms, cb, arg)
	if c.deferred && token != 0 {
		c.defer_token = token
	}
}

// fetch answers this request once an upstream (App.upstream) replies, without holding
// the worker: the handler returns, the request goes out to up as `method target`, and
// cb(mut c, arg) runs on this worker with the reply in c.fetched(), or with the error
// that ended the wait. As with after, the request is gone by then: pass what cb needs
// in arg. Before the handler returns, fetch_body and fetch_header add to the request;
// target, body and header values may be views of this request, they are copied when
// the handler returns.
pub fn (mut c Context) fetch(up Upstream, method Method, target string, cb Resume, arg u64) {
	if c.responded || c.deferred {
		$if viltrum_debug ? {
			panic('viltrum: fetch() on a request that already has a response')
		}
		return
	}
	c.deferred = true
	c.defer_ms = 0
	c.defer_cb = cb
	c.defer_arg = arg
	c.fetching = true
	c.fetch_up = up.id
	c.fetch_method = method
	c.fetch_target = target
	c.fetch_body = view(c.buf, 0, 0)
	c.nfetch_hdrs = 0
}

// fetch_body sets the body of the request fetch sends (Content-Length is added).
pub fn (mut c Context) fetch_body(data []u8) {
	if c.fetching {
		c.fetch_body = data
	}
}

// fetch_header adds a header to the request fetch sends; at most 8. The engine
// frames the request, so Host, Content-Length, Transfer-Encoding and the
// connection's own fields (fetch_reserved) are dropped, as is a field that is not a
// valid header.
pub fn (mut c Context) fetch_header(name string, value string) {
	if c.fetching && c.nfetch_hdrs < c.fetch_hdrs.len && valid_name(name) && valid_value(value)
		&& !fetch_reserved(name) {
		c.fetch_hdrs[c.nfetch_hdrs] = HeaderPair{name, value}
		c.nfetch_hdrs++
	}
}

// fetch_reserved is whether name is a field the client writes itself or that speaks
// for the connection, not the request: forwarded from a caller, it would frame the
// request a second way on a connection other requests share.
fn fetch_reserved(name string) bool {
	return match name.len {
		2 { eq_ci(name, 'te') }
		4 { eq_ci(name, 'host') }
		6 { eq_ci(name, 'expect') }
		7 { eq_ci(name, 'upgrade') }
		10 { eq_ci(name, 'connection') || eq_ci(name, 'keep-alive') }
		14 { eq_ci(name, 'content-length') }
		16 { eq_ci(name, 'proxy-connection') }
		17 { eq_ci(name, 'transfer-encoding') }
		else { false }
	}
}

// fetched is the reply in a fetch callback: err, status and body. body is valid
// until the callback returns.
pub fn (c &Context) fetched() Fetched {
	return c.reply
}

// fetched_header is the first field of the reply named name (any case).
pub fn (c &Context) fetched_header(name string) ?string {
	return reply_header(c.reply_head, name)
}

// fetch_valid is whether the request fetch asked for can go out: a known method and
// a target with no space or control byte, which would split the request line.
pub fn (c &Context) fetch_valid() bool {
	if c.fetch_method == .other {
		return false
	}
	for b in c.fetch_target {
		if b <= 0x20 || b == 0x7f {
			return false
		}
	}
	return true
}

// write_fetch appends the request fetch asked for to out: request line, Host,
// Content-Length, the added headers, the body.
pub fn (c &Context) write_fetch(mut out []u8, host string) {
	append_str(mut out, c.fetch_method.name())
	out << ` `
	append_str(mut out, if c.fetch_target.len > 0 { c.fetch_target } else { '/' })
	append_str(mut out, ' HTTP/1.1\r\nHost: ')
	append_str(mut out, host)
	m := c.fetch_method
	if c.fetch_body.len > 0 || m == .post || m == .put || m == .patch {
		append_str(mut out, '\r\nContent-Length: ')
		append_int(mut out, c.fetch_body.len)
	}
	for i in 0 .. c.nfetch_hdrs {
		append_str(mut out, '\r\n')
		append_str(mut out, c.fetch_hdrs[i].name)
		append_str(mut out, ': ')
		append_str(mut out, c.fetch_hdrs[i].value)
	}
	append_str(mut out, '\r\n\r\n')
	append_bytes(mut out, c.fetch_body)
}

// driver is this worker's instance of the driver App.driver registered as id.
pub fn (mut c Context) driver(id driver.DriverId) driver.Driver {
	return c.drivers[id.id]
}

// park answers this request later, without holding the worker: hand the returned
// ticket to this worker's driver (c.driver), which resumes it with a value through
// DriverIo.resume, or with an error through resume_err. cb(mut c, arg) then runs on
// this worker with the result in c.resumed(); after ms it runs with .timeout. As with
// after, the request is gone by then: pass what cb needs in arg. cb may park again.
// Works on HTTP/1.1 and HTTP/2. A negative ms sets no timer: the driver keeps its own
// deadlines and must resume every ticket it takes (viltrum.pg does).
pub fn (mut c Context) park(ms int, cb Resume, arg u64) driver.Ticket {
	if c.responded || c.deferred {
		$if viltrum_debug ? {
			panic('viltrum: park() on a request that already has a response')
		}
		return driver.Ticket{
			fd: -1
		}
	}
	c.parking = true
	c.deferred = true
	c.defer_cb = cb
	c.defer_arg = arg
	c.defer_ms = ms
	c.defer_token = 0
	return driver.Ticket{
		worker: c.worker
		fd:     c.fd
		gen:    c.gen
		stream: c.stream_id
		serial: c.park_serial
	}
}

// resumed is the result in a park callback: the driver's value, or why there is none.
pub fn (c &Context) resumed() driver.Resumed {
	return c.park_resumed
}

// close asks the engine to close the connection after this response. Call it
// before writing the response so the Connection header says so.
pub fn (mut c Context) close() {
	c.close_after = true
}

// set_header adds a response header. At most 16; the strings must stay valid until
// the response is written (literals and request views are fine). A header whose name
// is not a token or whose value holds CR, LF or NUL is dropped, never written.
pub fn (mut c Context) set_header(name string, value string) {
	if !valid_name(name) || !valid_value(value) {
		return
	}
	if c.nextra == c.extra.len {
		// cold: a panic would take the whole process down (recover cannot catch it)
		$if viltrum_debug ? {
			panic('viltrum: more than 16 response headers')
		}
		return
	}
	c.extra[c.nextra] = HeaderPair{
		name:  name
		value: value
	}
	c.nextra++
}

// set_trailer adds a trailer field, sent after the response body (gRPC puts its
// grpc-status there). At most 4, held to the rules of set_header. Only HTTP/2 carries
// them: an HTTP/1.1 response, a file answer's and a stream's go without.
pub fn (mut c Context) set_trailer(name string, value string) {
	if !valid_name(name) || !valid_value(value) {
		return
	}
	if c.ntrailers == c.trailers.len {
		$if viltrum_debug ? {
			panic('viltrum: more than 4 trailer fields')
		}
		return
	}
	c.trailers[c.ntrailers] = HeaderPair{
		name:  name
		value: value
	}
	c.ntrailers++
}

// write_trailers appends the trailer fields as "name: value\r\n" lines, names in
// lower case; the engine reads them.
pub fn (c &Context) write_trailers(mut out []u8) {
	for k in 0 .. c.ntrailers {
		name := c.trailers[k].name
		for i in 0 .. name.len {
			b := name[i]
			out << if b >= `A` && b <= `Z` { b + 32 } else { b }
		}
		append_str(mut out, ': ')
		append_str(mut out, c.trailers[k].value)
		append_str(mut out, '\r\n')
	}
}

@[direct_array_access]
fn valid_name(name string) bool {
	if name.len == 0 {
		return false
	}
	for k in 0 .. name.len {
		if !is_tchar(name[k]) {
			return false
		}
	}
	return true
}

// valid_value refuses CR, LF and NUL, 8 bytes at a time: a mark in a word means one
// of them is there.
@[direct_array_access]
fn valid_value(v string) bool {
	mut k := 0
	for k + 8 <= v.len {
		w := unsafe { load8(v.str + k) }
		if zero8(w ^ u64(0x0d0d0d0d0d0d0d0d)) | zero8(w ^ u64(0x0a0a0a0a0a0a0a0a)) | zero8(w) != 0 {
			return false
		}
		k += 8
	}
	for k < v.len {
		b := v[k]
		if b == `\r` || b == `\n` || b == 0 {
			return false
		}
		k++
	}
	return true
}

pub fn (c &Context) has_header(name string) bool {
	for k in 0 .. c.nextra {
		if eq_fold(c.extra[k].name, name) {
			return true
		}
	}
	return false
}

// eq_fold compares two strings ignoring ASCII case on both sides.
fn eq_fold(a string, b string) bool {
	if a.len != b.len {
		return false
	}
	for k in 0 .. a.len {
		if lower(a[k]) != lower(b[k]) {
			return false
		}
	}
	return true
}

pub fn (mut c Context) text(status int, s string) {
	c.respond(status, ct_text, s.str, s.len)
}

pub fn (mut c Context) text_int(status int, n i64) {
	unsafe {
		c.jbuf.len = 0
	}
	append_int(mut c.jbuf, n)
	c.respond(status, ct_text, c.jbuf.data, c.jbuf.len)
}

pub fn (mut c Context) json[T](status int, val T) {
	c.jbuf.len = 0

	_ = jsonenc.encode_into(mut c.jbuf, val)
	_ = c.respond(status, ct_json, c.jbuf.data, c.jbuf.len)
}

pub fn (mut c Context) bytes(status int, content_type string, data []u8) {
	c.respond(status, content_type, data.data, data.len)
}

pub fn (mut c Context) no_content(status int) {
	c.respond(status, '', nil, 0)
}

// captured_body is what a handler wrote while capture was on.
pub fn (c &Context) captured_body() []u8 {
	return view(c.jbuf, 0, c.jbuf.len)
}

// send_captured writes the captured response with body, which may be a re-encoding
// of captured_body (content_encoding names it, '' for none).
pub fn (mut c Context) send_captured(body []u8, content_encoding string) {
	c.write_response(c.status, c.cap_type, content_encoding, body.data, body.len)
}

// respond returns false when a response was already sent, or is deferred (after, fetch).
fn (mut c Context) respond(status int, content_type string, body voidptr, n int) bool {
	if c.responded || c.deferred {
		$if viltrum_debug ? {
			panic('viltrum: second response for one request')
		}
		return false
	}
	c.responded = true
	c.status = status
	if c.capture {
		c.cap_type = content_type
		if body != c.jbuf.data {
			unsafe {
				c.jbuf.len = 0
				c.jbuf.push_many(body, n)
			}
		}
		return true
	}
	c.write_response(status, content_type, '', body, n)
	return true
}

fn (mut c Context) write_response(status int, content_type string, content_encoding string, body voidptr, n int) {
	if !c.write_response_fast(status, content_type, content_encoding, body, n) {
		c.write_response_slow(status, content_type, content_encoding, body, n)
	}
}

// write_response_slow is the piece-by-piece writer, for what the fast one declines.
fn (mut c Context) write_response_slow(status int, content_type string, content_encoding string, body voidptr, n int) {
	length := if body_allowed(status) { i64(n) } else { i64(-1) }
	c.write_head(status, content_type, content_encoding, length)
	if n > 0 && body_allowed(status) && c.head.method != .head {
		unsafe { c.out.push_many(body, n) }
	}
}

// write_head writes the status line and headers; length < 0 leaves Content-Length out.
fn (mut c Context) write_head(status int, content_type string, content_encoding string, length i64) {
	write_status_line(mut c.out, status)
	if content_type.len > 0 {
		write_header(mut c.out, 'Content-Type', if valid_value(content_type) {
			content_type
		} else {
			'application/octet-stream'
		})
	}
	if content_encoding.len > 0 {
		write_header(mut c.out, 'Content-Encoding', content_encoding)
	}
	if length >= 0 {
		append_str(mut c.out, 'Content-Length: ')
		append_int(mut c.out, length)
		append_str(mut c.out, crlf)
	}
	for k in 0 .. c.nextra {
		write_header(mut c.out, c.extra[k].name, c.extra[k].value)
	}
	if c.send_date {
		c.date.write(mut c.out)
	}
	if c.server.len > 0 {
		write_header(mut c.out, 'Server', c.server)
	}
	if c.close_after {
		append_str(mut c.out, 'Connection: close\r\n')
	} else if c.head.minor == 0 {
		append_str(mut c.out, 'Connection: keep-alive\r\n')
	}
	append_str(mut c.out, crlf)
}

// write_response_fast writes what write_response does with one capacity check and
// plain copies; a push per piece was about 20 calls per response. It declines (false)
// when out lacks room or is a slice, or the status is not three digits.
@[direct_array_access]
fn (mut c Context) write_response_fast(status int, content_type string, content_encoding string, body voidptr, n int) bool {
	if status < 100 || status > 999 || c.out.flags.has(.is_slice) {
		return false
	}
	ct := if content_type.len == 0 || valid_value(content_type) {
		content_type
	} else {
		'application/octet-stream'
	}
	rs := reason(status)
	with_length := body_allowed(status)
	with_body := n > 0 && with_length && c.head.method != .head
	// every fixed piece below, counted generously
	mut need := 160 + rs.len + ct.len + content_encoding.len + c.server.len
	for k in 0 .. c.nextra {
		need += c.extra[k].name.len + c.extra[k].value.len + 4
	}
	if with_body {
		need += n
	}
	if c.out.len + need > c.out.cap {
		return false
	}
	unsafe {
		mut p := &u8(c.out.data) + c.out.len
		p = put_str(p, 'HTTP/1.1 ')
		p[0] = u8(`0` + status / 100)
		p[1] = u8(`0` + status / 10 % 10)
		p[2] = u8(`0` + status % 10)
		p[3] = ` `
		p = put_str(p + 4, rs)
		p = put_str(p, crlf)
		if ct.len > 0 {
			p = put_str(p, 'Content-Type: ')
			p = put_str(p, ct)
			p = put_str(p, crlf)
		}
		if content_encoding.len > 0 {
			p = put_str(p, 'Content-Encoding: ')
			p = put_str(p, content_encoding)
			p = put_str(p, crlf)
		}
		if with_length {
			p = put_str(p, 'Content-Length: ')
			p = put_uint(p, u64(n))
			p = put_str(p, crlf)
		}
		for k in 0 .. c.nextra {
			p = put_str(p, c.extra[k].name)
			p = put_str(p, ': ')
			p = put_str(p, c.extra[k].value)
			p = put_str(p, crlf)
		}
		if c.send_date {
			p = put_str(p, 'Date: ')
			C.memcpy(p, c.date.text_now(), 29)
			p = put_str(p + 29, crlf)
		}
		if c.server.len > 0 {
			p = put_str(p, 'Server: ')
			p = put_str(p, c.server)
			p = put_str(p, crlf)
		}
		if c.close_after {
			p = put_str(p, 'Connection: close\r\n')
		} else if c.head.minor == 0 {
			p = put_str(p, 'Connection: keep-alive\r\n')
		}
		p = put_str(p, crlf)
		if with_body {
			C.memcpy(p, body, n)
			p += n
		}
		c.out.len = int(p - &u8(c.out.data))
	}
	return true
}

// put_str copies s to p and returns the byte after it.
@[inline; unsafe]
fn put_str(p &u8, s string) &u8 {
	unsafe {
		C.memcpy(p, s.str, s.len)
		return p + s.len
	}
}

// put_uint writes n in decimal at p and returns the byte after it.
@[inline; unsafe]
fn put_uint(p &u8, n u64) &u8 {
	mut tmp := [20]u8{}
	mut i := 20
	mut v := n
	for {
		i--
		tmp[i] = u8(`0` + v % 10)
		v /= 10
		if v == 0 {
			break
		}
	}
	unsafe {
		C.memcpy(p, &tmp[i], 20 - i)
		return p + (20 - i)
	}
}
