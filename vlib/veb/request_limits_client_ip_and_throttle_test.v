module veb

import io
import net
import net.http
import strings
import compress.gzip
import time

fn test_request_head_byte_limit_maps_to_431() {
	assert request_read_error_response(http.RequestHeaderLimitError{}).status_code == 431
}

struct BodyFragmentReader {
	bytes       []u8
	step        int = 2
	zero_at_end bool
mut:
	pos                    int
	max_read_buffer_length int
}

fn (mut source BodyFragmentReader) read(mut buf []u8) !int {
	if buf.len > source.max_read_buffer_length {
		source.max_read_buffer_length = buf.len
	}
	if source.pos == source.bytes.len {
		if source.zero_at_end { return 0 }
		return io.Eof{}
	}
	mut count := source.step
	if count > buf.len { count = buf.len }
	if count > source.bytes.len - source.pos { count = source.bytes.len - source.pos }
	for i in 0 .. count { buf[i] = source.bytes[source.pos + i] }
	source.pos += count
	return count
}

fn parse_limited_body(framing string, body string, limit int, zero_at_end bool) !string {
	mut source := BodyFragmentReader{
		bytes:       ('PUT /upload HTTP/1.1\r\nHost: localhost\r\n' + framing + '\r\n\r\n' + body).bytes()
		zero_at_end: zero_at_end
	}
	mut reader := io.new_buffered_reader(reader: source, cap: 7)
	return read_request_from_buffered_reader(mut reader, limit)!.data
}

fn test_content_length_requires_complete_decimal_and_int_range() {
	for value in ['', '-1', '+1', '1x', '0x10', '1, 1', '9223372036854775808', '18446744073709551616'] {
		if _ := parse_limited_body('Content-Length: ' + value, '', 3, false) {
			assert false, 'accepted invalid Content-Length ' + value
		} else {
			assert request_read_error_response(err).status_code == 400
		}
	}
	assert parse_request_content_length('0003')! == 3
	assert parse_request_content_length(max_int.str())! == max_int
}

fn test_request_body_reads_use_a_bounded_temporary_buffer() {
	body_text := 'abcde'.repeat(request_body_read_buffer_size)
	mut source := BodyFragmentReader{
		bytes: body_text.bytes()
		step:  request_body_read_buffer_size / 2
	}
	mut body := strings.new_builder(0)
	mut read_buffer := []u8{}
	read_request_body_bytes(mut source, body_text.len, mut body, mut read_buffer)!
	assert body.str() == body_text
	assert source.max_read_buffer_length <= request_body_read_buffer_size

	mut incomplete_source := BodyFragmentReader{
		bytes: 'short'.bytes()
		step:  2
	}
	mut incomplete_body := strings.new_builder(0)
	mut incomplete_buffer := []u8{}
	read_request_body_bytes(mut incomplete_source, 1024 * 1024, mut incomplete_body,
		mut incomplete_buffer) or {
		assert err.msg() == 'unexpected end of request body'
		assert incomplete_source.max_read_buffer_length == request_body_read_buffer_size
		assert incomplete_body.len == 0
		return
	}
	assert false, 'accepted a truncated body'
}

fn test_content_length_limit_before_body_read_and_exact_fragmented_boundary() {
	assert parse_limited_body('Content-Length: 3', 'abc', 3, false)! == 'abc'
	assert parse_limited_body('Content-Length: 3', 'abc', 0, false)! == 'abc'
	if _ := parse_limited_body('Content-Length: 4', '', 3, false) {
		assert false
	} else {
		assert err is RequestBodyLimitError
		assert request_read_error_response(err).status_code == 413
		assert (request_read_error_response(err).header.get(.connection) or { '' }) == 'close'
	}
}

fn test_chunked_body_cumulative_limit_and_fragmented_trailers() {
	chunks := '2;tag=ok\r\nab\r\n1\r\nc\r\n0\r\nX-Test: yes\r\n\r\n'
	assert parse_limited_body('Transfer-Encoding: chunked', chunks, 3, false)! == 'abc'
	assert parse_limited_body('Transfer-Encoding: chunked', chunks, 0, false)! == 'abc'
	if _ := parse_limited_body('Transfer-Encoding: chunked', '2\r\nab\r\n2\r\n', 3, false) {
		assert false
	} else {
		assert err is RequestBodyLimitError
		assert request_read_error_response(err).status_code == 413
	}
}

fn test_chunk_size_rejects_prefixes_junk_and_overflow() {
	for value in ['+1', '-1', '1x', '0x1', '10000000000000000', '8000000000000000'] {
		if _ := parse_limited_body('Transfer-Encoding: chunked', value + '\r\n', 0, false) {
			assert false, 'accepted invalid chunk ' + value
		} else {
			assert request_read_error_response(err).status_code == 400
		}
	}
}

fn test_truncated_and_zero_progress_body_read_returns_error() {
	for zero_at_end in [false, true] {
		for fixture in ['Content-Length: 3\n:a', 'Transfer-Encoding: chunked\n:2\r\na',
			'Transfer-Encoding: chunked\n:1\r\na\r', 'Transfer-Encoding: chunked\n:1\r\naXX'] {
			parts := fixture.split('\n:')
			if _ := parse_limited_body(parts[0], parts[1], 3, zero_at_end) {
				assert false, 'accepted truncated/malformed body'
			} else {
				assert request_read_error_response(err).status_code == 400
			}
		}
	}
}

fn test_unsupported_transfer_encoding_is_rejected() {
	for framing in [
		'Transfer-Encoding: gzip',
		'Transfer-Encoding: identity',
		'Transfer-Encoding: chunked, gzip',
		'Transfer-Encoding: gzip, chunked',
		'Transfer-Encoding: chunked\r\nTransfer-Encoding: chunked',
		'Transfer-Encoding: ',
	] {
		if _ := parse_limited_body(framing, 'a', 0, false) {
			assert false, 'accepted unsupported transfer encoding: ${framing}'
		} else {
			assert request_read_error_response(err).status_code == 400
		}
	}
	assert parse_limited_body('Transfer-Encoding: CHUNKED', '1\r\na\r\n0\r\n\r\n', 0, false)! == 'a'
}

fn test_conflicting_lengths_cannot_hide_an_oversized_body() {
	for framing in ['Content-Length: 1\r\nContent-Length: 4', 'Content-Length: 1\r\nContent-Length: 4x',
		'Content-Length: 1\r\nTransfer-Encoding: chunked', 'Content-Length: 1\r\nTransfer-Encoding: gzip',
		'Content-Length: 1\r\nTransfer-Encoding: gzip\r\nTransfer-Encoding: chunked',
		'Transfer-Encoding: gzip\r\nContent-Length: 0',
		'Transfer-Encoding: gzip\r\nTransfer-Encoding: chunked\r\nContent-Length: 1'] {
		if _ := parse_limited_body(framing, 'a', 3, false) {
			assert false, 'accepted ambiguous request framing'
		} else {
			assert request_read_error_response(err).status_code == 400
		}
	}
	assert parse_limited_body('Content-Length: 3\r\nContent-Length: 3', 'abc', 3, false)! == 'abc'
}

// Reject oversized bodies with 413 before calling the handler.
struct LimitBodyApp {
	Middleware[LimitBodyContext]
}

struct LimitBodyContext {
	Context
}

@['/upload'; post]
fn (app &LimitBodyApp) upload(mut ctx LimitBodyContext) Result {
	return ctx.text('stored ${ctx.req.data.len} bytes')
}

@['/ping'; post]
fn (app &LimitBodyApp) ping(mut ctx LimitBodyContext) Result {
	return ctx.text('pong')
}

// limited_request posts one body through an app whose `/upload` route allows
// ten bytes.
fn limited_request(url string, body string) &Context {
	return request_with_limit(10, url, body)
}

// request_with_limit posts one body through an app whose `/upload` route allows
// `max_bytes` bytes.
fn request_with_limit(max_bytes int, url string, body string) &Context {
	mut app := LimitBodyApp{}
	app.route_use('/upload', body_limit[LimitBodyContext](max_bytes))
	return render_request[LimitBodyApp, LimitBodyContext](mut app, http.Request{
		method: .post
		url:    url
		data:   body
		header: http.new_header_from_map({
			http.CommonHeader.host:           'localhost'
			http.CommonHeader.content_type:   'text/plain'
			http.CommonHeader.content_length: '${body.len}'
		})
	}) or { panic(err) }
}

fn test_a_body_within_the_limit_reaches_the_handler() {
	ctx := limited_request('/upload', '12345')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'stored 5 bytes'
}

fn test_a_body_at_exactly_the_limit_reaches_the_handler() {
	ctx := limited_request('/upload', '1234567890')
	assert ctx.res.status_code == int(http.Status.ok)
}

fn test_a_body_past_the_limit_is_refused_with_413() {
	ctx := limited_request('/upload', '12345678901')
	assert ctx.res.status_code == int(http.Status.request_entity_too_large)
	assert ctx.res.body.contains('exceeds the limit of 10 bytes')
}

fn test_a_route_without_the_limit_is_unaffected() {
	// The same oversized body on an unprotected route answers normally: the
	// limit is per route, not global.
	ctx := limited_request('/ping', '12345678901')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'pong'
}

fn test_a_limit_of_zero_refuses_any_non_empty_body() {
	empty := request_with_limit(0, '/upload', '')
	assert empty.res.status_code == int(http.Status.ok)
	assert empty.res.body == 'stored 0 bytes'
	one_byte := request_with_limit(0, '/upload', '1')
	assert one_byte.res.status_code == int(http.Status.request_entity_too_large)
	assert one_byte.res.body == 'request body of 1 bytes exceeds the limit of 0 bytes'
}

fn test_http1_request_head_byte_limit_maps_to_431() {
	assert request_head_error_response(http.RequestHeaderLimitError{}).bytestr() == http_431_response.bytestr()
	assert request_head_error_response(http.HeaderLimitError{}).bytestr() == http_431_response.bytestr()
}

fn test_malformed_request_line_maps_to_400_with_body() {
	// An empty request target or a doubled space before the HTTP version is a
	// client error, so the raw response is a framed 400, never an empty 500.
	// See https://github.com/vlang/v/issues/32333.
	for head in ['GET  HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n',
		'GET /  HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n'] {
		http.parse_request_head_str(head) or {
			resp := http.parse_response(request_head_error_response(err).bytestr()) or {
				panic(err)
			}
			assert resp.status_code == int(http.Status.bad_request)
			assert resp.body == '400 Bad Request'
			assert resp.header.get(.content_length) or { '' } == resp.body.len.str()
			assert resp.header.get(.connection) or { '' } == 'close'
			continue
		}
		assert false, 'accepted malformed request head: ' + head
	}
}

fn test_listening_process_ids_from_lsof_output() {
	assert listening_process_ids_from_lsof_output('42\n123\n') == [42, 123]
	assert listening_process_ids_from_lsof_output('42\ninvalid\n0\n-1\n') == [42]
}

// `Context.ip()` trusts only the peers it is told to trust.
//
// Every one of `CF-Connecting-IP`, `X-Forwarded-For` and `X-Real-Ip` is set by
// the client, so believing any of them by default hands any client the pen for
// `ip()`. Before this change `ip()` preferred all three over the socket peer.
// An app opts in by holding a `trusted_proxies` field, which the framework
// copies into every request context; the default stays the socket peer.
struct IpApp {
	trusted_proxies []string
}

struct IpContext {
	Context
}

@['/who']
fn (app &IpApp) who(mut ctx IpContext) Result {
	return ctx.text(ctx.ip())
}

// ip_request renders one spoofed `X-Forwarded-For` through the dispatcher.
fn ip_request(spoofed string) string {
	mut app := IpApp{}
	mut header := http.new_header_from_map({
		http.CommonHeader.host: 'localhost'
	})
	if spoofed != '' {
		header.set(.x_forwarded_for, spoofed)
	}
	ctx := render_request[IpApp, IpContext](mut app, http.Request{
		method: .get
		url:    '/who'
		header: header
	}) or { panic(err) }
	return ctx.res.body
}

fn test_a_forwarding_header_is_ignored_without_a_trusted_peer() {
	// The app declares an (empty) `trusted_proxies` list and `render_request` has
	// no socket, so the peer is empty and untrusted, and the spoofed header must
	// not reach the handler. With the old `ip()` this returned the spoof verbatim.
	assert ip_request('1.2.3.4') != '1.2.3.4'
}

fn test_the_app_list_reaches_the_request_context() {
	// The wiring half of the change: the framework copies the app's list, so a
	// proxy the app knows is trusted the next request after this one.
	mut app := IpApp{
		trusted_proxies: ['10.0.0.1']
	}
	ctx := render_request[IpApp, IpContext](mut app, http.Request{
		method: .get
		url:    '/who'
	}) or { panic(err) }
	assert ctx.trusted_proxies == ['10.0.0.1']
}

fn test_an_untrusted_peer_keeps_its_own_address() {
	// 203.0.113.7 is not trusted, so its X-Forwarded-For is a client claim and
	// the peer wins.
	assert resolved_client_ip('203.0.113.7', '198.51.100.9', ['10.0.0.1']) == '203.0.113.7'
}

fn test_a_trusted_peer_reveals_the_client_behind_it() {
	// 10.0.0.1 is our proxy and it says the client is 198.51.100.9.
	assert resolved_client_ip('10.0.0.1', '198.51.100.9', ['10.0.0.1']) == '198.51.100.9'
}

fn test_a_chain_skips_proxies_we_trust() {
	// Each proxy appends its peer: walk back from our proxy to the nearest
	// address it cannot vouch for.
	assert resolved_client_ip('10.0.0.2', '198.51.100.9, 10.0.0.1', ['10.0.0.1', '10.0.0.2']) == '198.51.100.9'
}

fn test_a_chain_of_only_trusted_proxies_answers_the_left_most() {
	// The client is behind proxies only; there is no untrusted address, so the
	// left-most entry is the best answer there is.
	assert resolved_client_ip('10.0.0.2', '10.0.0.1, 10.0.0.2', ['10.0.0.1', '10.0.0.2']) == '10.0.0.1'
}

fn test_an_empty_peer_is_never_trusted() {
	// No socket address is available in this path (for example a test render),
	// and an empty peer must not unlock the forwarding headers.
	assert resolved_client_ip('', '198.51.100.9', ['']) == ''
}

fn test_an_attacker_prefix_cannot_select_the_client_address() {
	assert resolved_client_ip('10.0.0.2', '203.0.113.66, 198.51.100.9', ['10.0.0.2']) == '198.51.100.9'
	assert resolved_client_ip('10.0.0.2', '203.0.113.66, 198.51.100.9, 10.0.0.1', [
		'10.0.0.1',
		'10.0.0.2',
	]) == '198.51.100.9'
}

fn test_the_chain_stops_before_a_trusted_address_in_an_untrusted_prefix() {
	assert resolved_client_ip('10.0.0.2', '10.0.0.1, 203.0.113.66, 198.51.100.9', [
		'10.0.0.1',
		'10.0.0.2',
	]) == '198.51.100.9'
}

fn test_empty_or_malformed_entries_do_not_cross_the_trust_boundary() {
	for invalid in ['', ' ', 'unknown', '999.1.2.3', '198.51.100.9:80', '[2001:db8::1]',
		'2001:db8::not-an-ip'] {
		assert resolved_client_ip('10.0.0.2', invalid, ['10.0.0.2']) == '10.0.0.2'
		assert resolved_client_ip('10.0.0.2', '203.0.113.66, ${invalid}, 10.0.0.1', [
			'10.0.0.1',
			'10.0.0.2',
		]) == '10.0.0.1'
	}
	// Unverified data to the left of the boundary is never examined.
	assert resolved_client_ip('10.0.0.2', 'unknown, 198.51.100.9', ['10.0.0.2']) == '198.51.100.9'
}

fn test_ipv6_and_mixed_family_trusted_hops() {
	assert resolved_client_ip('2001:db8::2', '203.0.113.66, 2001:db8::9, 10.0.0.1', [
		'2001:0db8:0:0:0:0:0:2',
		'10.0.0.1',
	]) == '2001:db8::9'
	assert resolved_client_ip('10.0.0.2', '203.0.113.66, 198.51.100.9, 2001:0db8::1', [
		'10.0.0.2',
		'2001:db8::1',
	]) == '198.51.100.9'
	assert resolved_client_ip('2001:db8::2', '2001:0db8::1', [
		'2001:db8::1',
		'2001:db8::2',
	]) == '2001:db8::1'
}

// socket_client_ip exercises Context.ip with a real loopback socket peer.
fn socket_client_ip(header http.Header, trusted_proxies []string) string {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0') or { panic(err) }
	defer {
		listener.close() or {}
	}
	address := listener.addr() or { panic(err) }
	mut client := net.dial_tcp(address.str()) or { panic(err) }
	defer {
		client.close() or {}
	}
	mut conn := listener.accept() or { panic(err) }
	defer {
		conn.close() or {}
	}
	ctx := Context{
		conn:            conn
		trusted_proxies: trusted_proxies
		req:             http.Request{
			header: header
		}
	}
	return ctx.ip()
}

fn test_context_ip_combines_duplicate_forwarded_fields_in_order() {
	mut header := http.new_header()
	header.add(.x_forwarded_for, '203.0.113.66')
	header.add_custom('x-forwarded-for', '198.51.100.9, 10.0.0.1') or { panic(err) }
	assert socket_client_ip(header, ['127.0.0.1', '10.0.0.1']) == '198.51.100.9'
}

fn test_single_address_headers_cannot_override_the_forwarded_boundary() {
	mut header := http.new_header()
	header.set_custom('CF-Connecting-IP', '203.0.113.66') or { panic(err) }
	header.set_custom('X-Real-Ip', '203.0.113.67') or { panic(err) }
	header.set(.x_forwarded_for, '203.0.113.68, 198.51.100.9')
	assert socket_client_ip(header, ['127.0.0.1']) == '198.51.100.9'
	for invalid in ['', 'unknown', '203.0.113.68, , 10.0.0.1'] {
		header.set(.x_forwarded_for, invalid)
		expected := if invalid.ends_with('10.0.0.1') { '10.0.0.1' } else { '127.0.0.1' }
		assert socket_client_ip(header, ['127.0.0.1', '10.0.0.1']) == expected
	}
}

fn test_untrusted_socket_peers_ignore_all_forwarding_headers() {
	mut header := http.new_header()
	header.set(.x_forwarded_for, '198.51.100.9')
	header.set_custom('CF-Connecting-IP', '203.0.113.66') or { panic(err) }
	header.set_custom('X-Real-Ip', '203.0.113.67') or { panic(err) }
	assert socket_client_ip(header, []) == '127.0.0.1'
	assert socket_client_ip(header, ['10.0.0.1']) == '127.0.0.1'
}

fn test_single_address_headers_require_valid_ip_literals() {
	for name in ['CF-Connecting-IP', 'X-Real-Ip'] {
		mut header := http.new_header()
		header.set_custom(name, ' 198.51.100.9 ') or { panic(err) }
		assert socket_client_ip(header, ['127.0.0.1']) == '198.51.100.9'
		header.set_custom(name, '2001:0db8::9') or { panic(err) }
		assert socket_client_ip(header, ['127.0.0.1']) == '2001:db8::9'
		for invalid in ['unknown', '198.51.100.9, 203.0.113.66'] {
			header.set_custom(name, invalid) or { panic(err) }
			assert socket_client_ip(header, ['127.0.0.1']) == '127.0.0.1'
		}
	}
}

// The throttle caps concurrent handlers and queues the rest.
//
// A rate limiter caps how often clients may arrive; a throttle caps how many
// may be inside at once. Without one, slow handlers park every worker thread
// on a single batch of requests. The store tests below drive explicit
// timestamps and thread rendezvous instead of sleeping through timeouts,
// except where a timeout is the behaviour under test.

struct ThrottleApp {
	Middleware[ThrottleContext]
}

struct ThrottleContext {
	Context
}

@['/work']
fn (app &ThrottleApp) work(mut ctx ThrottleContext) Result {
	return ctx.text('done')
}

@['/compressed']
fn (app &ThrottleApp) compressed(mut ctx ThrottleContext) Result {
	return ctx.text('compressible content '.repeat(100))
}

fn blocking_acquire(mut store ThrottleStore) u64 {
	return store.acquire(throttle_now_ms(), 5000)
}

fn throttle_waiter_is_queued(mut store ThrottleStore) bool {
	wait := time.new_stopwatch()
	for wait.elapsed() < 2 * time.second {
		store.mu.lock()
		waiting := store.wait
		store.mu.unlock()
		if waiting == 1 {
			return true
		}
		time.sleep(time.millisecond)
	}
	return false
}

fn throttle_render(mut app ThrottleApp, method http.Method, url string, header http.Header) &Context {
	return render_request[ThrottleApp, ThrottleContext](mut app, http.Request{
		method: method
		url:    url
		header: header
	}) or { panic(err) }
}

fn throttle_get(mut app ThrottleApp, url string) &Context {
	return throttle_render(mut app, .get, url, http.Header{})
}

// refuse_unauthorized stands in for an auth middleware: it answers 401 and
// stops the chain, so neither the handler nor any after-middleware runs.
fn refuse_unauthorized(mut ctx ThrottleContext) bool {
	if (ctx.req.header.get(.authorization) or { '' }) == '' {
		ctx.res.set_status(.unauthorized)
		ctx.text('unauthorized')
		return false
	}
	return true
}

// register_throttle builds and registers a throttle the way an app's setup
// function does: the `Throttle` is a local that is gone before the first
// request arrives, so the middleware must not point at it.
fn register_throttle(mut app ThrottleApp) {
	th := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0, wait_timeout: 0)
	app.use(th.acquire())
}

// overwrite_stack reuses the stack that `register_throttle` left behind.
fn overwrite_stack() u64 {
	mut words := [64]u64{}
	for i in 0 .. words.len {
		words[i] = u64(0xdeadbeefdeadbeef)
	}
	return words[7]
}

fn test_throttle_passes_below_capacity() {
	mut store := new_throttle_store(2, 2, time.minute)
	assert store.acquire(0, 0) != 0
	assert store.acquire(0, 0) != 0
}

fn test_throttle_refuses_past_capacity_without_waiting() {
	mut store := new_throttle_store(1, 5, time.minute)
	assert store.acquire(0, 0) != 0
	// A zero wait never polls: full means refused, immediately.
	assert store.acquire(0, 0) == 0
}

fn test_a_cap_below_one_still_admits_one_request() {
	mut store := new_throttle_store(0, 0, time.minute)
	assert store.acquire(0, 0) != 0
	assert store.acquire(0, 0) == 0
}

fn test_release_frees_a_slot() {
	mut store := new_throttle_store(1, 5, time.minute)
	slot := store.acquire(0, 0)
	assert slot != 0
	assert store.acquire(0, 0) == 0
	store.release(slot)
	assert store.acquire(0, 0) != 0
}

fn test_release_of_an_unknown_slot_is_a_noop() {
	// Releasing twice, or releasing garbage, must never free another
	// request's slot: the table only deletes the exact id.
	mut store := new_throttle_store(1, 5, time.minute)
	slot := store.acquire(0, 0)
	store.release(999999)
	assert store.acquire(0, 0) == 0
	store.release(slot)
	store.release(slot)
	assert store.acquire(0, 0) != 0
}

fn test_expired_slots_are_swept() {
	mut store := new_throttle_store(1, 5, 50 * time.millisecond)
	assert store.acquire(0, 0) != 0
	assert store.acquire(0, 0) == 0
	// Past the 50ms lease the slot is gone whether or not anyone released it.
	assert store.acquire(200, 0) != 0
}

fn test_a_zero_lease_never_expires() {
	// No backlog, so the second acquire is refused at once rather than
	// waiting out a deadline on the explicit clock.
	mut store := new_throttle_store(1, 0, 0)
	assert store.acquire(0, 0) != 0
	assert store.acquire(1_000_000, 0) == 0
}

fn test_a_waiting_request_gets_a_released_slot() {
	mut store := new_throttle_store(1, 5, time.minute)
	slot := store.acquire(throttle_now_ms(), 0)
	assert slot != 0
	mut waiter_store := store
	waiter := spawn blocking_acquire(mut waiter_store)
	queued := throttle_waiter_is_queued(mut store)
	store.release(slot)
	acquired := waiter.wait()
	assert queued, 'the request never queued'
	assert acquired != 0, 'the waiting request did not get the released slot'
}

fn test_waiting_past_the_backlog_is_refused() {
	mut store := new_throttle_store(1, 1, time.minute)
	slot := store.acquire(throttle_now_ms(), 0)
	assert slot != 0
	mut waiter_store := store
	waiter := spawn blocking_acquire(mut waiter_store)
	queued := throttle_waiter_is_queued(mut store)
	// Give the second request time to queue so this exercises the backlog cap.
	wait := time.new_stopwatch()
	rejected := store.acquire(throttle_now_ms(), 2000) == 0
	elapsed := wait.elapsed()
	store.release(slot)
	acquired := waiter.wait()
	assert queued, 'the first request never filled the backlog'
	assert rejected, 'the second request was admitted over capacity'
	assert elapsed < time.second, 'the second request waited with a full backlog'
	assert acquired != 0, 'the first request did not get the released slot'
}

fn test_retry_after_is_whole_seconds() {
	assert retry_after_seconds(30_000) == 30
	assert retry_after_seconds(1500) == 2
	assert retry_after_seconds(300) == 1
	assert retry_after_seconds(0) == 1
}

fn test_throttle_middleware_passes_and_releases() {
	th := throttle[ThrottleContext](max_concurrent: 2, max_waiting: 2)
	mut app := ThrottleApp{}
	app.use(th.acquire())
	ctx := throttle_get(mut app, '/work')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'done'
	// veb freed the slot when the request finished.
	assert th.store.slots.len == 0
}

fn test_throttle_middleware_refuses_a_full_server() {
	th := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0)
	mut app := ThrottleApp{}
	app.use(th.acquire())
	// Occupy the only slot directly, so the render below meets a full server
	// without any threads.
	slot := th.store.acquire(throttle_now_ms(), 0)
	assert slot != 0
	ctx := throttle_get(mut app, '/work')
	assert ctx.res.status_code == int(http.Status.service_unavailable)
	assert ctx.res.body == '503 Service Unavailable'
	// Retry-After counts seconds: the default 30s wait, not 30000.
	assert (ctx.res.header.get(.retry_after) or { '' }) == '30'
	th.store.release(slot)
}

fn test_retry_after_rounds_a_short_wait_up_to_one_second() {
	th := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0, wait_timeout: 0)
	mut app := ThrottleApp{}
	app.use(th.acquire())
	slot := th.store.acquire(throttle_now_ms(), 0)
	ctx := throttle_get(mut app, '/work')
	assert ctx.res.status_code == int(http.Status.service_unavailable)
	assert (ctx.res.header.get(.retry_after) or { '' }) == '1'
	th.store.release(slot)
}

fn test_a_404_frees_its_slot() {
	// No after-middleware runs for a path nothing claims, so a slot freed only
	// there would leak: one per scanner request for /wp-admin or /.env.
	th := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0, wait_timeout: 0)
	mut app := ThrottleApp{}
	app.use(th.acquire())
	for path in ['/wp-admin', '/.env'] {
		ctx := throttle_get(mut app, path)
		assert ctx.res.status_code == int(http.Status.not_found)
		assert th.store.slots.len == 0
	}
	assert throttle_get(mut app, '/work').res.status_code == int(http.Status.ok)
}

fn test_a_request_a_later_middleware_refuses_frees_its_slot() {
	th := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0, wait_timeout: 0)
	mut app := ThrottleApp{}
	app.use(th.acquire())
	app.use(handler: refuse_unauthorized)
	for _ in 0 .. 2 {
		ctx := throttle_get(mut app, '/work')
		assert ctx.res.status_code == int(http.Status.unauthorized)
		assert th.store.slots.len == 0
	}
	ctx := throttle_render(mut app, .get, '/work', http.new_header(
		key:   .authorization
		value: 'Bearer x'
	))
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'done'
}

fn test_a_request_a_route_middleware_refuses_frees_its_slot() {
	th := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0, wait_timeout: 0)
	mut app := ThrottleApp{}
	app.use(th.acquire())
	app.route_use('/work', handler: refuse_unauthorized)
	for _ in 0 .. 2 {
		ctx := throttle_get(mut app, '/work')
		assert ctx.res.status_code == int(http.Status.unauthorized)
		assert th.store.slots.len == 0
	}
}

fn test_a_cors_preflight_frees_its_slot() {
	th := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0, wait_timeout: 0)
	mut app := ThrottleApp{}
	app.use(th.acquire())
	app.use(cors[ThrottleContext](origins: ['*'], allowed_methods: [.get, .options]))
	for _ in 0 .. 2 {
		ctx := throttle_render(mut app, .options, '/work', http.new_header(
			key:   .origin
			value: 'http://example.com'
		))
		assert ctx.res.status_code == int(http.Status.ok)
		assert th.store.slots.len == 0
	}
	assert throttle_get(mut app, '/work').res.status_code == int(http.Status.ok)
}

fn test_a_compressed_response_frees_its_slot() {
	// encode_gzip returns false once it compresses, which stops the
	// after-middleware chain behind it.
	th := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0, wait_timeout: 0)
	mut app := ThrottleApp{}
	app.use(encode_gzip[ThrottleContext]())
	app.use(th.acquire())
	for _ in 0 .. 3 {
		ctx := throttle_render(mut app, .get, '/compressed', http.new_header(
			key:   .accept_encoding
			value: 'gzip'
		))
		assert ctx.res.status_code == int(http.Status.ok)
		assert (ctx.res.header.get(.content_encoding) or { '' }) == 'gzip'
		body := gzip.decompress(ctx.res.body.bytes()) or { panic(err) }
		assert body.bytestr() == 'compressible content '.repeat(100)
		assert th.store.slots.len == 0
	}
}

fn test_two_throttles_on_one_request_each_free_their_own_slot() {
	global := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0, wait_timeout: 0)
	route := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0, wait_timeout: 0)
	mut app := ThrottleApp{}
	app.use(global.acquire())
	app.route_use('/work', route.acquire())
	for _ in 0 .. 3 {
		ctx := throttle_get(mut app, '/work')
		assert ctx.res.status_code == int(http.Status.ok)
		assert global.store.slots.len == 0
		assert route.store.slots.len == 0
	}
}

fn test_a_throttle_registered_in_a_helper_keeps_working() {
	mut app := ThrottleApp{}
	register_throttle(mut app)
	assert overwrite_stack() != 0
	for _ in 0 .. 3 {
		ctx := throttle_get(mut app, '/work')
		assert ctx.res.status_code == int(http.Status.ok)
		assert ctx.res.body == 'done'
	}
}

// the rate limiter passes bursts and refuses floods.
//
// A token bucket per client key refills at the configured rate up to the
// burst size. The bucket math is pure (explicit millisecond timestamps, no
// threads), and the middleware is driven through `render_request`, where every
// request shares one store on the app. Without a limit, one client can spend
// the whole server; the first test below is that client.

struct LimitApp {
	Middleware[LimitContext]
}

struct LimitContext {
	Context
}

@['/api']
fn (app &LimitApp) api(mut ctx LimitContext) Result {
	return ctx.text('data')
}

// limit_request renders one GET through an app whose limiter was registered
// once, so all renders share the same buckets.
fn limit_request(mut app LimitApp, url string) &Context {
	return render_request[LimitApp, LimitContext](mut app, http.Request{
		method: .get
		url:    url
	}) or { panic(err) }
}

fn test_a_burst_of_requests_passes() {
	mut app := LimitApp{}
	app.use(rate_limit[LimitContext](requests_per_second: 1, burst: 3))
	for _ in 0 .. 3 {
		ctx := limit_request(mut app, '/api')
		assert ctx.res.status_code == int(http.Status.ok)
		assert ctx.res.body == 'data'
	}
}

fn test_the_request_past_the_burst_is_refused_with_retry_after() {
	mut app := LimitApp{}
	app.use(rate_limit[LimitContext](requests_per_second: 1, burst: 2))
	limit_request(mut app, '/api')
	limit_request(mut app, '/api')
	// All renders here share the test second, far below one token of refill.
	ctx := limit_request(mut app, '/api')
	assert ctx.res.status_code == int(http.Status.too_many_requests)
	assert ctx.res.body == '429 Too Many Requests'
	retry_after := ctx.res.header.get_custom('Retry-After') or {
		assert false, 'a refused request must carry Retry-After'
		return
	}
	assert retry_after.int() >= 1
}

fn test_a_custom_message_reaches_the_refused_client() {
	mut app := LimitApp{}
	app.use(rate_limit[LimitContext](
		requests_per_second: 1
		burst:               1
		message:             'slow down'
	))
	limit_request(mut app, '/api')
	ctx := limit_request(mut app, '/api')
	assert ctx.res.status_code == int(http.Status.too_many_requests)
	assert ctx.res.body == 'slow down'
}

fn test_closed_capacity_uses_the_configured_response_and_retry_header() {
	mut app := LimitApp{}
	app.use(rate_limit[LimitContext](max_keys: 0, message: 'no client slots'))
	ctx := limit_request(mut app, '/api')
	assert ctx.res.status_code == int(http.Status.too_many_requests)
	assert ctx.res.body == 'no client slots'
	retry_after := ctx.res.header.get_custom('Retry-After') or {
		assert false, 'a full store must carry Retry-After'
		return
	}
	assert retry_after == '60'
}

fn test_buckets_refill_with_time() {
	mut store := new_rate_limit_store()
	options := RateLimitOptions{
		requests_per_second: 1
		burst:               1
	}
	allowed, _ := store.allow('client', 0, options)
	assert allowed
	allowed_again, retry_after := store.allow('client', 100, options)
	assert !allowed_again
	assert retry_after >= 1
	// A second later the bucket holds a whole token again.
	allowed_later, _ := store.allow('client', 1100, options)
	assert allowed_later
}

fn test_buckets_are_per_key() {
	mut store := new_rate_limit_store()
	options := RateLimitOptions{
		requests_per_second: 1
		burst:               1
	}
	allowed, _ := store.allow('first', 0, options)
	assert allowed
	_, _ = store.allow('first', 0, options)
	// `second` has its own full bucket: one's flood is not the other's.
	allowed_second, _ := store.allow('second', 0, options)
	assert allowed_second
	denied_first, _ := store.allow('first', 0, options)
	assert !denied_first
}

fn test_idle_keys_are_swept_past_the_cap() {
	mut store := new_rate_limit_store()
	options := RateLimitOptions{
		requests_per_second: 1
		burst:               1
		max_keys:            2
		idle_timeout:        time.minute
	}
	_, _ = store.allow('old', 0, options)
	_, _ = store.allow('recent', 59000, options)
	// Three keys with a cap of two sweeps the idle one; `recent` was touched
	// a second before `now` and survives, while `old` has been idle longer
	// than the minute timeout.
	_, _ = store.allow('new', 60001, options)
	assert 'old' !in store.buckets
	assert 'recent' in store.buckets
	assert 'new' in store.buckets
}

fn test_active_clients_cannot_grow_the_table_past_the_cap() {
	mut store := new_rate_limit_store()
	options := RateLimitOptions{
		requests_per_second: 1
		burst:               1
		max_keys:            2
		idle_timeout:        time.minute
	}
	for i in 0 .. 20 {
		allowed, retry_after := store.allow('client-${i}', 0, options)
		assert allowed == (i < options.max_keys)
		if i >= options.max_keys {
			assert retry_after == 61
		}
		assert store.buckets.len <= options.max_keys
	}
	// Refusing new clients must not evict a depleted bucket or reset its burst.
	allowed, retry_after := store.allow('client-0', 0, options)
	assert !allowed
	assert retry_after >= 1
	assert store.buckets['client-0'].tokens == 0
	assert store.buckets.len == options.max_keys
	refilled, _ := store.allow('client-0', 1000, options)
	assert refilled
	assert store.buckets.len == options.max_keys
}

fn test_full_table_retries_when_the_earliest_bucket_can_expire() {
	mut store := new_rate_limit_store()
	options := RateLimitOptions{
		requests_per_second: 1
		burst:               1
		max_keys:            2
		idle_timeout:        1500 * time.millisecond
	}
	_, _ = store.allow('first', 1000, options)
	_, _ = store.allow('second', 1500, options)
	allowed_earlier, retry_earlier := store.allow('new', 1500, options)
	assert !allowed_earlier
	assert retry_earlier == 2
	allowed, retry_after := store.allow('new', 2000, options)
	assert !allowed
	assert retry_after == 1
	assert 'new' !in store.buckets
	// Exactly the timeout is still occupied; expiry requires longer idle time.
	allowed_at_timeout, retry_at_timeout := store.allow('new', 2500, options)
	assert !allowed_at_timeout
	assert retry_at_timeout == 1
	allowed_after_timeout, _ := store.allow('new', 2501, options)
	assert allowed_after_timeout
	assert 'first' !in store.buckets
	assert 'second' in store.buckets
	assert store.buckets.len == options.max_keys
}

fn test_nonpositive_max_keys_reject_without_allocating_buckets() {
	for max_keys in [0, -1] {
		mut store := new_rate_limit_store()
		options := RateLimitOptions{
			max_keys: max_keys
		}
		for i in 0 .. 20 {
			allowed, retry_after := store.allow('client-${i}', 0, options)
			assert !allowed
			assert retry_after == 60
		}
		assert store.buckets.len == 0
	}
}

fn test_requests_without_refill_keep_their_bucket_active() {
	mut store := new_rate_limit_store()
	options := RateLimitOptions{
		requests_per_second: 0
		burst:               1
		max_keys:            1
		idle_timeout:        time.second
	}
	allowed, _ := store.allow('active', 0, options)
	assert allowed
	allowed_again, _ := store.allow('active', 1000, options)
	assert !allowed_again
	allowed_new, retry_after := store.allow('new', 1001, options)
	assert !allowed_new
	assert retry_after == 1
	assert 'active' in store.buckets
	assert store.buckets['active'].tokens == 0
}
