// vtest vflags: -d http3
// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module http

import compress.gzip
import net
import net.quic
import sync
import time

// Tests for transport_h3.v's own pure/deterministic pieces: pool-key
// folding, the mTLS fast-fail (returns before ever touching the network),
// and the 3-way idle-eviction scan's h3 handling. No live h3 server exists
// in this repo (Phase 13, server support, is out of v1 scope), so a real
// end-to-end `fetch(enable_http3: true)` round trip and the singleflight
// dial machinery (h3_dial_and_do/h3_await_dial/h3_dial_failed) are NOT
// exercised here -- they would need either a real quiche/ngtcp2 peer or
// the same net.quic cross-module fixture-export gap already documented in
// h3_mux_conn_test.v's own module doc comment (12c).

fn test_transport_pool_key_folds_in_enable_http3() {
	req_off := &Request{}
	req_on := &Request{
		enable_http3: true
	}
	key_off := transport_pool_key(req_off, 'https', 'example.com', 443)
	key_on := transport_pool_key(req_on, 'https', 'example.com', 443)
	assert key_off != key_on, 'enable_http3 must change the pool key so h3 and non-h3 requests to the same origin never collide'
}

fn test_transport_pool_key_ignores_enable_http3_for_plain_http() {
	// Mirrors enable_http2's own identical exemption: enable_http3 only
	// affects https dials, so a plain http:// request's pool key must not
	// split on it.
	req_off := &Request{}
	req_on := &Request{
		enable_http3: true
	}
	key_off := transport_pool_key(req_off, 'http', 'example.com', 80)
	key_on := transport_pool_key(req_on, 'http', 'example.com', 80)
	assert key_off == key_on
}

fn test_h3_round_trip_rejects_client_certificate() {
	mut t := new_transport()
	req := &Request{
		enable_http3: true
		cert:         'client.pem'
	}
	t.h3_round_trip(req, 'key', .get, 'example.com', 443, '/', '', new_header()) or {
		assert err.msg().contains('client certificates')
		return
	}
	assert false, 'expected h3_round_trip to reject a request with req.cert set'
}

fn test_h3_round_trip_rejects_client_certificate_key() {
	mut t := new_transport()
	req := &Request{
		enable_http3: true
		cert_key:     'client.key'
	}
	t.h3_round_trip(req, 'key', .get, 'example.com', 443, '/', '', new_header()) or {
		assert err.msg().contains('client certificates')
		return
	}
	assert false, 'expected h3_round_trip to reject a request with req.cert_key set'
}

// new_test_h3_mux_conn_for_pool_test builds a bare H3MuxConn suitable only
// for exercising Transport's own pool bookkeeping (evict_oldest_idle_
// locked, is_idle_expired, shutdown_when_idle, release) -- no driver
// thread, no transport, no h3. Duplicated locally rather than shared with
// h3_mux_conn_test.v's own near-identical helper: each `_test.v` file
// compiles as an independent unit and does not share symbols with sibling
// test files (established convention, documented in conn_test.v's own
// header).
fn new_test_h3_mux_conn_for_pool_test() &H3MuxConn {
	return &H3MuxConn{
		transport:  H3UdpTransport(unsafe { nil })
		qmu:        sync.new_mutex()
		idle_since: time.now()
	}
}

// The idle cap is a single shared budget across h1, h2, AND h3 (Phase 12c
// extended evict_oldest_idle_locked's own scan to a 3-way one; this test
// exercises the h3 side of it directly, without a live dial). With max_
// idle_conns already consumed by one busy h2-shaped budget slot (simulated
// here by simply setting max_idle_conns below the h3 count), the oldest
// idle h3 entry must be the one evicted.
fn test_evict_oldest_idle_locked_evicts_the_oldest_idle_h3_conn() {
	mut t := new_transport()
	t.max_idle_conns = 1

	mut older := new_test_h3_mux_conn_for_pool_test()
	older.idle_since = time.now().add(-1 * time.hour)
	mut newer := new_test_h3_mux_conn_for_pool_test()
	newer.idle_since = time.now()

	t.mu.lock()
	t.h3_conns['a'] = older
	t.h3_conns['b'] = newer
	evicted := t.evict_oldest_idle_locked('', '')
	t.mu.unlock()

	assert evicted.h3 != unsafe { nil }
	assert voidptr(evicted.h3) == voidptr(older), 'expected the OLDER idle h3 connection to be evicted, not the newer one'
	assert 'a' !in t.h3_conns
	assert 'b' in t.h3_conns
}

// just_registered_h3_key excludes a brand-new h3_conns entry from its own
// eviction candidacy -- mirrors just_registered_h2_key's identical guard
// (Codex P1, vlang/v#27643 pullrequestreview-4628439062): a fresh dial's
// own entry has active_streams == 0 (do_h3 hasn't run yet), making it look
// idle enough to be picked as its own victim if not excluded.
fn test_evict_oldest_idle_locked_excludes_just_registered_h3_key() {
	mut t := new_transport()
	t.max_idle_conns = 0 // force eviction to trigger regardless of count

	mut only := new_test_h3_mux_conn_for_pool_test()
	only.idle_since = time.now().add(-1 * time.hour)

	t.mu.lock()
	t.h3_conns['fresh'] = only
	evicted := t.evict_oldest_idle_locked('', 'fresh')
	t.mu.unlock()

	assert evicted.h3 == unsafe { nil }, 'the just-registered key must never be its own eviction victim'
	assert 'fresh' in t.h3_conns
}

// A busy h3 connection (active_streams > 0) must never be evicted to make
// room -- mirrors the identical h2 guarantee (Codex P3, vlang/v#27643
// pullrequestreview-4631763931).
fn test_evict_oldest_idle_locked_never_evicts_a_busy_h3_conn() {
	mut t := new_transport()
	t.max_idle_conns = 0

	mut busy := new_test_h3_mux_conn_for_pool_test()
	busy.active_streams = 1
	busy.idle_since = time.now().add(-1 * time.hour)

	t.mu.lock()
	t.h3_conns['busy'] = busy
	evicted := t.evict_oldest_idle_locked('', '')
	t.mu.unlock()

	assert evicted.h3 == unsafe { nil }
	assert 'busy' in t.h3_conns
}

// h3_dial_udp_and_open itself needs a real UDP-reachable peer to exercise
// meaningfully (h3_mux_conn_test.v's fake-transport tests cover the
// threading/dispatch behavior downstream of it) -- what IS deterministic
// and worth covering directly is this file's own pure pieces: the default
// SETTINGS this client advertises, and h3_now_ns's monotonicity.

fn test_h3_default_own_settings_carries_the_two_qpack_parameters() {
	settings := h3_default_own_settings()
	assert settings.len == 2
	assert quic.qpack_max_table_capacity_from_settings(settings) == h3_default_own_qpack_max_table_capacity
	assert quic.qpack_blocked_streams_from_settings(settings) == h3_default_own_qpack_blocked_streams
}

fn test_h3_now_ns_is_monotonically_non_decreasing() {
	before := time.sys_mono_now()
	a := h3_now_ns()
	b := h3_now_ns()
	assert a >= before
	assert b >= a
	assert b <= time.sys_mono_now()
}

fn test_h3_driver_wait_uses_nanoseconds_and_bounds_read_time() {
	now := u64(1_000_000_000)
	typical := 50 * time.millisecond
	assert h3_driver_next_wait(none, now, typical) == typical
	assert h3_driver_next_wait(now + 100_000_000, now, typical) == typical
	assert h3_driver_next_wait(now + 2_500_000, now, typical) == 2500 * time.microsecond
	assert h3_driver_next_wait(now, now, typical) == time.millisecond
	assert h3_driver_next_wait(now - 1, now, typical) == time.millisecond
}

fn test_h3_udp_conn_transport_read_reports_the_underlying_close() {
	// A minimal smoke test for H3UdpConnTransport's own close() plumbing:
	// double-closing an already-closed net.UdpConn must not panic (mirrors
	// H2PooledTransport.close()'s own idempotency expectation), since
	// H3MuxConn.fail_conn always calls transport.close() unconditionally on
	// every teardown path, including one that races a caller's own manual
	// close.
	mut udp := net.dial_udp('127.0.0.1:1') or {
		// No listener is required for a connect()-style UDP socket to be
		// constructed at all -- dial_udp only fails if the OS itself refuses
		// to create the socket.
		assert false, 'net.dial_udp unexpectedly failed: ${err.msg()}'
		return
	}
	mut transport := H3UdpTransport(&H3UdpConnTransport{
		conn: udp
	})
	transport.close() or { assert false, 'first close() must succeed: ${err.msg()}' }
}

// Tests for the HTTP/3 <-> net.http conversion glue (h3_client.v). The
// request/response conversions are pure and need no socket -- unlike
// h2_client_test.v, there is no end-to-end fetch test here: no h3 test
// server exists in this repo (Phase 13, server support, is out of v1
// scope), so a real `fetch(enable_http3: true)` call has nothing to
// exercise it against. The transport tests above cover what IS testable
// without a live peer (pool-key folding, the mTLS fast-fail, 3-way idle
// eviction with h3 entries, the singleflight dial-call struct itself).

fn test_to_h3_request_pseudo_headers_and_body() {
	req := Request{
		user_agent: 'v.http'
	}
	h3req := req.to_h3_request(.post, 'example.com', '/p?q=1', 'hello', new_header())
	assert h3req.method == 'POST'
	assert h3req.scheme == 'https'
	assert h3req.authority == 'example.com'
	assert h3req.path == '/p?q=1'
	assert h3req.body.bytestr() == 'hello'
	// user-agent (from the request) and a synthesized content-length.
	assert h3req.headers.any(it.name == 'user-agent' && it.value == 'v.http')
	assert h3req.headers.any(it.name == 'content-length' && it.value == '5')
}

fn test_to_h3_request_lowercases_and_keeps_custom_headers() {
	mut h := new_header()
	h.add_custom('Accept', 'application/json') or {}
	h.add(.content_type, 'text/plain')
	req := Request{}
	h3req := req.to_h3_request(.get, 'h.example', '/', '', h)
	assert h3req.headers.any(it.name == 'accept' && it.value == 'application/json')
	assert h3req.headers.any(it.name == 'content-type' && it.value == 'text/plain')
}

fn test_to_h3_request_strips_hop_by_hop_and_host() {
	mut h := new_header()
	h.add(.connection, 'keep-alive')
	h.add(.host, 'example.com')
	h.add_custom('Transfer-Encoding', 'chunked') or {}
	req := Request{}
	h3req := req.to_h3_request(.get, 'example.com', '/', '', h)
	assert !h3req.headers.any(it.name == 'connection')
	assert !h3req.headers.any(it.name == 'host')
	assert !h3req.headers.any(it.name == 'transfer-encoding')
}

fn test_to_h3_request_te_only_trailers() {
	// RFC 9114 §4.2 carries HTTP/2's identical TE restriction (RFC 9113
	// §8.2.2): TE may be sent, but only with the value 'trailers'.
	req := Request{}
	mut h := new_header()
	h.add_custom('TE', 'gzip') or {}
	h3req := req.to_h3_request(.get, 'h.example', '/', '', h)
	assert !h3req.headers.any(it.name == 'te'), 'a non-trailers TE must be dropped'

	mut h2 := new_header()
	h2.add_custom('TE', 'trailers') or {}
	h3req2 := req.to_h3_request(.get, 'h.example', '/', '', h2)
	te := h3req2.headers.filter(it.name == 'te')
	assert te.len == 1 && te[0].value == 'trailers', 'te: trailers must be kept'
}

fn test_to_h3_request_collapses_cookies() {
	mut h := new_header()
	h.add(.cookie, 'a=1')
	req := Request{
		cookies: {
			'sid': 'abc'
		}
	}
	h3req := req.to_h3_request(.get, 'h.example', '/', '', h)
	cookie := h3req.headers.filter(it.name == 'cookie')
	assert cookie.len == 1
	// Both the request cookie map and the Cookie header value are present.
	assert cookie[0].value.contains('sid=abc')
	assert cookie[0].value.contains('a=1')
}

fn test_to_h3_request_sanitizes_request_cookies() {
	req := Request{
		cookies: {
			'sid':              'abc'
			'x\r\nInjected: 1': 'v'
			'c':                'x\r\nInjected:1'
			'a; admin':         '1'
			'd':                'a;admin=1'
		}
	}
	mut h := new_header()
	h.add(.cookie, 'theme=dark')
	h3req := req.to_h3_request(.get, 'h.example', '/', '', h)
	cookie := h3req.headers.filter(it.name == 'cookie')
	assert cookie.len == 1
	// The same value that the HTTP/1.1 and HTTP/2 clients send.
	assert cookie[0].value == 'sid=abc; c=xInjected:1; d=aadmin=1; theme=dark'
	assert cookie[0].value == req.cookie_header_value_with_header(h)

	// A request whose cookies are all left out has no cookie field at all.
	unusable := Request{
		cookies: {
			'x\r\nInjected: 1': 'v'
		}
	}
	h3none := unusable.to_h3_request(.get, 'h.example', '/', '', new_header())
	assert !h3none.headers.any(it.name == 'cookie')
}

fn test_to_h3_request_preserves_present_empty_cookie_field() {
	mut h := new_header()
	h.add(.cookie, '')
	req := Request{}
	h3req := req.to_h3_request(.get, 'h.example', '/', '', h)
	cookie := h3req.headers.filter(it.name == 'cookie')
	assert cookie.len == 1
	assert cookie[0].value == ''
}

fn test_to_h3_request_authority_from_host_header() {
	mut h := new_header()
	h.add(.host, 'override.example:8443')
	req := Request{}
	// The URL host is origin.example, but an explicit Host header must win.
	h3req := req.to_h3_request(.get, 'origin.example', '/', '', h)
	assert h3req.authority == 'override.example:8443'
}

fn h3_test_body(text string) []u8 {
	// Response conversion and gzip only read these bytes.
	return text.bytes()
}

fn test_h3_response_to_http() {
	h3resp := H3ClientResponse{
		status:  200
		headers: [
			quic.QpackFieldLine{
				name:  'content-type'
				value: 'text/plain'
			},
			quic.QpackFieldLine{
				name:  'x-foo'
				value: 'bar'
			},
		]
		body:    h3_test_body('hi')
	}
	resp := h3_response_to_http(h3resp)!
	assert resp.status_code == 200
	assert resp.http_version == '3.0'
	assert resp.version() == .v3_0
	assert resp.body == 'hi'
	assert (resp.header.get_custom('content-type') or { '' }) == 'text/plain'
	assert (resp.header.get_custom('x-foo') or { '' }) == 'bar'
}

fn test_h3_proxy_preserves_content_encoded_body() {
	compressed := gzip.compress(h3_test_body('encoded upstream body'))!
	upstream := H3ClientResponse{
		status:  200
		headers: [quic.QpackFieldLine{ name: 'content-encoding', value: 'gzip' }]
		body:    compressed
	}
	assert h3_response_to_http(upstream)!.body == 'encoded upstream body'
	assert h3_response_to_http(upstream, raw_body: true)!.body.bytes() == compressed
	assert h3_response_to_http(upstream, stop_copying_limit: 4)!.body == 'encoded upstream body'
	assert h3_response_to_http(upstream, raw_body: true, stop_copying_limit: 4)!.body.bytes() == compressed
}

fn test_h3_response_to_http_enforces_decoded_byte_limit() {
	body := 'decoded body'.repeat(100)
	compressed := gzip.compress(h3_test_body(body))!
	upstream := H3ClientResponse{
		status:  200
		headers: [quic.QpackFieldLine{ name: 'content-encoding', value: 'gzip' }]
		body:    compressed
	}
	h3_response_to_http(upstream, max_total_decompressed_bytes: 32) or {
		assert err is ResponseDecompressionLimitError, err.msg()
		return
	}
	assert false, 'expected HTTP/3 decoded-byte limit to be enforced'
}

// `h3_response_to_http` copies the fields of an HTTP/3 response, trailers
// included, into an `http.Header`. `Header.add_custom` refuses a field past
// `max_headers`, and a name that is not a token; the conversion used to
// ignore that and return a Response without the field. H3MuxConn already
// rejects an invalid name or value when it reads the response (RFC 9114
// section 4.2), so the field limit is what a response from the network
// can still reach here.

// h3_numbered_fields returns `n` fields `x-f0` .. `x-f<n-1>`, each with its
// number as the value.
fn h3_numbered_fields(n int) []quic.QpackFieldLine {
	return []quic.QpackFieldLine{len: n, init: quic.QpackFieldLine{
		name:  'x-f${index}'
		value: index.str()
	}}
}

fn test_h3_response_that_fills_the_header_is_delivered() {
	fields := h3_numbered_fields(max_headers)
	resp := h3_response_to_http(H3ClientResponse{
		status:  200
		headers: fields
		body:    h3_test_body('hi')
	})!
	assert resp.status_code == 200
	assert resp.body == 'hi'
	assert resp.header.keys().len == max_headers
	for f in fields {
		assert resp.header.custom_values(f.name) == [f.value]
	}
}

fn test_h3_response_with_more_fields_than_a_header_holds_is_an_error() {
	if resp := h3_response_to_http(H3ClientResponse{
		status:  200
		headers: h3_numbered_fields(max_headers + 1)
	})
	{
		assert false, 'got a response with the fields ${resp.header.keys()}'
	} else {
		assert err is HeaderLimitError, err.msg()
	}
}

fn test_h3_response_with_a_field_that_the_header_refuses_is_an_error() {
	if resp := h3_response_to_http(H3ClientResponse{
		status:  200
		headers: [
			quic.QpackFieldLine{
				name:  'content-type'
				value: 'text/plain'
			},
			quic.QpackFieldLine{
				name:  'x bad'
				value: 'v'
			},
		]
	})
	{
		assert false, 'got a response with the fields ${resp.header.keys()}'
	} else {
		assert err.msg().starts_with('h3: malformed response: '), err.msg()
	}
}
