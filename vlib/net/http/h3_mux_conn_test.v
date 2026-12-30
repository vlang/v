// vtest vflags: -d http3
// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module http

import net
import net.quic
import sync
import time

// This file tests H3MuxConn's own bookkeeping and concurrency behavior in
// isolation from real HTTP/3 protocol content. A genuinely reactive fake
// QUIC server (decrypting and replying to whatever the client actually
// sends) is not built here -- that would mean re-deriving a second QUIC/
// TLS 1.3 server-role implementation from scratch, since conn_test.v's own
// fixture-handshake harness (net.quic) is built from private, test-file-
// only helpers that cannot be called across module boundaries; the
// approved Phase 12 plan's own "manual/documented run against a real
// quiche/ngtcp2 container ... recommended before merge as a non-CI-
// blocking check" already accounts for that gap, and a shared, exported
// cross-module test-fixture helper in net.quic is a scoped, worthwhile
// follow-up rather than something to build inline here.
//
// What IS fully testable without any peer response at all is everything
// this file actually covers: the pure admission/pool bookkeeping (can_
// take_new_request/is_idle_expired/do()'s three rejection paths) and, via
// a REAL driver thread against an in-memory FakeH3UdpTransport, the plan's
// own top-ranked risk callout for this sub-phase -- a request queued by
// do() between one driver_loop iteration and the next must not be
// stranded on cv.wait() forever when the connection dies in that exact
// window (fail_conn's own doc comment). quic.dial() itself needs no peer
// interaction (it only builds a ClientHello locally), so a real, valid
// &quic.QuicConn/&quic.H3Conn pair -- sitting in .handshaking, never
// established -- is enough to drive a genuine H3MuxConn.driver_loop.

// FakeH3UdpTransport is an in-memory H3UdpTransport stand-in.
@[heap]
struct FakeH3UdpTransport {
	read_started chan bool = chan bool{cap: 1}
	release_read chan bool = chan bool{cap: 1}
mut:
	mu        &sync.Mutex = sync.new_mutex()
	fatal_msg string
	writes    [][]u8
	closed    bool
}

fn new_fake_h3_udp_transport() &FakeH3UdpTransport {
	return &FakeH3UdpTransport{
		mu: sync.new_mutex()
	}
}

// read can hold a fatal error until the test has queued its requests.
fn (mut t FakeH3UdpTransport) read(mut buf []u8) !int {
	if t.fatal_msg == '' {
		return error_with_code('fake: no data', net.err_timed_out_code)
	}
	t.read_started <- true
	_ := <-t.release_read
	return error(t.fatal_msg)
}

fn (mut t FakeH3UdpTransport) write(buf []u8) !int {
	t.mu.lock()
	t.writes << buf.clone()
	t.mu.unlock()
	return buf.len
}

fn (mut t FakeH3UdpTransport) set_read_timeout(timeout time.Duration) {}

fn (mut t FakeH3UdpTransport) close() ! {
	t.mu.lock()
	t.closed = true
	t.mu.unlock()
}

// new_test_h3_mux_conn_no_driver builds an H3MuxConn directly, without
// calling new_h3_mux_conn -- no driver thread is spawned, so tests using
// this can manipulate qmu-guarded fields directly and call admission-side
// methods deterministically. Safe only for tests that never touch c.h3.
fn new_test_h3_mux_conn_no_driver() &H3MuxConn {
	return &H3MuxConn{
		transport:  H3UdpTransport(new_fake_h3_udp_transport())
		qmu:        sync.new_mutex()
		idle_since: time.now()
	}
}

// --- admission / pool bookkeeping --------------------------------------

fn test_can_take_new_request_true_initially() {
	mut c := new_test_h3_mux_conn_no_driver()
	assert c.can_take_new_request()
}

fn test_can_take_new_request_false_after_closed() {
	mut c := new_test_h3_mux_conn_no_driver()
	c.closed = true
	assert !c.can_take_new_request()
}

fn test_can_take_new_request_false_after_goaway_received() {
	mut c := new_test_h3_mux_conn_no_driver()
	c.goaway_received = true
	assert !c.can_take_new_request()
}

fn test_can_take_new_request_false_after_shutting_down() {
	mut c := new_test_h3_mux_conn_no_driver()
	c.shutting_down = true
	assert !c.can_take_new_request()
}

fn test_is_idle_expired_false_with_active_streams_even_if_old() {
	mut c := new_test_h3_mux_conn_no_driver()
	c.active_streams = 1
	c.idle_since = time.now().add(-1 * time.hour)
	assert !c.is_idle_expired(10 * time.millisecond)
}

fn test_is_idle_expired_true_when_idle_past_timeout() {
	mut c := new_test_h3_mux_conn_no_driver()
	c.idle_since = time.now().add(-1 * time.hour)
	assert c.is_idle_expired(10 * time.millisecond)
}

fn test_is_idle_expired_false_when_idle_but_recent() {
	mut c := new_test_h3_mux_conn_no_driver()
	c.idle_since = time.now()
	assert !c.is_idle_expired(1 * time.hour)
}

fn test_shutdown_when_idle_sets_the_flag() {
	mut c := new_test_h3_mux_conn_no_driver()
	c.shutdown_when_idle()
	assert c.shutting_down
	assert !c.can_take_new_request()
}

fn test_release_decrements_refs() {
	mut c := new_test_h3_mux_conn_no_driver()
	assert c.refs == 1
	c.release()
	assert c.refs == 0
}

// --- do()'s three rejection paths ---------------------------------------
// None of these ever reach start_request/the driver thread -- do() checks
// closed/goaway_received/shutting_down and returns before queueing
// anything -- so they are deterministic without a spawned driver.

fn test_do_rejects_when_closed_with_the_stored_reason() {
	mut c := new_test_h3_mux_conn_no_driver()
	c.closed = true
	c.conn_err = 'boom'
	c.do(H3ClientRequest{ authority: 'example.com' }) or {
		assert err.code() == h3_err_retryable_code
		assert err.msg().contains('boom')
		return
	}
	assert false, 'expected do() to reject a closed connection'
}

fn test_do_rejects_when_goaway_received() {
	mut c := new_test_h3_mux_conn_no_driver()
	c.goaway_received = true
	c.do(H3ClientRequest{ authority: 'example.com' }) or {
		assert err.code() == h3_err_retryable_code
		return
	}
	assert false, 'expected do() to reject a GOAWAY-received connection'
}

fn test_do_rejects_when_shutting_down() {
	mut c := new_test_h3_mux_conn_no_driver()
	c.shutting_down = true
	c.do(H3ClientRequest{ authority: 'example.com' }) or {
		assert err.code() == h3_err_retryable_code
		return
	}
	assert false, 'expected do() to reject a shutting-down connection'
}

// --- fail_conn: the pending-request-leak fix (12c's own top-ranked risk) ---

fn test_fail_conn_fails_a_request_still_in_pending() {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := new_h3_mux_stream()
	c.pending << PendingH3Request{
		req:    H3ClientRequest{
			authority: 'example.com'
		}
		stream: s
	}
	c.fail_conn('connection died')
	s.mu.lock()
	ended := s.ended
	err_msg := s.err
	retryable := s.retryable
	s.mu.unlock()
	assert ended
	assert err_msg == 'connection died'
	assert retryable, 'a request still in c.pending never reached the wire, so must be retryable'
	assert c.pending.len == 0
}

fn test_fail_conn_fails_a_registered_stream_too() {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := new_h3_mux_stream()
	s.sent_headers = true
	c.streams[42] = s
	c.fail_conn('connection died')
	s.mu.lock()
	ended := s.ended
	retryable := s.retryable
	s.mu.unlock()
	assert ended
	assert !retryable, 'headers already reached the wire, so must not be blind-retried'
	assert 42 !in c.streams
}

fn test_fail_conn_is_idempotent() {
	mut c := new_test_h3_mux_conn_no_driver()
	c.fail_conn('first')
	c.fail_conn('second')
	assert c.conn_err == 'first'
}

// --- dispatch_h3_event: certificate failures stay non-retryable ----------
// The QUIC CONNECTION_CLOSE wire code (RFC 9001 §4.8: 0x100 + TLS alert)
// must still reach the peer, but a local HTTP/3 caller must not retry a
// deterministic certificate/trust-store failure (request.v's
// is_no_need_retry_error).

fn test_h3_connection_close_local_code_classifies_only_certificate_alerts() {
	assert h3_connection_close_local_code(0x100 + 42) == net.err_tls_certificate_invalid_code // bad_certificate
	assert h3_connection_close_local_code(0x100 + 48) == net.err_tls_certificate_invalid_code // unknown_ca
	assert h3_connection_close_local_code(0x100 + 40) == 0 // handshake_failure is not certificate-specific
	assert h3_connection_close_local_code(0x0a) == 0 // H3_INTERNAL_ERROR, an application code
	assert h3_connection_close_local_code(0x200) == 0 // outside the CRYPTO_ERROR range
}

fn test_dispatch_connection_error_bad_certificate_is_not_retryable() {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := new_h3_mux_stream()
	c.streams[0] = s
	c.dispatch_h3_event(quic.H3Event{
		kind:       .connection_error
		error_code: u64(0x100 + 42) // CRYPTO_ERROR + bad_certificate
		reason:     'certificate verification failed'
	})
	c.wait_response(mut s, H3ClientRequest{}) or {
		assert err.code() == net.err_tls_certificate_invalid_code, 'got ${err.code()}'
		assert err.msg().contains('certificate verification failed')
		return
	}
	assert false, 'expected the certificate close to fail the waiting request'
}

fn test_do_after_certificate_close_keeps_the_classification() {
	mut c := new_test_h3_mux_conn_no_driver()
	c.dispatch_h3_event(quic.H3Event{
		kind:       .connection_error
		error_code: u64(0x100 + 48) // CRYPTO_ERROR + unknown_ca
		reason:     'unknown ca'
	})
	c.do(H3ClientRequest{ authority: 'example.com' }) or {
		assert err.code() == net.err_tls_certificate_invalid_code, 'got ${err.code()}'
		return
	}
	assert false, 'expected do() to report the certificate failure'
}

fn test_dispatch_connection_error_without_a_certificate_alert_stays_retryable() {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := new_h3_mux_stream()
	c.streams[0] = s
	c.dispatch_h3_event(quic.H3Event{
		kind:       .connection_error
		error_code: u64(0x100 + 40) // CRYPTO_ERROR + handshake_failure
		reason:     'handshake failed'
	})
	c.wait_response(mut s, H3ClientRequest{}) or {
		assert err.code() == h3_err_retryable_code, 'got ${err.code()}'
		return
	}
	assert false, 'expected the connection error to fail the waiting request'
}

// --- real driver thread: no-hang guarantee under a dying transport -----

// new_handshaking_h3_conn builds a real (never-established) QuicConn/
// H3Conn pair. quic.dial() needs no peer response at all -- it only builds
// a ClientHello and the first Initial packet locally -- so this is a fully
// real, valid connection object sitting in .handshaking, safe to drive a
// genuine H3MuxConn.driver_loop against without a fixture-handshake
// harness.
fn new_handshaking_h3_conn() &quic.H3Conn {
	mut qc, _ := quic.dial(quic.DialParams{
		server_name:    'example.com'
		alpn_protocols: ['h3']
	}, u64(1000)) or { panic('quic.dial: ${err.msg()}') }
	return quic.new_h3_conn(mut qc, quic.H3ConnParams{})
}

// H3TestDoOutcome carries one do() call's result out of its worker thread.
@[heap]
struct H3TestDoOutcome {
mut:
	got_err  bool
	err_code int
}

// h3_test_do_worker runs c.do(req) and reports the outcome, then signals
// done. A NAMED, non-closure function taking every captured value as an
// explicit parameter -- not an inline `spawn fn [...] () {...}()` literal --
// because two or more spawned closures sharing an identical parameter-list
// signature can have their capture contexts silently conflated by V's
// closure codegen (see project memory: v-closure-capture-conflation-bug);
// this file spawns more than one do()-calling worker across its tests, so
// every one of them uses this same named-function form to sidestep it
// entirely, per that bug's own documented fix.
fn h3_test_do_worker(mut c H3MuxConn, req H3ClientRequest, mut outcome H3TestDoOutcome, done chan bool) {
	c.do(req) or {
		outcome.got_err = true
		outcome.err_code = err.code()
		done <- true
		return
	}
	done <- true
}

// Exercise a transport failure while one or more requests are still queued.
fn check_h3_driver_fails_pending_requests(request_count int) ! {
	mut transport := new_fake_h3_udp_transport()
	transport.fatal_msg = 'simulated transport death'
	defer {
		transport.release_read.close()
	}
	mut h3 := new_handshaking_h3_conn()
	mut c := new_h3_mux_conn(H3UdpTransport(transport), h3, unsafe { nil })

	// Wait for the driver to enter read(), after it has drained the queue for
	// this iteration. New requests must stay pending until the fatal read returns.
	select {
		_ := <-transport.read_started {
		}
		2 * time.second {
			return error('the driver did not reach the blocked read')
		}
	}

	done := chan bool{cap: request_count}
	mut outcomes := []&H3TestDoOutcome{cap: request_count}
	for i in 0 .. request_count {
		mut outcome := &H3TestDoOutcome{}
		outcomes << outcome
		spawn h3_test_do_worker(mut c, H3ClientRequest{ authority: '${i}.example.com' },
			mut outcome, done)
	}

	sw := time.new_stopwatch()
	for {
		c.qmu.lock()
		pending := c.pending.len
		c.qmu.unlock()
		if pending == request_count {
			break
		}
		if sw.elapsed() >= 2 * time.second {
			return error('only ${pending}/${request_count} requests queued during the blocked read')
		}
		time.sleep(time.millisecond)
	}
	transport.release_read <- true

	for _ in outcomes {
		select {
			_ := <-done {
			}
			2 * time.second {
				return error('a request queued during the blocked read never returned')
			}
		}
	}
	for outcome in outcomes {
		assert outcome.got_err, 'expected the pending request to fail once the transport died'
		assert outcome.err_code == h3_err_retryable_code
	}
}

fn test_driver_fails_a_pending_request_stranded_by_a_dying_transport() ! {
	check_h3_driver_fails_pending_requests(1)!
}

fn test_driver_fails_a_second_concurrent_pending_request_too() ! {
	check_h3_driver_fails_pending_requests(2)!
}

// --- dispatch_h3_event: GOAWAY draining (RFC 9114 section 5.2) -----------

fn test_dispatch_goaway_fails_streams_at_or_above_the_boundary_retryable() {
	mut c := new_test_h3_mux_conn_no_driver()
	mut below := new_h3_mux_stream()
	below.sent_headers = true
	mut at := new_h3_mux_stream()
	at.sent_headers = true
	mut above := new_h3_mux_stream()
	above.sent_headers = true
	c.streams[0] = below
	c.streams[4] = at
	c.streams[8] = above

	c.dispatch_h3_event(quic.H3Event{
		kind:      .goaway
		goaway_id: u64(4)
	})

	assert c.goaway_received
	below.mu.lock()
	below_ended := below.ended
	below.mu.unlock()
	assert !below_ended, 'a stream below the GOAWAY boundary must be left alone'

	at.mu.lock()
	at_ended := at.ended
	at_retryable := at.retryable
	at.mu.unlock()
	assert at_ended && at_retryable, 'a stream AT the GOAWAY boundary is guaranteed unprocessed and must be failed retryable'

	above.mu.lock()
	above_ended := above.ended
	above_retryable := above.retryable
	above.mu.unlock()
	assert above_ended && above_retryable, 'a stream ABOVE the GOAWAY boundary must also be failed retryable'
}

fn test_start_request_rejects_a_pending_request_once_goaway_received() {
	mut c := new_test_h3_mux_conn_no_driver()
	c.goaway_received = true
	mut s := new_h3_mux_stream()
	mut p := PendingH3Request{
		req:    H3ClientRequest{
			authority: 'example.com'
		}
		stream: s
	}
	c.start_request(mut p)
	s.mu.lock()
	ended := s.ended
	retryable := s.retryable
	s.mu.unlock()
	assert ended, 'a request admitted before GOAWAY but drained after it must not silently open a new stream above the boundary'
	assert retryable
}

// --- dispatch_h3_event: request_error retry eligibility (RFC 9114 section 8.1) ---

fn test_dispatch_request_error_h3_request_rejected_is_retryable() {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := new_h3_mux_stream()
	c.streams[1] = s
	c.dispatch_h3_event(quic.H3Event{
		kind:       .request_error
		stream_id:  u64(1)
		error_code: quic.H3ErrorCode.request_rejected.code()
		reason:     'rejected'
	})
	s.mu.lock()
	ended := s.ended
	retryable := s.retryable
	s.mu.unlock()
	assert ended
	assert retryable, 'H3_REQUEST_REJECTED (RFC 9114 section 8.1) means the server never processed this request, mirroring HTTP/2 REFUSED_STREAM -- it must be retryable'
}

fn test_dispatch_request_error_other_codes_are_not_retryable() {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := new_h3_mux_stream()
	c.streams[1] = s
	c.dispatch_h3_event(quic.H3Event{
		kind:       .request_error
		stream_id:  u64(1)
		error_code: quic.H3ErrorCode.internal_error.code()
		reason:     'boom'
	})
	s.mu.lock()
	retryable := s.retryable
	s.mu.unlock()
	assert !retryable
}

// --- wait_response: :status validation ------------------------------------

fn test_wait_response_rejects_malformed_status() {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := new_h3_mux_stream()
	s.headers_done = true
	s.resp_headers = [
		quic.QpackFieldLine{
			name:  ':status'
			value: '20000'
		},
	]
	s.ended = true
	c.wait_response(mut s, H3ClientRequest{}) or {
		assert err.msg().contains('malformed')
		return
	}
	assert false, 'expected an out-of-range, non-3-digit :status to be rejected'
}

fn test_wait_response_rejects_duplicate_status() {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := new_h3_mux_stream()
	s.headers_done = true
	s.resp_headers = [
		quic.QpackFieldLine{
			name:  ':status'
			value: '200'
		},
		quic.QpackFieldLine{
			name:  ':status'
			value: '404'
		},
	]
	s.ended = true
	c.wait_response(mut s, H3ClientRequest{}) or {
		assert err.msg().contains('duplicate')
		return
	}
	assert false, 'expected a duplicate :status pseudo-header to be rejected'
}

fn test_wait_response_rejects_status_after_a_regular_field() {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := new_h3_mux_stream()
	s.headers_done = true
	s.resp_headers = [
		quic.QpackFieldLine{
			name:  'content-type'
			value: 'text/plain'
		},
		quic.QpackFieldLine{
			name:  ':status'
			value: '200'
		},
	]
	s.ended = true
	c.wait_response(mut s, H3ClientRequest{}) or {
		assert err.msg().contains('duplicate or out-of-order')
		return
	}
	assert false, 'RFC 9114 section 4.3 requires :status to precede regular fields, mirroring RFC 9113 section 8.3'
}

// h3_test_wait_response_error runs wait_response on an already-ended stream
// carrying `headers` (after a valid :status) and `trailers`, returning the
// error message, or '' when the response was accepted.
fn h3_test_wait_response_error(headers []quic.QpackFieldLine, trailers []quic.QpackFieldLine) string {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := new_h3_mux_stream()
	s.headers_done = true
	s.resp_headers = [quic.QpackFieldLine{
		name:  ':status'
		value: '200'
	}]
	s.resp_headers << headers
	s.resp_trailers = trailers
	s.ended = true
	c.wait_response(mut s, H3ClientRequest{}) or {
		msg := err.msg()
		// Every rejection returns with s.mu still in hand unless it unlocks
		// first; a leak would deadlock the real caller, do() -> finish_stream,
		// which re-locks s.mu while holding qmu.
		assert h3_test_mutex_is_free(mut s.mu), 'wait_response returned "${msg}" with s.mu still held'
		return msg
	}
	assert h3_test_mutex_is_free(mut s.mu), 'wait_response succeeded with s.mu still held'
	return ''
}

// h3_test_mutex_is_free reports whether `mu` can be acquired from another
// thread within 500ms. Deliberately not try_lock(): on Windows that always
// fails unless built with -d windows_7.
fn h3_test_mutex_is_free(mut mu sync.Mutex) bool {
	done := chan bool{cap: 1}
	spawn h3_test_lock_then_unlock(mut mu, done)
	select {
		_ := <-done {
			return true
		}
		500 * time.millisecond {
			return false
		}
	}
	return false
}

fn h3_test_lock_then_unlock(mut mu sync.Mutex, done chan bool) {
	mu.lock()
	mu.unlock()
	done <- true
}

fn h3_test_field(name string, value string) quic.QpackFieldLine {
	return quic.QpackFieldLine{
		name:  name
		value: value
	}
}

// RFC 9114 §4.1.2/§4.2: uppercase or invalid field names, invalid characters in
// values, and connection-specific fields (TE included -- it is permitted only in
// requests) make a response malformed, in the header AND the trailer section;
// trailers additionally MUST NOT carry pseudo-headers. h2_mux_conn.v rejects
// the same classes via h2_response_field_error.
fn test_wait_response_rejects_malformed_response_fields() {
	malformed := [
		h3_test_field('Content-Type', 'text/plain'),
		h3_test_field('bad name', 'v'),
		h3_test_field('', 'v'),
		h3_test_field('connection', 'close'),
		h3_test_field('transfer-encoding', 'chunked'),
		h3_test_field('te', 'trailers'),
		h3_test_field('x-bad', 'a\nb'),
		h3_test_field('x-bad', 'a\x00b'),
		// RFC 9114 §10.3: any character outside RFC 9110 §5.5 field-content
		// (VCHAR, obs-text, SP, HTAB) is invalid, not only NUL/CR/LF.
		h3_test_field('x-bad', 'a\x01b'),
		h3_test_field('x-bad', 'a\x1fb'),
		h3_test_field('x-bad', 'a\x7fb'),
	]
	for f in malformed {
		header_err := h3_test_wait_response_error([f], [])
		assert header_err.contains('malformed'), 'header "${f.name}: ${f.value}" must be rejected, got "${header_err}"'
		trailer_err := h3_test_wait_response_error([], [f])
		assert trailer_err.contains('malformed'), 'trailer "${f.name}: ${f.value}" must be rejected, got "${trailer_err}"'
	}
	pseudo_err := h3_test_wait_response_error([], [h3_test_field(':path', '/')])
	assert pseudo_err.contains('malformed'), 'a pseudo-header in trailers must be rejected, got "${pseudo_err}"'
}

struct H3ContentLengthCase {
	values []string
	reason string // the specific rejection this case must hit
}

// A non-numeric Content-Length, or two differing ones, makes the response
// malformed (RFC 9110 §8.6: Content-Length = 1*DIGIT; RFC 9114 §4.1.2) -- it
// must not be silently ignored, which would skip the body-length check
// entirely. Each case asserts its OWN reason, so a later check cannot mask a
// removed earlier one: strconv.parse_uint alone rejects 'abc' and '1_0' too,
// but as out of range, so the digits-only guard must be what rejects these.
fn test_wait_response_rejects_malformed_or_conflicting_content_length() {
	cases := [
		H3ContentLengthCase{['abc'], 'invalid content-length'},
		H3ContentLengthCase{['12junk'], 'invalid content-length'},
		H3ContentLengthCase{['1_0'], 'invalid content-length'},
		H3ContentLengthCase{['+5'], 'invalid content-length'},
		H3ContentLengthCase{['0x10'], 'invalid content-length'},
		H3ContentLengthCase{['99999999999999999999999'], 'out of range'},
		H3ContentLengthCase{['0', '5'], 'conflicting content-length'},
	]
	for tc in cases {
		headers := tc.values.map(h3_test_field('content-length', it))
		msg := h3_test_wait_response_error(headers, [])
		assert msg.contains(tc.reason), 'content-length ${tc.values} must be rejected with "${tc.reason}", got "${msg}"'
	}
}

fn test_wait_response_accepts_well_formed_fields_and_trailers() {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := new_h3_mux_stream()
	s.headers_done = true
	s.resp_headers = [
		h3_test_field(':status', '200'),
		h3_test_field('content-length', '3'),
		// Duplicates are compared as NUMBERS: '03' equals '3' (RFC 9110 §8.6
		// 1*DIGIT), so this pair is consistent, not conflicting.
		h3_test_field('content-length', '03'),
		h3_test_field('x-ok', 'value with spaces'),
		h3_test_field('x-empty', ''),
		h3_test_field('x-tab', 'a\tb'),
		h3_test_field('x-utf8', 'caf\xc3\xa9'),
	]
	s.chunks << 'abc'.bytes()
	s.queued_bytes = 3
	s.resp_trailers = [h3_test_field('x-checksum', 'ok'), h3_test_field('x-trailer-tab', 'a\tb')]
	s.ended = true
	resp := c.wait_response(mut s, H3ClientRequest{})!
	assert resp.status == 200
	assert resp.body == 'abc'.bytes()
	assert resp.headers.any(it.name == 'x-ok')
	assert resp.headers.any(it.name == 'x-checksum' && it.value == 'ok')
	assert resp.headers.any(it.name == 'x-empty' && it.value == '')
	assert resp.headers.any(it.name == 'x-tab' && it.value == 'a\tb')
	assert resp.headers.any(it.name == 'x-utf8' && it.value == 'caf\xc3\xa9')
	assert resp.headers.any(it.name == 'x-trailer-tab')
}

// A malformed trailer must never mask a retryable terminal stream failure:
// wait_response reports the trailer verdict only after the stream-error checks,
// so the caller still sees h3_err_retryable_code and can redial.
fn test_wait_response_malformed_trailer_does_not_mask_retryable_error() {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := new_h3_mux_stream()
	s.headers_done = true
	s.resp_headers = [h3_test_field(':status', '200')]
	s.resp_trailers = [h3_test_field('connection', 'close')]
	s.err = 'request not processed (GOAWAY)'
	s.retryable = true
	s.ended = true
	c.wait_response(mut s, H3ClientRequest{}) or {
		assert err.code() == h3_err_retryable_code, 'got "${err.msg()}" (code ${err.code()})'
		return
	}
	assert false, 'expected the retryable stream error'
}

fn test_wait_response_rejects_unknown_pseudo_header() {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := new_h3_mux_stream()
	s.headers_done = true
	s.resp_headers = [
		quic.QpackFieldLine{
			name:  ':status'
			value: '200'
		},
		quic.QpackFieldLine{
			name:  ':path'
			value: '/'
		},
	]
	s.ended = true
	c.wait_response(mut s, H3ClientRequest{}) or {
		assert err.msg().contains('invalid pseudo-header')
		return
	}
	assert false, 'RFC 9114 section 4.3 defines no response pseudo-header besides :status'
}

fn test_wait_response_rejects_missing_status() {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := new_h3_mux_stream()
	s.headers_done = true
	s.resp_headers = [
		quic.QpackFieldLine{
			name:  'content-type'
			value: 'text/plain'
		},
	]
	s.ended = true
	c.wait_response(mut s, H3ClientRequest{}) or {
		assert err.msg().contains('missing')
		return
	}
	assert false, 'expected a response with no :status pseudo-header to be rejected'
}

fn test_wait_response_accepts_well_formed_status() {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := new_h3_mux_stream()
	s.headers_done = true
	s.resp_headers = [
		quic.QpackFieldLine{
			name:  ':status'
			value: '204'
		},
	]
	s.ended = true
	resp := c.wait_response(mut s, H3ClientRequest{ method: 'GET' }) or {
		assert false, 'expected a well-formed :status to be accepted: ${err.msg()}'
		return
	}
	assert resp.status == 204
}

// --- wait_response: a peer-controlled error code must never be mistaken
// --- for the internal retryable sentinel -----------------------------------

fn test_wait_response_never_propagates_a_non_positive_cast_error_code() {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := new_h3_mux_stream()
	// A peer-controlled u64 whose low 32 bits are negative once narrowed to
	// `int` -- the class of value that could otherwise collide with an
	// internal sentinel like h3_err_retryable_code (-20014).
	s.err = 'stream reset by peer'
	s.err_code = u64(0xFFFFFFFF80000000)
	s.retryable = false
	s.ended = true
	c.wait_response(mut s, H3ClientRequest{}) or {
		assert err.code() == 0, 'a raw peer error code that casts to a non-positive int must never be propagated as the error code (got ${err.code()})'
		return
	}
	assert false, 'expected an error'
}

fn h3_progress_stream() &H3MuxStream {
	mut s := new_h3_mux_stream()
	s.quic_stream_id = u64(0)
	s.headers_done = true
	s.resp_headers = [
		quic.QpackFieldLine{ name: ':status', value: '206' },
		quic.QpackFieldLine{ name: 'content-length', value: '6' },
	]
	s.chunks = ['abc'.bytes(), 'def'.bytes()]
	s.queued_bytes = 6
	return s
}

fn test_h3_copy_limit_keeps_both_progress_callbacks() ! {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := h3_progress_stream()
	s.ended = true
	progress := chan string{cap: 4}
	req := Request{
		stop_copying_limit: 4
		on_progress:        fn [progress] (_ &Request, chunk []u8, total u64) ! {
			progress <- '${chunk.bytestr()}:${total}'
		}
		on_progress_body:   fn [progress] (_ &Request, chunk []u8, total u64, expected u64, status int) ! {
			progress <- '${chunk.bytestr()}:${total}/${expected}:${status}'
		}
	}
	s.progress = req.h3_progress()
	resp := c.wait_response(mut s, req.to_h3_request(.get, 'example.com', '/', '', new_header()))!
	assert resp.body.bytestr() == 'abcd'
	assert resp.body_truncated
	assert progress.len == 4
	assert <-progress == 'abc:3'
	assert <-progress == 'abc:3/6:206'
	assert <-progress == 'def:6'
	assert <-progress == 'def:6/6:206'
	assert c.pending.len == 0
}

fn assert_h3_cancellation(pending []PendingH3Request, expected u64) {
	assert pending.len == 1
	id := pending[0].cancel_id or { panic('expected a stream cancellation') }
	assert id == expected
}

fn test_h3_receive_limit_cancels_only_one_stream() ! {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := h3_progress_stream()
	req := Request{ stop_receiving_limit: 2 }
	s.progress = req.h3_progress()
	resp := c.wait_response(mut s, req.to_h3_request(.get, 'example.com', '/', '', new_header()))!
	assert resp.body.bytestr() == 'abc'
	assert resp.body_truncated
	assert s.ended
	assert_h3_cancellation(c.pending, 0)
	assert c.can_take_new_request()
}

fn test_h3_progress_error_cancels_stream() {
	mut c := new_test_h3_mux_conn_no_driver()
	mut s := h3_progress_stream()
	req := Request{
		on_progress: fn (_ &Request, _ []u8, _ u64) ! {
			return error_with_code('abort', h3_err_retryable_code)
		}
	}
	s.progress = req.h3_progress()
	c.wait_response(mut s, req.to_h3_request(.get, 'example.com', '/', '', new_header())) or {
		assert is_no_need_retry(err)
		assert err.msg() == 'abort'
		assert_h3_cancellation(c.pending, 0)
		assert c.can_take_new_request()
		return
	}
	assert false
}

fn test_h3_blocked_progress_applies_backpressure_and_receive_limit() ! {
	for limit in [i64(-1), 1] {
		mut c := new_test_h3_mux_conn_no_driver()
		mut s := new_h3_mux_stream()
		s.quic_stream_id = u64(0)
		s.headers_done = true
		s.resp_headers = [h3_test_field(':status', '200')]
		c.streams[0] = s
		started := chan bool{cap: 1}
		release := chan bool{cap: 1}
		req := Request{
			stop_copying_limit:   0
			stop_receiving_limit: limit
			on_progress:          fn [started, release] (_ &Request, _ []u8, total u64) ! {
				if total == 1 {
					started <- true
					_ := <-release
				}
			}
		}
		s.progress = req.h3_progress()
		c.dispatch_h3_event(quic.H3Event{ kind: .response_data, stream_id: u64(0), data: [u8(1)] })
		t := spawn c.wait_response(mut s, H3ClientRequest{})
		_ := <-started
		c.dispatch_h3_event(quic.H3Event{ kind: .response_data, stream_id: u64(0), data: []u8{len: 65536} })
		paused := s.should_pause_reads()
		queued := s.chunks.len
		pending := c.pending.clone()
		c.dispatch_h3_event(quic.H3Event{ kind: .response_ended, stream_id: u64(0) })
		release <- true
		resp := t.wait()!
		assert resp.body.len == 0
		assert !s.should_pause_reads()
		if limit < 0 {
			assert paused
			assert queued == 1
			assert pending.len == 0
		} else {
			assert queued == 0
			assert_h3_cancellation(pending, 0)
		}
	}
}

fn test_h3_positional_wire_literals() {
	fields := []quic.QpackFieldLine{}
	req := H3ClientRequest{'GET', 'https', 'example.com', '/', fields, []u8{}}
	resp := H3ClientResponse{200, fields, []u8{}}
	assert req.method == 'GET'
	assert resp.status == 200
}
