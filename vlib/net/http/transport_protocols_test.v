module http

// Dial selection must not perform I/O or inspect a connection while holding
// the transport mutex. These inert connections model publication by a dialer.
struct H2UnusedDialTransport {}

fn (mut t H2UnusedDialTransport) read(mut buf []u8) !int {
	return error('unexpected read during dial selection')
}

fn (mut t H2UnusedDialTransport) write(buf []u8) !int {
	return error('unexpected write during dial selection')
}

fn test_h2_dial_selection_reuses_connection_published_after_previous_check() {
	mut t := new_transport()
	key := 'newly-published'
	conn := &H2MuxConn{ transport: H2UnusedDialTransport{} }
	// Another dial completed after the caller saw an empty pool.
	t.h2_conns[key] = conn
	t.key_proto[key] = 2
	selected := t.h2_select_dial(key, unsafe { nil })
	assert selected.pooled == conn
	assert selected.call == unsafe { nil }
	assert key !in t.dialing
}

fn test_h2_dial_selection_rechecks_replacement_of_rejected_connection() {
	mut t := new_transport()
	key := 'replaced'
	old := &H2MuxConn{ transport: H2UnusedDialTransport{} }
	replacement := &H2MuxConn{ transport: H2UnusedDialTransport{} }
	t.h2_conns[key] = old
	first := t.h2_select_dial(key, unsafe { nil })
	assert first.pooled == old
	// While the caller checks old outside the mutex, a completed dial
	// publishes a different connection and removes its in-flight entry.
	t.h2_conns[key] = replacement
	second := t.h2_select_dial(key, first.pooled)
	assert second.pooled == replacement
	assert second.call == unsafe { nil }
	assert key !in t.dialing
	// A genuinely unusable current connection still permits a new dial.
	third := t.h2_select_dial(key, second.pooled)
	assert third.dialer
	reserved := t.dialing[key] or { panic('dial was not reserved') }
	assert third.call == reserved
}

fn test_h2_dial_selection_observes_h1_after_unlocked_pool_check() {
	mut t := new_transport()
	key := 'h1-fallback'
	old := &H2MuxConn{ transport: H2UnusedDialTransport{} }
	t.h2_conns[key] = old
	first := t.h2_select_dial(key, unsafe { nil })
	t.h2_conns.delete(key)
	t.key_proto[key] = 1
	second := t.h2_select_dial(key, first.pooled)
	assert second.is_h1
	assert second.call == unsafe { nil }
	assert key !in t.dialing
}

fn h2_select_dial_worker(mut t Transport, key string) H2DialSelection {
	return t.h2_select_dial(key, unsafe { nil })
}

fn test_h2_dial_selection_reserves_only_one_concurrent_dial() {
	mut t := new_transport()
	key := 'concurrent-first-dial'
	mut workers := []thread H2DialSelection{}
	for _ in 0 .. 8 {
		workers << spawn h2_select_dial_worker(mut t, key)
	}
	mut dialers := 0
	mut calls := []&H2DialCall{}
	for worker in workers {
		selected := worker.wait()
		if selected.dialer {
			dialers++
		}
		calls << selected.call
	}
	assert dialers == 1
	reserved := t.dialing[key] or { panic('dial was not reserved') }
	for call in calls {
		assert call == reserved
	}
}

fn test_http3_reports_compile_gate_without_http3_define() {
	$if !http3 ? {
		mut transport := new_transport()
		req := &Request{
			enable_http3: true
		}
		transport.h3_round_trip(req, 'key', .get, 'example.com', 443, '/', '', new_header()) or {
			assert err.msg().contains('not compiled in')
			assert err.msg().contains('-d http3')
			return
		}
		assert false, 'HTTP/3 should be unavailable without -d http3'
	}
}
