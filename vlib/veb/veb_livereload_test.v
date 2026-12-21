// vtest vflags: -d veb_livereload
module veb

import net
import os
import time

fn livereload_tcp_pair() (&net.TcpListener, &net.TcpConn, &net.TcpConn) {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0') or { panic(err) }
	address := listener.addr() or {
		listener.close() or {}
		panic(err)
	}
	mut dialer := net.dial_tcp(address.str()) or {
		listener.close() or {}
		panic(err)
	}
	mut accepted := listener.accept() or {
		dialer.close() or {}
		listener.close() or {}
		panic(err)
	}
	return listener, accepted, dialer
}

fn livereload_read_at_least(mut conn net.TcpConn, expected int) !string {
	conn.set_read_timeout(2 * time.second)
	mut data := []u8{}
	mut buf := []u8{len: 4096}
	for data.len < expected {
		n := conn.read(mut buf)!
		if n == 0 {
			break
		}
		data << buf[..n]
	}
	return data.bytestr()
}

fn test_livereload_hub_add_set_status_and_broadcast() {
	listener, accepted, mut dialer := livereload_tcp_pair()
	defer {
		listener.close() or {}
		dialer.close() or {}
		accepted.close() or {}
	}
	mut hub := &LivereloadHub{}
	assert hub.add(accepted)
	assert hub.conns.len == 1

	head := livereload_stream_head()
	assert livereload_read_at_least(mut dialer, head.len)! == head

	hub.set_status('ok')
	status_frame := livereload_sse_frame('status', 'ok')
	assert hub.status == 'ok'
	assert livereload_read_at_least(mut dialer, status_frame.len)! == status_frame

	hub.broadcast('change', 'css')
	change_frame := livereload_sse_frame('change', 'css')
	assert livereload_read_at_least(mut dialer, change_frame.len)! == change_frame
}

fn test_livereload_hub_add_sends_pending_non_ok_status() {
	listener, accepted, mut dialer := livereload_tcp_pair()
	defer {
		listener.close() or {}
		dialer.close() or {}
		accepted.close() or {}
	}
	mut hub := &LivereloadHub{}
	hub.status = 'failed\nfirst error'
	assert hub.add(accepted)
	expected := livereload_stream_head() + livereload_sse_frame('status', hub.status)
	assert livereload_read_at_least(mut dialer, expected.len)! == expected
}

fn test_livereload_hub_add_rejects_over_cap_and_handles_closed_streams() {
	listener, accepted, mut dialer := livereload_tcp_pair()
	defer {
		listener.close() or {}
		dialer.close() or {}
		accepted.close() or {}
	}

	mut full := &LivereloadHub{}
	for _ in 0 .. veb_livereload_max_streams {
		full.conns << accepted
	}
	assert !full.add(accepted)

	accepted.close() or {}
	mut closed := &LivereloadHub{}
	assert closed.add(accepted)
	assert closed.conns.len == 0

	closed.conns << accepted
	closed.send('dropped')
	assert closed.conns.len == 0
}

fn test_livereload_hub_start_is_idempotent_when_already_started() {
	mut hub := &LivereloadHub{}
	hub.started = true
	hub.start(map[string]string{})
	assert hub.started
}

fn test_livereload_file_state_reads_existing_and_missing_paths() {
	missing := livereload_file_state('/nonexistent/veb_livereload_missing_file')
	assert missing.mtime == 0
	assert missing.size == 0

	existing := livereload_file_state(os.join_path(os.dir(@FILE), 'veb_livereload.js'))
	assert existing.size > 0
}

fn test_livereload_handlers_serve_current_and_script() {
	mut current := Context{}
	current.handle_veb_livereload_current()
	assert current.res.body == veb_livereload_server_start

	mut script := Context{}
	script.handle_veb_livereload_script()
	assert script.res.body == livereload_script()
}

fn test_livereload_events_handler_returns_without_connection() {
	mut ctx := Context{}
	ctx.handle_veb_livereload_events()
	assert ctx.takeover_mode == .manual
	assert ctx.conn == unsafe { nil }
}

fn test_livereload_events_handler_streams_hello_on_live_connection() {
	listener, accepted, mut dialer := livereload_tcp_pair()
	defer {
		listener.close() or {}
		dialer.close() or {}
		accepted.close() or {}
	}
	mut ctx := Context{}
	ctx.conn = accepted
	ctx.handle_veb_livereload_events()
	assert ctx.takeover_mode == .manual
	head := livereload_stream_head()
	assert livereload_read_at_least(mut dialer, head.len)! == head
}
