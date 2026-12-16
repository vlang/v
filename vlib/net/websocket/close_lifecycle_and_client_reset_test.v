module websocket

import net
import time

struct LifecycleClose {
	code   int
	reason string
	state  State
}

fn lifecycle_pair() !(&Client, &net.TcpConn) {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	mut peer := net.dial_tcp(listener.addr()!.str())!
	mut socket := listener.accept()!
	peer.set_read_timeout(2 * time.second)
	peer.set_write_timeout(2 * time.second)
	socket.set_read_timeout(net.infinite_timeout)
	socket.set_write_timeout(2 * time.second)
	return &Client{
		conn:         socket
		client_state: ClientState{ state: .open }
	}, peer
}

fn lifecycle_events(mut ws Client) chan LifecycleClose {
	events := chan LifecycleClose{cap: 4}
	ws.on_close(fn [events] (mut client Client, code int, reason string) ! {
		events <- LifecycleClose{ code: code, reason: reason.clone(), state: client.get_state() }
	})
	return events
}

fn lifecycle_event(events chan LifecycleClose) !LifecycleClose {
	select {
		event := <-events {
			return event
		}
		3 * time.second {
			return error('timed out waiting for close event')
		}
	}
	return error('missing close event')
}

fn lifecycle_wait(events chan bool) ! {
	select {
		_ := <-events {
		}
		3 * time.second {
			return error('timed out waiting for listener')
		}
	}
}

fn lifecycle_listen(mut ws Client) chan bool {
	done := chan bool{cap: 1}
	spawn fn [mut ws, done] () {
		ws.listen() or {}
		done <- true
	}()
	return done
}

fn lifecycle_assert_no_more_events(events chan LifecycleClose) {
	select {
		event := <-events {
			assert false, 'duplicate close: ${event.code}'
		}
		else {
		}
	}
}

fn test_peer_close_preserves_code_and_reason_once() ! {
	mut ws, mut peer := lifecycle_pair()!
	defer { peer.close() or {} }
	events := lifecycle_events(mut ws)
	peer.write([u8(0x88), 5, 0x0f, 0xa0, `b`, `y`, `e`])!
	ws.listen()!
	event := lifecycle_event(events)!
	assert event.code == 4000
	assert event.reason == 'bye'
	assert event.state == .closed
	lifecycle_assert_no_more_events(events)
}

fn test_peer_disconnect_without_close_frame_is_abnormal() ! {
	mut ws, mut peer := lifecycle_pair()!
	events := lifecycle_events(mut ws)
	peer.close()!
	ws.listen() or {}
	event := lifecycle_event(events)!
	assert event.code == 1006
	assert event.state == .closed
	lifecycle_assert_no_more_events(events)
}

fn test_close_wakes_listener_while_peer_stays_open() ! {
	mut ws, mut peer := lifecycle_pair()!
	defer { peer.close() or {} }
	events := lifecycle_events(mut ws)
	ready := chan bool{cap: 1}
	ws.on_message(fn [ready] (mut client Client, message &Message) ! {
		ready <- true
	})
	done := lifecycle_listen(mut ws)
	peer.write([u8(0x81), 1, `x`])!
	lifecycle_wait(ready)!
	ws.close(4001, 'local close')!
	lifecycle_wait(done)!
	event := lifecycle_event(events)!
	assert event.code == 4001
	assert event.reason == 'local close'
	assert event.state == .closed
	lifecycle_assert_no_more_events(events)
}

fn test_close_preserves_reader_fragments_until_callback_returns() ! {
	mut ws, mut peer := lifecycle_pair()!
	defer { peer.close() or {} }
	events := lifecycle_events(mut ws)
	ready := chan bool{cap: 1}
	release := chan bool{cap: 1}
	ws.on_message(fn [ready, release] (mut client Client, message &Message) ! {
		assert message.opcode == .pong
		assert client.fragments.len == 1
		ready <- true
		lifecycle_wait(release)!
		assert client.fragments.len == 1
		assert client.fragments[0].data.bytestr() == 'part'
	})
	done := lifecycle_listen(mut ws)
	// A control frame interrupts reassembly without consuming its fragments.
	peer.write([u8(0x01), 4, `p`, `a`, `r`, `t`, 0x8a, 1, `x`])!
	lifecycle_wait(ready)!
	ws.close(1000, 'stop reader')!
	still_owned := rlock ws.client_state {
		!ws.client_state.transport_closed
	}
	assert still_owned
	assert ws.get_state() == .closing
	// The descriptor is shut down but remains open until the reader leaves.
	ws.conn.addr()!
	release <- true
	lifecycle_wait(done)!
	assert ws.fragments.len == 0
	assert !ws.has_socket()
	assert lifecycle_event(events)!.code == 1000
	lifecycle_assert_no_more_events(events)
}

fn test_concurrent_close_requests_emit_one_event() ! {
	mut ws, mut peer := lifecycle_pair()!
	defer { peer.close() or {} }
	events := lifecycle_events(mut ws)
	ready := chan bool{cap: 1}
	ws.on_message(fn [ready] (mut client Client, message &Message) ! { ready <- true })
	done := lifecycle_listen(mut ws)
	peer.write([u8(0x81), 1, `x`])!
	lifecycle_wait(ready)!
	mut closers := []thread{}
	for code in [4001, 4002] {
		closers << spawn fn [mut ws, code] () { ws.close(code, 'racing close') or {} }()
	}
	closers.wait()
	lifecycle_wait(done)!
	event := lifecycle_event(events)!
	assert event.code in [4001, 4002]
	assert event.state == .closed
	lifecycle_assert_no_more_events(events)
}

fn test_plain_client_reset_keeps_tls_uninitialized() ! {
	mut client := new_client('ws://127.0.0.1:1')!
	defer { client.dispose() }
	assert !client.is_ssl
	assert isnil(client.ssl_conn)
	client.reset_state()!
	assert isnil(client.ssl_conn)
}

fn test_accepted_plain_client_close_keeps_tls_uninitialized() ! {
	mut server := new_server(.ip, 0, '')
	server.ls = net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { server.ls.close() or {} }
	mut peer := net.dial_tcp(server.ls.addr()!.str())!
	defer { peer.close() or {} }
	mut client := server.accept_new_client()!
	defer { client.dispose() }
	assert client.is_server
	assert !client.is_ssl
	assert isnil(client.ssl_conn)
	client.close(1000, 'done')!
	assert client.get_state() == .closed
	assert isnil(client.ssl_conn)
}

fn test_tls_client_reset_initializes_reconnect_context() ! {
	mut client := new_client('wss://127.0.0.1:1')!
	defer { client.dispose() }
	assert client.is_ssl
	assert !isnil(client.ssl_conn)
	previous := client.ssl_conn
	client.ssl_conn.shutdown() or {}
	client.reset_state()!
	assert !isnil(client.ssl_conn)
	assert client.ssl_conn != previous
}
