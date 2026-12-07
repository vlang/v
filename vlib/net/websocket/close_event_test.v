module websocket

import net
import time

struct CloseEvents {
mut:
	codes   []int
	reasons []string
}

fn record_close_event(mut ws Client, code int, reason string, mut events CloseEvents) ! {
	assert ws.get_state() == .closed
	events.codes << code
	events.reasons << reason.clone()
}

fn test_peer_close_reports_received_code_once() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	mut socket := net.dial_tcp(listener.addr()!.str())!
	mut peer := listener.accept()!
	defer { peer.close() or {} }
	socket.set_read_timeout(2 * time.second)
	socket.set_write_timeout(2 * time.second)
	mut ws := Client{ conn: socket }
	ws.set_state(.open)
	defer { ws.dispose() }
	mut events := CloseEvents{}
	ws.on_close_ref(record_close_event, &events)
	// A normal, unmasked server close frame carries application code 4000.
	peer.write([u8(0x88), 5, 0x0f, 0xa0, `b`, `y`, `e`])!
	ws.listen()!
	assert events.codes == [4000]
	assert events.reasons == ['bye']
	assert ws.get_state() == .closed
}

fn test_unexpected_disconnect_reports_abnormal_close_once() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	mut socket := net.dial_tcp(listener.addr()!.str())!
	mut peer := listener.accept()!
	socket.set_read_timeout(2 * time.second)
	mut ws := Client{ conn: socket }
	ws.set_state(.open)
	defer { ws.dispose() }
	mut events := CloseEvents{}
	ws.on_close_ref(record_close_event, &events)
	peer.close()!
	if _ := ws.listen() {
		assert false, 'disconnect without a close frame must report a read error'
	}
	assert events.codes == [1006]
	assert ws.get_state() == .closed
}
