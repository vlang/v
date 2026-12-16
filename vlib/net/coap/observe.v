module coap

import net
import sync
import time

// observe_poll_interval bounds how long the notification thread waits for a
// datagram before checking whether the observation was cancelled.
const observe_poll_interval = 100 * time.millisecond

// ObserveState is the heap state shared by an ObserveHandle and its
// notification thread.
struct ObserveState {
mut:
	conn    &net.UdpConn    = unsafe { nil }
	mu      &sync.Mutex     = unsafe { nil }
	done    &sync.WaitGroup = unsafe { nil }
	stopped bool
	next_id u16
}

// ObserveHandle is an active observation. cancel stops it and deregisters
// from the server.
pub struct ObserveHandle {
pub:
	token []u8
mut:
	path  string
	state &ObserveState = unsafe { nil }
}

// observe registers an observation of path and dispatches notifications
// matching the registration token to handler from a background thread.
pub fn (mut c Client) observe(path string, handler fn (Message)) !ObserveHandle {
	mut conn := net.dial_udp(c.address)!
	token := c.next_token()
	message_id := c.next_message_id()
	mut options := uri_path_options(path)
	options << uint_option(opt_observe, 0)
	options.sort(a.number < b.number)
	request := Message{
		msg_type:   MessageType.con
		code:       code_get
		message_id: message_id
		token:      token
		options:    options
	}
	resp := exchange_on(mut conn, request, c.options.timeout, c.options.max_retransmit,
		true) or {
		conn.close() or {}
		return err
	}
	if resp.code != code_content || resp.option(opt_observe) == none {
		conn.close() or {}
		return err_no_observe
	}
	mut state := &ObserveState{
		conn:    conn
		mu:      sync.new_mutex()
		done:    sync.new_waitgroup()
		next_id: message_id
	}
	state.done.add(1)
	spawn observe_loop(state, handler, token)
	return ObserveHandle{
		token: token
		path:  path
		state: state
	}
}

// observe_loop reads notifications for token, acknowledges confirmable ones
// and calls handler. It exits when the observation is cancelled or
// the deregistration reply arrives.
fn observe_loop(state &ObserveState, handler fn (Message), token []u8) {
	defer { state.done.done() }
	remote := state.conn.sock.remote() or { return }
	expected := remote.str()
	mut buf := []u8{len: 65535}
	for {
		state.conn.set_read_deadline(time.now().add(observe_poll_interval))
		n, from := state.conn.read(mut buf) or {
			state.mu.lock()
			stopped_now := state.stopped
			state.mu.unlock()
			if stopped_now {
				break
			}
			continue
		}
		if from.str() != expected {
			continue
		}
		msg := decode(buf[..n]) or { continue }
		if !is_response(msg.code) || msg.token != token {
			continue
		}
		match msg.msg_type {
			.con {
				ack := Message{
					msg_type:   MessageType.ack
					code:       code_empty
					message_id: msg.message_id
				}
				if ack_data := ack.encode() {
					state.conn.write(ack_data) or {}
				}
			}
			else {}
		}
		if msg.option(opt_observe) == none {
			// A response without Observe ends the observation (or answers the
			// deregistration request).
			break
		}
		handler(msg)
	}
}

// cancel deregisters the observation with Observe=1 and stops dispatching
// notifications. It is safe to call more than once.
pub fn (mut h ObserveHandle) cancel() ! {
	if h.state == unsafe { nil } {
		return
	}
	h.state.mu.lock()
	if h.state.stopped {
		h.state.mu.unlock()
		return
	}
	h.state.stopped = true
	h.state.mu.unlock()
	mut options := uri_path_options(h.path)
	options << uint_option(opt_observe, 1)
	options.sort(a.number < b.number)
	h.state.next_id = if h.state.next_id == 0xffff { u16(1) } else { h.state.next_id + 1 }
	request := Message{
		msg_type:   MessageType.con
		code:       code_get
		message_id: h.state.next_id
		token:      h.token
		options:    options
	}
	h.state.conn.write(request.encode()!)!
	h.state.done.wait()
	h.state.conn.close()!
}
