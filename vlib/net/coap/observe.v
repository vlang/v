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
	path    string
	options ClientOptions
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
// Block2 notifications are assembled before delivery, up to 1 MiB.
// Stale notifications are ignored. A final response without Observe is delivered once.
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
	initial := resp.option(opt_observe) or {
		conn.close() or {}
		return err_no_observe
	}
	if resp.code != code_content || initial.value.len > 3 {
		conn.close() or {}
		return err_no_observe
	}
	mut state := &ObserveState{
		conn:    conn
		mu:      sync.new_mutex()
		done:    sync.new_waitgroup()
		next_id: message_id
		path:    path
		options: c.options
	}
	state.done.add(1)
	spawn observe_loop(mut state, handler, token, option_uint(initial))
	return ObserveHandle{
		token: token
		path:  path
		state: state
	}
}

// RFC 7641 section 3.4 uses 24-bit serial arithmetic and a 128 second freshness window.
fn newer_notification(previous u32, current u32, elapsed time.Duration) bool {
	delta := (current + 0x1000000 - previous) & 0xffffff
	return (delta != 0 && delta < 0x800000) || elapsed > 128 * time.second
}

// Keep reading the observation socket while fetching blocks so a newer
// notification can replace an incomplete representation.
struct ObserveDownload {
mut:
	token   []u8
	acked   bool
	first   Message
	request []u8
	id      u16
	due     time.Time
	delay   time.Duration
	retries int
}

fn (mut state ObserveState) request_next(mut download ObserveDownload, block Block) ! {
	state.mu.lock()
	defer { state.mu.unlock() }
	if state.stopped { return }
	state.next_id = if state.next_id == 0xffff { u16(1) } else { state.next_id + 1 }
	mut request := Message{
		msg_type:   .con
		code:       code_get
		message_id: state.next_id
		token:      download.token
		options:    uri_path_options(state.path)
	}
	request.set_option(Block{ num: block.num + 1, szx: block.szx }.option(opt_block2))
	download.id = request.message_id
	download.acked = false
	download.request = request.encode()!
	download.retries = 0
	download.delay = state.options.timeout
	download.due = time.now().add(download.delay)
	state.conn.write(download.request)!
}

// observe_loop reads notifications for token, acknowledges confirmable ones
// and calls handler. It exits when the observation is cancelled or
// the deregistration reply arrives.
fn observe_loop(mut state ObserveState, handler fn (Message), token []u8, initial u32) {
	defer {
		state.mu.lock()
		state.stopped = true
		state.conn.close() or {}
		state.mu.unlock()
		state.done.done()
	}
	mut last := initial
	mut age := time.new_stopwatch()
	remote := state.conn.sock.remote() or { return }
	expected := remote.str()
	mut buf := []u8{len: 65535}
	mut download := ObserveDownload{}
	for {
		if download.id != 0 && time.now() >= download.due {
			if download.acked || download.retries >= state.options.max_retransmit {
				download = ObserveDownload{}
			} else {
				download.retries++
				download.delay *= 2
				download.due = time.now().add(download.delay)
				state.conn.write(download.request) or {}
			}
		}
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
		if msg.msg_type == .ack {
			if download.id == 0 || msg.message_id != download.id || download.acked { continue }
			if msg.code == code_empty {
				download.acked = true
				download.due = time.now().add(download.delay * 2)
				continue
			}
		}
		follow_up := msg.msg_type == .ack || (msg.option(opt_observe) == none && msg.option(opt_block2) != none)
		if !is_response(msg.code) || (if follow_up {
			download.id == 0 || msg.token != download.token
		} else {
			msg.token != token
		}) {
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
		state.mu.lock()
		stopped := state.stopped
		state.mu.unlock()
		if stopped { break }
		// Separate Block2 responses carry a fresh MID and no Observe option.
		if follow_up {
			block := msg.block(opt_block2) or { continue }
			if msg.code != code_content || !block.is_valid()
				|| int(block.num) * block.size() != download.first.payload.len
				|| !valid_block_payload(block, msg.payload.len)
				|| msg.option(opt_etag) != download.first.option(opt_etag)
				|| download.first.payload.len + msg.payload.len > 1024 * 1024 {
				continue
			}
			download.first.payload << msg.payload
			if block.more {
				state.request_next(mut download, block) or { download = ObserveDownload{} }
			} else {
				download.first.set_option(block.option(opt_block2))
				handler(download.first)
				download = ObserveDownload{}
			}
			continue
		}
		sequence := msg.option(opt_observe) or {
			state.mu.lock()
			deliver := !state.stopped
			state.stopped = true
			state.mu.unlock()
			if deliver { handler(msg) }
			break
		}
		if sequence.value.len > 3 { continue }
		current := option_uint(sequence)
		if !newer_notification(last, current, age.elapsed()) { continue }
		last = current
		age.restart()
		download = ObserveDownload{}
		if block := msg.block(opt_block2) {
			if !block.is_valid() || block.num != 0 || !valid_block_payload(block, msg.payload.len) {
				continue
			}
			if block.more {
				download.first = msg
				download.token = token.clone()
				if msg.option(opt_etag) == none {
					// A delayed separate response has a different MID. Without an ETag,
					// identify its representation by a distinct follow-up token.
					download.token << [u8(current >> 16), u8(current >> 8), u8(current)]
				}
				state.request_next(mut download, block) or { download = ObserveDownload{} }
				continue
			}
		}
		handler(msg)
	}
}

// cancel deregisters the observation with Observe=1 and stops dispatching
// notifications. It is safe to call more than once.
pub fn (mut h ObserveHandle) cancel() ! {
	if h.state == nil {
		return
	}
	h.state.mu.lock()
	if h.state.stopped {
		h.state.mu.unlock()
		return
	}
	h.state.stopped = true
	// Keep the socket alive through the write. The reader closes it on all exit paths.
	defer {
		h.state.mu.unlock()
		h.state.done.wait()
	}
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
}
