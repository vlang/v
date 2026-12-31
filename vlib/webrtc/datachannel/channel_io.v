module datachannel

import time
import webrtc.sctp

// Sending and receiving on a channel, and the routing loop that feeds it.

// send_text sends a string message.
pub fn (mut c Channel) send_text(text string) ! {
	c.send(text.bytes(), true)!
}

// send_binary sends a binary message.
pub fn (mut c Channel) send_binary(data []u8) ! {
	c.send(data, false)!
}

// buffered_amount is how many bytes sent on the channel have not gone out yet.
pub fn (mut c Channel) buffered_amount() u64 {
	c.mu.lock()
	mut manager := c.manager
	c.mu.unlock()
	if manager == unsafe { nil } {
		return 0
	}
	mut association := manager.association
	return association.buffered_amount(c.stream_identifier)
}

// send delivers a message on the channel.
//
// The payload protocol identifier is what carries the string-or-binary
// distinction, not the bytes, which is why an empty string and empty binary
// data stay distinguishable. RFC 8831 gives each an identifier of its own for
// exactly that reason.
pub fn (mut c Channel) send(data []u8, is_string bool) ! {
	c.mu.lock()
	defer { c.mu.unlock() }
	state := c.state
	mut manager := c.manager

	if state != .open {
		return ChannelError{
			reason: .wrong_state
			detail: 'the channel is ${state}, not open'
		}
	}
	if manager == unsafe { nil } {
		return ChannelError{
			reason: .closed
			detail: 'the channel is detached from its manager'
		}
	}

	ppid := if data.len == 0 {
		if is_string { sctp.ppid_string_empty } else { sctp.ppid_binary_empty }
	} else if is_string {
		sctp.ppid_string
	} else {
		sctp.ppid_binary
	}

	manager.association.send(c.stream_identifier, ppid, data, c.channel_type.is_ordered()) or {
		if err is sctp.AssociationError && err.reason in [.too_large, .queue_full] {
			return ChannelError{
				reason: if err.reason == .too_large {
					ChannelErrorReason.too_large
				} else {
					ChannelErrorReason.queue_full
				}
				detail: err.detail
			}
		}
		return ChannelError{
			reason: .closed
			detail: err.msg()
		}
	}
}

// recv returns the next message, waiting up to timeout. Messages that arrived
// before the channel closed are returned before the closed error.
//
// Unread messages take up the receive window, which all channels of a
// connection share. A channel that is never read can therefore fill it and
// stall the others, including the opening of new ones.
pub fn (mut c Channel) recv(timeout time.Duration) !Message {
	timer := time.new_stopwatch()
	for {
		if message := c.try_recv() {
			return message
		}
		if c.state() == .closed {
			// The last message may have been queued since the queue was read.
			return c.try_recv() or {
				return ChannelError{
					reason: .closed
					detail: 'the channel is closed'
				}
			}
		}
		remaining := timeout - timer.elapsed()
		if remaining <= 0 {
			break
		}
		select {
			_ := <-c.arrived {
			}
			remaining {
				break
			}
		}
	}
	return ChannelError{
		reason: .timed_out
		detail: 'no message within ${timeout.milliseconds()}ms'
	}
}

// try_recv returns a message if one is already queued. See recv for what
// leaving messages unread does to other channels.
pub fn (mut c Channel) try_recv() ?Message {
	c.mu.lock()
	if c.queue_head == c.queue.len {
		c.mu.unlock()
		return none
	}
	next := c.queue[c.queue_head]
	c.queue[c.queue_head] = QueuedMessage{}
	c.queue_head++
	if c.queue_head * 2 >= c.queue.len {
		c.queue = c.queue[c.queue_head..].clone()
		c.queue_head = 0
	}
	if c.queue.len > c.queue_head {
		c.signal_arrival()
	}
	released := c.released
	mut manager := c.manager
	c.mu.unlock()
	if !released {
		manager.association.release(next.charged, 1)
	}
	return next.message
}

// signal_arrival wakes one waiting recv. The caller must hold the mutex.
fn (mut c Channel) signal_arrival() {
	if c.state == .closed {
		return
	}
	select {
		c.arrived <- true {
		}
		else {
		}
	}
}

// release_queue gives back the window space of every unread message. They stay
// readable.
fn (mut c Channel) release_queue() {
	c.mu.lock()
	if c.released {
		c.mu.unlock()
		return
	}
	c.released = true
	mut bytes := 0
	for item in c.queue[c.queue_head..] {
		bytes += item.charged
	}
	messages := c.queue.len - c.queue_head
	mut manager := c.manager
	c.mu.unlock()
	if messages > 0 {
		manager.association.release(bytes, messages)
	}
}

// close starts the outgoing reset. Stream identifiers remain reserved for
// the lifetime of the association even after both directions have reset.
//
// Messages that have already arrived can still be read. Later ones are
// discarded.
pub fn (mut c Channel) close() {
	c.mu.lock()
	if c.state in [.closing, .closed] {
		c.mu.unlock()
		return
	}
	c.state = .closing
	mut manager := c.manager
	c.mu.unlock()
	// The peer finishes its side only after its remaining data has arrived,
	// which it can't while the window is full. The space is given back now
	// and not when the close completes.
	c.release_queue()
	if manager == unsafe { nil } || !manager.association.reset_stream(c.stream_identifier) {
		c.mark_closed()
	}
}

// handle_reset answers a peer's reset with our own (RFC 8831 section 6.7).
// Either direction can complete first, including when both ends close at once.
fn (mut c Channel) handle_reset(event sctp.StreamEvent) {
	if event == .reset_denied {
		c.mark_closed()
		return
	}
	if event in [.incoming_reset, .all_incoming_reset] {
		c.close()
	}
	c.mu.lock()
	if event == .outgoing_reset {
		c.outgoing_reset = true
	} else {
		c.incoming_reset = true
	}
	done := c.incoming_reset && c.outgoing_reset
	c.mu.unlock()
	if done { c.mark_closed() }
}

fn (mut c Channel) mark_open() {
	c.mu.lock()
	if c.state == .connecting {
		c.state = .open
	}
	c.mu.unlock()
}

fn (mut c Channel) mark_closed() {
	c.mu.lock()
	if c.state == .closed {
		c.mu.unlock()
		return
	}
	c.state = .closed
	c.arrived.close()
	c.mu.unlock()
	c.release_queue()
}

// deliver queues a message for the application. It reports false for a channel
// that no longer takes any and the caller then releases the message.
//
// A connecting channel does take them: the peer may send as soon as it has the
// OPEN and unordered data can overtake its acknowledgement.
fn (mut c Channel) deliver(message Message, charged int) bool {
	c.mu.lock()
	defer { c.mu.unlock() }
	if c.state !in [.connecting, .open] || c.incoming_reset {
		return false
	}
	c.queue << QueuedMessage{
		message: message
		charged: charged
	}
	c.signal_arrival()
	return true
}

// run is the routing loop: it reads the association and dispatches what
// arrives to the right channel.
fn (mut m Manager) run() {
	for {
		if m.is_closed() {
			return
		}
		message := m.association.recv(50 * time.millisecond) or {
			if err is sctp.AssociationError && err.reason == .timed_out {
				continue
			}
			// The association is gone. Every channel on it is finished.
			m.log.debug('association ended: ${err.msg()}')
			m.shut_all_channels()
			return
		}
		m.route(message)
	}
}

// route dispatches one SCTP message.
fn (mut m Manager) route(message sctp.Message) {
	if message.event == .all_incoming_reset {
		m.mu.lock()
		mut channels := m.channels.values()
		m.mu.unlock()
		for mut channel in channels {
			channel.handle_reset(message.event)
		}
		return
	}
	if message.payload_protocol_identifier == sctp.ppid_dcep {
		m.association.release(message.data.len, 1)
		m.handle_dcep(message)
		return
	}

	m.mu.lock()
	mut channel := m.channels[message.stream_identifier] or {
		m.mu.unlock()
		// The peer still needs our reset to finish closing even if we
		// never registered its channel (RFC 8831 section 6.7).
		if message.event == .incoming_reset {
			m.association.reset_stream(message.stream_identifier)
		}
		if message.event != .data {
			return
		}
		m.association.release(message.data.len, 1)
		// Data for a stream with no channel. A peer that opens a channel and
		// sends on it in the same flight can produce this legitimately when the
		// OPEN is still being processed; there is nothing useful to do but drop
		// it, and the channel's reliability guarantees do not extend to before
		// it existed.
		m.log.debug('dropped ${message.data.len} bytes for stream ${message.stream_identifier}, which has no channel')
		return
	}
	m.mu.unlock()

	if message.event != .data {
		channel.handle_reset(message.event)
		return
	}
	is_string := message.payload_protocol_identifier == sctp.ppid_string
		|| message.payload_protocol_identifier == sctp.ppid_string_empty
		|| message.payload_protocol_identifier == sctp.ppid_string_partial
	// An empty message is carried as one padding byte under its own identifier,
	// so the byte is dropped here and the application sees the empty message it
	// was sent.
	empty := message.payload_protocol_identifier == sctp.ppid_string_empty
		|| message.payload_protocol_identifier == sctp.ppid_binary_empty
	data := if empty { []u8{} } else { message.data }

	if !channel.deliver(Message{ is_string: is_string, data: data }, message.data.len) {
		m.association.release(message.data.len, 1)
		m.log.debug('channel on stream ${message.stream_identifier} is closing; discarded ${data.len} bytes')
	}
}

// handle_dcep processes a channel establishment message.
fn (mut m Manager) handle_dcep(message sctp.Message) {
	if is_ack(message.data) {
		m.mu.lock()
		mut channel := m.channels[message.stream_identifier] or {
			m.mu.unlock()
			m.log.debug('acknowledgement for stream ${message.stream_identifier}, which has no channel')
			return
		}
		m.mu.unlock()
		channel.mark_open()
		return
	}

	open := Open.decode(message.data) or {
		m.log.debug('malformed channel open on stream ${message.stream_identifier}: ${err.msg()}')
		return
	}

	m.mu.lock()
	if m.channels.len >= m.config.max_channels {
		m.mu.unlock()
		m.log.warn('refusing a channel on stream ${message.stream_identifier}: already carrying ${m.config.max_channels}')
		return
	}
	if message.stream_identifier in m.channels {
		m.mu.unlock()
		// Both ends opened a channel on the same stream. That should not happen
		// - the identifier parity keeps the two sides apart - so it is a peer
		// bug, and taking the existing channel's stream would be worse.
		m.log.warn('the peer opened a channel on stream ${message.stream_identifier}, which is already in use')
		return
	}
	mut channel := &Channel{
		manager:           m
		state:             .open
		stream_identifier: message.stream_identifier
		label:             open.label
		protocol:          open.protocol
		channel_type:      open.channel_type
	}
	m.channels[message.stream_identifier] = channel
	m.mu.unlock()

	// A channel is one thing with one policy, so what the peer asked for
	// applies to what we send on it too.
	m.apply_negotiated_reliability(message.stream_identifier, open.channel_type,
		open.reliability_parameter)

	m.association.send(message.stream_identifier, sctp.ppid_dcep, ack_message(), true) or {
		m.log.warn('could not acknowledge the channel on stream ${message.stream_identifier}: ${err.msg()}')
		channel.mark_closed()
		m.forget(message.stream_identifier)
		return
	}
	m.log.debug('peer opened channel "${open.label}" on stream ${message.stream_identifier}')

	select {
		m.incoming <- channel {
		}
		else {
			m.log.warn('the incoming channel queue is full; channel "${open.label}" was dropped')
			channel.mark_closed()
			m.forget(message.stream_identifier)
		}
	}
}

// shut_all_channels closes every channel, for when the association ends.
fn (mut m Manager) shut_all_channels() {
	m.mu.lock()
	// set under the same lock and no channel can be added after the list is taken
	m.ended = true
	mut channels := m.channels.values()
	m.mu.unlock()
	for mut channel in channels {
		channel.mark_closed()
	}
}
