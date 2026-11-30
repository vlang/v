module utp

import crypto.rand

// State is the phase of a uTP connection as seen by this endpoint.
pub enum State {
	closed
	syn_sent
	syn_received
	connected
	closing
}

// EventKind identifies a connection-level notification delivered through Output.
pub enum EventKind {
	connected
	eof
	reset
	closed
}

// Event is a single connection-level notification for the caller to handle.
pub struct Event {
pub:
	kind EventKind
}

// Config holds the immutable parameters used to create a Conn.
pub struct Config {
pub:
	mtu                    int = 1400
	local_id               ?u16
	peer_id                ?u16
	max_retransmits        int = 8
	receive_buffer_packets int = 64
}

// Datagram is one encoded uTP packet ready to be handed to the transport below.
pub struct Datagram {
pub:
	bytes []u8
}

// AssignedPacket is an accepted payload whose DATA sequence number has already
// been reserved. close() reserves these before the FIN so that EOF is always
// the last sequence number of the stream.
struct AssignedPacket {
	seq_nr  u16
	payload []u8
}

// Output is the result of every Conn method: packets to send, events to handle
// and the absolute time at which the caller should next invoke on_timeout.
pub struct Output {
pub mut:
	outgoing     []Datagram
	events       []Event
	next_timeout ?i64 // absolute microseconds on the caller's clock
}

// Conn is a single uTP connection. It owns no sockets and reads no clock; every
// time-bearing method takes the current time in microseconds from the caller.
@[heap]
pub struct Conn {
mut:
	state       State
	is_client   bool
	recv_id     u16
	send_id     u16
	seq_nr      u16
	ack_nr      u16
	initial_seq u16
	sender      Sender
	receiver    Receiver
	pending     []u8
	assigned    []AssignedPacket
	fin_emitted bool
	// syn_id, syn_seq and syn_reply_wire let the server answer a retransmitted
	// opening SYN after it has already switched to the established connection
	// ids, without resetting the established stream.
	syn_id          ?u16
	syn_seq         u16
	syn_reply_wire  []u8
	peer_window     u32
	fin_received    bool
	eof_emitted     bool
	eof_seq         ?u16
	our_fin_seq     ?u16
	closed_emitted  bool
	control_wire    []u8
	control_due_us  i64
	control_retries int
	control_active  bool
}

// random_id returns a fresh 16-bit connection id from the OS entropy source.
fn random_id() !u16 {
	b := rand.bytes(2)!
	return (u16(b[0]) << 8) | u16(b[1])
}

// add_out stamps a packet with the caller's clock and appends its wire form to
// the outgoing list. timestamp carries only the low 32 bits of now_us, exactly
// as BEP 29 specifies.
fn (mut c Conn) add_out(mut out Output, mut packet Packet, now_us i64) ! {
	packet.timestamp = u32(now_us)
	mut reply := c.sender.reply_micro_us
	if reply < 0 {
		reply = 0
	}
	if reply > i64(0xffff_ffff) {
		reply = i64(0xffff_ffff)
	}
	packet.timestamp_diff = u32(reply)
	out.outgoing << Datagram{ bytes: encode(&packet)! }
}

// note_in measures the peer -> us delay from the 32-bit wire timestamp. Both
// values are interpreted modulo 2^32 so a wall-clock microsecond timebase works
// instead of requiring the caller to pass a small elapsed counter.
fn (mut c Conn) note_in(packet &Packet, now_us i64) {
	mut delta := i64(u32(now_us)) - i64(packet.timestamp)
	if delta < 0 {
		delta += i64(0x1_0000_0000)
	}
	// Values above half the range are negative delays (clock skew or a stale
	// packet); they are not usable delay samples.
	if delta > i64(0x7fff_ffff) {
		delta -= i64(0x1_0000_0000)
	}
	c.sender.reply_micro_us = if delta > 0 { delta } else { i64(0) }
}

// sync_ack mirrors the receiver's cumulative acknowledgement into the Conn.
fn (mut c Conn) sync_ack() {
	c.ack_nr = c.receiver.ack_nr
}

// emit_data sends one data packet without adding an inflight entry. Retransmits
// must call Sender.mark_retransmit first so the timer and attempt count move.
fn (mut c Conn) emit_data(mut out Output, seq_nr u16, payload []u8, now_us i64) ! {
	mut p := new_data(c.send_id, seq_nr, c.receiver.ack_nr, u32(c.receiver.remaining_bytes()), payload)
	c.add_out(mut out, mut p, now_us)!
}

// eof_reached reports whether every sequence number up to the peer's FIN has
// been acknowledged. A FIN that arrives behind a gap must not close early.
fn (c &Conn) eof_reached() bool {
	seq := c.eof_seq or {
		return false
	}
	return seq_diff(c.receiver.ack_nr, seq) >= 0
}

// flush_closed delivers the terminal events once a FIN has been seen, all its
// predecessors have arrived and all readable bytes have been drained.
fn (mut c Conn) flush_closed(mut out Output) {
	if c.closed_emitted || !c.fin_received || !c.eof_reached() || c.receiver.ready.len > 0 {
		return
	}
	if !c.eof_emitted {
		out.events << Event{ kind: .eof }
		c.eof_emitted = true
	}
	out.events << Event{ kind: .closed }
	c.closed_emitted = true
	c.state = .closed
	c.control_active = false
}

// flush_pending sends as much of the outbound byte queue as the peer's
// advertised window and our congestion window allow. Chunks whose sequence
// numbers were reserved by close() go first; the FIN is emitted only once every
// reserved chunk and unassigned payload has been put on the wire.
fn (mut c Conn) flush_pending(mut out Output, now_us i64) ! {
	for c.assigned.len > 0 && c.sender.can_send(c.peer_window) {
		item := c.assigned[0]
		c.assigned = c.assigned[1..].clone()
		c.sender.on_send(item.seq_nr, item.payload, now_us)
		c.emit_data(mut out, item.seq_nr, item.payload, now_us)!
	}
	for c.pending.len > 0 && c.sender.can_send(c.peer_window) {
		mut n := c.sender.packet_size
		if n > c.pending.len {
			n = c.pending.len
		}
		chunk := c.pending[..n].clone()
		c.pending = c.pending[n..].clone()
		seq := c.seq_nr
		c.seq_nr = seq_add(c.seq_nr, u16(1))
		c.sender.on_send(seq, chunk, now_us)
		c.emit_data(mut out, seq, chunk, now_us)!
	}
	if c.state == .closing && !c.fin_emitted && c.assigned.len == 0 && c.pending.len == 0 {
		if seq := c.our_fin_seq {
			mut fin := new_fin(c.send_id, seq, c.receiver.ack_nr, u32(c.receiver.remaining_bytes()))
			c.add_out(mut out, mut fin, now_us)!
			c.fin_emitted = true
			c.arm_control(out.outgoing[out.outgoing.len - 1].bytes, now_us)
		}
	}
}

// flush_window_update advertises capacity freed by read(). Every packet this
// Conn emits already carries the current window, so a bare STATE is only needed
// when the current entry point would otherwise emit nothing.
fn (mut c Conn) flush_window_update(mut out Output, now_us i64) ! {
	if !c.receiver.window_update {
		return
	}
	c.receiver.window_update = false
	if c.state == .closed || out.outgoing.len > 0 {
		return
	}
	mut p := new_state(c.send_id, c.seq_nr, c.receiver.ack_nr, u32(c.receiver.remaining_bytes()))
	c.add_out(mut out, mut p, now_us)!
}

// process_ack applies the peer's cumulative acknowledgement and SACK bitfield,
// then retransmits any packet the sender marked as lost.
fn (mut c Conn) process_ack(mut out Output, packet &Packet, now_us i64) ! {
	bitfield := sack_bitfield(packet)
	res := c.sender.on_ack(packet.ack_nr, bitfield, now_us)
	for lost in res.lost {
		resent := c.sender.mark_retransmit(lost.seq_nr, now_us) or { continue }
		c.emit_data(mut out, resent.seq_nr, resent.payload, now_us)!
	}
}

// arm_control remembers a SYN or FIN wire packet so on_timeout can retry it.
// Control packets are not part of the data sender's inflight window.
fn (mut c Conn) arm_control(wire []u8, now_us i64) {
	c.control_wire = wire.clone()
	c.control_due_us = now_us + c.sender.effective_timeout_us()
	c.control_retries = 0
	c.control_active = true
}

// retry_control resends a stalled SYN or FIN, backing off after each attempt.
fn (mut c Conn) retry_control(mut out Output, now_us i64) {
	if !c.control_active || now_us < c.control_due_us {
		return
	}
	out.outgoing << Datagram{ bytes: c.control_wire.clone() }
	c.control_retries++
	if c.control_retries >= c.sender.max_retransmits {
		c.control_active = false
		return
	}
	mut factor := i64(1)
	for _ in 0 .. c.control_retries {
		factor *= 2
	}
	c.control_due_us = now_us + c.sender.effective_timeout_us() * factor
}

// next_deadline returns the earlier of the data timer and the control timer.
fn (c &Conn) next_deadline(data_due ?i64) ?i64 {
	mut best := data_due
	if c.control_active {
		if due := best {
			if c.control_due_us < due {
				best = c.control_due_us
			}
		} else {
			best = c.control_due_us
		}
	}
	return best
}

// new_client creates a Conn in syn_sent. When config.local_id is absent a
// random connection id is generated; send_id is always one greater than recv_id.
pub fn new_client(config Config) !&Conn {
	recv_id := config.local_id or { random_id()! }
	c := &Conn{
		state:           .syn_sent
		is_client:       true
		recv_id:         recv_id
		send_id:         seq_add(recv_id, u16(1))
		seq_nr:          u16(1)
		ack_nr:          u16(0)
		initial_seq:     u16(1)
		sender:          new_sender(config.mtu, config.max_retransmits, u16(1))
		receiver:        new_receiver(u16(0), config.receive_buffer_packets, config.mtu)
		pending:         []u8{}
		assigned:        []AssignedPacket{}
		syn_seq:         u16(0)
		syn_reply_wire:  []u8{}
		peer_window:     u32(4 * config.mtu)
		eof_emitted:     false
		closed_emitted:  false
		control_wire:    []u8{}
		control_retries: 0
		control_active:  false
	}
	return c
}

// new_server creates a Conn in syn_received, waiting for the client's SYN. The
// initial send sequence is config.local_id or a random 16-bit value.
pub fn new_server(config Config) !&Conn {
	initial := config.local_id or { random_id()! }
	c := &Conn{
		state:           .syn_received
		is_client:       false
		recv_id:         u16(0)
		send_id:         u16(0)
		seq_nr:          initial
		ack_nr:          u16(0)
		initial_seq:     initial
		sender:          new_sender(config.mtu, config.max_retransmits, initial)
		receiver:        new_receiver(u16(0), config.receive_buffer_packets, config.mtu)
		pending:         []u8{}
		assigned:        []AssignedPacket{}
		syn_seq:         u16(0)
		syn_reply_wire:  []u8{}
		peer_window:     u32(4 * config.mtu)
		eof_emitted:     false
		closed_emitted:  false
		control_wire:    []u8{}
		control_retries: 0
		control_active:  false
	}
	return c
}

// start emits the client's opening ST_SYN and advances its send sequence. A
// server starts silently and waits for the SYN instead.
pub fn (mut c Conn) start(now_us i64) !Output {
	mut out := Output{}
	c.flush_closed(mut out)
	if c.is_client {
		mut p := new_syn(c.recv_id, c.seq_nr)
		p.window_size = u32(c.receiver.remaining_bytes())
		c.seq_nr = seq_add(c.seq_nr, u16(1))
		c.add_out(mut out, mut p, now_us)!
		if out.outgoing.len > 0 {
			c.arm_control(out.outgoing[0].bytes, now_us)
		}
	}
	c.flush_window_update(mut out, now_us)!
	out.next_timeout = c.next_deadline(c.sender.next_due_us())
	return out
}

// on_datagram consumes one incoming wire packet and returns the packets and
// events it caused. Packets after the handshake must carry recv_id; the server
// accepts the opening SYN with any connection id and derives its ids from it.
// A retransmitted opening SYN is recognized before that established-id check
// and gets the stored handshake reply again.
pub fn (mut c Conn) on_datagram(data []u8, now_us i64) !Output {
	mut out := Output{}
	c.flush_closed(mut out)
	packet := decode(data)!
	handshake_syn := c.state == .syn_received && packet.typ == st_syn
	mut duplicate_syn := false
	if packet.typ == st_syn && c.state == .connected {
		if id := c.syn_id {
			duplicate_syn = packet.connection_id == id && packet.seq_nr == c.syn_seq
		}
	}
	if !handshake_syn && !duplicate_syn && packet.connection_id != c.recv_id {
		return error('utp: connection id ${packet.connection_id} does not match ${c.recv_id}')
	}
	if !duplicate_syn {
		c.peer_window = packet.window_size
	}
	c.note_in(&packet, now_us)

	if packet.typ == st_syn {
		if handshake_syn {
			c.recv_id = seq_add(packet.connection_id, u16(1))
			c.send_id = packet.connection_id
			c.seq_nr = c.initial_seq
			c.ack_nr = packet.seq_nr
			c.receiver.ack_nr = packet.seq_nr
			c.syn_id = packet.connection_id
			c.syn_seq = packet.seq_nr
			mut p := new_state(c.send_id, c.seq_nr, c.ack_nr, u32(c.receiver.remaining_bytes()))
			c.seq_nr = seq_add(c.seq_nr, u16(1))
			c.state = .connected
			c.add_out(mut out, mut p, now_us)!
			c.syn_reply_wire = out.outgoing[out.outgoing.len - 1].bytes.clone()
			out.events << Event{ kind: .connected }
		} else if duplicate_syn && c.syn_reply_wire.len > 0 {
			out.outgoing << Datagram{ bytes: c.syn_reply_wire.clone() }
		}
	} else if packet.typ == st_state {
		if c.state == .syn_sent {
			c.ack_nr = packet.seq_nr
			c.receiver.ack_nr = packet.seq_nr
			c.state = .connected
			c.control_active = false
			out.events << Event{ kind: .connected }
		}
		if fin_seq := c.our_fin_seq {
			if c.state == .closing && c.fin_emitted && !c.closed_emitted && seq_diff(packet.ack_nr, fin_seq) >= 0 {
				out.events << Event{ kind: .closed }
				c.closed_emitted = true
				c.state = .closed
				c.control_active = false
			}
		}
		c.sender.on_delay_sample(packet.timestamp_diff, now_us)
		c.process_ack(mut out, &packet, now_us)!
		c.flush_pending(mut out, now_us)!
	} else if packet.typ == st_data {
		c.receiver.on_data(packet.seq_nr, packet.payload)
		c.sync_ack()
		c.sender.on_delay_sample(packet.timestamp_diff, now_us)
		c.process_ack(mut out, &packet, now_us)!
		gap := c.receiver.buffered.len > 0
		mut p := new_state(c.send_id, c.seq_nr, c.receiver.ack_nr, u32(c.receiver.remaining_bytes()))
		if gap {
			if ext := c.receiver.sack() {
				p.extensions << ext
			}
		}
		c.add_out(mut out, mut p, now_us)!
		c.flush_pending(mut out, now_us)!
	} else if packet.typ == st_fin {
		c.receiver.on_data(packet.seq_nr, packet.payload)
		c.fin_received = true
		c.eof_seq = packet.seq_nr
		c.sync_ack()
		c.sender.on_delay_sample(packet.timestamp_diff, now_us)
		c.process_ack(mut out, &packet, now_us)!
		gap := c.receiver.buffered.len > 0
		mut p := new_state(c.send_id, c.seq_nr, c.receiver.ack_nr, u32(c.receiver.remaining_bytes()))
		if gap {
			if ext := c.receiver.sack() {
				p.extensions << ext
			}
		}
		c.add_out(mut out, mut p, now_us)!
		c.flush_closed(mut out)
	} else if packet.typ == st_reset {
		c.state = .closed
		c.control_active = false
		out.events << Event{ kind: .reset }
	}
	c.flush_closed(mut out)
	c.flush_window_update(mut out, now_us)!
	out.next_timeout = c.next_deadline(c.sender.next_due_us())
	return out
}

// write queues payload for transmission and flushes whatever the windows allow.
// Once close() has reserved the FIN sequence, no further bytes may be accepted.
pub fn (mut c Conn) write(payload []u8, now_us i64) !Output {
	mut out := Output{}
	c.flush_closed(mut out)
	if payload.len > 0 && (c.our_fin_seq != none || c.state == .closing || c.state == .closed) {
		return error('utp: write after close')
	}
	c.pending << payload
	c.flush_pending(mut out, now_us)!
	c.flush_closed(mut out)
	c.flush_window_update(mut out, now_us)!
	out.next_timeout = c.next_deadline(c.sender.next_due_us())
	return out
}

// read pops the next fully ordered payload delivered by the peer, if any.
pub fn (mut c Conn) read() ?[]u8 {
	return c.receiver.pop_ready()
}

// on_timeout retransmits every due data packet once, retries a stalled SYN or
// FIN, and restarts a window that has shrunk to zero with pending data.
pub fn (mut c Conn) on_timeout(now_us i64) !Output {
	mut out := Output{}
	c.flush_closed(mut out)
	due := c.sender.due(now_us)
	if due.len > 0 {
		c.sender.note_timeout()
	}
	for p in due {
		resent := c.sender.mark_retransmit(p.seq_nr, now_us) or { continue }
		c.emit_data(mut out, resent.seq_nr, resent.payload, now_us)!
	}
	c.retry_control(mut out, now_us)
	if c.sender.in_flight_bytes() == 0 && (c.pending.len > 0 || c.assigned.len > 0) {
		c.sender.max_window = i64(c.sender.packet_size)
		c.flush_pending(mut out, now_us)!
	}
	c.flush_closed(mut out)
	c.flush_window_update(mut out, now_us)!
	out.next_timeout = c.next_deadline(c.sender.next_due_us())
	return out
}

// close reserves a FIN sequence number and enters the closing state. DATA
// already accepted by write() is assigned its sequence numbers first; the FIN
// itself is held back until all of it has been put on the wire. Once the stream
// is closing, further writes are rejected so no sequence can follow the FIN.
pub fn (mut c Conn) close(now_us i64) !Output {
	mut out := Output{}
	c.flush_closed(mut out)
	if c.our_fin_seq != none || c.state == .closed {
		c.flush_window_update(mut out, now_us)!
		out.next_timeout = c.next_deadline(c.sender.next_due_us())
		return out
	}
	for c.pending.len > 0 {
		mut n := c.sender.packet_size
		if n <= 0 || n > c.pending.len {
			n = c.pending.len
		}
		chunk := c.pending[..n].clone()
		c.pending = c.pending[n..].clone()
		c.assigned << AssignedPacket{ seq_nr: c.seq_nr, payload: chunk }
		c.seq_nr = seq_add(c.seq_nr, u16(1))
	}
	c.our_fin_seq = c.seq_nr
	c.seq_nr = seq_add(c.seq_nr, u16(1))
	c.state = .closing
	c.flush_pending(mut out, now_us)!
	c.flush_window_update(mut out, now_us)!
	out.next_timeout = c.next_deadline(c.sender.next_due_us())
	return out
}

// reset sends ST_RESET and closes the connection immediately.
pub fn (mut c Conn) reset(now_us i64) !Output {
	mut out := Output{}
	mut p := new_reset(c.send_id, c.seq_nr)
	c.state = .closed
	c.control_active = false
	c.add_out(mut out, mut p, now_us)!
	c.flush_window_update(mut out, now_us)!
	out.next_timeout = c.next_deadline(c.sender.next_due_us())
	return out
}
