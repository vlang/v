module utp

import math

// Config bounds memory, UDP packet size, and retransmission attempts.
pub struct Config {
pub:
	receive_buffer          int = 262144
	send_buffer             int = 262144
	max_packet_size         int = 1200
	max_receive_packet_size int = max_datagram_size
	max_retries             int = 8
}

pub enum State {
	idle
	listening
	syn_sent
	connected
	closing
	draining
	closed
	reset
}

pub enum Event {
	connected
	readable
	eof
	closed
	reset
	timed_out
}

// Output contains datagrams to send immediately, connection events, and an
// absolute microsecond deadline. Call tick at that deadline if no input arrives.
pub struct Output {
pub mut:
	outgoing     [][]u8
	events       []Event
	next_timeout ?u64
}

// ReadResult returns buffered stream bytes and the window update to send.
// eof is true once every byte preceding the peer's FIN has been read.
pub struct ReadResult {
pub:
	data   []u8
	output Output
	eof    bool
}

enum Role {
	client
	server
}

// Conn owns exactly one bidirectional byte stream. It performs no I/O, reads no
// clock, and starts no threads. Serialize calls to each Conn in the caller.
pub struct Conn {
	config      Config
	role        Role
	initial_seq u16
mut:
	phase            State
	send_id          u16
	receive_id       u16
	peer_syn         u16
	receiver         Receiver
	sender           Sender
	pending          []u8
	pending_offset   int
	reply_delay      u32
	fin_sent         bool
	fin_acked        bool
	last_now         u64
	has_clock        bool
	persist_deadline ?u64
	linger_deadline  ?u64
}

fn (config Config) validate() ! {
	if config.max_packet_size < min_packet_size || config.max_packet_size > max_datagram_size {
		return error('utp: max_packet_size must be between 150 and 65507')
	}
	if config.max_receive_packet_size < min_packet_size
		|| config.max_receive_packet_size > max_datagram_size {
		return error('utp: max_receive_packet_size must be between 150 and 65507')
	}
	if config.receive_buffer < config.max_packet_size || config.send_buffer < config.max_packet_size
		|| u64(config.receive_buffer) > u64(0xffffffff) {
		return error('utp: buffers must fit at least one packet and the receive window must fit u32')
	}
	if config.max_retries < 0 || config.max_retries > 32 {
		return error('utp: max_retries must be between zero and 32')
	}
}

// new_client creates an idle connection. Supply a randomly chosen connection_id
// that is unused for the destination, then call start to produce its SYN.
pub fn new_client(connection_id u16, config Config) !Conn {
	config.validate()!
	return Conn{
		config:      config
		role:        .client
		initial_seq: 1
		phase:       .idle
		send_id:     seq_add(connection_id, 1)
		receive_id:  connection_id
		receiver:    Receiver{
			capacity:           config.receive_buffer
			max_packet_payload: config.max_receive_packet_size - header_size
		}
		sender:      new_sender(1, config.max_packet_size, config.send_buffer)
	}
}

// new_server creates a connection waiting for one SYN. Supply a randomly chosen
// initial_seq; the caller associates this Conn with the initiating UDP peer.
pub fn new_server(initial_seq u16, config Config) !Conn {
	config.validate()!
	return Conn{
		config:      config
		role:        .server
		initial_seq: initial_seq
		phase:       .listening
		receiver:    Receiver{
			capacity:           config.receive_buffer
			max_packet_payload: config.max_receive_packet_size - header_size
		}
		sender:      new_sender(initial_seq, config.max_packet_size, config.send_buffer)
	}
}

// state returns the current connection state.
pub fn (conn &Conn) state() State {
	return conn.phase
}

fn (mut conn Conn) check_clock(now u64) ! {
	if conn.has_clock && now < conn.last_now {
		return error('utp: the microsecond clock must be monotonic')
	}
	conn.has_clock = true
	conn.last_now = now
}

fn (conn &Conn) queued_len() int {
	return conn.pending.len - conn.pending_offset
}

fn (conn &Conn) packet(kind PacketType, seq u16, payload []u8, now u64) Packet {
	mut extensions := []Extension{}
	if kind == .state {
		mask := conn.receiver.sack()
		if mask.len > 0 {
			length := math.min(mask.len, (conn.sender.packet_size - header_size - 2) / 4 * 4)
			extensions << Extension{ kind: sack_extension, data: mask[..length].clone() }
		}
	}
	return Packet{
		kind:                 kind
		connection_id:        if kind == .syn { conn.receive_id } else { conn.send_id }
		timestamp:            u32(now & 0xffffffff)
		timestamp_difference: conn.reply_delay
		window_size:          conn.receiver.window()
		seq_nr:               seq
		ack_nr:               conn.receiver.ack
		extensions:           extensions
		payload:              payload
	}
}

fn (conn &Conn) send_state(now u64, mut output Output) ! {
	output.outgoing << conn.packet(.state, conn.sender.next_seq, []u8{}, now).encode()!
}

fn (mut conn Conn) send_new(kind PacketType, data []u8, now u64, mut output Output) ! {
	packet := conn.sender.track(kind, data, now)
	output.outgoing << conn.packet(kind, packet.seq, packet.payload, now).encode()!
}

fn (mut conn Conn) take_pending(length int) []u8 {
	data := conn.pending[conn.pending_offset..conn.pending_offset + length].clone()
	conn.pending_offset += length
	if conn.pending_offset == conn.pending.len {
		conn.pending = []u8{}
		conn.pending_offset = 0
	}
	return data
}

fn (mut conn Conn) flush(now u64, mut output Output) ! {
	if conn.phase !in [.connected, .closing] {
		return
	}
	for conn.queued_len() > 0 {
		length := math.min(conn.queued_len(), conn.sender.payload_limit())
		if length == 0 {
			break
		}
		data := conn.take_pending(length)
		conn.send_new(.data, data, now, mut output)!
	}
	if conn.phase == .closing && !conn.fin_sent && conn.queued_len() == 0
		&& conn.sender.sent.len < max_sent_packets
		&& (conn.sender.in_flight == 0
			|| f64(conn.sender.in_flight + header_size) <= conn.sender.max_window) {
		conn.send_new(.fin, []u8{}, now, mut output)!
		conn.fin_sent = true
	}
}

fn (mut conn Conn) finish_output(now u64, mut output Output) {
	if conn.phase == .closing && conn.fin_acked && conn.receiver.eof && conn.sender.sent.len == 0 {
		conn.phase = .draining
		conn.linger_deadline = deadline_after(now, max_timeout_us * 2)
	}
	if conn.phase == .draining {
		output.next_timeout = conn.linger_deadline
		return
	}
	if conn.phase in [.closed, .reset, .idle, .listening] {
		output.next_timeout = none
		return
	}
	if deadline := conn.sender.next_timeout() {
		conn.persist_deadline = none
		output.next_timeout = deadline
	} else if conn.queued_len() > 0 {
		if conn.persist_deadline == none {
			conn.persist_deadline = deadline_after(now, conn.sender.timeout)
		}
		output.next_timeout = conn.persist_deadline
	} else {
		conn.persist_deadline = none
		output.next_timeout = none
	}
}

// start initiates a client handshake. A server is already listening; calling
// start on it just returns an empty Output.
pub fn (mut conn Conn) start(now u64) !Output {
	conn.check_clock(now)!
	mut output := Output{}
	if conn.phase == .idle {
		conn.phase = .syn_sent
		conn.send_new(.syn, []u8{}, now, mut output)!
	} else if conn.phase != .listening {
		return error('utp: connection already started')
	}
	conn.finish_output(now, mut output)
	return output
}

// write copies data into the bounded send queue and emits packets allowed by
// the peer and congestion windows. It accepts queued writes during a SYN retry.
// A full queue returns an error without consuming any of data.
pub fn (mut conn Conn) write(data []u8, now u64) !Output {
	conn.check_clock(now)!
	if conn.phase !in [.syn_sent, .connected] {
		return error('utp: connection is not writable')
	}
	if data.len > conn.config.send_buffer - conn.queued_len() - conn.sender.payload_in_flight {
		return error('utp: send buffer is full')
	}
	if conn.pending_offset > 0 {
		conn.pending = conn.pending[conn.pending_offset..].clone()
		conn.pending_offset = 0
	}
	conn.pending << data
	mut output := Output{}
	conn.flush(now, mut output)!
	conn.finish_output(now, mut output)
	return output
}

// read removes up to limit bytes from the ordered receive buffer. Send its
// Output, including the receive-window update, even when no application writes occur.
pub fn (mut conn Conn) read(limit int, now u64) !ReadResult {
	conn.check_clock(now)!
	if limit < 0 {
		return error('utp: read limit must not be negative')
	}
	data := conn.receiver.read(limit)
	mut output := Output{}
	if data.len > 0 && conn.phase in [.connected, .closing, .draining] {
		conn.send_state(now, mut output)!
	}
	conn.finish_output(now, mut output)
	return ReadResult{
		data:   data
		output: output
		eof:    conn.receiver.eof && conn.receiver.ready.len == 0
	}
}

fn (mut conn Conn) terminate(event Event, now u64, send_reset bool, mut output Output) ! {
	if send_reset {
		output.outgoing << conn.packet(.reset, conn.sender.next_seq, []u8{}, now).encode()!
	}
	conn.phase = .reset
	conn.pending = []u8{}
	conn.pending_offset = 0
	conn.sender.sent = []SentPacket{}
	conn.sender.in_flight = 0
	conn.sender.payload_in_flight = 0
	conn.persist_deadline = none
	output.events << event
}

fn (mut conn Conn) resend(seq u16, now u64, mut output Output) ! {
	packet := conn.sender.retransmit(seq, now) or { return }
	if packet.transmissions > conn.config.max_retries + 1 {
		conn.terminate(.timed_out, now, true, mut output)!
		return
	}
	output.outgoing << conn.packet(packet.kind, packet.seq, packet.payload, now).encode()!
}

// poll processes one datagram from this connection's UDP peer. Invalid packets
// return an error; the caller may discard them and continue polling.
pub fn (mut conn Conn) poll(datagram []u8, now u64) !Output {
	if datagram.len > conn.config.max_receive_packet_size {
		return error('utp: datagram exceeds the configured receive packet limit')
	}
	packet := decode_packet(datagram)!
	conn.check_clock(now)!
	mut output := Output{}
	if conn.phase in [.closed, .reset] {
		return output
	}
	if conn.phase == .listening {
		if packet.kind != .syn {
			return error('utp: server expected SYN')
		}
		conn.send_id = packet.connection_id
		conn.receive_id = seq_add(packet.connection_id, 1)
		conn.peer_syn = packet.seq_nr
		conn.receiver.ack = packet.seq_nr
		conn.sender.peer_window = packet.window_size
		conn.reply_delay = timestamp_difference(u32(now & 0xffffffff), packet.timestamp)
		conn.phase = .connected
		output.events << Event.connected
		conn.send_state(now, mut output)!
		conn.finish_output(now, mut output)
		return output
	}
	// SYN retransmissions use the original ID rather than the established receive ID.
	if packet.kind == .syn && conn.role == .server && packet.connection_id == conn.send_id
		&& packet.seq_nr == conn.peer_syn {
		conn.reply_delay = timestamp_difference(u32(now & 0xffffffff), packet.timestamp)
		output.outgoing << conn.packet(.state, conn.initial_seq, []u8{}, now).encode()!
		conn.finish_output(now, mut output)
		return output
	}
	if packet.connection_id != conn.receive_id || conn.phase == .idle || packet.kind == .syn {
		return error('utp: packet does not belong to this connection')
	}
	if packet.kind == .reset {
		conn.terminate(.reset, now, false, mut output)!
		return output
	}
	if conn.phase == .syn_sent && (packet.kind != .state || packet.ack_nr != conn.initial_seq) {
		return error('utp: client expected a SYN acknowledgement')
	}
	// Piggybacked ACKs and receive-window updates do not signal packet loss.
	can_duplicate := packet.kind == .state && packet.window_size == conn.sender.peer_window
	ack := conn.sender.acknowledge(packet.ack_nr, packet.selective_ack(),
		packet.timestamp_difference, now, can_duplicate)!
	if ack.valid {
		conn.sender.peer_window = packet.window_size
	}
	conn.reply_delay = timestamp_difference(u32(now & 0xffffffff), packet.timestamp)
	conn.fin_acked = conn.fin_acked || ack.fin_acked
	if conn.phase == .syn_sent {
		// STATE does not consume a sequence number, including the SYN response.
		conn.receiver.ack = seq_add(packet.seq_nr, 65535)
		conn.phase = .connected
		output.events << Event.connected
		conn.send_state(now, mut output)!
	}
	if packet.kind in [.data, .fin] {
		ready_before := conn.receiver.ready.len
		eof_before := conn.receiver.eof
		conn.receiver.accept(packet)
		conn.send_state(now, mut output)!
		if conn.receiver.ready.len > ready_before {
			output.events << Event.readable
		}
		if !eof_before && conn.receiver.eof {
			output.events << Event.eof
		}
	}
	for seq in ack.retransmit {
		conn.resend(seq, now, mut output)!
		if conn.phase == .reset {
			break
		}
	}
	conn.flush(now, mut output)!
	conn.finish_output(now, mut output)
	return output
}

// tick processes retransmission, zero-window probe, and graceful-close timers.
// A timeout keeps the original retransmission payload; only new packets shrink.
pub fn (mut conn Conn) tick(now u64) !Output {
	conn.check_clock(now)!
	mut output := Output{}
	if conn.phase == .draining {
		if deadline := conn.linger_deadline {
			if now >= deadline {
				conn.phase = .closed
				output.events << Event.closed
			}
		}
	} else if conn.phase in [.syn_sent, .connected, .closing] {
		if deadline := conn.sender.next_timeout() {
			if now >= deadline {
				if oldest := conn.sender.oldest() {
					conn.sender.on_timeout()
					conn.resend(oldest.seq, now, mut output)!
				}
			}
		} else if deadline := conn.persist_deadline {
			if now >= deadline && conn.queued_len() > 0 {
				// One small reliable probe recovers from a lost window update.
				conn.sender.on_timeout()
				data := conn.take_pending(math.min(conn.queued_len(), min_packet_size - header_size))
				conn.send_new(.data, data, now, mut output)!
			}
		}
		conn.flush(now, mut output)!
	}
	conn.finish_output(now, mut output)
	return output
}

// close half-closes the send stream after queued data. Continue polling and
// reading until both FINs are acknowledged and the draining deadline expires.
pub fn (mut conn Conn) close(now u64) !Output {
	conn.check_clock(now)!
	if conn.phase !in [.connected, .closing, .draining, .closed] {
		return error('utp: connection is not established')
	}
	if conn.phase == .connected {
		conn.phase = .closing
	}
	mut output := Output{}
	conn.flush(now, mut output)!
	conn.finish_output(now, mut output)
	return output
}

// abort discards queued outgoing data and sends RESET for an active connection.
pub fn (mut conn Conn) abort(now u64) !Output {
	conn.check_clock(now)!
	mut output := Output{}
	if conn.phase !in [.closed, .reset] {
		conn.terminate(.reset, now, conn.phase !in [.idle, .listening], mut output)!
	}
	return output
}
