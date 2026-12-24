module sctp

import time
import webrtc.internal.codec

// Results from RFC 6525 section 4.4, Table 3.
const reset_nothing = u32(0)
const reset_performed = u32(1)
const reset_denied = u32(2)
const reset_bad_sequence = u32(5)
const reset_in_progress = u32(6)

struct ResetRequest {
	sequence u32
	last_tsn u32
	streams  map[u16]bool
}

fn (r &ResetRequest) includes(id u16) bool {
	return r.streams.len == 0 || id in r.streams
}

struct ResetSend {
	fragments int
	ppid      u32
	body      []u8
	ordered   bool
	deadline  ?time.Time
}

// StreamResets keeps the two request sequences independent. Only one request
// in each direction can be outstanding (RFC 6525 section 5.1.1).
struct StreamResets {
mut:
	enabled           bool
	expected          u32
	last_response     ?Parameter
	previous_response ?Parameter
	deferred          ?ResetRequest

	next          u32
	pending       map[u16]bool
	queued        map[u16][]ResetSend
	queued_bytes  u64
	queued_chunks int
	held          int
	inflight      []u16
	request       RawChunk
	deadline      time.Time
	interval      time.Duration
	retries       int
	in_progress   bool
}

// reset_stream schedules an outgoing reset after the stream's queued data.
// It returns false when the association cannot reset streams. Later sends
// wait for the response, reported by recv as outgoing_reset or reset_denied.
pub fn (mut a Association) reset_stream(id u16) bool {
	a.mu.lock()
	defer { a.mu.unlock() }
	if !a.resets.enabled || a.closed || a.state != .established || id >= a.config.streams {
		return false
	}
	a.resets.pending[id] = true
	return true
}

// tick_reconfig waits for the scheduler to assign TSNs to every queued
// fragment of a closing stream. I-DATA gets its TSN only as it is sent.
fn (mut a Association) tick_reconfig() {
	if a.resets.pending.len == 0 || a.state != .established { return }
	now := time.now()
	if a.resets.inflight.len > 0 {
		if now < a.resets.deadline { return }
		if !a.resets.in_progress {
			if a.resets.retries >= a.config.max_retransmits {
				a.abort('stream reset retransmission limit reached')
				return
			}
			a.resets.retries++
		}
		a.resets.in_progress = false
		a.resets.interval = min_duration(a.resets.interval * 2, a.config.rto_max)
	} else {
		// leave room for the chunk header and fixed request fields and
		// round down to a whole number of padded 32 bit words.
		budget := a.transport.max_write() - packet_header_size
		if budget < 24 {
			a.abort('transport cannot carry a stream reset')
			return
		}
		limit := (int(min_u32(u32(budget), 65535)) - 20) / 4 * 2
		for id, _ in a.resets.pending {
			if a.pending_bytes[id] != 0 { continue }
			a.resets.inflight << id
			if a.resets.inflight.len >= limit { break }
		}
		if a.resets.inflight.len == 0 { return }
		mut w := codec.Writer.new()
		w.u32(a.resets.next)
		w.u32(a.resets.expected - 1)
		w.u32(a.my_next_tsn - 1)
		for id in a.resets.inflight { w.u16(id) }
		a.resets.request = reconfig_chunk([Parameter{ typ: param_outgoing_ssn_reset, value: w.buf }])
		a.resets.next++
		a.resets.retries = 0
		a.resets.in_progress = false
		a.resets.interval = a.rto
	}
	a.queue_outbound(a.resets.request)
	a.resets.deadline = now.add(a.resets.interval)
}

fn (mut a Association) handle_reset_response(sequence u32, result u32) {
	if a.resets.inflight.len == 0 || sequence != a.resets.next - 1 { return }
	if result == reset_in_progress {
		a.resets.in_progress = true
		a.resets.interval = a.rto
		a.resets.deadline = time.now().add(a.rto)
		return
	}
	success := result in [reset_performed, reset_nothing]
	for id in a.resets.inflight {
		a.resets.pending.delete(id)
		if success {
			a.outbound.delete(id)
		}
		for message in a.resets.queued[id] {
			a.resets.queued_bytes -= u64(message.body.len)
			a.resets.queued_chunks -= message.fragments
			a.queue_message(id, message.ppid, message.body, message.ordered, message.deadline)
		}
		a.resets.queued.delete(id)
		a.forward(Message{
			stream_identifier: id
			event:             if success {
				StreamEvent.outgoing_reset
			} else {
				StreamEvent.reset_denied
			}
		})
	}
	a.resets.inflight.clear()
}

// reconfig_chunk leaves padding of the last parameter to the chunk encoder.
// The chunk length excludes that padding (RFC 9260 section 3.2).
fn reconfig_chunk(params []Parameter) RawChunk {
	mut w := codec.Writer.new()
	for param in params {
		w.pad(4)
		w.u16(param.typ)
		w.u16(u16(4 + param.value.len))
		w.bytes(param.value)
	}
	return RawChunk{ typ: u8(ChunkType.reconfig), value: w.buf }
}

fn reset_response(sequence u32, result u32) Parameter {
	mut w := codec.Writer.new()
	w.u32(sequence)
	w.u32(result)
	return Parameter{ typ: param_reconfig_response, value: w.buf }
}

// decode_reconfig validates both parameters before either can affect a stream.
fn decode_reconfig(body []u8) ![]Parameter {
	params := unmarshal_parameters(body)!
	if params.len == 0 || params.len > 2 {
		return DecodeError{ reason: .bad_length, detail: 'RE-CONFIG needs one or two parameters' }
	}
	mut length := 0
	for p in params {
		n := p.value.len
		length = padded_size(length) + 4 + n
		valid := match p.typ {
			param_outgoing_ssn_reset { n >= 12 && n % 2 == 0 }
			param_incoming_ssn_reset { n >= 4 && n % 2 == 0 }
			param_ssn_tsn_reset { n == 4 }
			param_add_outgoing_streams, param_add_incoming_streams { n == 8 }
			param_reconfig_response { n == 8 || n == 16 }
			else { false }
		}
		if !valid {
			return DecodeError{ reason: .bad_length, detail: 'invalid RE-CONFIG parameter ${p.typ}' }
		}
	}
	if length != body.len && padded_size(length) != body.len {
		return DecodeError{ reason: .bad_length, detail: 'trailing bytes after RE-CONFIG parameters' }
	}
	if params.len == 2 {
		// RFC 6525 section 3.1 limits which requests can share a chunk.
		second := params[1].typ
		allowed := match params[0].typ {
			param_outgoing_ssn_reset { second == param_incoming_ssn_reset }
			param_add_outgoing_streams { second == param_add_incoming_streams }
			param_reconfig_response {
				second in [param_outgoing_ssn_reset, param_reconfig_response]
			}
			else { false }
		}
		if !allowed {
			return DecodeError{ reason: .bad_value, detail: 'invalid RE-CONFIG parameter pair' }
		}
	}
	return params
}

// handle_reconfig bundles the replies to a paired request (RFC 6525 section 5.2.1).
fn (mut a Association) handle_reconfig(body []u8) ! {
	params := decode_reconfig(body)!
	mut replies := []Parameter{}
	for i, p in params {
		mut r := codec.Reader.new(p.value)
		sequence := r.u32('reconfiguration sequence')!
		if p.typ == param_reconfig_response {
			a.handle_reset_response(sequence, r.u32('reconfiguration result')!)
			continue
		}
		a.schedule_sack(true)
		// a paired request consumes two consecutive sequence numbers
		if i == 0 && params.len == 2 && sequence == a.resets.expected - 2 {
			if response := a.resets.previous_response {
				replies << response
				continue
			}
		}
		if sequence == a.resets.expected - 1 {
			if response := a.resets.last_response {
				replies << response
				continue
			}
		}
		if sequence != a.resets.expected {
			replies << reset_response(sequence, reset_bad_sequence)
			continue
		}
		if a.resets.deferred != none && (p.typ == param_outgoing_ssn_reset || replies.len == 0) {
			// a second request must wait until the deferred one completes
			continue
		}
		mut response := reset_response(sequence, reset_denied)
		if p.typ == param_outgoing_ssn_reset {
			response = reset_response(sequence, a.receive_reset(sequence, mut r)!)
		} else if p.typ == param_ssn_tsn_reset {
			// Only SSN/TSN reset responses carry both next TSNs (section 5.1.7).
			mut w := codec.Writer.new()
			w.bytes(response.value)
			w.u32(a.my_next_tsn)
			w.u32(a.last_received_tsn + 0x80000000)
			response = Parameter{ typ: param_reconfig_response, value: w.buf }
		}
		a.resets.previous_response = if replies.len > 0 { a.resets.last_response } else { none }
		a.resets.expected++
		a.resets.last_response = response
		replies << response
	}
	if replies.len > 0 { a.queue_outbound(reconfig_chunk(replies)) }
}

fn (mut a Association) receive_reset(sequence u32, mut r codec.Reader) !u32 {
	// The response sequence acknowledges an Incoming SSN Reset Request.
	// We only originate Outgoing SSN Reset Requests.
	r.skip(4, 'response sequence')!
	last := r.u32('sender last assigned TSN')!
	mut ids := map[u16]bool{}
	for r.remaining() > 0 {
		id := r.u16('stream identifier')!
		if id >= a.config.streams { return reset_denied }
		ids[id] = true
	}
	request := ResetRequest{ sequence: sequence, last_tsn: last, streams: ids }
	if tsn_after(last, a.last_received_tsn) {
		a.resets.deferred = request
		return reset_in_progress
	}
	a.reset_inbound(request)
	return reset_performed
}

// finish_deferred_reset runs between TSNs. The gap list already holds DATA
// and I-DATA above the boundary until all preceding chunks are accounted for.
fn (mut a Association) finish_deferred_reset() {
	request := a.resets.deferred or { return }
	if tsn_after(request.last_tsn, a.last_received_tsn) { return }
	a.resets.deferred = none
	a.reset_inbound(request)
	response := reset_response(request.sequence, reset_performed)
	if request.sequence == a.resets.expected - 1 {
		a.resets.last_response = response
	} else {
		a.resets.previous_response = response
	}
	a.queue_outbound(reconfig_chunk([response]))
	a.schedule_sack(true)
}

fn (mut a Association) reset_inbound(request ResetRequest) {
	if request.streams.len == 0 {
		for _, mut stream in a.inbound {
			a.discharge(stream.reset())
		}
		a.forward(Message{ event: .all_incoming_reset })
		return
	}
	for id, _ in request.streams {
		if id in a.inbound {
			a.discharge(a.inbound[id].reset())
		}
		a.forward(Message{ stream_identifier: id, event: .incoming_reset })
	}
}
