module sctp

import time

// Message interleaving (RFC 8260).
//
// With I-DATA a message is identified by its stream, its ordered or unordered
// flag and a 32 bit message identifier instead of by a run of consecutive TSNs.
// That frees the sender to hand out TSNs fragment by fragment, alternating
// between streams, so a 256 KiB message on one data channel no longer holds up
// a small one on another.

// QueuedData is a fragment waiting for its TSN.
struct QueuedData {
mut:
	data     Data
	deadline ?time.Time
}

// queue_interleaved splits body into I-DATA fragments on the stream queue.
// The caller must hold the mutex.
fn (mut a Association) queue_interleaved(stream_identifier u16, ppid u32, mid u32, body []u8, ordered bool, limit int, deadline ?time.Time) {
	mut queue := a.stream_queues[stream_identifier] or { []QueuedData{} }
	if queue.len == 0 {
		a.stream_order << stream_identifier
	}
	mut offset := 0
	mut fsn := u32(0)
	for offset < body.len {
		mut size := body.len - offset
		if size > limit {
			size = limit
		}
		queue << QueuedData{
			data:     Data{
				stream_identifier:           stream_identifier
				interleaved:                 true
				message_identifier:          mid
				fragment_sequence_number:    fsn
				payload_protocol_identifier: ppid
				user_data:                   body[offset..offset + size].clone()
				beginning:                   offset == 0
				end:                         offset + size >= body.len
				unordered:                   !ordered
			}
			deadline: deadline
		}
		a.pending_bytes[stream_identifier] += u64(size)
		offset += size
		fsn++
	}
	a.stream_queues[stream_identifier] = queue
}

// feed_interleaved moves the next fragment, taking streams in turn, into
// pending and gives it a TSN. The caller must hold the mutex.
fn (mut a Association) feed_interleaved() {
	for a.stream_order.len > 0 {
		identifier := a.stream_order[0]
		a.stream_order.delete(0)
		mut queue := a.stream_queues[identifier] or { continue }
		if queue.len == 0 {
			a.stream_queues.delete(identifier)
			continue
		}
		mut next := queue[0]
		queue.delete(0)
		if queue.len > 0 {
			a.stream_queues[identifier] = queue
			a.stream_order << identifier
		} else {
			a.stream_queues.delete(identifier)
		}
		next.data.tsn = a.my_next_tsn
		if at := next.deadline {
			a.pending_deadlines[a.my_next_tsn] = at
		}
		a.my_next_tsn++
		a.pending << next.data
		return
	}
}

// abandon_interleaved gives up every fragment of the message data belongs to,
// sent or not. Adjacent TSNs can belong to other messages here, so the message
// is found by identifier rather than by walking TSNs. The caller must hold the mutex.
fn (mut a Association) abandon_interleaved(data Data) {
	mut tsns := []u32{}
	for tsn, chunk in a.inflight {
		if chunk.data.same_message(data) {
			tsns << tsn
		}
	}
	for pending in a.pending {
		if pending.same_message(data) {
			tsns << pending.tsn
		}
	}
	for tsn in tsns {
		a.abandon_chunk(tsn)
	}
	queue := a.stream_queues[data.stream_identifier] or { return }
	kept := queue.filter(!it.data.same_message(data))
	for queued in queue {
		if queued.data.same_message(data) {
			a.pending_bytes[data.stream_identifier] -= u64(queued.data.user_data.len)
		}
	}
	if kept.len == 0 {
		a.stream_queues.delete(data.stream_identifier)
	} else {
		a.stream_queues[data.stream_identifier] = kept
	}
}

// queue_i_forward_tsn is queue_forward_tsn for I-FORWARD-TSN, which names the
// highest abandoned message per stream and per ordered or unordered side.
fn (mut a Association) queue_i_forward_tsn() {
	mut highest := map[u64]AbandonedChunk{}
	for tsn, chunk in a.abandoned {
		if tsn_after(tsn, a.forward_point) {
			continue
		}
		key := (u64(chunk.stream_identifier) << 1) | u64(chunk.unordered)
		if current := highest[key] {
			if !tsn_after(chunk.message_identifier, current.message_identifier) {
				continue
			}
		}
		highest[key] = chunk
	}
	mut streams := []ForwardTsnStream{cap: highest.len}
	for _, chunk in highest {
		streams << ForwardTsnStream{
			identifier:         chunk.stream_identifier
			unordered:          chunk.unordered
			message_identifier: chunk.message_identifier
		}
	}
	forward := ForwardTsn{
		new_cumulative_tsn: a.forward_point
		interleaved:        true
		streams:            streams
	}
	a.control_queue << RawChunk{
		typ:   u8(ChunkType.i_forward_tsn)
		value: forward.marshal() or { return }
	}
}

fn (forward ForwardTsn) skips(data Data) bool {
	for stream in forward.streams {
		if stream.identifier == data.stream_identifier && stream.unordered == data.unordered
			&& stream.message_identifier == data.message_identifier {
			return true
		}
	}
	return false
}

fn partial_key(unordered bool, mid u32) u64 {
	return (u64(unordered) << 32) | u64(mid)
}

// accept_interleaved is accept for I-DATA. Fragments of one message still
// arrive in FSN order, because the association hands chunks over in TSN order
// and a sender gives a message's fragments increasing TSNs.
fn (mut s InboundStream) accept_interleaved(data Data, max_message_size int) ![]Message {
	if data.beginning && data.end {
		if data.user_data.len > max_message_size {
			return DecodeError{
				reason: .bad_value
				detail: 'message of ${data.user_data.len} bytes exceeds the ${max_message_size}-byte limit'
			}
		}
		message := Message{
			stream_identifier:           data.stream_identifier
			payload_protocol_identifier: data.payload_protocol_identifier
			data:                        data.user_data
			unordered:                   data.unordered
		}
		if data.unordered {
			return [message]
		}
		return s.deliver_mid(data.message_identifier, message)
	}

	key := partial_key(data.unordered, data.message_identifier)
	mut partial := s.partial_mid[key] or {
		if s.partial_mid.len >= max_partial_messages {
			return DecodeError{
				reason: .bad_value
				detail: 'stream ${data.stream_identifier} has ${s.partial_mid.len} messages part way through, more than ${max_partial_messages}'
			}
		}
		PartialMessage{
			unordered: data.unordered
		}
	}
	if data.fragment_sequence_number != u32(partial.fragments.len) {
		return DecodeError{
			reason: .bad_value
			detail: 'fragment ${data.fragment_sequence_number} of message ${data.message_identifier} on stream ${data.stream_identifier} arrived out of order'
		}
	}
	if data.user_data.len > max_message_size - partial.total_bytes {
		return DecodeError{
			reason: .bad_value
			detail: 'message on stream ${data.stream_identifier} exceeds the ${max_message_size}-byte limit'
		}
	}
	if data.beginning {
		partial.seen_beginning = true
		partial.payload_protocol_identifier = data.payload_protocol_identifier
	}
	if data.end {
		partial.seen_end = true
	}
	partial.fragments << data.user_data
	partial.total_bytes += data.user_data.len
	if !partial.seen_end {
		s.partial_mid[key] = partial
		return []Message{}
	}
	s.partial_mid.delete(key)

	mut body := []u8{cap: partial.total_bytes}
	for fragment in partial.fragments {
		body << fragment
	}
	message := Message{
		stream_identifier:           data.stream_identifier
		payload_protocol_identifier: partial.payload_protocol_identifier
		data:                        body
		unordered:                   partial.unordered
	}
	if partial.unordered {
		return [message]
	}
	return s.deliver_mid(data.message_identifier, message)
}

fn (mut s InboundStream) deliver_mid(mid u32, message Message) []Message {
	if mid != s.next_mid {
		if tsn_after(mid, s.next_mid) {
			s.ready_mid[mid] = message
		}
		return []Message{}
	}
	mut out := [message]
	s.next_mid++
	for {
		waiting := s.ready_mid[s.next_mid] or { break }
		out << waiting
		s.ready_mid.delete(s.next_mid)
		s.next_mid++
	}
	return out
}

// skip_message drops everything up to and including mid, which is what an
// I-FORWARD-TSN entry means. It returns what became deliverable and the bytes
// abandoned, like skip_to.
fn (mut s InboundStream) skip_message(unordered bool, mid u32) ([]Message, u32) {
	mut abandoned := u32(0)
	mut dropped := []u64{}
	for key, partial in s.partial_mid {
		if partial.unordered != unordered {
			continue
		}
		partial_mid := u32(key & 0xffffffff)
		if !tsn_after(partial_mid, mid) {
			abandoned += u32(partial.total_bytes)
			dropped << key
		}
	}
	for key in dropped {
		s.partial_mid.delete(key)
	}
	if unordered || tsn_before(mid, s.next_mid) {
		return []Message{}, abandoned
	}
	for s.next_mid != mid + 1 {
		if ready := s.ready_mid[s.next_mid] {
			abandoned += u32(ready.data.len)
			s.ready_mid.delete(s.next_mid)
		}
		s.next_mid++
	}
	mut out := []Message{}
	for {
		waiting := s.ready_mid[s.next_mid] or { break }
		out << waiting
		s.ready_mid.delete(s.next_mid)
		s.next_mid++
	}
	return out, abandoned
}
