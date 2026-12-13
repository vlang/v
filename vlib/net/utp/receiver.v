module utp

import math

struct ReceivedPacket {
	payload []u8
	fin     bool
}

struct Receiver {
	capacity           int
	max_packet_payload int = max_datagram_size - header_size
mut:
	ack      u16
	pending  map[u16]ReceivedPacket
	ready    []u8
	buffered int
	eof_seq  ?u16
	eof      bool
}

fn (receiver &Receiver) window() u32 {
	return u32(receiver.capacity - receiver.buffered)
}

fn (receiver &Receiver) sack() []u8 {
	return make_sack(receiver.ack, receiver.pending.keys())
}

// accept retains only packets in the bounded forward sequence window. It never
// acknowledges data that the receive buffer could not retain.
fn (mut receiver Receiver) accept(packet Packet) bool {
	distance := seq_distance(receiver.ack, packet.seq_nr)
	if distance == 0 || distance >= 32768 || receiver.eof {
		return false
	}
	if distance > max_reorder_distance || packet.seq_nr in receiver.pending {
		return false
	}
	if eof := receiver.eof_seq {
		if seq_before(eof, packet.seq_nr) || (packet.kind == .fin && packet.seq_nr != eof) {
			return false
		}
	}
	if packet.payload.len > receiver.max_packet_payload
		|| packet.payload.len > receiver.capacity - receiver.buffered {
		return false
	}
	// SACKed bytes cannot be discarded later. Leave room for the missing prefix
	// or a full out-of-order buffer could prevent both delivery and retransmission.
	reserve := math.min(receiver.capacity, receiver.max_packet_payload)
	if distance > 1 && packet.payload.len > 0
		&& receiver.capacity - receiver.buffered - packet.payload.len < reserve {
		return false
	}
	if packet.kind == .fin {
		receiver.eof_seq = packet.seq_nr
		// Data beyond a FIN cannot belong to this byte stream.
		for seq, pending in receiver.pending {
			if seq_before(packet.seq_nr, seq) {
				receiver.buffered -= pending.payload.len
				receiver.pending.delete(seq)
			}
		}
	}
	receiver.pending[packet.seq_nr] = ReceivedPacket{
		payload: packet.payload.clone()
		fin:     packet.kind == .fin
	}
	receiver.buffered += packet.payload.len
	for {
		next := seq_add(receiver.ack, 1)
		if pending := receiver.pending[next] {
			receiver.ready << pending.payload
			receiver.pending.delete(next)
			receiver.ack = next
			if pending.fin {
				receiver.eof = true
				break
			}
		} else {
			break
		}
	}
	return true
}

fn (mut receiver Receiver) read(limit int) []u8 {
	length := math.min(limit, receiver.ready.len)
	if length == 0 {
		return []u8{}
	}
	data := receiver.ready[..length].clone()
	receiver.ready = receiver.ready[length..].clone()
	receiver.buffered -= length
	return data
}
