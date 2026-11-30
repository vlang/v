module utp

// default_receive_buffer_limit is the number of out-of-order packets a
// receiver keeps when the caller does not supply a smaller limit.
pub const default_receive_buffer_limit = 64

// default_mtu is the assumed size of one buffered packet when computing the
// advertised receive window.
pub const default_mtu = 1400

// BufferedPacket is a data packet held until the gap before it is filled.
pub struct BufferedPacket {
pub:
	// seq_nr is the packet's sequence number.
	seq_nr u16
	// payload is an owned copy of the packet's data.
	payload []u8
}

// Receiver reassembles uTP data packets in sequence order and advertises the
// space left in its out-of-order buffer. It is purely in memory: no sockets
// and no clock reads happen here.
pub struct Receiver {
pub:
	// limit is the maximum number of out-of-order packets retained.
	limit int
	// mtu is the per-buffered-packet size used for window accounting.
	mtu int
pub mut:
	// ack_nr is the highest sequence number delivered to the reader.
	ack_nr u16
	// ready is the FIFO of in-order payloads waiting for read().
	ready [][]u8
	// buffered holds out-of-order packets sorted by sequence number.
	buffered []BufferedPacket
}

// new_receiver creates a receiver whose cumulative ACK starts at
// `initial_ack`, with at most `limit` buffered packets of `mtu` bytes each.
pub fn new_receiver(initial_ack u16, limit int, mtu int) Receiver {
	return Receiver{
		limit:    limit
		mtu:      mtu
		ack_nr:   initial_ack
		ready:    [][]u8{}
		buffered: []BufferedPacket{}
	}
}

// find_buffered returns the index of `seq_nr` in the out-of-order buffer, or
// -1 when that sequence number is not buffered.
pub fn (r &Receiver) find_buffered(seq_nr u16) int {
	for i, p in r.buffered {
		if p.seq_nr == seq_nr {
			return i
		}
	}
	return -1
}

// on_data accepts one data packet. It returns true only when the stream
// advanced, that is when at least one payload became ready. Duplicates, old
// packets (sequence distance from ack_nr <= 0), and packets dropping past the
// buffer limit are discarded; out-of-order packets are buffered and return
// false.
pub fn (mut r Receiver) on_data(seq_nr u16, payload []u8) bool {
	distance := seq_diff(seq_nr, r.ack_nr)
	if distance <= 0 || r.find_buffered(seq_nr) >= 0 {
		return false
	}

	if distance == 1 {
		r.ack_nr = seq_nr
		// ST_FIN carries no payload. Advancing the ACK is enough for it; an
		// empty payload must not look like readable data to the caller.
		if payload.len > 0 {
			r.ready << payload.clone()
		}
		for {
			idx := r.find_buffered(seq_add(r.ack_nr, u16(1)))
			if idx < 0 {
				break
			}
			p := r.buffered[idx]
			r.ack_nr = p.seq_nr
			if p.payload.len > 0 {
				r.ready << p.payload.clone()
			}
			r.buffered.delete(idx)
		}
		return true
	}

	if r.buffered.len >= r.limit {
		return false
	}
	mut pos := 0
	for pos < r.buffered.len && seq_lt(r.buffered[pos].seq_nr, seq_nr) {
		pos++
	}
	r.buffered.insert(pos, BufferedPacket{ seq_nr: seq_nr, payload: payload.clone() })
	return false
}

// pop_ready removes and returns the oldest in-order payload, or none when
// nothing has been delivered yet.
pub fn (mut r Receiver) pop_ready() ?[]u8 {
	if r.ready.len == 0 {
		return none
	}
	payload := r.ready[0]
	r.ready = r.ready[1..]
	return payload
}

// remaining_bytes returns the advertised receive window in bytes: the free
// slots in the out-of-order buffer multiplied by the assumed packet size.
pub fn (r &Receiver) remaining_bytes() int {
	return (r.limit - r.buffered.len) * r.mtu
}

// sack builds a selective ACK extension for the currently buffered packets,
// or none when there is no gap to report.
pub fn (r &Receiver) sack() ?Extension {
	return build_sack(r.ack_nr, r.buffered)
}
