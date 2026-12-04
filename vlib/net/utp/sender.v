module utp

// min_timeout_us is the lower bound on the retransmission timeout, as
// required by BEP 29.
pub const min_timeout_us = i64(500_000)

// initial_timeout_us is the retransmission timeout before any RTT sample has
// been collected.
pub const initial_timeout_us = i64(1_000_000)

// target_delay_us is the queueing delay the LEDBAT-style window controller
// aims for.
pub const target_delay_us = i64(100_000)

// min_packet_size is the packet size used after a timeout, to probe the path
// with a smaller packet.
pub const min_packet_size = 150

// default_max_retransmits is the retransmission count used when the caller
// does not override it.
pub const default_max_retransmits = 8

// SentPacket records one outstanding data packet and when it was last sent.
pub struct SentPacket {
pub:
	// seq_nr is the sequence number of the sent data packet.
	seq_nr u16
	// payload is an owned copy of the data sent in that packet.
	payload []u8
pub mut:
	// sent_us is the caller-clock time in microseconds of the last send.
	sent_us i64
	// retransmits counts how many times this packet has been retransmitted.
	retransmits int
}

// AckResult reports the outcome of processing one cumulative ACK/SACK.
pub struct AckResult {
pub:
	// newly is the number of inflight packets covered by this ACK.
	newly int
pub mut:
	// lost holds a fast-retransmit candidate, at most one packet.
	lost []SentPacket
}

// Sender tracks congestion state for uTP data packets. All windows are in
// bytes and every time value is a caller-supplied microsecond timestamp, so
// the sender is deterministic and never touches a socket or the system clock.
pub struct Sender {
pub:
	// mtu is the maximum packet payload size used when creating packets.
	mtu int
	// max_retransmits is the number of attempts allowed for one packet.
	max_retransmits int
pub mut:
	// max_window is the congestion window in bytes.
	max_window i64
	// packet_size is the payload size currently allowed per packet.
	packet_size int
	// inflight holds outstanding packets in the order they were first sent.
	inflight []SentPacket
	// highest_acked is the highest cumulatively acknowledged sequence number.
	highest_acked u16
	// dup_acks counts consecutive ACKs that acknowledged nothing new.
	dup_acks int
	// backoff is the number of timeouts since the last successful ACK.
	backoff int
	// sent_count counts calls to on_send.
	sent_count int
	// retrans_count counts packets actually retransmitted by on_timeout.
	retrans_count int
	// rtt_us is the smoothed round-trip time in microseconds.
	rtt_us i64
	// rtt_var_us is the smoothed round-trip time variation in microseconds.
	rtt_var_us i64
	// timeout_us is the base retransmission timeout in microseconds.
	timeout_us i64
	// base_delay_us is the smallest one-way delay seen in the current window.
	base_delay_us i64
	// base_delay_started_us marks the start of the base-delay window.
	base_delay_started_us i64
	// reply_micro_us is our own measurement of the peer -> us one-way delay.
	// It is the value BEP 29 puts in timestamp_difference_microseconds; only
	// Conn writes it, because only Conn sees incoming packets and the clock.
	reply_micro_us i64
	// peer_delay_us is the last delay sample the peer reported to us. It feeds
	// the congestion controller and is never echoed back as our own sample.
	peer_delay_us i64
}

// new_sender creates a sender with a four-packet congestion window, an
// initial one-second timeout, and `initial_ack` as the cumulative ACK base.
pub fn new_sender(mtu int, max_retransmits int, initial_ack u16) Sender {
	return Sender{
		mtu:                   mtu
		max_retransmits:       max_retransmits
		max_window:            i64(4 * mtu)
		packet_size:           mtu
		inflight:              []SentPacket{}
		highest_acked:         initial_ack
		dup_acks:              0
		backoff:               0
		sent_count:            0
		retrans_count:         0
		rtt_us:                i64(0)
		rtt_var_us:            i64(0)
		timeout_us:            initial_timeout_us
		base_delay_us:         i64(0)
		base_delay_started_us: i64(0)
		reply_micro_us:        i64(0)
		peer_delay_us:         i64(0)
	}
}

// in_flight_bytes returns the total payload bytes currently outstanding.
pub fn (s &Sender) in_flight_bytes() i64 {
	mut total := i64(0)
	for p in s.inflight {
		total += i64(p.payload.len)
	}
	return total
}

// can_send reports whether another `packet_size` bytes fit in the smaller of
// the congestion window and the peer's advertised window.
pub fn (s &Sender) can_send(peer_window u32) bool {
	mut limit := s.max_window
	peer := i64(peer_window)
	if peer < limit {
		limit = peer
	}
	return s.in_flight_bytes() + i64(s.packet_size) <= limit
}

// on_send records a newly transmitted packet at `now_us`.
pub fn (mut s Sender) on_send(seq_nr u16, payload []u8, now_us i64) {
	s.inflight << SentPacket{
		seq_nr:      seq_nr
		payload:     payload.clone()
		sent_us:     now_us
		retransmits: 0
	}
	s.sent_count++
}

// on_ack processes a cumulative ACK and optional SACK bitfield. It removes
// newly acknowledged packets from flight, updates the BEP 29 RTT estimators
// for packets sent exactly once, and returns a fast-retransmit candidate when
// three duplicate ACKs or three SACKed packets past the oldest packet have
// arrived. A lost packet is not removed from flight.
pub fn (mut s Sender) on_ack(ack_nr u16, bitfield []u8, now_us i64) AckResult {
	mut newly := 0
	mut remaining := []SentPacket{}
	mut sacked_past_oldest := 0

	for i, p in s.inflight {
		is_sacked := sacked(ack_nr, bitfield, p.seq_nr)
		if i > 0 && is_sacked {
			sacked_past_oldest++
		}
		if !seq_le(p.seq_nr, ack_nr) && !is_sacked {
			remaining << p
			continue
		}
		newly++
		if p.retransmits == 0 {
			packet_rtt := now_us - p.sent_us
			if packet_rtt > 0 {
				delta := s.rtt_us - packet_rtt
				mut abs_delta := delta
				if abs_delta < 0 {
					abs_delta = -abs_delta
				}
				s.rtt_var_us += (abs_delta - s.rtt_var_us) / 4
				s.rtt_us += (packet_rtt - s.rtt_us) / 8
				mut candidate := s.rtt_us + 4 * s.rtt_var_us
				if candidate < min_timeout_us {
					candidate = min_timeout_us
				}
				s.timeout_us = candidate
			}
		}
	}
	s.inflight = remaining

	if newly > 0 {
		s.dup_acks = 0
		// BEP 29 doubles the timeout only for consecutive timeouts; a real
		// ACK starts a fresh sequence.
		s.backoff = 0
		if seq_gt(ack_nr, s.highest_acked) {
			s.highest_acked = ack_nr
		}
	} else {
		s.dup_acks++
	}

	mut result := AckResult{ newly: newly, lost: []SentPacket{} }
	if s.inflight.len > 0 && (s.dup_acks >= 3 || sacked_past_oldest >= 3) {
		result.lost << s.inflight[0]
		s.max_window = s.max_window / 2
		s.dup_acks = 0
	}
	return result
}

// due returns copies of the inflight packets whose retransmission timeout has
// expired by `now_us`.
pub fn (s &Sender) due(now_us i64) []SentPacket {
	mut expired := []SentPacket{}
	deadline := s.effective_timeout_us()
	for p in s.inflight {
		if now_us >= p.sent_us + deadline {
			expired << SentPacket{
				seq_nr:      p.seq_nr
				payload:     p.payload.clone()
				sent_us:     p.sent_us
				retransmits: p.retransmits
			}
		}
	}
	return expired
}

// note_timeout applies the BEP 29 timeout reaction: halve the window, probe
// with the smallest packet and double the retransmission timer. It does not
// choose a packet to retransmit, so a caller can retransmit every due packet
// exactly once.
pub fn (mut s Sender) note_timeout() {
	if s.max_window > 0 {
		s.max_window = s.max_window / 2
	}
	s.packet_size = min_packet_size
	if s.backoff < s.max_retransmits {
		s.backoff++
	}
}

// mark_retransmit records that an outstanding packet was sent again at
// `now_us`, returning the updated packet. Once max_retransmits is reached the
// packet is dropped and none is returned. Retransmitted packets never supply
// an RTT sample, because the ACK cannot say which copy it acknowledged.
pub fn (mut s Sender) mark_retransmit(seq_nr u16, now_us i64) ?SentPacket {
	for i, p in s.inflight {
		if p.seq_nr != seq_nr {
			continue
		}
		if p.retransmits >= s.max_retransmits {
			s.inflight.delete(i)
			return none
		}
		mut updated := p
		updated.sent_us = now_us
		updated.retransmits++
		s.inflight[i] = updated
		s.retrans_count++
		return updated
	}
	return none
}

// on_timeout applies the timeout reaction and retransmits the oldest
// outstanding packet. Callers driving several due packets should use
// note_timeout plus mark_retransmit for each one instead.
pub fn (mut s Sender) on_timeout(now_us i64) []SentPacket {
	if s.inflight.len == 0 {
		return []SentPacket{}
	}
	s.note_timeout()
	p := s.mark_retransmit(s.inflight[0].seq_nr, now_us) or {
		return []SentPacket{}
	}
	return [p]
}

// on_delay_sample adjusts the congestion window from a peer delay sample.
// A zero diff is ignored; otherwise a two-minute sliding minimum delay is
// kept, and the window grows or shrinks according to the distance from the
// target delay scaled by the fraction of the window currently in flight.
pub fn (mut s Sender) on_delay_sample(diff_us u32, now_us i64) {
	if diff_us == 0 {
		return
	}
	diff := i64(diff_us)
	expired := now_us - s.base_delay_started_us >= i64(120_000_000)
	backwards := now_us < s.base_delay_started_us
	if s.base_delay_us == 0 || backwards || expired || diff < s.base_delay_us {
		s.base_delay_us = diff
		s.base_delay_started_us = now_us
	}

	mut our_delay := diff - s.base_delay_us
	if our_delay < 0 {
		our_delay = 0
	}
	off_target := target_delay_us - our_delay
	delay_factor := f64(off_target) / f64(target_delay_us)
	mut window_factor := 0.0
	if s.max_window > 0 {
		window_factor = f64(s.in_flight_bytes()) / f64(s.max_window)
	}
	growth := 1.0 * delay_factor * window_factor * f64(s.packet_size)
	s.max_window += i64(growth)
	if s.max_window < 0 {
		s.max_window = 0
	}
	s.peer_delay_us = diff
}

// effective_timeout_us returns the base timeout multiplied by a bounded
// exponential backoff factor of two raised to the current backoff count.
pub fn (s &Sender) effective_timeout_us() i64 {
	mut count := s.backoff
	if count < 0 {
		count = 0
	}
	if count > 20 {
		count = 20
	}
	mut factor := i64(1)
	for _ in 0 .. count {
		factor *= 2
	}
	return s.timeout_us * factor
}

// next_due_us returns the earliest absolute retransmission deadline among
// inflight packets, or none when nothing is outstanding.
pub fn (s &Sender) next_due_us() ?i64 {
	if s.inflight.len == 0 {
		return none
	}
	deadline := s.effective_timeout_us()
	mut earliest := i64(0)
	mut found := false
	for p in s.inflight {
		due_us := p.sent_us + deadline
		if !found || due_us < earliest {
			earliest = due_us
			found = true
		}
	}
	return earliest
}
