module utp

fn test_sender_init_and_can_send() {
	mut s := new_sender(1400, 8, u16(10))
	assert s.max_window == i64(5600), 'initial window must be four MTUs'
	assert s.packet_size == 1400, 'initial packet size must be the MTU'
	assert s.timeout_us == initial_timeout_us, 'initial timeout must be one second'
	assert s.highest_acked == u16(10), 'initial ack must be kept'
	assert s.can_send(5600), 'an empty sender must be able to send'
	s.on_send(u16(11), []u8{len: 1400}, i64(0))
	assert s.inflight.len == 1, 'on_send must add one packet'
	assert s.sent_count == 1, 'on_send must count sends'
	assert s.in_flight_bytes() == i64(1400), 'in-flight bytes count payloads'
	assert s.can_send(2800), 'a second packet fits a two-packet peer window'
	assert !s.can_send(1400), 'a second packet does not fit a full peer window'
}

fn test_rtt_rttvar_and_timeout_growth() {
	mut s := new_sender(1400, 8, u16(10))
	s.on_send(u16(11), [u8(1)], i64(0))
	mut res := s.on_ack(u16(11), []u8{}, i64(2_000_000))
	assert res.newly == 1, 'the cumulative ACK must acknowledge one packet'
	assert s.rtt_us == i64(250_000), 'first RTT estimate: ${s.rtt_us}'
	assert s.rtt_var_us == i64(500_000), 'first RTT variance: ${s.rtt_var_us}'
	assert s.timeout_us == i64(2_250_000), 'timeout is rtt + 4 * rttvar: ${s.timeout_us}'

	s.on_send(u16(12), [u8(2)], i64(3_000_000))
	res = s.on_ack(u16(12), []u8{}, i64(5_000_000))
	assert res.newly == 1, 'second cumulative ACK must acknowledge one packet'
	assert s.rtt_var_us == i64(812_500), 'second RTT variance: ${s.rtt_var_us}'
	assert s.rtt_us == i64(468_750), 'second RTT estimate: ${s.rtt_us}'
	assert s.timeout_us == i64(3_718_750), 'second timeout: ${s.timeout_us}'
	assert s.inflight.len == 0, 'acked packets must leave flight'
}

fn test_timeout_floor_500ms() {
	mut s := new_sender(1400, 8, u16(1))
	s.on_send(u16(2), [u8(1)], i64(0))
	_ = s.on_ack(u16(2), []u8{}, i64(1_000))
	assert s.rtt_us == i64(125), 'RTT uses one eighth of the sample'
	assert s.rtt_var_us == i64(250), 'RTTVAR uses one quarter of the sample'
	assert s.timeout_us == min_timeout_us, 'timeout must not drop below 500ms'
	assert s.timeout_us == i64(500_000), '500ms is 500000us'
}

fn test_exponential_backoff_is_bounded() {
	mut s := new_sender(1400, 8, u16(1))
	assert s.effective_timeout_us() == i64(1_000_000), 'no backoff means base timeout'
	s.backoff = 2
	assert s.effective_timeout_us() == i64(4_000_000), 'backoff two means four times'
	s.backoff = 25
	assert s.effective_timeout_us() == i64(1_048_576_000_000), 'backoff caps at 20 shifts'
}

fn test_due_and_next_due_us() {
	mut s := new_sender(1400, 8, u16(1))
	s.on_send(u16(2), [u8(1)], i64(100))
	s.on_send(u16(3), [u8(2)], i64(500))
	next := s.next_due_us() or {
		panic('expected a retransmission deadline')
	}
	assert next == i64(1_000_100), 'earliest deadline comes from the oldest packet'
	assert s.due(i64(1_000_099)).len == 0, 'nothing is due before the deadline'
	assert s.due(i64(1_000_100)).len == 1, 'oldest packet is due exactly at deadline'
	assert s.due(i64(1_000_500)).len == 2, 'both packets are due later'
}

fn test_on_timeout_retransmit_then_drop() {
	mut s := new_sender(1400, 2, u16(1))
	s.on_send(u16(2), [u8(1)], i64(0))
	s.on_send(u16(3), [u8(2)], i64(0))
	first := s.on_timeout(i64(1_000_000))
	assert first.len == 1, 'timeout must retransmit one packet'
	assert first[0].seq_nr == u16(2), 'timeout must pick the oldest packet'
	assert first[0].sent_us == i64(1_000_000), 'retransmission time must be updated'
	assert s.inflight[0].retransmits == 1, 'retransmit count must increase'
	assert s.backoff == 1, 'timeout must increase backoff'
	assert s.packet_size == min_packet_size, 'timeout must shrink packet size'
	assert s.max_window == i64(2800), 'timeout must halve the window'
	second := s.on_timeout(i64(2_000_000))
	assert second.len == 1, 'second timeout retransmits again'
	assert second[0].retransmits == 2, 'second retransmit count'
	third := s.on_timeout(i64(3_000_000))
	assert third.len == 0, 'a packet at max_retransmits must be dropped'
	assert s.inflight.len == 1, 'dropped packet leaves flight'
	assert s.inflight[0].seq_nr == u16(3), 'the younger packet stays'
	assert s.retrans_count == 2, 'only real retransmissions are counted'
}

fn test_fast_retransmit_from_sack() {
	mut s := new_sender(1400, 8, u16(10))
	for seq in [u16(11), u16(12), u16(13), u16(14), u16(15)] {
		s.on_send(seq, [u8(1)], i64(0))
	}
	mut bits := []u8{len: 4}
	bits[0] = u8(7)
	res := s.on_ack(u16(10), bits, i64(500_000))
	assert res.newly == 3, 'three packets must be SACKed: ${res.newly}'
	assert res.lost.len == 1, 'three SACKs past the oldest trigger fast retransmit'
	assert res.lost[0].seq_nr == u16(11), 'oldest packet is the loss candidate'
	assert s.inflight.len == 2, 'only SACKed packets leave flight: ${s.inflight.len}'
	assert s.inflight[0].seq_nr == u16(11), 'a lost packet must stay in flight'
	assert s.max_window == i64(2800), 'fast retransmit halves the window'
	assert s.dup_acks == 0, 'fast retransmit resets duplicate ACK count'
}

fn test_fast_retransmit_from_duplicate_acks() {
	mut s := new_sender(1400, 8, u16(10))
	s.on_send(u16(11), [u8(1)], i64(0))
	s.on_send(u16(12), [u8(2)], i64(0))
	s.on_send(u16(13), [u8(3)], i64(0))
	for _ in 0 .. 2 {
		res := s.on_ack(u16(10), []u8{}, i64(100_000))
		assert res.lost.len == 0, 'two duplicate ACKs are not enough'
		assert res.newly == 0, 'a stale cumulative ACK acknowledges nothing'
	}
	res := s.on_ack(u16(10), []u8{}, i64(100_000))
	assert res.lost.len == 1, 'three duplicate ACKs trigger fast retransmit'
	assert res.lost[0].seq_nr == u16(11), 'oldest packet is the loss candidate'
	assert res.newly == 0, 'duplicate ACKs acknowledge nothing new'
	assert s.inflight.len == 3, 'loss candidate stays in flight: ${s.inflight.len}'
}

fn test_new_ack_resets_duplicate_acks() {
	mut s := new_sender(1400, 8, u16(10))
	s.on_send(u16(11), [u8(1)], i64(0))
	s.on_send(u16(12), [u8(2)], i64(0))
	_ = s.on_ack(u16(10), []u8{}, i64(100_000))
	assert s.dup_acks == 1, 'stale ACK increments duplicate count'
	res := s.on_ack(u16(11), []u8{}, i64(200_000))
	assert res.newly == 1, 'new cumulative ACK acknowledges one packet'
	assert s.dup_acks == 0, 'new data ACK resets duplicate count'
}

fn test_new_ack_clears_timeout_backoff() {
	mut s := new_sender(1400, 8, u16(10))
	s.on_send(u16(11), [u8(1)], i64(0))
	s.note_timeout()
	assert s.backoff == 1, 'the timeout backed off once'
	res := s.on_ack(u16(11), []u8{}, i64(1_000_000))
	assert res.newly == 1, 'the ACK was for the outstanding packet'
	assert s.backoff == 0, 'a successful ACK starts a fresh timeout sequence'
	assert s.effective_timeout_us() == s.timeout_us, 'no stale backoff remains'
}

fn test_mark_retransmit_updates_state_once_per_attempt() {
	mut s := new_sender(1400, 2, u16(10))
	s.on_send(u16(11), [u8(1)], i64(0))
	first := s.mark_retransmit(u16(11), i64(1_000_000)) or {
		assert false, 'the first retransmit must be recorded'
		return
	}
	assert first.sent_us == i64(1_000_000), 'the timer restarts at the retransmit'
	assert first.retransmits == 1, 'one attempt has been used'
	assert s.inflight[0].retransmits == 1, 'inflight state is updated too'
	_ = s.mark_retransmit(u16(11), i64(2_000_000))
	assert s.mark_retransmit(u16(11), i64(3_000_000)) == none, 'a packet past max_retransmits must be dropped'
	assert s.inflight.len == 0, 'the dropped packet leaves flight'
}

fn test_delay_window_growth_and_shrink() {
	mut s := new_sender(1000, 8, u16(1))
	s.on_send(u16(2), []u8{len: 1000}, i64(0))
	s.on_delay_sample(u32(0), i64(1_000_000))
	assert s.max_window == i64(4000), 'zero diff must be ignored'
	assert s.peer_delay_us == i64(0), 'zero diff must not store a sample'
	assert s.reply_micro_us == i64(0), 'delay samples must not overwrite our own reply delay'

	s.on_delay_sample(u32(100_000), i64(1_000_000))
	assert s.base_delay_us == i64(100_000), 'first non-zero sample sets base delay'
	assert s.max_window == i64(4250), 'on-target sample grows window: ${s.max_window}'
	assert s.peer_delay_us == i64(100_000), 'peer delay must be stored'

	s.on_delay_sample(u32(300_000), i64(2_000_000))
	assert s.base_delay_us == i64(100_000), 'base delay is a sliding minimum'
	assert s.max_window == i64(4015), 'over-target sample shrinks window: ${s.max_window}'
	assert s.peer_delay_us == i64(300_000), 'latest peer delay must be stored'

	s.on_delay_sample(u32(300_000), i64(121_000_000))
	assert s.base_delay_us == i64(300_000), 'base delay resets after two minutes'
	assert s.max_window > i64(4015), 'reset base delay allows growth again'
}

fn test_next_due_none_when_empty() {
	mut s := new_sender(1400, 8, u16(1))
	_ = s.next_due_us() or {
		return
	}
	assert false, 'an empty sender must have no next deadline'
}
