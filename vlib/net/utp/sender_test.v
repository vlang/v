module utp

fn test_rtt_variance_minimum_timeout_and_karns_rule() ! {
	mut sender := new_sender(10, 1200, 65536)
	sender.track(.data, 'first'.bytes(), 0)
	sender.acknowledge(10, []u8{}, 0, 1000000)!
	assert sender.rtt == 1000000
	assert sender.rtt_var == 500000
	assert sender.timeout == 3000000
	sender.track(.data, 'second'.bytes(), 1000000)
	sender.acknowledge(11, []u8{}, 0, 3000000)!
	assert sender.rtt == 1125000
	assert sender.rtt_var == 625000
	assert sender.timeout == 3625000
	mut retry := new_sender(1, 1200, 65536)
	retry.track(.data, 'lost'.bytes(), 0)
	retry.retransmit(1, 1000000) or { panic('missing packet') }
	retry.acknowledge(1, []u8{}, 0, 2000000)!
	assert !retry.has_rtt
	assert retry.timeout == 1000000
	retry.track(.data, 'quick'.bytes(), 2000000)
	retry.acknowledge(2, []u8{}, 0, 2000010)!
	assert retry.timeout == min_timeout_us
}

fn test_sack_fast_retransmission_and_cumulative_ack_across_wrap() ! {
	mut sender := new_sender(65534, 1200, 65536)
	for _ in 0 .. 5 {
		sender.track(.data, [u8(7)], 0)
	}
	mask := make_sack(65533, [u16(65535), 0, 1])
	result := sender.acknowledge(65533, mask, 0, 1000)!
	assert result.valid
	assert result.retransmit == [u16(65534)]
	assert sender.in_flight == 2 * (header_size + 1)
	assert sender.payload_in_flight == 2
	assert sender.max_window == 1200
	duplicate := sender.acknowledge(65533, mask, 0, 2000)!
	assert duplicate.retransmit.len == 0
	sender.acknowledge(1, []u8{}, 0, 3000)!
	assert sender.sent.len == 1
	assert sender.sent[0].seq == 2
	assert sender.in_flight == header_size + 1
	sender.acknowledge(2, []u8{}, 0, 4000)!
	assert sender.sent.len == 0
	assert sender.in_flight == 0
}

fn test_three_duplicate_acks_retransmit_only_once() ! {
	mut sender := new_sender(400, 1200, 65536)
	sender.track(.data, [u8(1)], 0)
	first := sender.acknowledge(399, []u8{}, 0, 1)!
	second := sender.acknowledge(399, []u8{}, 0, 2)!
	third := sender.acknowledge(399, []u8{}, 0, 3)!
	fourth := sender.acknowledge(399, []u8{}, 0, 4)!
	assert first.retransmit.len == 0
	assert second.retransmit.len == 0
	assert third.retransmit == [u16(400)]
	assert fourth.retransmit.len == 0
}

fn test_timeout_backoff_shrinks_new_packets_without_repackaging() {
	mut sender := new_sender(1, 1200, 65536)
	payload := []u8{len: 1000, init: 42}
	sender.track(.data, payload, 10)
	first_deadline := sender.next_timeout() or { panic('missing deadline') }
	assert first_deadline == 1000010
	sender.on_timeout()
	resent := sender.retransmit(1, first_deadline) or { panic('missing packet') }
	assert resent.payload == payload
	assert resent.seq == 1
	assert resent.transmissions == 2
	assert sender.packet_size == 150
	assert sender.max_window == 150
	assert sender.timeout == 2000000
	for _ in 0 .. 10 {
		sender.on_timeout()
	}
	assert sender.timeout == max_timeout_us
}

fn test_impossible_ack_cannot_release_data_and_stale_ack_is_ignored() ! {
	mut sender := new_sender(10, 1200, 65536)
	sender.track(.data, 'pending'.bytes(), 100)
	if _ := sender.acknowledge(11, []u8{}, 0, 200) {
		assert false, 'unsent data was acknowledged'
	}
	stale := sender.acknowledge(8, []u8{}, 0, 200)!
	assert !stale.valid
	assert sender.payload_in_flight == 7
	outside := sender.acknowledge(9, make_sack(9, [u16(100)]), 0, 200)!
	assert outside.valid
	assert sender.payload_in_flight == 7
}

fn test_advertised_window_and_packet_count_bound() {
	mut sender := new_sender(1, 1200, 65536)
	assert sender.payload_limit() == 1180
	sender.peer_window = 10
	assert sender.payload_limit() == 10
	sender.track(.data, [u8(1), 2, 3, 4, 5], 0)
	assert sender.payload_limit() == 5
	sender.peer_window = 0
	assert sender.payload_limit() == 0
	sender.peer_window = 65535
	sender.max_window = 100000
	for _ in 1 .. max_sent_packets {
		sender.track(.data, [u8(1)], 0)
	}
	assert sender.payload_limit() == 0
}

fn test_delay_base_expires_and_compares_wrapped_timestamps() {
	mut sender := new_sender(1, 1200, 65536)
	first := sender.base_delay(1000, 0)
	second := sender.base_delay(1200, 60000000)
	third := sender.base_delay(1400, 121000000)
	fourth := sender.base_delay(1500, 181000000)
	assert first == 1000
	assert second == 1000
	assert third == 1200
	assert fourth == 1400
	mut wrapped := new_sender(1, 1200, 65536)
	wrapped.base_delay(0xfffffff0, 0)
	base := wrapped.base_delay(10, 1000000)
	assert base == 0xfffffff0
	assert timestamp_difference(10, base) == 26
}

fn test_delay_window_grows_below_target_and_shrinks_above_it() {
	mut sender := new_sender(1, 1200, 65536)
	sender.update_window(1200, 10000, 0)
	assert sender.max_window == 3000
	sender.update_window(1200, 300000, 1000000)
	assert sender.max_window == 2088
	assert sender.packet_size == 1200
}
