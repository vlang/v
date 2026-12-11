module utp

fn test_reassembly_duplicates_and_window_across_wrap() {
	mut receiver := Receiver{ capacity: 16, max_packet_payload: 8, ack: 65534 }
	second := Packet{ kind: .data, seq_nr: 0, payload: 'b'.bytes() }
	accepted := receiver.accept(second)
	assert accepted
	assert receiver.ack == 65534
	assert receiver.sack() == [u8(1), 0, 0, 0]
	assert receiver.window() == 15
	duplicate := receiver.accept(second)
	assert !duplicate
	receiver.accept(Packet{ kind: .data, seq_nr: 65535, payload: 'a'.bytes() })
	assert receiver.ack == 0
	assert receiver.sack().len == 0
	assert receiver.ready.bytestr() == 'ab'
	first := receiver.read(1)
	assert first.bytestr() == 'a'
	assert receiver.window() == 15
	last := receiver.read(100)
	assert last.bytestr() == 'b'
	assert receiver.window() == 16
	old := receiver.accept(Packet{ kind: .data, seq_nr: 65535, payload: 'a'.bytes() })
	assert !old
}

fn test_receive_limits_and_far_future_packets_are_not_acked() {
	mut receiver := Receiver{ capacity: 3, ack: 1 }
	too_big := receiver.accept(Packet{ kind: .data, seq_nr: 2, payload: 'four'.bytes() })
	assert !too_big
	far := receiver.accept(Packet{ kind: .data, seq_nr: 2019, payload: 'x'.bytes() })
	assert !far
	assert receiver.ack == 1
	assert receiver.window() == 3
	receiver.accept(Packet{ kind: .data, seq_nr: 2, payload: 'abc'.bytes() })
	assert receiver.window() == 0
	full := receiver.accept(Packet{ kind: .data, seq_nr: 3, payload: 'd'.bytes() })
	assert !full
	assert receiver.ack == 2
	receiver.read(3)
	accepted := receiver.accept(Packet{ kind: .data, seq_nr: 3, payload: 'd'.bytes() })
	assert accepted
}

fn test_out_of_order_fin_waits_for_gaps_and_excludes_later_data() {
	mut receiver := Receiver{ capacity: 32, max_packet_payload: 8, ack: 10 }
	receiver.accept(Packet{ kind: .data, seq_nr: 14, payload: 'discard'.bytes() })
	receiver.accept(Packet{ kind: .fin, seq_nr: 13, payload: 'c'.bytes() })
	assert !receiver.eof
	assert receiver.pending.len == 1
	assert receiver.buffered == 1
	receiver.accept(Packet{ kind: .data, seq_nr: 12, payload: 'b'.bytes() })
	receiver.accept(Packet{ kind: .data, seq_nr: 11, payload: 'a'.bytes() })
	assert receiver.eof
	assert receiver.ack == 13
	assert receiver.ready.bytestr() == 'abc'
	late := receiver.accept(Packet{ kind: .data, seq_nr: 14, payload: 'late'.bytes() })
	assert !late
	duplicate_fin := receiver.accept(Packet{ kind: .fin, seq_nr: 13 })
	assert !duplicate_fin
	assert receiver.buffered == 3
}

fn test_out_of_order_buffer_reserves_capacity_for_missing_prefix() {
	mut receiver := Receiver{ capacity: 10, max_packet_payload: 5, ack: 1 }
	first := receiver.accept(Packet{ kind: .data, seq_nr: 3, payload: 'later'.bytes() })
	assert first
	blocked := receiver.accept(Packet{ kind: .data, seq_nr: 4, payload: 'x'.bytes() })
	assert !blocked
	assert receiver.buffered == 5
	missing := receiver.accept(Packet{ kind: .data, seq_nr: 2, payload: 'first'.bytes() })
	assert missing
	assert receiver.ready.bytestr() == 'firstlater'
	assert receiver.pending.len == 0
	assert receiver.window() == 0
}
