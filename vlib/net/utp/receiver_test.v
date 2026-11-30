module utp

fn test_receiver_in_order_delivery() {
	mut r := new_receiver(u16(10), 4, default_mtu)
	payload := [u8(1), u8(2), u8(3)]
	assert r.on_data(u16(11), payload), 'in-order data must advance the stream'
	assert r.ack_nr == u16(11), 'ack must follow in-order data'
	assert r.ready.len == 1, 'one payload must be ready'
	got := r.pop_ready() or {
		panic('expected a ready payload')
	}
	assert got.len == 3, 'payload must be cloned intact: ${got.len}'
	assert got[2] == u8(3), 'payload bytes must survive'
}

fn test_receiver_advances_ack_on_an_empty_fin_payload() {
	mut r := new_receiver(u16(10), 4, default_mtu)
	assert r.on_data(u16(11), []u8{}), 'a FIN advances the ACK'
	assert r.ack_nr == u16(11), 'the FIN sequence must be acknowledged'
	assert r.ready.len == 0, 'an empty FIN payload must not look like readable data'
	assert r.pop_ready() == none, 'there must be nothing to read after a FIN'
}

fn test_receiver_out_of_order_reassembly() {
	mut r := new_receiver(u16(10), 8, default_mtu)
	assert !r.on_data(u16(13), [u8(3)]), 'buffered data must not advance the stream'
	assert !r.on_data(u16(12), [u8(2)]), 'buffered data must not advance the stream'
	assert r.buffered.len == 2, 'both gaps must be buffered: ${r.buffered.len}'
	assert r.find_buffered(u16(12)) == 0, 'buffer must be sorted by sequence'
	assert r.find_buffered(u16(13)) == 1, 'buffer must be sorted by sequence'
	assert r.find_buffered(u16(99)) == -1, 'missing sequence must return -1'
	assert r.ack_nr == u16(10), 'ack must not move before the gap is filled'

	ext := r.sack() or {
		panic('a gap must produce a SACK')
	}
	assert ext.data.len == 4, 'SACK must be word padded: ${ext.data.len}'
	assert ext.data[0] == u8(3), 'ack+2 and ack+3 must be SACKed'

	assert r.on_data(u16(11), [u8(1)]), 'filling the gap must advance the stream'
	assert r.ack_nr == u16(13), 'ack must drain contiguous packets'
	assert r.ready.len == 3, 'all three payloads must be ready: ${r.ready.len}'
	assert r.buffered.len == 0, 'drained packets must leave the buffer'
	first := r.pop_ready() or { panic('first payload missing') }
	second := r.pop_ready() or { panic('second payload missing') }
	third := r.pop_ready() or { panic('third payload missing') }
	assert first[0] == u8(1), 'first payload out of order'
	assert second[0] == u8(2), 'second payload out of order'
	assert third[0] == u8(3), 'third payload out of order'
}

fn test_receiver_drops_duplicates_and_old_packets() {
	mut r := new_receiver(u16(10), 4, default_mtu)
	assert !r.on_data(u16(10), [u8(0)]), 'a packet at ack must be dropped'
	assert !r.on_data(u16(9), [u8(9)]), 'an old packet must be dropped'
	assert r.on_data(u16(11), [u8(1)]), 'the next packet must be accepted'
	assert !r.on_data(u16(11), [u8(7)]), 'a duplicate in-order packet must be dropped'
	assert !r.on_data(u16(13), [u8(2)]), 'an out-of-order packet is buffered'
	assert !r.on_data(u16(13), [u8(8)]), 'a duplicate buffered packet must be dropped'
	assert r.buffered.len == 1, 'only one packet may be buffered: ${r.buffered.len}'
	assert r.ready.len == 1, 'duplicates must not add ready payloads: ${r.ready.len}'
}

fn test_receiver_bounded_buffer_and_window() {
	mut r := new_receiver(u16(10), 2, 1400)
	full := 'x'.repeat(1400).bytes()
	assert !r.on_data(u16(12), full.clone()), 'first out-of-order packet buffered'
	assert !r.on_data(u16(13), full.clone()), 'second out-of-order packet buffered'
	assert r.buffered.len == 2, 'buffer must be full'
	assert r.remaining_bytes() == 0, 'two full packets fill the two-slot window'
	assert !r.on_data(u16(14), [u8(5)]), 'packet beyond the limit must be dropped'
	assert r.find_buffered(u16(14)) == -1, 'dropped packet must not be buffered'
	assert r.remaining_bytes() == 0, 'dropped packet must not change the window'

	// A small in-order packet is accepted even while full: it drains the buffer.
	assert r.on_data(u16(11), [u8(1)]), 'gap filler accepted'
	assert r.ack_nr == u16(13), 'ack must drain the contiguous buffered packets'
	assert r.ready.len == 3, 'only retained packets may be delivered: ${r.ready.len}'
	assert r.remaining_bytes() == 0, 'unread ready payloads keep the window closed'
	_ = r.pop_ready() or { panic('first payload missing') }
	_ = r.pop_ready() or { panic('second payload missing') }
	_ = r.pop_ready() or { panic('third payload missing') }
	assert r.remaining_bytes() == 2800, 'window must recover after draining'
	assert r.on_data(u16(14), [u8(5)]), 're-sent packet now in order'
	assert r.ack_nr == u16(14), 'ack must advance again'
}

fn test_receiver_pop_ready_empty() {
	mut r := new_receiver(u16(1), 4, default_mtu)
	_ = r.pop_ready() or {
		return
	}
	assert false, 'an empty receiver must return none from pop_ready'
}

fn test_receiver_window_counts_unread_ordered_data() {
	mut r := new_receiver(u16(10), 2, 4) // 8 bytes of receive capacity
	assert r.on_data(u16(11), [u8(1), u8(2), u8(3), u8(4)]), 'first in-order packet accepted'
	assert r.remaining_bytes() == 4, 'unread ready bytes must consume the window: ${r.remaining_bytes()}'
	assert r.on_data(u16(12), [u8(5), u8(6), u8(7), u8(8)]), 'second in-order packet accepted'
	assert r.remaining_bytes() == 0, 'two unread packets must consume the whole window: ${r.remaining_bytes()}'
	assert !r.on_data(u16(13), [u8(9)]), 'data beyond the advertised window must be dropped'
	assert r.ack_nr == u16(12), 'dropped data must not advance the ACK'
	got := r.pop_ready() or { panic('a ready payload is expected') }
	assert got.len == 4, 'the ready payload must survive'
	assert r.remaining_bytes() == 4, 'reading must free receive capacity'
}

fn test_receiver_window_counts_both_queues() {
	mut r := new_receiver(u16(10), 4, 4) // 16 bytes of receive capacity
	assert !r.on_data(u16(13), [u8(1), u8(2), u8(3), u8(4)]), 'out-of-order data is buffered'
	assert r.remaining_bytes() == 12, 'buffered bytes must consume the window'
	assert r.on_data(u16(11), [u8(5), u8(6), u8(7), u8(8)]), 'in-order data advances the ACK'
	assert r.remaining_bytes() == 8, 'ready and buffered bytes must both consume the window: ${r.remaining_bytes()}'
	assert r.on_data(u16(12), [u8(9), u8(10), u8(11), u8(12)]), 'filling the gap drains the buffer'
	assert r.remaining_bytes() == 4, 'unread ready payloads must still consume the window: ${r.remaining_bytes()}'
	assert r.buffered.len == 0, 'the gap must be fully drained'
	assert r.ready.len == 3, 'all three payloads must be ready'
	_ = r.pop_ready() or { panic('a ready payload is expected') }
	assert r.remaining_bytes() == 8, 'a read must free receive capacity'
}
