module utp

fn test_sack_literal_bit_order_and_sequence_wrap() {
	assert make_sack(100, [u16(102), 109, 110, 133]) == [u8(0x81), 1, 0, 0x80]
	assert make_sack(65534, [u16(0), 1, 31]) == [u8(3), 0, 0, 0x80]
	assert make_sack(100, [u16(100), 101, 99, 2118]) == []u8{}
}

fn test_every_representable_sack_bit_round_trips() {
	for ack in [u16(0), 65500] {
		for bit in 0 .. max_sack_bytes * 8 {
			seq := seq_add(ack, bit + 2)
			mask := make_sack(ack, [seq])
			assert mask.len % 4 == 0
			assert mask.len <= max_sack_bytes
			assert sack_contains(ack, mask, seq)
			assert !sack_contains(ack, mask, ack)
			assert !sack_contains(ack, mask, seq_add(ack, 1))
			assert !sack_contains(ack, mask, seq_add(seq, 1))
			assert !sack_contains(ack, mask, seq_add(seq, 65535))
		}
	}
}
