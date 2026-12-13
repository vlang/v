module utp

fn test_sequence_ordering_and_wrap_for_every_sequence() {
	for n in 0 .. 65536 {
		seq := u16(n)
		assert seq_distance(seq, seq_add(seq, 1)) == 1
		assert seq_distance(seq, seq_add(seq, 65535)) == 65535
		assert seq_before(seq, seq_add(seq, 32767))
		assert !seq_before(seq_add(seq, 32767), seq)
		assert !seq_before(seq, seq)
		assert !seq_before(seq, seq_add(seq, 32768))
		assert !seq_before(seq_add(seq, 32768), seq)
	}
	assert seq_add(65535, 1) == 0
}

fn test_timestamp_wrap_and_saturating_deadlines() {
	assert timestamp_difference(10, 0xfffffff0) == 26
	assert delay_before(0xfffffff0, 10)
	assert !delay_before(10, 0xfffffff0)
	assert deadline_after(100, 500) == 600
	assert deadline_after(u64(0xfffffffffffffffe), 5) == u64(0xffffffffffffffff)
}
