module utp

// test_seq_diff_rfc1982_vectors pins the signed distance to literal values,
// including the half-space boundary where the sign flips.
fn test_seq_diff_rfc1982_vectors() {
	assert seq_diff(10, 5) == 5, 'forward distance'
	assert seq_diff(5, 10) == -5, 'backward distance'
	assert seq_diff(7, 7) == 0, 'identical sequence numbers'
	assert seq_diff(100, 0) == 100
	assert seq_diff(0, 100) == -100

	// Crossing 0xffff -> 0 must stay a distance of one, not 65535.
	assert seq_diff(0, 0xffff) == 1, 'wrap forward'
	assert seq_diff(0xffff, 0) == -1, 'wrap backward'
	assert seq_diff(3, 0xfffe) == 5, 'wrap with a multi-byte gap'
	assert seq_diff(0xfffe, 3) == -5

	assert seq_diff(0x8000, 0) == i16(-32768), 'half-space boundary is negative'
	assert seq_diff(0x7fff, 0) == 32767, 'largest positive distance'
}

// test_seq_add_wraps covers the wrap that every BEP 29 sequence increment
// eventually performs.
fn test_seq_add_wraps() {
	assert seq_add(100, 200) == 300
	assert seq_add(0xfffe, 1) == 0xffff
	assert seq_add(0xffff, 1) == 0, '16-bit wrap'
	assert seq_add(0xffff, 2) == 1, 'wrap more than one'
	assert seq_add(0xff00, 0x100) == 0, 'full u16 addition wraps'
	assert seq_add(0, 0xffff) == 0xffff
}

// test_seq_ordering_across_wrap checks that all three comparisons agree,
// both on ordinary numbers and across the 16-bit boundary.
fn test_seq_ordering_across_wrap() {
	assert seq_lt(100, 200), '100 is before 200'
	assert seq_le(100, 200)
	assert seq_gt(200, 100)
	assert !seq_gt(100, 200)
	assert !seq_lt(100, 100)
	assert seq_le(100, 100)

	assert seq_lt(0xffff, 0), '0xffff is before 0 after wrap'
	assert seq_le(0xffff, 0)
	assert seq_gt(0, 0xffff)
	assert !seq_lt(0, 0xffff)
	assert seq_lt(0xfffe, 1)
	assert seq_gt(1, 0xfffe)
}

// test_seq_diff_and_add_round_trip verifies that subtracting then adding a
// distance returns the original sequence number, in both directions and
// across the wrap point.
fn test_seq_diff_and_add_round_trip() {
	a_values := [u16(0), 1, 100, 1000, 0xfffe, 0xffff]
	b_values := [u16(0), 7, 500, 0x8000, 0xfffe, 0xffff]
	for a in a_values {
		for b in b_values {
			got := seq_add(b, u16(seq_diff(a, b)))
			assert got == a, 'a=${a} b=${b}: got ${got}'
		}
	}
}
