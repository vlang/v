module utp

// seq_diff returns the RFC 1982 signed distance from b to a, using the
// serial-number arithmetic of BEP 29's 16-bit sequence space: the result is
// the unique i16 value in [-32768, 32767] congruent to `a - b` modulo 2^16.
// A positive result means a is after b; a negative one means a is before b.
pub fn seq_diff(a u16, b u16) i16 {
	return i16((u32(a) + 0x10000 - u32(b)) & 0xffff)
}

// seq_add adds n to the 16-bit sequence number a, wrapping modulo 2^16 as
// BEP 29 sequence numbers do (e.g. seq_add(0xffff, 1) == 0).
pub fn seq_add(a u16, n u16) u16 {
	return u16((u32(a) + u32(n)) & 0xffff)
}

// seq_lt reports whether a is before b in RFC 1982 serial order. Callers
// must keep the distance between the two numbers below 2^15 for the result
// to be unambiguous.
pub fn seq_lt(a u16, b u16) bool {
	return seq_diff(a, b) < 0
}

// seq_le reports whether a is the same as, or before, b in RFC 1982 serial
// order. As with seq_lt, the two numbers must be less than 2^15 apart.
pub fn seq_le(a u16, b u16) bool {
	return seq_diff(a, b) <= 0
}

// seq_gt reports whether a is after b in RFC 1982 serial order. As with
// seq_lt, the two numbers must be less than 2^15 apart.
pub fn seq_gt(a u16, b u16) bool {
	return seq_diff(a, b) > 0
}
