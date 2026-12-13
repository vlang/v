module utp

// Keep every live window below half the 16-bit sequence space (RFC 1982).
fn seq_distance(from u16, to u16) int {
	return int((u32(to) + 65536 - u32(from)) & 0xffff)
}

fn seq_add(seq u16, n int) u16 {
	return u16((u32(seq) + u32(n)) & 0xffff)
}

fn seq_before(a u16, b u16) bool {
	distance := seq_distance(a, b)
	return distance > 0 && distance < 32768
}

fn timestamp_difference(now u32, then u32) u32 {
	return u32((u64(now) + 0x100000000 - u64(then)) & 0xffffffff)
}

fn delay_before(a u32, b u32) bool {
	distance := timestamp_difference(b, a)
	return distance > 0 && distance < 0x80000000
}

fn deadline_after(now u64, interval u64) u64 {
	if now > u64(0xffffffffffffffff) - interval {
		return u64(0xffffffffffffffff)
	}
	return now + interval
}
