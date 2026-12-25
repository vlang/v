import os
import rand

fn test_seeded_random_bytes_round_trip() {
	seed := os.getenv('VTEST_SEED').u64() // 0 when VTEST_SEED is unset
	rand.seed([u32(seed), u32(seed >> 32)])
	for _ in 0 .. 100 {
		n := rand.intn(64) or { 0 }
		data := rand.bytes(n) or { []u8{} }
		assert data.len == n
		// A V string is a byte container, so the conversion is lossless even for
		// bytes that are not valid UTF-8.
		assert data.bytestr().bytes() == data
	}
}
