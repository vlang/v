// vtest vflags: -check-overflow
module quick

fn test_checked_rng_preserves_the_seeded_sequence() {
	mut rng := new_rng(1)
	expected := [u64(0x47e4ce4b896cdd1d), 0xabcfa6a8e079651d, 0xb9d10d8feb731f57, 0x4db418a0bb1b019d,
		0x0e6199b04d5aa600, 0xc8674bcb42e3aad9]
	for value in expected {
		assert rng.next_u64() == value
	}
}

fn test_checked_int_ranges_keep_signed_bounds() {
	for bounds in [[-10, 10], [min_int, 1], [min_int, max_int], [-20, -10], [0, max_int]] {
		mut rng := new_rng(42)
		for _ in 0 .. 100 {
			value := rng.next_int_range(bounds[0], bounds[1])
			assert value >= bounds[0] && value < bounds[1], '${bounds}: ${value}'
		}
	}
	mut rng := new_rng(1)
	assert rng.next_int_range(min_int, min_int) == min_int
	assert rng.next_int_range(max_int, min_int) == max_int
	assert rng.next_int_range(-1, 0) == -1
}
