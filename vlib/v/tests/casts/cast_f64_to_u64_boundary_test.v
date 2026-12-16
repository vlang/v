import math.bits

fn test_f64_to_u64_boundary_values() {
	max_u64 := u64(-1)
	pow_63 := bits.f64_from_bits(0x43e0000000000000)
	pow_64 := bits.f64_from_bits(0x43f0000000000000)
	high_step := pow_63 + 2048.0

	assert u64(-1.0) == 0
	assert u64(pow_63) == u64(1) << 63
	assert u64(high_step) == (u64(1) << 63) + u64(2048)
	assert u64(pow_64) == max_u64
	assert u64(f64(max_u64)) == max_u64
}

fn test_f64_to_u64_special_values() {
	max_u64 := u64(-1)
	assert u64(bits.f64_from_bits(0x7ff0000000000000)) == max_u64
	assert u64(bits.f64_from_bits(0xfff0000000000000)) == 0
	assert u64(bits.f64_from_bits(0x7ff8000000000000)) == 0
	assert u64(bits.f64_from_bits(0xfff8000000000000)) == 0
	assert u64(bits.f64_from_bits(0x8000000000000000)) == 0
	assert u64(bits.f64_from_bits(0x43efffffffffffff)) == max_u64 - 2047
	assert u64(42.75) == 42
}

fn test_f32_to_u64_boundary_and_special_values() {
	max_u64 := u64(-1)
	assert u64(f32(-1.0)) == 0
	assert u64(bits.f32_from_bits(0x5f000000)) == u64(1) << 63
	assert u64(bits.f32_from_bits(0x5f7fffff)) == max_u64 - ((u64(1) << 40) - 1)
	assert u64(bits.f32_from_bits(0x5f800000)) == max_u64
	assert u64(bits.f32_from_bits(0x7f800000)) == max_u64
	assert u64(bits.f32_from_bits(0xff800000)) == 0
	assert u64(bits.f32_from_bits(0x7fc00000)) == 0
	assert u64(bits.f32_from_bits(0xffc00000)) == 0
	assert u64(bits.f32_from_bits(0x80000000)) == 0
	assert u64(f32(42.75)) == 42
}
