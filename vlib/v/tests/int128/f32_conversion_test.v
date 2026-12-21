// A 128-bit integer converted to f32 has to be rounded once, to the nearest f32
// with ties to even. Converting through f64 first rounds twice: the f64 step can
// drop the low bits that put a value just above an f32 midpoint, and the f32 step
// then rounds the resulting tie down.
import math.bits

// f32_bits_of_power builds the bits of 2^exponent * (1 + mantissa / 2^23).
fn f32_bits_of_power(exponent int, mantissa u32) u32 {
	return (u32(exponent + 127) << 23) | mantissa
}

fn test_values_just_above_an_f32_midpoint() {
	x := (u128(1) << 60) + (u128(1) << 36) + u128(1)
	assert bits.f32_bits(f32(x)) == u32(0x5d800001)
	assert bits.f32_bits(f32(i128(x))) == u32(0x5d800001)
	assert bits.f32_bits(f32(-i128(x))) == u32(0xdd800001)
	// The same in the high limb, where the guard and sticky bits span both limbs.
	large := (u128(1) << 100) + (u128(1) << 76) + u128(1)
	assert bits.f32_bits(f32(large)) == u32(0x71800001)
	assert bits.f32_bits(f32(-i128(large))) == u32(0xf1800001)
}

fn test_midpoints_round_to_even_at_every_exponent() {
	for exponent in 25 .. 128 {
		base := u128(1) << exponent
		half_step := u128(1) << (exponent - 24)
		below := base + half_step - u128(1)
		tie_even := base + half_step
		above := base + half_step + u128(1)
		tie_odd := base + half_step * u128(3)
		assert bits.f32_bits(f32(below)) == f32_bits_of_power(exponent, 0), 'below 2^${exponent}'
		assert bits.f32_bits(f32(tie_even)) == f32_bits_of_power(exponent, 0), 'tie 2^${exponent}'
		assert bits.f32_bits(f32(above)) == f32_bits_of_power(exponent, 1), 'above 2^${exponent}'
		assert bits.f32_bits(f32(tie_odd)) == f32_bits_of_power(exponent, 2), 'odd tie 2^${exponent}'
		if exponent < 127 {
			negative := -i128(above)
			assert bits.f32_bits(f32(negative)) == (u32(1) << 31) | f32_bits_of_power(exponent, 1), 'negative 2^${exponent}'
		}
	}
}

fn test_limits() {
	// Rounding the largest unsigned value carries past the largest f32.
	assert bits.f32_bits(f32(~u128(0))) == u32(0x7f800000)
	min_signed := i128(1) << 127
	assert bits.f32_bits(f32(min_signed)) == u32(0xff000000)
	assert bits.f32_bits(f32(u128(0))) == u32(0)
	assert bits.f32_bits(f32(i128(-1))) == u32(0xbf800000)
	assert bits.f32_bits(f32(u128(16777217))) == u32(0x4b800000)
}

fn test_f64_conversions_are_unchanged() {
	x := (u128(1) << 60) + (u128(1) << 36) + u128(1)
	assert bits.f64_bits(f64(x)) == bits.f64_bits(f64(u64(1) << 60) + f64(u64(1) << 36))
	assert f64(~u128(0)) == f64(u128(1) << 127) * 2.0
}
