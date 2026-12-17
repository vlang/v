module bits

fn test_f32_bits_and_back() {
	assert f32_bits(f32(1.0)) == u32(0x3f800000)
	assert f32_bits(f32(0.5)) == u32(0x3f000000)
	assert f32_bits(f32(0.1)) == u32(0x3dcccccd)
	// negative zero keeps only its sign bit
	assert f32_bits(f32(-0.0)) == u32(0x80000000)
	assert f32_bits(f32_from_bits(u32(0x80000000))) == u32(0x80000000)

	for f in [f32(0.0), f32(-1.5), f32(3.14159), f32(1e30), f32(-1e-30)] {
		assert f32_from_bits(f32_bits(f)) == f
	}

	assert f32_from_bits(u32(0x7fc00000)) != f32_from_bits(u32(0x7fc00000)) // nan
	assert f32_from_bits(u32(0x7f800000)) > f32(3.4e38) // +inf
	assert f32_from_bits(u32(0xff800000)) < f32(-3.4e38) // -inf
}

fn test_f64_bits_and_back() {
	assert f64_bits(f64(1.0)) == u64(0x3ff0000000000000)
	assert f64_bits(f64(0.5)) == u64(0x3fe0000000000000)
	assert f64_bits(f64(0.1)) == u64(0x3fb999999999999a)
	assert f64_bits(f64(-0.0)) == u64(0x8000000000000000)
	assert f64_bits(f64_from_bits(u64(0x8000000000000000))) == u64(0x8000000000000000)

	for f in [f64(0.0), f64(-1.5), f64(3.141592653589793), f64(1e300), f64(5e-324)] {
		assert f64_from_bits(f64_bits(f)) == f
	}

	assert f64_from_bits(u64(0x7ff8000000000000)) != f64_from_bits(u64(0x7ff8000000000000)) // nan
	assert f64_from_bits(u64(0x7ff0000000000000)) > f64(1.7e308) // +inf
	assert f64_from_bits(u64(0xfff0000000000000)) < f64(-1.7e308) // -inf
}
