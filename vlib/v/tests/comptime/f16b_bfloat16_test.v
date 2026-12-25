// RFC #3983: `f16b` (bfloat16) storage, casts and layout.
// bfloat16 has binary32's sign, 8-bit exponent and top 7 fraction bits,
// stored in 16 bits with identical ABI to C `__bf16` on supported targets.

struct Bfloat16Box {
	a f16b
	b f16b
}

fn is_f16b_type[T]() bool {
	$if T is f16b {
		return true
	} $else {
		return false
	}
}

fn roundtrip(value f32) f32 {
	stored := f16b(value)
	return f32(stored)
}

fn test_f16b_bfloat16() {
	assert sizeof(f16b) == 2
	assert is_f16b_type[f16b]()
	assert !is_f16b_type[f32]()

	// Storage in a struct and a fixed array.
	box := Bfloat16Box{
		a: f16b(f32(1.0))
		b: f16b(f32(-2.5))
	}
	assert f32(box.a) == 1.0
	assert f32(box.b) == -2.5
	values := [f16b(f32(1.0)), f16b(f32(-2.5)), f16b(f32(0.0))]
	assert f32(values[0]) == 1.0
	assert f32(values[1]) == -2.5
	assert f32(values[2]) == 0.0

	// Exact round trips for representable values.
	for expected in [f32(1.0), f32(-2.5), f32(0.0), f32(-0.0), f32(3.38953139e38), f32(1.17549435e-38)] {
		assert roundtrip(expected) == expected
	}

	// Round-to-nearest-even: 1.0 + 2^-8 (0x3f808000) has an exact tie,
	// and the kept 7-bit mantissa is even, so it rounds down to 1.0.
	tie_even := f32_from_bits(0x3f808000)
	assert roundtrip(tie_even) == 1.0
	// One ULP above that tie rounds up to 1.0 + 2^-7.
	above_tie := f32_from_bits(0x3f808001)
	assert roundtrip(above_tie) == f32_from_bits(0x3f810000)

	// Values outside bfloat16's finite range overflow to infinity.
	max_f32 := f32(3.4028235e38)
	assert f32(f16b(max_f32)) > max_f32
	zero := f32(0.0)
	nan := zero / zero
	nan_roundtrip := f32(f16b(nan))
	assert nan_roundtrip != nan_roundtrip

	// Direct builtin helpers.
	bits := __v_f32_to_f16b(f32(-2.5))
	raw := unsafe { *(&u16(&bits)) }
	assert raw == 0xc020
	assert f32_from_bits(u32(raw) << 16) == -2.5
	assert __v_f16b_to_f32(bits) == -2.5
}

fn f32_from_bits(bits u32) f32 {
	return unsafe { *(&f32(&bits)) }
}
