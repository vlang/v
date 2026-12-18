module bits

// The `_default` implementations are the portable fallbacks used when the C
// compiler provides no bit builtins (notably tcc, a common V compiler on
// Windows). The bundled tcc cannot be used on this host, so the fallbacks are
// compared directly against the builtin-backed public functions instead.

fn test_bit_fallbacks_8() {
	for x in 0 .. 256 {
		assert leading_zeros_8(u8(x)) == leading_zeros_8_default(u8(x))
		assert trailing_zeros_8(u8(x)) == trailing_zeros_8_default(u8(x))
		assert ones_count_8(u8(x)) == ones_count_8_default(u8(x))
	}
}

fn test_bit_fallbacks_16() {
	mut values := [u16(0), 1, 2, 3, 0xff, 0x100, max_u16, max_u16 - 1, u16(0xaaaa), u16(0x5555)]
	for i in 0 .. 16 {
		values << u16(1) << u16(i)
	}
	for x in values {
		assert leading_zeros_16(x) == leading_zeros_16_default(x)
		assert trailing_zeros_16(x) == trailing_zeros_16_default(x)
		assert ones_count_16(x) == ones_count_16_default(x)
	}
}

fn test_bit_fallbacks_32() {
	mut values := [u32(0), 1, 2, 3, 0xff, 0x100, max_u32, max_u32 - 1, u32(0xaaaaaaaa),
		u32(0x55555555)]
	for i in 0 .. 32 {
		values << u32(1) << u32(i)
	}
	for x in values {
		assert leading_zeros_32(x) == leading_zeros_32_default(x)
		assert trailing_zeros_32(x) == trailing_zeros_32_default(x)
		assert ones_count_32(x) == ones_count_32_default(x)
	}
}

fn test_bit_fallbacks_64() {
	mut values := [u64(0), 1, 2, 3, 0xff, 0x100, max_u64, max_u64 - 1, u64(0xaaaaaaaaaaaaaaaa),
		u64(0x5555555555555555)]
	for i in 0 .. 64 {
		values << u64(1) << u64(i)
	}
	for x in values {
		assert leading_zeros_64(x) == leading_zeros_64_default(x)
		assert trailing_zeros_64(x) == trailing_zeros_64_default(x)
		assert ones_count_64(x) == ones_count_64_default(x)
	}
}
