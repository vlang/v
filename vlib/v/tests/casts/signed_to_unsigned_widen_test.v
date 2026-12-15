@[noinline]
fn signed_byte(n i8) i8 {
	return n
}

@[noinline]
fn signed_short(n i16) i16 {
	return n
}

fn test_signed_to_unsigned_widen() {
	assert u32(signed_short(-25)) == u32(4294967271)
	assert f64(u32(signed_short(-25))) == 4294967271.0
	assert u16(signed_byte(-25)) == u16(65511)
	assert f64(u16(signed_byte(-25))) == 65511.0
	assert u64(signed_short(-25)) == u64(18446744073709551591)
	assert i32(signed_short(-25)) == -25
	assert u32(signed_short(25)) == u32(25)
}
