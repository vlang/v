module eval

fn test_eval_iteration_preserves_element_and_range_types() {
	mut e := create()
	e.run_text('
fn main() {
	for byte in "Az" { assert sizeof(byte) == 1, "string byte width"; assert byte > 0 }
	for index, byte in [u8(255)] {
		assert sizeof(index) == sizeof(int), "array index width"
		assert index == 0
		assert sizeof(byte) == 1, "array element width"
		assert byte + 1 == u8(0), "array element arithmetic"
	}
	for key, value in {u8(1): u16(2)} {
		assert sizeof(key) == 1, "map key width"
		assert sizeof(value) == 2, "map value width"
		assert key == 1 && value == 2
	}
	for value in u8(0)..u8(2) {
		assert sizeof(value) == 1, "narrow range width"
		assert value < 2
	}
	for value in 0..u8(1) {
		assert sizeof(value) == sizeof(int), "literal range width"
		assert value == 0
	}
}
') or { panic(err) }
}

fn test_eval_runtime_integer_operands_use_checked_storage_promotion() {
	mut e := create()
	e.run_text('
fn main() {
	wide := u64(0xffffffffffffffff)
	narrow := u32(0xffffffff)
	assert 1 / wide == u64(0)
	assert 1 % wide == u64(1)
	assert 1 + narrow == u32(0)
	assert narrow + 1 == u32(0)
	assert 1000 + u8(250) == 1250
	assert u8(250) + u16(1000) == u16(1250)
	assert u16(1000) + u8(250) == u16(1250)
}
') or { panic(err) }
}

fn test_eval_float_conversions_preserve_source_width_and_unsigned_range() {
	mut e := create()
	e.run_text('
fn main() {
	assert f32(16777217.0) == f32(16777216.0)
	assert f64(u64(0xffffffffffffffff)) > 0.0
	assert f32(u64(0xffffffffffffffff)) > 0.0
	assert u64(9223372036854775808.0) == u64(0x8000000000000000)
	assert f64(u32(0xffffffff)) == 4294967295.0
	large := u64(0xffffffffffffffff)
	pointer := &large
	assert unsafe { pointer[0] / u64(3) } == u64(6148914691236517205)
}
') or { panic(err) }
}

fn test_eval_custom_integer_precision_and_storage() {
	mut e := create()
	e.run_text('
fn main() {
	mut color := u24(0xff_ffff)
	color++
	assert color == 0
	color -= 1
	assert color == 16777215
	assert sizeof(u24) == 3
	assert sizeof(i41) == 6
	assert u1(1) + u1(1) == 0
	assert i1(-1) / i1(-1) == -1
	assert ~u7(1) == 126
	assert i7(-1).hex() == "7f"
	assert u24(5).bin() == "101"
	assert i7(-1) >>> 1 == 63
	n := 17
	assert i17(-2) >> n == -1
	assert u63(0x7fff_ffff_ffff_ffff) + 1 == 0
	high := u64(0xffff_ffff_ffff_ffff)
	assert u65(high) == u65(18446744073709551615)
	assert i129(high) == i129(18446744073709551615)
	assert i129(i64(-1)) == -1
	assert u65(0) + high == u65(high)
	assert high + u65(0) == u65(high)
	assert high > i129(-1)
	mut total := i129(0)
	total += high
	assert total == i129(high)
	count := u65(1)
	assert int(u7(64) << count) == 0
	assert int(u7(4) >> count) == 2
	assert int(u7(1) << (count << 64)) == 0
}
') or { panic(err) }
}
