module eval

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
