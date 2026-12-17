// An operation on `i8`, `u8`, `i16` or `u16` values has that type, so every use of it
// sees the wrapped value, as when it is stored first.
fn take_u32(x u32) u32 {
	return x
}

fn test_converting_a_narrow_operation_converts_the_wrapped_value() {
	a := u8(255)
	b := u8(1)
	sum := a + b
	assert u32(a + b) == u32(sum)
	assert u32(a + b) == 0
	assert i64(a * a) == 1
	assert int(a << 1) == 254
	assert f64(a * a) == 1.0
	x := u16(0)
	y := u16(5)
	assert i64(x - y) == 65531
	assert u64((x - y) * 2) == 65526
	c := i16(7)
	d := i16(32767)
	assert int(c * d) == 32761
	e := i8(127)
	assert int(e + 1) == -128
	assert int(-i8(-128)) == -128
	assert int(~a) == 0
}

fn test_a_narrow_operation_in_a_wider_context() {
	a := u8(255)
	b := u8(1)
	assert u32(7) + (a + b) == 7
	assert take_u32(a + b) == 0
	items := ['first', 'second']
	assert items[a + b] == 'first'
	mut wide := []u32{}
	wide << a + b
	assert wide == [u32(0)]
	assert '${a + b}' == '0'
	values := [u32(u8(200) + u8(100)), u32(200) + u32(100)]
	assert values == [u32(44), 300]
}

// An explicit cast is typed, so `u8 + int(1)` is an `int` operation and does not wrap
// like an untyped literal would.
fn test_an_explicit_cast_operand_widens_a_narrow_operation() {
	a := u8(255)
	b := i16(32767)
	sum := a + int(1)
	assert sizeof(sum) == sizeof(int)
	assert sizeof(a + int(1)) == sizeof(int)
	assert sum == 256
	assert a + (int(1)) == 256
	assert int(1) + a == 256
	assert b + int(1) == 32768
	assert a + 1 == 0
}
