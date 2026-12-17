// Constants of types narrower than `int` keep their wrapped value in comparisons
// and arithmetic, not the `int` value that C computes for the expression.
const u16_wrapped = u16(1) - u16(3)
const i16_wrapped = i16(32767) + i16(1)
const i8_wrapped = i8(127) * i8(127)
const i8_shifted = i8(7) << 5
const u8_wrapped = u8(250) + u8(10)

fn test_narrow_integer_constants_compare_with_their_wrapped_value() {
	assert u16_wrapped == 65534
	assert u16_wrapped == u16(65534)
	assert i16_wrapped == -32768
	assert i8_wrapped == 1
	assert i8_shifted == -32
	assert u8_wrapped == 4
	runtime := u16(1)
	assert u16_wrapped == runtime - u16(3)
	assert u16_wrapped > u16(60000)
	assert i16_wrapped < 0
}

fn test_narrow_integer_constants_in_expressions() {
	assert u16_wrapped / 2 == 32767
	assert i8_shifted + 1 == -31
	values := [u16_wrapped, 1]
	assert values[0] == 65534
	assert '${u16_wrapped} ${i16_wrapped} ${i8_wrapped} ${i8_shifted}' == '65534 -32768 1 -32'
}
