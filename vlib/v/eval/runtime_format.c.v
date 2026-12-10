module eval

// The C backend uses snprintf for exponent/general formatting as well. Only a
// fixed verb and a bounded precision reach this bridge; never a user format.
fn runtime_format_native_float(value f64, precision int, verb u8) !string {
	if precision < 0 || precision > runtime_format_precision_limit {
		return error('v.eval: floating-point interpolation precision is out of range')
	}
	format := match verb {
		`e` { '%.*e' }
		`E` { '%.*E' }
		`g` { '%.*g' }
		`G` { '%.*G' }
		else { return error('v.eval: unsupported native floating-point interpolation format') }
	}
	mut buffer := []u8{len: runtime_format_precision_limit + 384}
	// snprintf receives only host-owned storage and an actual f64 variadic value.
	length := unsafe {
		C.snprintf(&char(buffer.data), u32(buffer.len), &char(format.str), precision, value)
	}
	if length < 0 || length >= buffer.len {
		return error('v.eval: native floating-point formatting failed')
	}
	text := buffer[..length].bytestr()
	mut exponent := text.last_index('e') or { -1 }
	if exponent < 0 { exponent = text.last_index('E') or { return text } }
	if exponent + 2 >= text.len || text[exponent + 1] !in [`+`, `-`] { return text }
	mut first_digit := exponent + 2
	for text.len - first_digit > 2 && text[first_digit] == `0` { first_digit++ }
	return text[..exponent + 2] + text[first_digit..]
}
