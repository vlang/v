import math

fn test_round_sig() {
	// values from the documented example and the never-run fn_test_round_sig
	assert math.round_sig(4.3239437319748394, 0) == 4.3239437319748394
	assert math.round_sig(4.3239437319748394, 1) == 4.0
	assert math.round_sig(4.3239437319748394, 2) == 4.3
	assert math.round_sig(4.3239437319748394, 3) == 4.32
	assert math.round_sig(4.3239437319748394, 6) == 4.32394
	assert math.round_sig(4.3239437319748394, 12) == 4.32394373197
	// precision outside 1..16 leaves the value unchanged
	assert math.round_sig(4.3239437319748394, -1) == 4.3239437319748394
	assert math.round_sig(4.3239437319748394, 17) == 4.3239437319748394
	assert math.round_sig(0.0, 3) == 0.0
	assert math.round_sig(123.456, 1) == 100.0
}

fn test_round_sig_significant_digits() {
	// rounds to significant digits, not decimal places
	assert math.round_sig(1234.5678, 3) == 1230.0
	assert math.round_sig(0.001234, 2) == 0.0012
	assert math.round_sig(-1234.5678, 3) == -1230.0
	assert math.round_sig(-0.001234, 2) == -0.0012
	assert math.round_sig(9.87654321, 4) == 9.877
	// extreme magnitudes must not overflow or underflow the scaling
	assert math.round_sig(math.max_f64, 16) == math.max_f64
	assert math.round_sig(1e-300, 16) == 1e-300
}

fn test_log_factorial_large() {
	// beyond the lookup table log_factorial uses its asymptotic expansion
	mut expected := f64(0)
	for i in 1 .. 1001 {
		expected += math.log(f64(i))
	}
	assert math.abs(math.log_factorial(1000) - expected) < 1e-9
	// negative arguments clamp to -max_f64
	assert math.log_factorial(-1) == -math.max_f64
}

fn test_wrapping_str() {
	assert math.wrapping[u8](200).str() == '200'
	assert math.wrapping[u16](max_u16).str() == '65535'
	assert math.wrapping[u32](max_u32).str() == '4294967295'
	assert math.wrapping[u64](max_u64).str() == '18446744073709551615'
	assert math.wrapping[i8](min_i8).str() == '-128'
	assert math.wrapping[i16](min_i16).str() == '-32768'
	assert math.wrapping[i32](min_i32).str() == '-2147483648'
	assert math.wrapping[i64](min_i64).str() == '-9223372036854775808'
	assert math.wrapping[int](-7).str() == '-7'
}

fn test_saturating_str() {
	assert math.saturating[u8](max_u8).str() == '255'
	assert math.saturating[u16](max_u16).str() == '65535'
	assert math.saturating[u32](max_u32).str() == '4294967295'
	assert math.saturating[u64](max_u64).str() == '18446744073709551615'
	assert math.saturating[i8](min_i8).str() == '-128'
	assert math.saturating[i16](min_i16).str() == '-32768'
	assert math.saturating[i32](min_i32).str() == '-2147483648'
	assert math.saturating[i64](min_i64).str() == '-9223372036854775808'
	assert math.saturating[int](-7).str() == '-7'
}
