import strconv
import math

fn test_atof_quick_parses_signed_decimals() {
	assert strconv.atof_quick('1.5') == 1.5
	assert strconv.atof_quick('-1.5') == -1.5
	assert strconv.atof_quick('+2.25') == 2.25
	assert strconv.atof_quick('.5') == 0.5
}

fn test_atof_quick_skips_leading_spaces() {
	assert strconv.atof_quick('  3.5') == 3.5
}

fn test_atof_quick_parses_zero() {
	assert strconv.atof_quick('0') == 0.0
	assert strconv.atof_quick('-0') == -0.0
}

fn test_atof_quick_parses_exponents() {
	assert strconv.atof_quick('1e3') == 1000.0
	assert strconv.atof_quick('1E3') == 1000.0
	assert strconv.atof_quick('1.5e-2') == 0.015
}

fn test_atof_quick_parses_signed_infinity() {
	assert strconv.atof_quick('inf') == math.inf(1)
	assert strconv.atof_quick('-inf') == math.inf(-1)
}

fn test_atof_quick_ignores_trailing_garbage() {
	// documented limitation: parsing stops at the first unexpected byte
	assert strconv.atof_quick('42abc') == 42.0
}

fn test_l_parse_rejects_words_beginning_with_i() {
	for input in ['invalid', 'indigo', 'info', 'infinity'] {
		assert strconv.fxx_to_str_l_parse(input) == 'Float conversion error!!'
		assert strconv.fxx_to_str_l_parse_with_dot(input) == 'Float conversion error!!'
	}
}

fn test_ftoa_long_64_uses_long_decimal_notation() {
	assert strconv.ftoa_long_64(34.2) == '34.2'
	assert strconv.ftoa_long_64(0.0) == '0.0'
	assert strconv.ftoa_long_64(-12.5) == '-12.5'
	assert strconv.ftoa_long_64(123.1234567891011121) == '123.12345678910111'
}
