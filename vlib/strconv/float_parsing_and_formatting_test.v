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

fn test_around() {
	// do not pass 0
	for f in [f32(1e-12), 1e-9, 1e-6, 1e-4, 0.1, 0.2, 0.5, 1, 2, 5, 10, 1e6, 1e7, 1e9, 1e12] {
		check_around(f, 1000)
	}
}

fn check_around(fval f32, total int) {
	check(fval, total)
	check(-fval, total)
}

fn check(fval f32, total int) {
	middle_bits := math.f32_bits(fval)
	start_bits := middle_bits - u32(total / 2)
	end_bits := middle_bits + u32(total / 2)
	min, max := if start_bits < end_bits { start_bits, end_bits } else { end_bits, start_bits }
	println('> check_around ${total} f32 values around fval: ${fval:26.12f}, middle_bits for fval: ${middle_bits:12} | min: ${min:12} | max: ${max:12}')
	for ux in min .. max {
		x := math.f32_from_bits(ux)
		if math.is_nan(x) {
			continue
		}
		uy := ux - 1
		y := math.f32_from_bits(uy)
		if x == y {
			continue
		}
		sx := x.str()
		sy := y.str()
		assert sx != sy, 'math.f32_from_bits(${ux})'
	}
}
