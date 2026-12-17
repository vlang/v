// Copyright (c) 2019-2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
import json2
import math.big
import math.decimal

fn must_decimal(value string) decimal.Decimal {
	return decimal.from_string(value) or { panic(err) }
}

fn assert_parse_error(value string, expected string) {
	decimal.from_string(value) or {
		assert err.msg() == expected
		return
	}
	assert false
}

fn assert_div_error(dividend string, divisor string, precision int, expected string) {
	must_decimal(dividend).div_prec(must_decimal(divisor), precision) or {
		assert err.msg() == expected
		return
	}
	assert false
}

fn test_new_and_getters() {
	value := decimal.new(big.integer_from_string('123400') or { panic(err) }, 4)
	assert value.str() == '12.34'
	assert value.coefficient().str() == '123400'
	assert value.scale() == 4
}

fn test_from_ints() {
	assert decimal.from_int(42).str() == '42'
	assert decimal.from_i64(-99).str() == '-99'
	assert decimal.from_u64(123456789).str() == '123456789'
}

fn test_from_string_formats_without_trailing_zeroes() {
	assert must_decimal('00123.4500').str() == '123.45'
	assert must_decimal('-0.5000').str() == '-0.5'
	assert must_decimal('.25').str() == '0.25'
	assert must_decimal('5.').str() == '5'
	assert must_decimal('0.000').is_zero()
}

fn test_from_string_rejects_invalid_input() {
	assert_parse_error('', 'math.decimal: empty input')
	assert_parse_error('abc', 'math.decimal: invalid decimal value `abc`')
	assert_parse_error('1.2.3', 'math.decimal: invalid decimal value `1.2.3`')
	assert_parse_error('+-1', 'math.decimal: invalid decimal value `+-1`')
	assert_parse_error('.', 'math.decimal: invalid decimal value `.`')
}

fn test_from_string_exponent_notation() {
	cases := {
		'1e3':        '1000'
		'1.5E-2':     '0.015'
		'-12e+2':     '-1200'
		'+12E-1':     '1.2'
		'.25e1':      '2.5'
		'1.2e-2':     '0.012'
		'1.e2':       '100'
		' 1e2 ':      '100'
		'001.200e0':  '1.2'
		'1e000001':   '10'
		'1e-00001':   '0.1'
		'-0e+100':    '0'
		'+0.00e-100': '0'
	}
	for input, expected in cases {
		assert must_decimal(input).str() == expected, input
	}
	zeros := '0'.repeat(128)
	assert must_decimal('1e${zeros}').str() == '1'
	assert must_decimal('1e-${zeros}').str() == '1'
	assert must_decimal('1e+${zeros}100').str() == '1' + '0'.repeat(100)
	assert must_decimal('1e-${zeros}100').str() == '0.' + '0'.repeat(99) + '1'
	assert must_decimal('-0e-${zeros}').is_zero()
}

const malformed_exponents = ['1e', '1e+', '1e-', 'e1', '.e1', '-e1', '1e--2', '1e+-2', '1e-+2',
	'1e++2', '1e2-', '1e2+', '1e2e3', '1E2E3', '1e2.0', '1 e2', '1e 2']!

fn test_from_string_rejects_invalid_exponents() {
	for input in malformed_exponents {
		assert_parse_error(input, 'math.decimal: invalid decimal value `${input}`')
	}
}

const out_of_range_exponents = ['1e101', '1e-101', '1e+101', '1e2147483648', '1e-2147483648',
	'1e99999999999999999999', '1e-99999999999999999999', '1e00000000000000101', '1e-00000000000000101']!

fn test_from_string_rejects_exponents_out_of_range() {
	for input in out_of_range_exponents {
		assert_parse_error(input, 'math.decimal: exponent out of range `${input}`')
	}
}

fn test_add_sub_and_mul() {
	assert (must_decimal('1.23') + must_decimal('4.5')).str() == '5.73'
	assert (must_decimal('4.5') - must_decimal('1.23')).str() == '3.27'
	assert (must_decimal('12.5') * must_decimal('0.04')).str() == '0.5'
	assert (must_decimal('9999999999999999999999999999.99') + must_decimal('0.01')).str() == '10000000000000000000000000000'
}

fn test_neg_abs_and_compare() {
	assert must_decimal('-1.20').neg().str() == '1.2'
	assert must_decimal('-1.20').abs().str() == '1.2'
	assert must_decimal('1.20') == must_decimal('1.2')
	assert must_decimal('-2') < must_decimal('-1.99')
	assert must_decimal('0.009') < must_decimal('0.01')
}

fn test_div_prec_rounds_half_up() {
	assert must_decimal('1').div_prec(must_decimal('3'), 2)!.str() == '0.33'
	assert must_decimal('1').div_prec(must_decimal('6'), 2)!.str() == '0.17'
	assert must_decimal('-1').div_prec(must_decimal('6'), 2)!.str() == '-0.17'
	assert must_decimal('10').div_prec(must_decimal('4'), 2)!.str() == '2.5'
}

fn test_div_operator_uses_default_precision() {
	assert (must_decimal('1') / must_decimal('8')).str() == '0.125'
	assert (must_decimal('1') / must_decimal('3')).str() == '0.3333333333333333'
}

fn test_div_prec_errors() {
	assert_div_error('1', '0', 2, 'math.decimal: cannot divide by zero')
	assert_div_error('1', '2', -1, 'math.decimal: precision cannot be negative')
}

struct RoundingCase {
	mode     decimal.RoundingMode
	expected []string
}

fn test_round_modes_to_integer() {
	// The reference table from java.math.RoundingMode.
	inputs := ['5.5', '2.5', '1.6', '1.1', '1.0', '-1.0', '-1.1', '-1.6', '-2.5', '-5.5']
	cases := [
		RoundingCase{.up, ['6', '3', '2', '2', '1', '-1', '-2', '-2', '-3', '-6']},
		RoundingCase{.down, ['5', '2', '1', '1', '1', '-1', '-1', '-1', '-2', '-5']},
		RoundingCase{.ceiling, ['6', '3', '2', '2', '1', '-1', '-1', '-1', '-2', '-5']},
		RoundingCase{.floor, ['5', '2', '1', '1', '1', '-1', '-2', '-2', '-3', '-6']},
		RoundingCase{.half_up, ['6', '3', '2', '1', '1', '-1', '-1', '-2', '-3', '-6']},
		RoundingCase{.half_down, ['5', '2', '2', '1', '1', '-1', '-1', '-2', '-2', '-5']},
		RoundingCase{.half_even, ['6', '2', '2', '1', '1', '-1', '-1', '-2', '-2', '-6']},
	]
	for c in cases {
		for i, input in inputs {
			got := must_decimal(input).round(0, c.mode)!.str()
			assert got == c.expected[i], '${c.mode} ${input}: got ${got}'
		}
	}
}

fn test_round_to_places() {
	vat := must_decimal('19.99') * must_decimal('0.21')
	assert vat.round(2, .half_up)!.str() == '4.2'
	assert vat.round(3, .down)!.str() == '4.197'
	assert must_decimal('0.125').round(2, .half_even)!.str() == '0.12'
	assert must_decimal('0.135').round(2, .half_even)!.str() == '0.14'
	assert must_decimal('0.125').round(2, .half_up)!.str() == '0.13'
	assert must_decimal('-0.004').round(2, .half_up)!.is_zero()
	assert must_decimal('-0.001').round(2, .floor)!.str() == '-0.01'
	assert must_decimal('9.995').round(2, .half_up)!.str() == '10'
	assert must_decimal('1.5').round(3, .up)!.str() == '1.5'
}

fn test_div_with_modes() {
	one := must_decimal('1')
	assert one.div(must_decimal('6'), 2, .down)!.str() == '0.16'
	assert one.div(must_decimal('-6'), 2, .floor)!.str() == '-0.17'
	assert one.div(must_decimal('-6'), 2, .ceiling)!.str() == '-0.16'
	assert one.div(must_decimal('8'), 2, .half_even)!.str() == '0.12'
	assert must_decimal('3').div(must_decimal('8'), 2, .half_even)!.str() == '0.38'
	assert one.div(must_decimal('8'), 2, .half_down)!.str() == '0.12'
	assert must_decimal('0.1').div(must_decimal('0.08'), 1, .half_even)!.str() == '1.2'
	assert must_decimal('10').div(must_decimal('4'), 0, .half_even)!.str() == '2'
}

fn test_round_and_div_errors() {
	mut messages := []string{}
	must_decimal('1.25').round(-1, .half_up) or { messages << err.msg() }
	must_decimal('1').div(decimal.zero, 2, .half_even) or { messages << err.msg() }
	must_decimal('1').div(must_decimal('3'), -1, .floor) or { messages << err.msg() }
	assert messages == ['math.decimal: precision cannot be negative',
		'math.decimal: cannot divide by zero', 'math.decimal: precision cannot be negative']
}

fn test_stored_scale_and_normalization() {
	for row in [['00123.4500', '1234500', '4', '123.45'], ['-0.5000', '-5000', '4', '-0.5'],
		['0.000', '0', '3', '0'], ['1.50e1', '150', '1', '15'], ['1.50e-1', '150', '3', '0.15'],
		['5.', '5', '0', '5'], ['+0.00e-100', '0', '102', '0']] {
		value := must_decimal(row[0])
		assert value.coefficient().str() == row[1], row[0]
		assert value.scale() == row[2].int(), row[0]
		assert value.str() == row[3], row[0]
		normalized := value.normalize()
		assert normalized == value
		assert normalized.str() == value.str()
	}
	assert must_decimal('5.00').normalize().scale() == 0
	assert must_decimal('-1.2500').normalize().scale() == 2
	assert must_decimal('0.000').normalize().scale() == 0
}

fn test_arithmetic_keeps_internal_scale() {
	a := must_decimal('1.50')
	b := must_decimal('2.5')
	sum := a + b
	assert sum.coefficient().str() == '400'
	assert sum.scale() == 2
	assert sum.str() == '4'
	difference := a - must_decimal('1.5')
	assert difference.is_zero()
	assert difference.scale() == 2
	assert difference.str() == '0'
	product := a * must_decimal('2.0')
	assert product.coefficient().str() == '3000'
	assert product.scale() == 3
	assert product.str() == '3'
	assert must_decimal('-1.20').abs().scale() == 2
	assert must_decimal('-1.20').neg().scale() == 2
	padded := a.round(3, .up)!
	assert padded.coefficient().str() == '1500'
	assert padded.scale() == 3
	assert padded.str() == '1.5'
	quotient := must_decimal('7').div(must_decimal('2'), 2, .half_up)!
	assert quotient.coefficient().str() == '350'
	assert quotient.scale() == 2
	assert quotient.str() == '3.5'
}

fn test_comparison_ignores_stored_scale() {
	assert must_decimal('5.0') == must_decimal('5.00')
	assert must_decimal('0') == must_decimal('0.000')
	assert must_decimal('-1.10') == must_decimal('-1.1')
	assert must_decimal('1.10') != must_decimal('1.101')
	assert !(must_decimal('5.0') < must_decimal('5.00'))
	assert must_decimal('5.0') <= must_decimal('5.00')
	assert must_decimal('-1.100') < must_decimal('-1.09')
}

fn test_str_fixed_rounds_half_up_and_pads() {
	for row in [['5.00', '2', '5.00'], ['5', '0', '5'], ['1.5', '3', '1.500'], ['1.234', '2', '1.23'],
		['1.235', '2', '1.24'], ['-1.235', '2', '-1.24'], ['9.995', '2', '10.00'],
		['-9.995', '2', '-10.00'], ['-0.004', '2', '0.00'], ['-0.005', '2', '-0.01'],
		['0.000', '4', '0.0000'], ['2.5', '0', '3'], ['-2.5', '0', '-3'],
		['0.0000001', '8', '0.00000010']] {
		value := must_decimal(row[0])
		original_scale := value.scale()
		assert value.str_fixed(row[1].int())! == row[2], row[0]
		assert value.scale() == original_scale
	}
	must_decimal('1.2').str_fixed(-1) or {
		assert err.msg() == 'math.decimal: precision cannot be negative'
		return
	}
	assert false
}

const division_precision_inputs = ['0.000000000000000000012', '-0.000000000000000000012',
	'1.000000000000000012']!
const scaled_divisors = ['1', '1.0', '1.00']!

fn test_division_precision_is_independent_of_operand_scale() {
	for input in division_precision_inputs {
		value := must_decimal(input)
		for divisor in scaled_divisors {
			result := value / must_decimal(divisor)
			assert result == value.div_prec(decimal.from_int(1), decimal.default_division_precision)!
			assert result.scale() == decimal.default_division_precision
			assert value.div_prec(must_decimal(divisor), 21)! == value
		}
	}
	assert (must_decimal('0.000000000000000000012') / decimal.from_int(1)).str() == '0'
	assert (must_decimal('10.00') / must_decimal('4')).str() == '2.5'
	assert (must_decimal('2') / must_decimal('-3')).str() == '-0.6666666666666667'
}

fn minor_units_error(value string, precision int) string {
	must_decimal(value).to_minor_units(precision) or { return err.msg() }
	return 'no error'
}

fn test_from_minor_units() {
	assert decimal.from_minor_units(1999, 2)!.str() == '19.99'
	assert decimal.from_minor_units(-5, 3)!.str() == '-0.005'
	assert decimal.from_minor_units(100, 2)!.str() == '1'
	assert decimal.from_minor_units(100, 2)!.scale() == 2
	assert decimal.from_minor_units(0, 2)!.is_zero()
	assert decimal.from_minor_units(min_i64, 0)!.str() == '-9223372036854775808'
	decimal.from_minor_units(1, -1) or {
		assert err.msg() == 'math.decimal: precision cannot be negative'
		return
	}
	assert false
}

fn test_to_minor_units() {
	assert must_decimal('19.99').to_minor_units(2)! == 1999
	assert must_decimal('19.9').to_minor_units(2)! == 1990
	assert must_decimal('5').to_minor_units(2)! == 500
	assert must_decimal('-0.01').to_minor_units(2)! == -1
	assert must_decimal('0').to_minor_units(30)! == 0
	assert must_decimal('1').to_minor_units(18)! == 1_000_000_000_000_000_000
	assert must_decimal('0.1').to_minor_units(19)! == 1_000_000_000_000_000_000
	assert must_decimal('5.000').to_minor_units(2)! == 500
	assert must_decimal('19.990').to_minor_units(2)! == 1999
	assert must_decimal('0.000').to_minor_units(0)! == 0
}

fn test_to_minor_units_i64_bounds() {
	assert must_decimal('9223372036854775807').to_minor_units(0)! == max_i64
	assert must_decimal('92233720368547758.07').to_minor_units(2)! == max_i64
	assert must_decimal('-9223372036854775808').to_minor_units(0)! == min_i64
	assert minor_units_error('9223372036854775808', 0) == 'math.decimal: value does not fit in i64'
	assert minor_units_error('-9223372036854775809', 0) == 'math.decimal: value does not fit in i64'
	assert minor_units_error('100000000000000000000', 0) == 'math.decimal: value does not fit in i64'
	assert minor_units_error('1', 19) == 'math.decimal: value does not fit in i64'
	assert minor_units_error('-1', 1000000) == 'math.decimal: value does not fit in i64'
}

fn test_to_minor_units_rejects_inexact_and_negative_precision() {
	assert minor_units_error('19.999', 2) == 'math.decimal: value has more than 2 decimal places'
	assert minor_units_error('0.5', 0) == 'math.decimal: value has more than 0 decimal places'
	assert minor_units_error('1', -1) == 'math.decimal: precision cannot be negative'
}

const minor_unit_amounts = [i64(0), 1, -1, 1999, -123456789, max_i64, min_i64]!
const minor_unit_precisions = [0, 2, 6]!

fn test_minor_units_round_trip() {
	for units in minor_unit_amounts {
		for precision in minor_unit_precisions {
			assert decimal.from_minor_units(units, precision)!.to_minor_units(precision)! == units
		}
	}
}

fn test_rem_takes_sign_of_dividend() {
	assert must_decimal('7').rem(must_decimal('3'))!.str() == '1'
	assert must_decimal('-7').rem(must_decimal('3'))!.str() == '-1'
	assert must_decimal('7').rem(must_decimal('-3'))!.str() == '1'
	assert must_decimal('-7').rem(must_decimal('-3'))!.str() == '-1'
	// The same signs as `%` on V integers.
	assert -7 % 3 == -1 && 7 % -3 == 1
}

fn test_rem_with_fractions() {
	assert must_decimal('5.5').rem(must_decimal('2'))!.str() == '1.5'
	assert must_decimal('-7.5').rem(must_decimal('2'))!.str() == '-1.5'
	assert must_decimal('1').rem(must_decimal('0.3'))!.str() == '0.1'
	assert must_decimal('-0.75').rem(must_decimal('0.5'))!.str() == '-0.25'
	assert must_decimal('6').rem(must_decimal('3'))!.is_zero()
	assert must_decimal('0.2').rem(must_decimal('5'))!.str() == '0.2'
	must_decimal('1').rem(decimal.zero) or {
		assert err.msg() == 'math.decimal: cannot divide by zero'
		return
	}
	assert false
}

// Each row holds a dividend and a divisor, then the quotient and remainder of
// the truncated, floored and Euclidean conventions.
const division_conventions = [
	['-7.5', '2', '-3', '-1.5', '-4', '0.5', '-4', '0.5'],
	['7.5', '-2', '-3', '1.5', '-4', '-0.5', '-3', '1.5'],
	['-7.5', '-2', '3', '-1.5', '3', '-1.5', '4', '0.5'],
	['7.5', '2', '3', '1.5', '3', '1.5', '3', '1.5'],
	['-6', '3', '-2', '0', '-2', '0', '-2', '0'],
	['6', '-3', '-2', '0', '-2', '0', '-2', '0'],
	['-1', '0.3', '-3', '-0.1', '-4', '0.2', '-4', '0.2'],
	['0.2', '-5', '0', '0.2', '-1', '-4.8', '0', '0.2'],
	['0', '-5', '0', '0', '0', '0', '0', '0'],
]

fn test_division_conventions() {
	for row in division_conventions {
		a := must_decimal(row[0])
		b := must_decimal(row[1])
		results := [
			[a.div(b, 0, .down)!, a.rem(b)!],
			[a.floor_div(b)!, a.floor_mod(b)!],
			[a.div_euclid(b)!, a.mod_euclid(b)!],
		]
		for i, result in results {
			assert result[0].str() == row[2 + 2 * i], '${row} quotient ${i}'
			assert result[1].str() == row[3 + 2 * i], '${row} remainder ${i}'
			assert result[0] * b + result[1] == a, '${row} identity ${i}'
		}
	}
}

fn test_floor_and_euclid_reject_zero_divisor() {
	one := must_decimal('1')
	mut errors := []string{}
	one.floor_div(decimal.zero) or { errors << err.msg() }
	one.floor_mod(decimal.zero) or { errors << err.msg() }
	one.div_euclid(decimal.zero) or { errors << err.msg() }
	one.mod_euclid(decimal.zero) or { errors << err.msg() }
	assert errors == ['math.decimal: cannot divide by zero'].repeat(4)
}

fn test_sign() {
	assert must_decimal('-0.5').sign() == -1
	assert must_decimal('0.000').sign() == 0
	assert must_decimal('3').sign() == 1
}

fn test_min_and_max() {
	a := must_decimal('1.5')
	b := must_decimal('-2')
	assert decimal.min(a, b).str() == '-2'
	assert decimal.max(a, b).str() == '1.5'
	assert decimal.min(b, a).str() == '-2'
	assert decimal.max(b, a).str() == '1.5'
	assert decimal.min(must_decimal('1.10'), must_decimal('1.1')).str() == '1.1'
	assert decimal.min(must_decimal('1.10'), must_decimal('1.1')).scale() == 2
	assert decimal.max(must_decimal('1.1'), must_decimal('1.10')).scale() == 1
}

struct Invoice {
	total decimal.Decimal
	tax   ?decimal.Decimal
	lines []decimal.Decimal
}

struct Ledger {
	balances map[string]decimal.Decimal
}

type StringOrDecimal = string | decimal.Decimal
type DecimalOrString = decimal.Decimal | string

fn d(s string) decimal.Decimal {
	return decimal.from_string(s) or { panic(err) }
}

fn test_to_json_keeps_scale() {
	assert decimal.zero.to_json() == '0'
	assert d('10.50').to_json() == '10.50'
	assert d('-0.001').to_json() == '-0.001'
	assert d('-0.00').to_json() == '0.00'
	assert d('1.5e2').to_json() == '150'
	assert d('12345678901234567890.123456789').to_json() == '12345678901234567890.123456789'
}

fn test_from_json_number_and_string() {
	mut a := decimal.zero
	a.from_json_number('-12.340') or { panic(err) }
	assert a.coefficient().str() == '-12340'
	assert a.scale() == 3
	a.from_json_number('1.5e-2') or { panic(err) }
	assert a == d('0.015')
	assert a.scale() == 3
	mut b := decimal.zero
	b.from_json_string('19.99') or { panic(err) }
	assert b == d('19.99')
	assert b.scale() == 2
	b.from_json_string('-1.25E+1') or { panic(err) }
	assert b == d('-12.5')
}

const invalid_json_numbers = ['', 'abc', ' 10.50', '10.50 ', '+1', '.5', '5.', '007', '-', '1e',
	'1e+', '0x10', '1_000', 'NaN', 'Infinity']!

fn test_from_json_string_requires_json_number_syntax() {
	for raw in invalid_json_numbers {
		mut v := decimal.zero
		v.from_json_string(raw) or {
			assert err.msg() == 'math.decimal: invalid JSON number `${raw}`'
			continue
		}
		assert false, 'from_json_string(`${raw}`) should have failed'
	}
}

fn test_json2_round_trip() {
	src := '{"total":10.50,"tax":0.84,"lines":[1,2.25,7.250]}'
	invoice := json2.decode[Invoice](src)!
	assert invoice.total.scale() == 2
	assert invoice.tax or { panic('tax should be set') } == d('0.84')
	assert invoice.lines.map(it.scale()) == [0, 2, 3]
	assert json2.encode(invoice) == src
}

fn test_json2_decodes_strings_null_and_missing_values() {
	invoice := json2.decode[Invoice]('{"total":"10.50","tax":null,"lines":["0.1","2e1"]}')!
	assert invoice.total == d('10.50')
	assert invoice.total.scale() == 2
	assert invoice.tax == none
	assert invoice.lines == [d('0.1'), d('20')]
	missing := json2.decode[Invoice]('{"lines":[]}')!
	assert missing.total.is_zero()
	assert missing.tax == none
	// Outside strict mode a `null` field decodes to zero, like an integer field.
	assert json2.decode[Invoice]('{"total":null,"lines":[]}')!.total.is_zero()
}

fn test_json2_root_and_map_values() {
	assert json2.decode[decimal.Decimal]('-3.10')!.to_json() == '-3.10'
	assert json2.decode[decimal.Decimal]('"0.007"')!.scale() == 3
	ledger := json2.decode[Ledger]('{"balances":{"bank":"-5.5","cash":100.00}}')!
	assert ledger.balances['cash'] or { panic('cash') }.scale() == 2
	assert ledger.balances['bank'] or { panic('bank') } == d('-5.5')
	assert json2.encode(ledger) == '{"balances":{"bank":-5.5,"cash":100.00}}'
}

fn test_json2_rejects_invalid_values() {
	cases := {
		'{"total":"abc","lines":[]}': 'invalid JSON number `abc`'
		'{"total":"","lines":[]}':    'invalid JSON number ``'
		'{"total":" 1","lines":[]}':  'invalid JSON number ` 1`'
		'{"total":1e101,"lines":[]}': 'exponent out of range `1e101`'
		// json2 words these errors itself; only the failure is checked.
		'{"total":true,"lines":[]}':  ''
		'{"total":[1],"lines":[]}':   ''
	}
	for src, message in cases {
		json2.decode[Invoice](src) or {
			assert err.msg().contains(message), '`${src}`: ${err.msg()}'
			continue
		}
		assert false, 'decoding `${src}` should have failed'
	}
}

const nonfinite_invoices = ['{total: Infinity, lines: []}', '{total: -Infinity, lines: []}',
	'{total: NaN, lines: []}']!
const invalid_hex_numbers = ['0x', '-0x', '0x-1', '0x+1', '0xg', '0x1.5']!

fn test_json2_decodes_json5_numbers() {
	cases := {
		'{total: 0x1F, lines: []}':                               '31'
		'{total: -0X1f, lines: []}':                              '-31'
		'{total: +0x0, lines: []}':                               '0'
		'{total: .5, lines: []}':                                 '0.5'
		'{total: 5., lines: []}':                                 '5'
		'{total: +1.50, lines: []}':                              '1.50'
		"{total: '1.25', lines: []}":                             '1.25'
		// 2^124, beyond 64 bits
		'{total: 0x10000000000000000000000000000000, lines: []}': '21267647932558653966460912964485513216'
	}
	for src, expected in cases {
		invoice := json2.decode_json5[Invoice](src) or {
			assert false, '`${src}`: ${err.msg()}'
			continue
		}
		assert invoice.total.to_json() == expected, src
	}
	for src in nonfinite_invoices {
		json2.decode_json5[Invoice](src) or { continue }
		assert false, 'decoding `${src}` should have failed'
	}
	for raw in invalid_hex_numbers {
		mut v := decimal.zero
		v.from_json_number(raw) or {
			assert err.msg() == 'math.decimal: invalid decimal value `${raw}`'
			continue
		}
		assert false, 'from_json_number(`${raw}`) should have failed'
	}
}

fn test_json2_sum_types_with_a_string_variant() {
	// json2 gives a JSON string to the first of `string` and `decimal.Decimal` declared.
	text := json2.decode[StringOrDecimal]('"x"')!
	assert text as string == 'x'
	numeric_text := json2.decode[StringOrDecimal]('"1.5"')!
	assert numeric_text as string == '1.5'
	number := json2.decode[StringOrDecimal]('1.50')!
	assert (number as decimal.Decimal).to_json() == '1.50'
	quoted := json2.decode[DecimalOrString]('"1.5"')!
	assert quoted as decimal.Decimal == d('1.5')
	json2.decode[DecimalOrString]('"x"') or {
		assert err.msg().contains('invalid JSON number `x`'), err.msg()
		return
	}
	assert false, 'a non-numeric string should not decode into `decimal.Decimal | string`'
}
