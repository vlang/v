module money

import math.decimal

fn test_from_string_keeps_amount_and_currency() {
	m := from_string('1234.56', usd)!
	assert m.str_code() == 'USD 1234.56'
	assert m.currency_code() == 'USD'
}

fn test_from_string_accepts_sign_and_exponent() {
	positive := from_string('+5.25', usd)!
	assert positive.str_code() == 'USD 5.25'
	negative := from_string('-5.25', usd)!
	assert negative.str_code() == 'USD -5.25'
	exponent := from_string('1.50e1', usd)!
	assert exponent.str_code() == 'USD 15.00'
}

fn test_from_string_rejects_invalid_input() {
	for input in ['abc', '1.2.3', '12x', '1e'] {
		if _ := from_string(input, usd) {
			assert false, 'expected from_string(`${input}`) to fail'
		} else {
			assert err.msg().contains('invalid decimal value'), '${input}: ${err.msg()}'
		}
	}
}

fn test_from_string_rejects_empty_input() {
	if _ := from_string('   ', usd) {
		assert false, 'expected from_string to fail for blank input'
	} else {
		assert err.msg() == 'math.decimal: empty input'
	}
}

fn test_from_minor_units_scales_by_currency_decimals() {
	usd_amount := from_minor_units(1999, usd)!
	assert usd_amount.str_code() == 'USD 19.99'
	jpy_amount := from_minor_units(1500, jpy)!
	assert jpy_amount.str_code() == 'JPY 1500'
	bhd_amount := from_minor_units(1234, bhd)!
	assert bhd_amount.str_code() == 'BHD 1.234'
	negative := from_minor_units(-1999, usd)!
	assert negative.str_code() == 'USD -19.99'
}

fn test_from_minor_units_round_trips_through_minor_units() {
	for units in [i64(0), 1, -1, 99, 100, -100, 123456789] {
		m := from_minor_units(units, usd)!
		assert m.minor_units()! == units, '${units}'
	}
}

fn test_from_minor_units_rejects_negative_decimals() {
	invalid := Currency{ code: 'NEG', decimals: -1, symbol: 'N' }
	if _ := from_minor_units(1, invalid) {
		assert false, 'expected an error for negative decimals'
	} else {
		assert err.msg() == 'math.decimal: precision cannot be negative'
	}
}

fn test_from_decimal_wraps_decimal_amount() {
	d := decimal.from_string('12.34')!
	m := from_decimal(d, eur)
	assert m.str_code() == 'EUR 12.34'
	assert m.currency_code() == 'EUR'
}

fn test_minor_units_follows_currency_decimals() {
	usd_amount := from_string('19.99', usd)!
	assert usd_amount.minor_units()! == 1999
	jpy_amount := from_string('1500', jpy)!
	assert jpy_amount.minor_units()! == 1500
	bhd_amount := from_string('1.234', bhd)!
	assert bhd_amount.minor_units()! == 1234
	negative := from_string('-19.99', usd)!
	assert negative.minor_units()! == -1999
	trailing_zero := from_string('5.0', usd)!
	assert trailing_zero.minor_units()! == 500
}

fn test_minor_units_rejects_extra_precision() {
	m := from_string('1.999', usd)!
	if _ := m.minor_units() {
		assert false, 'expected an error for three decimals in USD'
	} else {
		assert err.msg() == 'math.decimal: value has more than 2 decimal places'
	}
}
