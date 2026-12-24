module money

import math.decimal

fn test_add_is_exact_for_decimals() {
	a := from_string('0.10', usd)!
	b := from_string('0.20', usd)!
	assert (a + b).str_code() == 'USD 0.30'
	assert a.add(b).str_code() == 'USD 0.30'
}

fn test_sub() {
	a := from_string('10.00', usd)!
	b := from_string('2.25', usd)!
	assert (a - b).str_code() == 'USD 7.75'
	assert a.sub(b).str_code() == 'USD 7.75'
	assert (b - a).str_code() == 'USD -7.75'
}

fn test_sub_from_zero_goes_negative() {
	one := from_minor_units(1, usd)!
	result := zero(usd) - one
	assert result.str_code() == 'USD -0.01'
	assert result.is_negative()
}

fn test_mul() {
	m := from_string('10.00', usd)!
	rate := decimal.from_string('1.21')!
	assert m.mul(rate).str_code() == 'USD 12.10'
	assert m.mul(decimal.zero).is_zero()
	discount := decimal.from_string('-0.5')!
	assert m.mul(discount).str_code() == 'USD -5.00'
}

fn test_div() {
	m := from_string('10.00', usd)!
	four := decimal.from_string('4')!
	assert m.div(four).str_code() == 'USD 2.50'
	three := decimal.from_string('3')!
	assert m.div(three).str_code() == 'USD 3.33'
	negative_four := decimal.from_string('-4')!
	assert m.div(negative_four).str_code() == 'USD -2.50'
}

fn test_neg() {
	positive := from_string('5.25', usd)!
	assert positive.neg().str_code() == 'USD -5.25'
	negative := from_string('-5.25', usd)!
	assert negative.neg().str_code() == 'USD 5.25'
	assert zero(usd).neg().is_zero()
}

fn test_abs() {
	negative := from_string('-5.25', usd)!
	assert negative.abs().str_code() == 'USD 5.25'
	positive := from_string('5.25', usd)!
	assert positive.abs().str_code() == 'USD 5.25'
	assert zero(usd).abs().is_zero()
}

fn test_add_currency_mismatch_panics() {
	a := from_string('1.00', usd)!
	b := from_string('1.00', eur)!
	defer {
		message := recover() or { panic('expected a currency mismatch panic') }
		assert message == 'money: currency mismatch: USD vs EUR'
	}
	_ = a.add(b)
}

fn test_sub_currency_mismatch_panics() {
	a := from_string('1.00', usd)!
	b := from_string('1.00', jpy)!
	defer {
		message := recover() or { panic('expected a currency mismatch panic') }
		assert message == 'money: currency mismatch: USD vs JPY'
	}
	_ = a.sub(b)
}

fn test_div_by_zero_panics() {
	m := from_string('1.00', usd)!
	defer {
		message := recover() or { panic('expected a division by zero panic') }
		assert message == 'math.decimal: cannot divide by zero'
	}
	_ = m.div(decimal.zero)
}
