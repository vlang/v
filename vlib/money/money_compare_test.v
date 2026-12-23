module money

fn test_cmp_orders_amounts() {
	one := from_string('1.00', usd)!
	two := from_string('2.00', usd)!
	assert one.cmp(two) == -1
	assert two.cmp(one) == 1
	same := from_string('1.0', usd)!
	assert one.cmp(same) == 0
}

fn test_equal_compares_amount_and_currency() {
	a := from_string('5.0', usd)!
	same_value := from_string('5.00', usd)!
	assert a.equal(same_value)
	other_value := from_string('5.01', usd)!
	assert !a.equal(other_value)
	other_currency := from_string('5.00', eur)!
	assert !a.equal(other_currency)
}

fn test_sign_predicates() {
	positive := from_string('0.01', usd)!
	assert positive.is_positive()
	assert !positive.is_negative()
	assert !positive.is_zero()
	negative := from_string('-0.01', usd)!
	assert negative.is_negative()
	assert !negative.is_positive()
	assert !negative.is_zero()
	zero_amount := from_string('0.00', usd)!
	assert zero_amount.is_zero()
	assert !zero_amount.is_positive()
	assert !zero_amount.is_negative()
	assert zero(usd).is_zero()
}

fn test_comparison_operators() {
	a := from_string('1.00', usd)!
	b := from_string('2.00', usd)!
	assert a < b
	assert !(b < a)
	same := from_string('1.0', usd)!
	assert a == same
	assert !(a == b)
}

fn test_cmp_currency_mismatch_panics() {
	a := from_string('1.00', usd)!
	b := from_string('1.00', gbp)!
	defer {
		message := recover() or { panic('expected a currency mismatch panic') }
		assert message == 'money: currency mismatch: USD vs GBP'
	}
	_ = a.cmp(b)
}
