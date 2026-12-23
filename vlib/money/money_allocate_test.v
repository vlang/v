module money

fn test_allocate_rejects_non_positive_parts() {
	one := from_string('1.00', usd)!
	for parts in [0, -1] {
		if _ := one.allocate(parts) {
			assert false, 'expected allocate(${parts}) to fail'
		} else {
			assert err.msg() == 'money: parts must be positive'
		}
	}
}

fn test_allocate_rounds_to_currency_before_splitting() {
	// allocate() rounds banker's style first: 10.005 -> 10.00, 10.015 -> 10.02.
	first := from_string('10.005', usd)!
	first_parts := first.allocate(2)!
	assert first_parts[0].str_code() == 'USD 5.00'
	assert first_parts[1].str_code() == 'USD 5.00'
	second := from_string('10.015', usd)!
	second_parts := second.allocate(2)!
	assert second_parts[0].str_code() == 'USD 5.01'
	assert second_parts[1].str_code() == 'USD 5.01'
}
