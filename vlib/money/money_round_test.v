module money

fn test_round_to_currency_uses_half_even() {
	// Ties round to the even minor unit, not away from zero.
	first := from_string('0.125', usd)!
	assert first.round_to_currency().str_code() == 'USD 0.12'
	second := from_string('0.135', usd)!
	assert second.round_to_currency().str_code() == 'USD 0.14'
	third := from_string('0.145', usd)!
	assert third.round_to_currency().str_code() == 'USD 0.14'
	fourth := from_string('0.155', usd)!
	assert fourth.round_to_currency().str_code() == 'USD 0.16'
}

fn test_round_to_currency_half_even_applies_to_magnitude() {
	first := from_string('-0.125', usd)!
	assert first.round_to_currency().str_code() == 'USD -0.12'
	second := from_string('-0.135', usd)!
	assert second.round_to_currency().str_code() == 'USD -0.14'
}

fn test_round_to_currency_with_zero_decimals() {
	first := from_string('100.5', jpy)!
	assert first.round_to_currency().str_code() == 'JPY 100'
	second := from_string('101.5', jpy)!
	assert second.round_to_currency().str_code() == 'JPY 102'
}

fn test_round_to_currency_with_three_decimals() {
	first := from_string('1.2345', bhd)!
	assert first.round_to_currency().str_code() == 'BHD 1.234'
	second := from_string('1.2355', bhd)!
	assert second.round_to_currency().str_code() == 'BHD 1.236'
}

fn test_round_to_currency_keeps_short_amounts() {
	m := from_string('1.2', usd)!
	rounded := m.round_to_currency()
	assert rounded == m
	assert rounded.str_code() == 'USD 1.20'
	assert rounded.currency_code() == 'USD'
}
