module money

fn test_str_uses_currency_symbol_and_decimals() {
	usd_amount := from_string('19.99', usd)!
	assert usd_amount.str() == '$19.99'
	eur_amount := from_string('19.99', eur)!
	assert eur_amount.str() == '€19.99'
	gbp_amount := from_string('19.99', gbp)!
	assert gbp_amount.str() == '£19.99'
	jpy_amount := from_string('1500', jpy)!
	assert jpy_amount.str() == '¥1500'
}

fn test_str_code_uses_iso_code_and_currency_decimals() {
	usd_amount := from_string('19.99', usd)!
	assert usd_amount.str_code() == 'USD 19.99'
	jpy_amount := from_string('1500', jpy)!
	assert jpy_amount.str_code() == 'JPY 1500'
	bhd_amount := from_minor_units(1234, bhd)!
	assert bhd_amount.str_code() == 'BHD 1.234'
}

fn test_str_of_custom_currency_with_four_decimals() {
	au := Currency{ code: 'XAU', decimals: 4, symbol: 'Au' }
	gold := from_string('1.2345', au)!
	assert gold.str() == 'Au1.2345'
	assert gold.str_code() == 'XAU 1.2345'
}

fn test_str_formats_zero_in_each_currency() {
	assert zero(usd).str() == '$0.00'
	assert zero(usd).str_code() == 'USD 0.00'
	assert zero(jpy).str() == '¥0'
	assert zero(bhd).str_code() == 'BHD 0.000'
}

fn test_str_formats_negative_amounts() {
	// str() prefixes the symbol, so the sign ends up after it.
	negative := from_string('-19.99', usd)!
	assert negative.str() == '$-19.99'
	assert negative.str_code() == 'USD -19.99'
	negative_jpy := from_string('-1500', jpy)!
	assert negative_jpy.str() == '¥-1500'
}

fn test_str_rounds_half_up_for_display() {
	// str() renders at the currency's precision, rounding half up, while
	// round_to_currency() uses banker's rounding.
	above_half := from_string('19.999', usd)!
	assert above_half.str() == '$20.00'
	tie := from_string('1.005', usd)!
	assert tie.str() == '$1.01'
	negative_tie := from_string('-1.005', usd)!
	assert negative_tie.str() == '$-1.01'
	jpy_tie := from_string('100.5', jpy)!
	assert jpy_tie.str() == '¥101'
}

fn test_str_falls_back_for_negative_decimals() {
	// A malformed currency with negative decimals cannot be rendered fixed,
	// so str() and str_code() fall back to the plain decimal representation.
	broken := Currency{ code: 'BAD', decimals: -1, symbol: 'B' }
	m := from_string('1.5', broken)!
	assert m.str() == 'B1.5'
	assert m.str_code() == 'BAD 1.5'
}
