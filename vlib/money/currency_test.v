module money

fn test_currency_from_code_round_trips_every_constant() {
	currencies := [usd, eur, gbp, jpy, chf, cad, aud, nzd, cny, inr, brl, sek, nok, dkk, pln, rub,
		try_, zar, mxn, sar, aed, thb, hkd, sgd, krw, isk, bhd, kwd, omr, jod]
	for c in currencies {
		found := currency_from_code(c.code)!
		assert found == c, '${c.code}'
	}
}

fn test_currency_from_code_is_case_insensitive() {
	lower := currency_from_code('usd')!
	assert lower == usd
	mixed := currency_from_code('Jpy')!
	assert mixed == jpy
}

fn test_currency_from_code_rejects_unknown_code() {
	if _ := currency_from_code('XXX') {
		assert false, 'expected an unknown currency error'
	} else {
		assert err.msg() == 'money: unknown currency code `XXX`'
	}
}
