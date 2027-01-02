struct OptionIErrorPoint {
	x int
}

type OptionIErrorAlias = IError

type OptionIErrorSum = int | IError

fn test_valid_option_ierror_casts() {
	err := error('ok')
	opt_err := ?IError(err)
	assert (opt_err or { panic('missing error') }).msg() == 'ok'
	opt_alias := ?OptionIErrorAlias(err)
	assert (opt_alias or { panic('missing alias error') }).msg() == 'ok'
	assert ?IError(none) == none
	opt_sum := ?OptionIErrorSum(err)
	assert opt_sum != none
	opt_point := ?OptionIErrorPoint(OptionIErrorPoint{
		x: 7
	})
	assert (opt_point or { panic('missing point') }).x == 7
}
