struct OptMutAbc {
	a int
}

fn set_opt_mut_abc(mut baz ?OptMutAbc) {
	baz = OptMutAbc{
		a: 3
	}
}

fn clear_opt_mut_value[T](mut out ?T) {
	out = none
}

fn opt_pair(ok bool) (?int, ?string) {
	if ok {
		return 7, 'seven'
	}
	return none, none
}

fn test_assign_value_to_mut_option_param() {
	mut a := ?OptMutAbc{
		a: 2
	}
	set_opt_mut_abc(mut a)
	assert a?.a == 3
}

fn test_assign_none_to_generic_mut_option_param() {
	mut b := ?int(3)
	clear_opt_mut_value(mut b)
	assert b == none
}

fn test_multi_return_wraps_option_elements() {
	x, y := opt_pair(true)
	assert x? == 7
	assert y? == 'seven'
	n, s := opt_pair(false)
	assert n == none
	assert s == none
}
