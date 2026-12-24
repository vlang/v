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

struct OptFixedField {
	f ?[3]u8
}

const opt_fixed_const = OptFixedField{
	f: [u8(4), 5, 6]!
}

fn opt_fixed_field_eq(opt OptFixedField) bool {
	if opt.f != none {
		return opt.f == [u8(2), 2, 2]!
	}
	return false
}

fn test_const_optional_fixed_array_field_keeps_payload() {
	if v := opt_fixed_const.f {
		assert v == [u8(4), 5, 6]!
	} else {
		assert false
	}
}

fn test_smartcast_optional_fixed_array_field_compares_payload() {
	assert opt_fixed_field_eq(OptFixedField{ f: [u8(2), 2, 2]! })
}
