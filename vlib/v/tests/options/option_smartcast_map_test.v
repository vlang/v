type SmartcastMapSum = int | string

fn append_opt_str(o ?string, xs []string) []string {
	if o != none {
		return xs.map(it + o)
	}
	return xs
}

fn prepend_opt_str(o ?string, xs []string) []string {
	if o != none {
		return xs.map(o + it)
	}
	return xs
}

fn replace_opt_str(o ?string, xs []string) []string {
	if o != none {
		return xs.map(o)
	}
	return xs
}

fn append_opt_str_assign(o ?string, xs []string) []string {
	if o != none {
		res := xs.map(it + o)
		return res
	}
	return xs
}

fn add_opt_int(o ?int, xs []int) []int {
	if o != none {
		return xs.map(it + o)
	}
	return xs
}

fn add_opt_int_rev(o ?int, xs []int) []int {
	if o != none {
		return xs.map(o + it)
	}
	return xs
}

fn add_opt_int_assign(o ?int, xs []int) []int {
	if o != none {
		res := xs.map(it + o)
		return res
	}
	return xs
}

fn early_return_opt_str(o ?string, xs []string) []string {
	if o == none {
		return xs
	}
	return xs.map(it + o)
}

fn lambda_opt_str(o ?string, xs []string) []string {
	if o != none {
		return xs.map(|x| x + o)
	}
	return xs
}

fn lambda_direct_opt_str(o ?string, xs []string) []string {
	if o != none {
		return xs.map(|_| o)
	}
	return xs
}

fn map_unnarrowed_opt_str(o ?string, xs []string) []?string {
	return xs.map(o)
}

fn map_if_inside_map_opt_str(o ?string, xs []string) []string {
	return xs.map(if o != none { it + o } else { it })
}

fn map_opt_sum_rev(o ?SmartcastMapSum, xs []int) []int {
	if o != none {
		if o is int {
			return xs.map(o + it)
		}
	}
	return xs
}

fn test_smartcast_option_captured_in_map_string() {
	assert append_opt_str('!', ['a', 'b']) == ['a!', 'b!']
	assert append_opt_str(none, ['a', 'b']) == ['a', 'b']
	assert prepend_opt_str('!', ['a', 'b']) == ['!a', '!b']
	assert replace_opt_str('!', ['a', 'b']) == ['!', '!']
	assert append_opt_str_assign('!', ['a', 'b']) == ['a!', 'b!']
	assert early_return_opt_str('!', ['a', 'b']) == ['a!', 'b!']
	assert early_return_opt_str(none, ['a', 'b']) == ['a', 'b']
	assert lambda_opt_str('!', ['a', 'b']) == ['a!', 'b!']
	assert lambda_direct_opt_str('!', ['a', 'b']) == ['!', '!']
}

fn test_smartcast_option_captured_in_map_int() {
	assert add_opt_int(10, [1, 2]) == [11, 12]
	assert add_opt_int(none, [1, 2]) == [1, 2]
	assert add_opt_int_rev(10, [1, 2]) == [11, 12]
	assert add_opt_int_assign(10, [1, 2]) == [11, 12]
}

fn test_smartcast_option_in_filter_all_any() {
	o := ?string('a')
	xs := ['a', 'b']
	if o != none {
		assert xs.filter(it == o) == ['a']
		assert xs.any(it == o)
		assert !xs.all(it == o)
	} else {
		assert false
	}
}

fn test_unnarrowed_option_in_map_stays_optional() {
	some := map_unnarrowed_opt_str('!', ['a', 'b'])
	assert some.len == 2
	assert some[0] or { '' } == '!'
	assert some[1] or { '' } == '!'
	empty := map_unnarrowed_opt_str(none, ['a', 'b'])
	assert empty.len == 2
	assert empty[0] == none
	assert empty[1] == none
}

fn stale_after_if_write(o ?string, xs []string, cond bool) []?string {
	mut v := o
	if v != none {
		if cond {
			v = none
		}
		r := xs.map(v)
		return r
	}
	return xs.map(v)
}

fn stale_after_else_write(o ?string, xs []string, cond bool) []?string {
	mut v := o
	if v == none {
		v = 'b'
	} else {
		if cond {
			v = none
		}
		r := xs.map(v)
		return r
	}
	return xs.map(v)
}

fn stale_after_match_write(o ?string, xs []string, n int) []?string {
	mut v := o
	if v != none {
		match n {
			1 { v = none }
			else {}
		}
		r := xs.map(v)
		return r
	}
	return xs.map(v)
}

fn stale_after_for_write(o ?string, xs []string, n int) []?string {
	mut v := o
	if v != none {
		for i := 0; i < n; i++ {
			v = none
		}
		r := xs.map(v)
		return r
	}
	return xs.map(v)
}

fn generic_opt_map[T](o ?T, xs []T) []T {
	if o != none {
		return xs.map(o)
	}
	return xs
}

fn test_smartcast_option_nested_in_map() {
	assert map_if_inside_map_opt_str('!', ['a', 'b']) == ['a!', 'b!']
	assert map_if_inside_map_opt_str(none, ['a', 'b']) == ['a', 'b']
	assert map_opt_sum_rev(10, [1, 2]) == [11, 12]
	assert map_opt_sum_rev('x', [1, 2]) == [1, 2]
	assert map_opt_sum_rev(none, [1, 2]) == [1, 2]
}

fn test_option_reassigned_in_branch_stays_optional_in_map() {
	r1 := stale_after_if_write('a', ['x'], true)
	assert r1.len == 1
	assert r1[0] == none
	r1_keep := stale_after_if_write('a', ['x'], false)
	assert r1_keep[0] or { '' } == 'a'

	r2 := stale_after_else_write('a', ['x'], true)
	assert r2.len == 1
	assert r2[0] == none
	r2_else := stale_after_else_write(none, ['x'], false)
	assert r2_else[0] or { '' } == 'b'

	r3 := stale_after_match_write('a', ['x'], 1)
	assert r3.len == 1
	assert r3[0] == none
	r3_keep := stale_after_match_write('a', ['x'], 0)
	assert r3_keep[0] or { '' } == 'a'

	r4 := stale_after_for_write('a', ['x'], 1)
	assert r4.len == 1
	assert r4[0] == none
	r4_keep := stale_after_for_write('a', ['x'], 0)
	assert r4_keep[0] or { '' } == 'a'
}

fn test_generic_smartcast_option_captured_in_map() {
	assert generic_opt_map('!', ['a', 'b']) == ['!', '!']
	assert generic_opt_map(?string(none), ['a', 'b']) == ['a', 'b']
	assert generic_opt_map(10, [1, 2]) == [10, 10]
	assert generic_opt_map(?int(none), [1, 2]) == [1, 2]
}
