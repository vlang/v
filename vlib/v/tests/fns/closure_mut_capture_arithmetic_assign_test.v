fn test_mut_capture_arithmetic_assignment_writes_through() {
	mut plus_src := 100
	plus := fn [mut plus_src] () i64 {
		plus_src = plus_src + 1
		return plus_src
	}
	assert plus() == 101
	assert plus() == 102
	assert plus() == 103

	mut sub_src := 100
	sub := fn [mut sub_src] () i64 {
		sub_src = sub_src - 1
		return sub_src
	}
	assert sub() == 99
	assert sub() == 98
	assert sub() == 97

	mut mul_src := 100
	mul := fn [mut mul_src] () i64 {
		mul_src = mul_src * 2
		return mul_src
	}
	assert mul() == 200
	assert mul() == 400
	assert mul() == 800

	mut div_src := 100
	div := fn [mut div_src] () i64 {
		div_src = div_src / 2
		return div_src
	}
	assert div() == 50
	assert div() == 25
	assert div() == 12

	mut neg_src := 100
	neg := fn [mut neg_src] () i64 {
		neg_src = -neg_src
		return neg_src
	}
	assert neg() == -100
	assert neg() == 100
	assert neg() == -100

	mut not_src := 100
	bit_not := fn [mut not_src] () i64 {
		not_src = ~not_src
		return not_src
	}
	assert bit_not() == -101
	assert bit_not() == 100
	assert bit_not() == -101
}

fn test_mut_capture_arithmetic_assignment_with_other_operands() {
	mut param_src := 100
	with_param := fn [mut param_src] (n i64) i64 {
		param_src = param_src + n
		return param_src
	}
	assert with_param(1) == 101
	assert with_param(1) == 102

	mut local_src := 100
	with_local := fn [mut local_src] () i64 {
		n := i64(1)
		local_src = local_src + n
		return local_src
	}
	assert with_local() == 101
	assert with_local() == 102

	mut capture_src := 100
	other := i64(1)
	with_capture := fn [mut capture_src, other] () i64 {
		capture_src = capture_src + other
		return capture_src
	}
	assert with_capture() == 101
	assert with_capture() == 102

	mut self_src := 100
	with_self := fn [mut self_src] () i64 {
		self_src = self_src + self_src
		return self_src
	}
	assert with_self() == 200
	assert with_self() == 400
}

fn make_counter() fn () i64 {
	mut count := 0
	return fn [mut count] () i64 {
		count = count + 2
		return count
	}
}

fn test_mut_capture_arithmetic_assignment_survives_return() {
	counter := make_counter()
	assert counter() == 2
	assert counter() == 4
	assert counter() == 6
}
