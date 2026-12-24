// H SPEC 3.3: narrowing across `&&` / `||` conditions and early returns.

fn present_and_true(x ?bool) bool {
	return x != none && x
}

fn present_and_false(x ?bool) bool {
	return x != none && !x
}

fn absent_or_false(x ?bool) bool {
	return x == none || !x
}

fn present_and_condition(x ?bool, ok bool) bool {
	return x != none && (ok || x)
}

fn narrowed_block(x ?bool) string {
	if x != none {
		b := x
		if b {
			return 'true'
		}
		return 'false'
	}
	return 'none'
}

fn early_return(x ?bool) string {
	if x == none {
		return 'none'
	}
	b := x
	if b {
		return 'true'
	}
	return 'false'
}

fn early_return_and(x ?bool, ok bool) string {
	if x == none {
		return 'none'
	}
	if ok && x {
		return 'true'
	}
	return 'false'
}

fn short_circuit_rhs_calls(x ?bool) (bool, int) {
	mut calls := 0
	result := x != none && x && (calls++ >= 0)
	return result, calls
}

fn main() {
	assert present_and_true(none) == false
	assert present_and_true(false) == false
	assert present_and_true(true) == true

	assert present_and_false(none) == false
	assert present_and_false(false) == true
	assert present_and_false(true) == false

	assert absent_or_false(none) == true
	assert absent_or_false(false) == true
	assert absent_or_false(true) == false

	assert present_and_condition(none, true) == false
	assert present_and_condition(false, true) == true
	assert present_and_condition(true, false) == true
	assert present_and_condition(false, false) == false

	assert narrowed_block(none) == 'none'
	assert narrowed_block(false) == 'false'
	assert narrowed_block(true) == 'true'

	assert early_return(none) == 'none'
	assert early_return(false) == 'false'
	assert early_return(true) == 'true'

	assert early_return_and(none, true) == 'none'
	assert early_return_and(false, true) == 'false'
	assert early_return_and(true, true) == 'true'
	assert early_return_and(false, false) == 'false'

	r1, c1 := short_circuit_rhs_calls(none)
	assert r1 == false && c1 == 0
	r2, c2 := short_circuit_rhs_calls(false)
	assert r2 == false && c2 == 0
	r3, c3 := short_circuit_rhs_calls(true)
	assert r3 == true && c3 == 1
	println('ok')
}
