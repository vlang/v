struct RefPower {
	value int
}

fn (left &RefPower) ** (right RefPower) RefPower {
	return RefPower{left.value * right.value}
}

fn next_operator_index(mut calls []int) int {
	calls << 1
	return 0
}

fn compound_reference_receiver(mut values []RefPower) {
	values[0] **= RefPower{2}
}

fn test_array_compound_operator_with_reference_receiver() {
	mut values := [RefPower{3}]
	values[0] **= RefPower{2}
	assert values[0].value == 6
	compound_reference_receiver(mut values)
	assert values[0].value == 12
}

fn test_array_compound_reference_receiver_evaluates_index_once() {
	mut values := [RefPower{3}]
	mut calls := []int{}
	values[next_operator_index(mut calls)] **= RefPower{2}
	assert values[0].value == 6
	assert calls == [1]
}

fn (left &RefPower) + (right &RefPower) RefPower {
	return RefPower{left.value + right.value}
}

@[direct_array_access]
fn direct_compound_reference_receiver(mut values []RefPower, mut calls []int) {
	values[next_operator_index(mut calls)] **= RefPower{2}
	values[0] += RefPower{1}
}

fn test_array_compound_reference_operands_and_direct_stores() {
	mut values := [RefPower{3}]
	mut calls := []int{}
	values[0] += RefPower{2}
	assert values[0].value == 5
	direct_compound_reference_receiver(mut values, mut calls)
	assert calls == [1]
	assert values[0].value == 11
	right := RefPower{4}
	values[0] += right
	assert values[0].value == 15
}

fn grow_operator_array(mut values []RefPower) RefPower {
	values[0] = RefPower{10}
	values << RefPower{7}
	return RefPower{2}
}

@[direct_array_access]
fn direct_compound_growing_rhs(mut values []RefPower) {
	values[0] += grow_operator_array(mut values)
}

fn test_array_compound_reference_receiver_is_read_before_rhs() {
	mut checked := [RefPower{3}]
	checked[0] += grow_operator_array(mut checked)
	assert checked == [RefPower{5}, RefPower{7}]

	mut direct := [RefPower{3}]
	direct_compound_growing_rhs(mut direct)
	assert direct == checked
}
