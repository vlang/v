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
