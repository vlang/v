type Endpoints = [2]int

fn (a Endpoints) first() int {
	return a[0] + 1
}

struct EndpointCalls {
mut:
	count int
}

fn make_endpoints(mut calls EndpointCalls) [2]int {
	calls.count++
	return [3, 5]!
}

fn test_fixed_array_endpoints() {
	values := [7, 9]!
	assert values.first() == 7
	assert values.last() == 9
	assert typeof(values.first()).name == 'int'
	assert ([11]!).last() == 11

	aliased := Endpoints(values)
	assert aliased.first() == 8
	assert aliased.last() == 9

	mut calls := EndpointCalls{}
	assert make_endpoints(mut calls).last() == 5
	assert calls.count == 1
}
