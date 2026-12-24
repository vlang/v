type Counter = int

fn (a Counter) * (b Counter) Counter {
	return Counter(int(a) * 1000 + int(b))
}

type Ratio = f64

fn (a Ratio) * (b Ratio) Ratio {
	return Ratio(f64(a) * 1000 + f64(b))
}

fn test_int_alias_operator_with_literal_on_either_side() {
	c := Counter(3)
	assert c * 2 == Counter(3002)
	assert 2 * c == Counter(2003)
	left := 2 * c
	right := c * 2
	assert typeof(left).name == 'Counter'
	assert typeof(right).name == 'Counter'
	assert typeof(2 * c).name == 'Counter'
	assert typeof(c * 2).name == 'Counter'
	assert 2 * c * c == Counter(2003003)
	// Without an operator method the literal keeps its plain int type.
	assert 2 + c == 5
}

fn test_float_alias_operator_with_literal_on_either_side() {
	r := Ratio(3)
	assert r * 2 == Ratio(3002.0)
	assert 2 * r == Ratio(2003.0)
	left := 2 * r
	right := r * 2
	assert typeof(left).name == 'Ratio'
	assert typeof(right).name == 'Ratio'
	assert typeof(2 * r).name == 'Ratio'
	assert typeof(r * 2).name == 'Ratio'
	assert 2 * r * r == Ratio(2003003.0)
}
