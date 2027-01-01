import v.tests.generics.generics_from_modules.operatorcalls

struct Point {
pub:
	x int
}

fn (a Point) + (b Point) Point {
	return Point{a.x + b.x}
}

fn (a Point) < (b Point) bool {
	return a.x < b.x
}

fn test_generic_operator_uses_the_caller_type_not_the_module_homonym() {
	a := Point{1}
	b := Point{2}
	assert operatorcalls.compare(a, b)
	assert !operatorcalls.compare(b, a)
	assert operatorcalls.less_than_sum(a, b)
	assert operatorcalls.less_than_sum(b, a)
}
