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

fn test_default_equality_of_an_operator_result() {
	a := Point{1}
	b := Point{2}
	assert !operatorcalls.sum_equals(a, b, a)
	assert operatorcalls.sum_equals(a, b, Point{3})
	assert !operatorcalls.sum_equals[Point](a, b, a)
	assert operatorcalls.differs_from_sum(a, b, a)
	assert !operatorcalls.differs_from_sum(a, b, Point{3})
}

fn test_default_equality_evaluates_operator_operands_once_in_order() {
	mut calls := []int{}
	mut calls_ref := &calls
	next := fn [mut calls_ref] () Point {
		calls_ref << calls_ref.len + 1
		return Point{calls_ref.len}
	}
	assert operatorcalls.traced_sum_equals(next)
	assert calls == [1, 2, 3]
}

fn test_operator_result_used_directly() {
	a := Point{1}
	b := Point{2}
	assert operatorcalls.pair_of_sum(a, b).value.x == 3
	assert operatorcalls.pair_of_sum[Point](a, b).value.x == 3
	assert operatorcalls.sum_text(a, b) == 'Point{\n    x: 3\n}'
	assert operatorcalls.doubled([a, b]).map(it.x) == [2, 4]
}

struct Length {
	n int
}

fn (a Length) + (b Length) Length {
	return Length{a.n + b.n}
}

fn (a Length) < (b Length) bool {
	return a.n < b.n
}

// Size is an alias named like a struct of the module.
type Size = Length

fn test_operator_of_an_alias_named_like_a_module_type() {
	a := Size(Length{1})
	b := Size(Length{2})
	assert operatorcalls.compare(a, b)
	assert !operatorcalls.compare(b, a)
	assert operatorcalls.compare[Size](a, b)
	assert operatorcalls.less_than_sum(a, b)
	assert operatorcalls.sum_equals(a, b, Size(Length{3}))
}
