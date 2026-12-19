// `fn div` and `fn v_div` must get distinct C names; both used to lower to `v_div`.
fn div(a int, b int) int {
	return a / b
}

fn v_div(a int, b int) int {
	return a * b
}

struct Foo {}

fn (f Foo) div(a int, b int) int {
	return a - b
}

fn test_div_and_v_div_are_distinct() {
	assert div(6, 3) == 2
	assert v_div(6, 3) == 18
	g := div
	assert g(8, 2) == 4
	assert Foo{}.div(6, 3) == 3
}
