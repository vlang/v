struct OptionPoint {
	x int
}

fn test_option_struct_accepts_value_or_none() {
	point := ?OptionPoint(OptionPoint{ x: 42 })
	assert (point or { panic('missing point') }).x == 42
	assert ?OptionPoint(none) == none
}
