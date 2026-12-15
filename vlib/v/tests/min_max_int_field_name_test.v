struct Bounds {
	min_int i64
	max_int i64
}

fn make_bounds(min_int i64, max_int i64) Bounds {
	return Bounds{
		min_int: min_int
		max_int: max_int
	}
}

fn test_struct_fields_named_min_int_and_max_int() {
	b := make_bounds(-10, 42)
	assert b.min_int == -10
	assert b.max_int == 42
	assert min_int < 0
	assert max_int > 0
}
