struct NestedArrayDefaultsInner {
	names     [2]string    = ['a', 'b']!
	callbacks [1]fn () int = [nested_array_default_first]!
	grid      [2][2]string = [['x', 'y']!, ['z', 'w']!]!
	computed  [2]string    = nested_array_default_names()
}

struct NestedArrayDefaultsOuter {
	rows [2]NestedArrayDefaultsInner
}

fn nested_array_default_first() int {
	return 73
}

fn nested_array_default_names() [2]string {
	return ['computed', 'default']!
}

fn test_nested_fixed_array_struct_field_defaults() {
	outer := NestedArrayDefaultsOuter{}
	for row in outer.rows {
		assert row.names == ['a', 'b']!
		assert row.callbacks[0]() == 73
		assert row.grid == [['x', 'y']!, ['z', 'w']!]!
		assert row.computed == ['computed', 'default']!
	}
}

fn test_heap_nested_fixed_array_struct_field_defaults() {
	outer := &NestedArrayDefaultsOuter{}
	assert outer.rows[1].names[1] == 'b'
	assert outer.rows[0].callbacks[0]() == 73
	assert outer.rows[1].grid[1][1] == 'w'
	assert outer.rows[0].computed[1] == 'default'
}
