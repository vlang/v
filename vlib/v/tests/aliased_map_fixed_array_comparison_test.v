type StringMap = map[string]string
type FloatMap = map[string]f64

fn test_aliased_string_map_fixed_array_comparison() {
	a := StringMap({
		'k':     'v'
		'other': 'value'
	})
	b := StringMap({
		'k':     'different'
		'other': 'value'
	})
	fa := [a, b]!
	assert fa[0] == a
	assert a == fa[0]
	assert fa[1] != a
	assert a != fa[1]
	assert fa[0] != fa[1]
	mut count := 0
	for k, v in fa[0] {
		assert a[k] == v
		count++
	}
	assert count == 2
}

fn test_aliased_float_map_fixed_array_comparison() {
	a := FloatMap({
		'k': 1.5
	})
	b := FloatMap({
		'k': 2.5
	})
	fa := [a, b]!
	assert fa[0] == a
	assert fa[1] != a
}
