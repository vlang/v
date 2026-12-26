type NestedValue = []NestedValue | string

struct NestedHolder {
	value NestedValue
}

fn test_if_expr_recursive_sum_and_array_variant() {
	list := [NestedValue('a'), NestedValue('b')]
	for v in [NestedValue(list), NestedValue('s')] {
		first := if v is []NestedValue { v } else { NestedValue('fallback') }
		second := if v !is []NestedValue { NestedValue('fallback') } else { v }
		assert first == second
		h := NestedHolder{v}
		field := if h.value is []NestedValue { h.value } else { h.value }
		assert field == v
		plain := if v is []NestedValue { list } else { NestedValue('fallback') }
		assert plain == first
		if v is []NestedValue {
			assert first is []NestedValue
			assert first.len == 2
			assert first[0] == NestedValue('a')
		} else {
			assert first == NestedValue('fallback')
		}
	}
}
