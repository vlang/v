struct NestedSortItem {
	id int
}

fn nested_sort_groups() [][]NestedSortItem {
	return [
		[NestedSortItem{7}, NestedSortItem{3}],
		[NestedSortItem{8}, NestedSortItem{1}],
		[NestedSortItem{9}, NestedSortItem{2}],
	]
}

fn test_nested_sorted_implicit_comparators_keep_independent_bindings() {
	groups := nested_sort_groups()
	actual := groups.sorted(a.sorted(a.id < b.id)[0].id < b.sorted(a.id < b.id)[0].id)
	assert actual == [groups[1], groups[2], groups[0]]
	assert groups == nested_sort_groups()
}

fn test_in_place_sort_with_nested_sorted_keeps_inner_arrays_unchanged() {
	original := nested_sort_groups()
	mut groups := original.clone()
	groups.sort(a.sorted(a.id < b.id)[0].id < b.sorted(a.id < b.id)[0].id)
	assert groups == [original[1], original[2], original[0]]
	assert original == nested_sort_groups()
}

fn test_nested_sort_lambdas_shadow_both_outer_parameter_names() {
	groups := nested_sort_groups()
	actual := groups.sorted(|a, b| a.sorted(|a, b| a.id < b.id)[0].id < b.sorted(|a, b| a.id < b.id)[0].id)
	assert actual == [groups[1], groups[2], groups[0]]
}

fn test_nested_sort_lambdas_shadow_one_name_and_capture_the_other() {
	groups := nested_sort_groups()
	actual := groups.sorted(|a, b| a.sorted(|a, y| a.id < y.id && b.len > 0)[0].id < b.sorted(|x, b| x.id < b.id && a.len > 0)[0].id)
	assert actual == [groups[1], groups[2], groups[0]]
}

fn test_nested_map_lambdas_shadow_one_sort_parameter() {
	groups := nested_sort_groups()
	actual := groups.sorted(|a, b| a.map(|a| a.id + b.len)[1] < b.map(|b| b.id + a.len)[1])
	assert actual == [groups[1], groups[2], groups[0]]
}

fn test_nested_sort_lambdas_keep_free_outer_parameter_names() {
	groups := nested_sort_groups()
	actual := groups.sorted(|left, right| left.sorted(|a, b| a.id < b.id && right.len > 0)[0].id < right.sorted(|a, b| a.id < b.id && left.len > 0)[0].id)
	assert actual == [groups[1], groups[2], groups[0]]
}

fn test_nested_sort_function_comparators_keep_their_own_parameters() {
	groups := nested_sort_groups()
	actual := groups.sorted(|a, b| a.sorted_with_compare(fn (a &NestedSortItem, b &NestedSortItem) int {
		return a.id - b.id
	})[0].id < b.sorted_with_compare(fn (a &NestedSortItem, b &NestedSortItem) int {
		return a.id - b.id
	})[0].id)
	assert actual == [groups[1], groups[2], groups[0]]
}

fn (item NestedSortItem) sorted(value int) int {
	return item.id + value
}

fn test_method_named_sorted_keeps_outer_comparator_argument_scope() {
	groups := nested_sort_groups()
	actual := groups.sorted(a[1].sorted(a[1].id) < b[1].sorted(b[1].id))
	assert actual == [groups[1], groups[2], groups[0]]
}

struct NestedSortCallback {
	id     int
	sorted fn (int) int = nested_sort_key
}

fn nested_sort_key(id int) int {
	return id * 2
}

fn test_function_field_named_sorted_keeps_outer_comparator_argument_scope() {
	items := [NestedSortCallback{ id: 8 }, NestedSortCallback{ id: 4 }]
	actual := items.sorted(|a, b| a.sorted(a.id) < b.sorted(b.id))
	assert actual.map(it.id) == [4, 8]
}
