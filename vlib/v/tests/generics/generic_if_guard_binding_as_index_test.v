// The binding of an `if i := opt {` guard inside a generic function has the
// unwrapped type, also where it indexes the left side of an assignment.
fn set_at[T](index ?int, xs []int) []int {
	mut a := xs.clone()
	if i := index {
		a[i] = 9
	}
	return a
}

fn add_at[T](index ?int, xs []int) []int {
	mut a := xs.clone()
	if i := index {
		j := i
		a[j] += 10
	}
	return a
}

fn test_if_guard_binding_indexes_assignment_in_generic_fn() {
	assert set_at[int](1, [1, 2, 3]) == [1, 9, 3]
	assert set_at[int](none, [1, 2, 3]) == [1, 2, 3]
	assert add_at[string](2, [1, 2, 3]) == [1, 2, 13]
}

fn index_or_err(i int) !int {
	if i < 0 {
		return error('negative')
	}
	return i
}

fn set_at_result[T](i0 int, xs []int) []int {
	mut a := xs.clone()
	if i := index_or_err(i0) {
		a[i] = 9
	}
	return a
}

fn set_at_else_if[T](first ?int, second ?int, xs []int) []int {
	mut a := xs.clone()
	if i := first {
		a[i] = 1
	} else if j := second {
		a[j] = 2
	}
	return a
}

fn set_at_nested[T](outer ?int, inner ?int, xs []int) []int {
	mut a := xs.clone()
	if i := outer {
		if j := inner {
			a[i] = 3
			a[j] = 4
		}
	}
	return a
}

fn test_result_guard_binding_indexes_assignment_in_generic_fn() {
	assert set_at_result[int](0, [1, 2, 3]) == [9, 2, 3]
	assert set_at_result[int](-1, [1, 2, 3]) == [1, 2, 3]
}

fn test_else_if_and_nested_guard_bindings_index_assignments_in_generic_fn() {
	assert set_at_else_if[int](0, 1, [0, 0]) == [1, 0]
	assert set_at_else_if[int](none, 1, [0, 0]) == [0, 2]
	assert set_at_else_if[int](none, none, [0, 0]) == [0, 0]
	assert set_at_nested[int](0, 1, [0, 0]) == [3, 4]
	assert set_at_nested[int](0, none, [0, 0]) == [0, 0]
}
