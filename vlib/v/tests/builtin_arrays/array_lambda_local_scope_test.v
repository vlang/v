fn test_array_lambdas_preserve_outer_local_types() {
	mut x := []u64{len: 1}
	assert [1, 2, 3].map(|x| x * 2) == [2, 4, 6]
	x[0] = u64(1) << 40
	assert x[0] == u64(1) << 40
	assert [1, 2, 3].filter(|x| x > 1) == [2, 3]
	x[0] = u64(1) << 41
	assert x[0] == u64(1) << 41
	assert [1, 2, 3].any(|x| x > 1)
	x[0] = u64(1) << 42
	assert x[0] == u64(1) << 42
	assert [1, 2, 3].all(|x| x > 0)
	x[0] = u64(1) << 43
	assert x[0] == u64(1) << 43
	assert [1, 2, 3].count(|x| x > 1) == 2
	x[0] = u64(1) << 44
	assert x[0] == u64(1) << 44
	assert 'abc'.bytes().any(|x| x == `b`)
	x[0] = u64(1) << 45
	assert x[0] == u64(1) << 45
	assert 'abc'.bytes().all(|x| x.is_letter())
	x[0] = u64(1) << 46
	assert x[0] == u64(1) << 46
	assert x == [u64(1) << 46]
}

fn test_array_lambdas_do_not_overwrite_function_defer_locals() {
	x := 42
	{
		defer(fn) {
			assert x == 42
		}
	}
	assert [1, 2, 3].map(|x| x * 2) == [2, 4, 6]
	assert [1, 2, 3].filter(|x| x > 1) == [2, 3]
	assert [1, 2, 3].any(|x| x > 1)
	assert [1, 2, 3].all(|x| x > 0)
	assert [1, 2, 3].count(|x| x > 1) == 2
	assert 'abc'.bytes().any(|x| x == `b`)
	assert 'abc'.bytes().all(|x| x.is_letter())
	assert x == 42
}

fn test_array_lambdas_preserve_receiver_and_fixed_array_scope() {
	x := [1, 2, 3]
	assert x.map(|x| x * 2) == [2, 4, 6]
	assert x == [1, 2, 3]
	s := '123'
	assert s.bytes().all(|s| s.is_digit())
	assert s == '123'
	y := [4, 5]!
	assert y.map(|y| y + 1) == [5, 6]!
	assert y == [4, 5]!
}

fn lambda_scope_apply(f fn (int, int) int) int {
	return f(3, 4)
}

fn test_array_lambda_parameters_keep_nested_scopes() {
	x := 'outer'
	assert [1, 2].map(|x| [3, 4].map(|y| x + y)).str() == '[[4, 5], [5, 6]]'
	assert [1, 2].map(|x| [3, 4].map(|x| x * 2)).str() == '[[6, 8], [6, 8]]'
	assert [1, 2].map(|x| [3, 4].map(x + it)).str() == '[[4, 5], [5, 6]]'
	assert [1, 2].map(|it| [3, 4].map(|y| it + y)).str() == '[[4, 5], [5, 6]]'
	assert [1, 2].filter(|x| [2, 3].any(|y| x == y)) == [2]
	assert [1, 2].map(|x| lambda_scope_apply(|y, x| y + x)) == [7, 7]
	assert x == 'outer'
}

fn test_array_lambda_sizeof_and_inner_array_index() {
	assert [i8(2), 3].map(|x| int(sizeof(x))) == [1, 1]
	assert [10, 20].map(|index| []int{len: 3, init: index}) == [[0, 1, 2], [0, 1, 2]]
}

fn test_nested_array_map_equality() {
	data := [1, 2, 3]
	assert data.map(|x| [3, 4].map(|y| x + y)) == [[4, 5], [5, 6], [6, 7]]
	assert data.map(|x| [3, 4].map(|y| x + y)) != [[4, 5], [5, 6], [6, 8]]
}
