enum SpreadColor {
	red
	green
	blue
}

struct SpreadAcc {
mut:
	base int
}

fn (a SpreadAcc) total(xs ...int) int {
	mut acc := a.base
	for i, x in xs {
		acc += (i + 1) * x
	}
	return acc
}

fn (a SpreadAcc) pair(x int, y int) int {
	return a.base + x * 10 + y
}

fn acc_push(mut acc SpreadAcc, xs ...int) {
	for x in xs {
		acc.base += x
	}
}

fn size(n ...int) int {
	return n.len
}

fn weighted(n ...int) int {
	mut total := 0
	for i, x in n {
		total += (i + 1) * x
	}
	return total
}

fn sum_from(base int, xs ...int) int {
	mut total := base
	for i, x in xs {
		total += (i + 1) * x
	}
	return total
}

fn all(list []int) int {
	return size(...list)
}

fn wrap(n ...int) int {
	return weighted(...n)
}

fn wrap_nested(n ...int) int {
	return wrap(...n)
}

fn pair_val(a int, b int) int {
	return a * 10 + b
}

fn first_item[T](xs ...T) T {
	return xs[0]
}

fn generic_count[T](xs ...T) int {
	return xs.len
}

fn color_sum(cs ...SpreadColor) int {
	mut total := 0
	for c in cs {
		total += int(c) + 1
	}
	return total
}

fn color_helper() int {
	return color_sum(...[.red, .blue])
}

fn slice_spread() int {
	arr := [10, 20, 30, 40]
	return weighted(...arr[1..3])
}

fn fixed_slice_spread() int {
	arr := [10, 20, 30]!
	return weighted(...arr[..])
}

fn excess_spread_fn_method_and_closure() int {
	acc := SpreadAcc{
		base: 100
	}
	arr := [1, 2, 3]
	f := fn (a int, b int) int {
		return a * 10 + b
	}
	return pair_val(...arr) + acc.pair(...arr) + f(...arr)
}

fn mut_and_spread() int {
	mut acc := SpreadAcc{
		base: 5
	}
	acc_push(mut acc, ...[10, 20, 30])
	return acc.base
}

fn method_and_closure_spread() int {
	acc := SpreadAcc{
		base: 100
	}
	list := [1, 2, 3]
	f := fn (xs ...int) int {
		return weighted(...xs)
	}
	return acc.total(...list) + f(...list)
}

fn nested_array_spread(xs ...[]int) int {
	mut total := 0
	for x in xs {
		total += x.len
	}
	return total
}

const const_spread_nums = [10, 20, 30]
const comptime_spread_len = $size(...[1, 2])
const comptime_spread_empty = $size(...[]int{})
const comptime_spread_weighted = $weighted(...[10, 20, 30])

fn test_comptime_variadic_spread_basic_and_forwarding() {
	assert comptime_spread_len == 2
	assert comptime_spread_empty == 0
	assert comptime_spread_weighted == 140
	assert $size(1, 2) == 2
	assert $size(...[1, 2]) == 2
	assert $size(...[]int{}) == 0
	assert $size(...[]) == 0
	assert $size(...const_spread_nums) == 3
	assert $weighted(...const_spread_nums) == 140
	assert all([1, 2]) == 2
	assert $all([1, 2]) == 2
	assert $all([]int{}) == 0
	assert $wrap(10, 20, 30) == 140
	assert $wrap() == 0
	assert $wrap_nested(4, 5) == 14
}

fn test_comptime_variadic_spread_fixed_params_and_values() {
	assert $sum_from(5, ...[10, 20, 30]) == 145
	assert $sum_from(5, ...[]int{}) == 5
	assert $sum_from(...[10, 20, 30]) == 90
	assert $sum_from(...[10]) == 10
	assert $pair_val(...[3, 4]) == 34
	assert $pair_val(...[1, 2, 3]) == 12
	assert $pair_val(1, ...[2, 3]) == 12
	assert $excess_spread_fn_method_and_closure() == 136
	assert $slice_spread() == 80
	assert $fixed_slice_spread() == 140
	assert $nested_array_spread(...[[1, 2], [3, 4, 5]]) == 5
}

fn test_comptime_variadic_spread_generics_methods_closures_and_enums() {
	assert $first_item(...[7, 8, 9]) == 7
	assert $first_item(...['alpha', 'beta']) == 'alpha'
	assert $generic_count(...[]string{}) == 0
	assert $mut_and_spread() == 65
	assert $method_and_closure_spread() == 128
	assert $color_sum(...[.red, .blue]) == 4
	assert $color_helper() == 4
}
