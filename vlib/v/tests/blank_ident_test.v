fn test_assign() {
	_ = 123
}

fn fn_with_blank_param(_ int) {
	_ = 456
}

fn test_fn_with_blank_param() {
	fn_with_blank_param(321)
}

fn fn_with_multiple_blank_param(_ int, _ f32) {
	_ = 'not an int nor a float'
}

interface Foo {
	fn_with_multiple_blank_param(int, f32)
}

struct Abc {}

fn (_ Abc) fn_with_multiple_blank_param(_ int, _ f32) {}

fn test_fn_with_multiple_blank_param() {
	fn_with_multiple_blank_param(1, 1.1)
	a := Abc{}
	a.fn_with_multiple_blank_param(1, 1.1)
}

fn call_fn_with_multiple_blank_param(foo Foo) {
	foo.fn_with_multiple_blank_param(1, 1.1)
}

fn test_interface_fn_with_multiple_blank_param() {
	call_fn_with_multiple_blank_param(Abc{})
}

fn test_for_in_range() {
	for _ in 1 .. 10 {
		assert true
	}
}

fn test_nested_range() {
	for _ in 1 .. 10 {
		for _ in 1 .. 10 {
			assert true
		}
	}
}

fn test_for_in_array_simple() {
	for _ in [1, 2, 3] {
		assert true
	}
}

fn test_for_in_array_key() {
	mut i := 1
	for _, v in [1, 2, 3] {
		assert v == i
		i++
	}
}

fn test_for_in_array_val() {
	mut j := 0
	for i, _ in [3, 4, 5] {
		assert i == j
		j++
	}
}

fn test_for_in_array_both() {
	for _, _ in [1, 2, 3] {
		assert true
	}
}

fn test_nested_for_in_array_simple() {
	for _ in [1, 2, 3] {
		for _ in [1, 2, 3] {
			assert true
		}
	}
}

fn test_nested_for_in_array_key() {
	for _, v in [1, 2, 3] {
		assert v > 0
		for _, w in [1, 2, 3] {
			assert w > 0
			assert true
		}
	}
}

fn test_nested_for_in_array_val() {
	for i, _ in [1, 2, 3] {
		assert i > -1
		for j, _ in [1, 2, 3] {
			assert j > -1
			assert true
		}
	}
}

fn test_nested_for_in_array_both() {
	for _, _ in [1, 2, 3] {
		for _, _ in [1, 2, 3] {
			assert true
		}
	}
}

const m = {
	'key': 'value'
}

fn test_for_in_map_key() {
	for _, v in m {
		assert v == 'value'
	}
}

fn test_for_in_map_val() {
	for i, _ in m {
		assert i == 'key'
	}
}

fn test_for_in_map_both() {
	mut i := 0
	for _, _ in m {
		i++
	}
	assert i == 1
}

fn test_nested_for_in_map_key() {
	for _, v in m {
		assert v == 'value'
		for _, w in m {
			assert w == 'value'
		}
	}
}

fn test_nested_for_in_map_val() {
	for i, _ in m {
		assert i == 'key'
		for j, _ in m {
			assert j == 'key'
		}
	}
}

fn test_nested_for_in_map_both() {
	mut i := 0
	for _, _ in m {
		for _, _ in m {
			i++
		}
	}
	assert i == 1
}

fn fn_for_in_variadic_args_simple(arr ...string) {
	for _ in arr {
		assert true
	}
}

fn fn_for_in_variadic_args_key(arr ...string) {
	for _, v in arr {
		assert v > 'A'
		assert true
	}
}

fn fn_for_in_variadic_args_val(arr ...string) {
	for i, _ in arr {
		assert i > -1
		assert true
	}
}

fn fn_for_in_variadic_args_both(arr ...string) {
	for _, _ in arr {
		assert true
	}
}

fn fn_nested_for_in_variadic_args(arr ...string) {
	for _ in arr {
		for _ in arr {
			assert true
		}
	}
}

fn fn_nested_for_in_variadic_args_key(arr ...string) {
	for _, v in arr {
		assert v > 'A'
		for _, w in arr {
			assert w > 'A'
			assert true
		}
	}
}

fn fn_nested_for_in_variadic_args_val(arr ...string) {
	for i, _ in arr {
		assert i > -1
		for j, _ in arr {
			assert j > -1
			assert true
		}
	}
}

fn fn_nested_for_in_variadic_args_both(arr ...string) {
	for _, _ in arr {
		for _, _ in arr {
			assert true
		}
	}
}

fn test_for_in_variadic_args() {
	fn_for_in_variadic_args_simple('a', 'b', 'c')
	fn_for_in_variadic_args_key('a', 'b', 'c')
	fn_for_in_variadic_args_val('a', 'b', 'c')
	fn_for_in_variadic_args_both('a', 'b', 'c')
	fn_nested_for_in_variadic_args('a', 'b', 'c')
	fn_nested_for_in_variadic_args_key('a', 'b', 'c')
	fn_nested_for_in_variadic_args_val('a', 'b', 'c')
	fn_nested_for_in_variadic_args_both('a', 'b', 'c')
}

fn test_for_in_string_simple() {
	for _ in 'abcd' {
		assert true
	}
}

fn test_for_in_string_key() {
	for _, v in 'a' {
		assert v == `a`
	}
}

fn test_for_in_string_val() {
	for i, _ in 'a' {
		assert i == 0
	}
}

fn test_for_in_string_both() {
	for _, _ in 'abcd' {
		assert true
	}
}

fn test_nested_for_in_string_simple() {
	for _ in 'abcd' {
		for _ in 'abcd' {
			assert true
		}
	}
}

fn test_nested_for_in_string_key() {
	for _, v in 'a' {
		assert v == `a`
		for _, w in 'a' {
			assert w == `a`
		}
	}
}

fn test_nested_for_in_string_val() {
	for i, _ in 'a' {
		assert i == 0
		for j, _ in 'a' {
			assert j == 0
		}
	}
}

fn test_nested_for_in_string_both() {
	for _, _ in 'abcd' {
		for _, _ in 'abcd' {
			assert true
		}
	}
}

fn multi_return() (int, int, string) {
	return 1, 2, '3'
}

fn test_blank_multi_return() {
	_, a, b := multi_return()
	c, _, d := multi_return()
	e, f, _ := multi_return()
	_, _, g := multi_return()
	_, h, _ := multi_return()
	i, _, _ := multi_return()
	_, _, _ := multi_return()
	assert c == 1
	assert e == 1
	assert i == 1
	assert a == 2
	assert f == 2
	assert h == 2
	assert b == '3'
	assert d == '3'
	assert g == '3'
}

fn test_blank_in_for_c_init_stmt() {
	a := []int{len: 2}
	for _ := a[1]; a[1] != 0; {
	}
	assert true
}

struct BlankDeclLog {
mut:
	calls []int
}

fn (mut l BlankDeclLog) call(n int) int {
	l.calls << n
	return n
}

fn (mut l BlankDeclLog) text(n int) string {
	l.calls << n
	return 'text ${n}'
}

fn (mut l BlankDeclLog) fixed(n int) [2]int {
	l.calls << n
	return [n, n]!
}

fn (mut l BlankDeclLog) option(n int) ?int {
	l.calls << n
	return none
}

fn (mut l BlankDeclLog) generic[T](n int, value T) T {
	l.calls << n
	return value
}

fn test_multi_decl_evaluates_blank_values_in_order() {
	mut l := BlankDeclLog{}
	a, _ := l.call(1), l.call(2)
	_, b := l.text(3), l.text(4)
	c, _, d := l.call(5), l.fixed(6), l.call(7)
	_, _ := l.call(8), l.text(9)
	assert a == 1
	assert b == 'text 4'
	assert c == 5
	assert d == 7
	assert l.calls == [1, 2, 3, 4, 5, 6, 7, 8, 9]
}

fn test_multi_decl_evaluates_blank_expressions() {
	mut l := BlankDeclLog{}
	a, _ := l.call(1), l.option(2) or { l.call(3) }
	b, _ := l.call(4), if a == 1 { l.call(5) } else { l.call(-1) }
	c, _ := l.call(6), l.generic(7, 'x')
	d, _ := l.call(8), l.call(b + 5) == 9 && l.call(10) == 10
	for i, _ := 0, l.call(11); i < 2; i++ {
		l.call(12)
	}
	assert [a, b, c, d] == [1, 4, 6, 8]
	assert l.calls == [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 12]
}

fn test_blank_fixed_array_literals() {
	mut l := BlankDeclLog{}
	_ = [l.call(1), 0]!
	a, _ := l.call(2), [l.call(3), 0]!
	b, _ := l.call(4), [[l.call(5), 0]!]!
	c, _ := l.call(6), ([l.call(7)]!)
	d, _ := l.call(8), [2]int{}
	assert [a, b, c, d] == [2, 4, 6, 8]
	assert l.calls == [1, 2, 3, 4, 5, 6, 7, 8]
}

fn test_multi_assign_evaluates_blank_values_in_order() {
	mut l := BlankDeclLog{}
	mut a := 0
	a, _ = l.call(1), l.call(2)
	_, a = l.call(3), l.call(4)
	assert a == 4
	assert l.calls == [1, 2, 3, 4]
}
