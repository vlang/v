const numbers = [
	fn () int {
		return 1
	},
	fn () int {
		return 2
	},
]

fn test_array_get_anon_fn_value() {
	num1 := numbers[0]
	ret1 := num1()
	println(ret1)
	assert ret1 == 1

	num2 := numbers[1]
	ret2 := num2()
	println(ret2)
	assert ret2 == 2
}

fn test_array_of_anon_fn_call() {
	xs := [fn (s string) (string, u32) {
		return s, 0
	}]
	r, n := xs[0]('e')
	assert n == 0
	assert r == 'e'
}

struct Bar {
	f []fn (int) int
}

fn func(n int) int {
	return n
}

@[direct_array_access]
fn (b Bar) foo() int {
	return b.f[0](22)
}

fn test_array_of_fns_index_call_with_direct_array_access() {
	bar := Bar{[func]}
	ret := bar.foo()
	println(ret)
	assert ret == 22
}
