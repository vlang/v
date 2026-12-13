module main

fn test_lambda_as_generic_method_argument() {
	my := MyError{
		path: 'err msg'
	}
	p := my.to[string](|m| m.path)
	p2 := my.to_str(|m| m.path)
	println(p)
	println(p2)

	assert p == p2
}

struct MyError {
pub:
	path string
}

fn (e &MyError) msg() string {
	return e.path
}

fn (e &MyError) code() int {
	return 1
}

fn (e &MyError) to[T](func fn (MyError) T) T {
	return func(e)
}

fn (e &MyError) to_str(func fn (MyError) string) string {
	return func(e)
}

fn test_generics_anon_fn_decl_with_type_only_arg() {
	ret := func_b[int](11, 22, add)
	println(ret)
	assert ret == 33
}

fn add(a int, b int) int {
	return a + b
}

fn func_b[T](x T, y T, f fn (T, T) T) T {
	return f(x, y)
}
