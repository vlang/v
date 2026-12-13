struct ParseResult[T] {
	result T
	rest   string
}

type ParseFunction[T] = fn (string) !ParseResult[T]

fn (f ParseFunction[T]) parse[T](input string) !ParseResult[T] {
	return f(input)
}

fn literal(l string) ParseFunction[string] {
	return fn [l] (input string) !ParseResult[string] {
		if !input.starts_with(l) {
			return error(input)
		}
		return ParseResult[string]{
			result: l
			rest:   input.all_after_first(l)
		}
	}
}

fn test_generic_fn_type_generic_method() {
	l_func := literal('start')
	val1 := l_func.parse('start test') or { ParseResult[string]{} }
	val2 := l_func.parse('test') or { ParseResult[string]{} }
	assert val1.result == 'start'
	assert val1.rest == ' test'
	assert val2.result == ''
	assert val2.rest == ''
}

fn test_concrete_parser_function_type_direct_call() {
	l_func := literal('start')
	val1 := l_func('start test') or { ParseResult[string]{} }
	val2 := l_func('test') or { ParseResult[string]{} }

	println(val1)
	assert val1.result == 'start'
	assert val1.rest == ' test'

	println(val2)
	assert val2.result == ''
	assert val2.rest == ''
}

type VoidFn[T] = fn (T)

type FnReturn[T, R] = fn (T) R

type FnMultiReturn[I, O, R] = fn (I) (O, R)

fn func_fn_concrete() VoidFn[string] {
	return fn (_s string) {}
}

fn func_fn_dynamic[T]() VoidFn[T] {
	return fn [T](_t T) {}
}

fn func_fn_return_concrete() FnReturn[string, string] {
	return fn (s string) string {
		return s
	}
}

fn func_fn_return_dynamic[T, R]() FnReturn[T, R] {
	return fn [T, R](t T) R {
		return t.int()
	}
}

fn func_fn_multi_return_concrete() FnMultiReturn[string, string, string] {
	return fn (s string) (string, string) {
		return s[..1], s[1..]
	}
}

fn test_concrete_function_type_as_generic_type() {
	func_fn_concrete()('V')
	func_fn_dynamic[string]()('V')

	func_fn_return_concrete()('V')
	assert func_fn_return_dynamic[string, int]()('100') == 100

	s1, s2 := func_fn_multi_return_concrete()('VLang')

	assert s1 == 'V'
	assert s2 == 'Lang'
}

type Fn[T] = fn () T

fn problem[X](f Fn[X]) X {
	return f[X]()
}

fn foo() int {
	return 1
}

fn test_generic_fn_type_with_different_generic_type() {
	t := problem[int](foo)
	println(t)
	assert t == 1
}
