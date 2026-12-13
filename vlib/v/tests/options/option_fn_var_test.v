module main

type DataFn = fn (name string) string

fn which_lang(name string) string {
	return name
}

fn find_func(name string) ?DataFn {
	return match name {
		'vlang' { which_lang }
		else { none }
	}
}

fn test_unwrap_optional_function_variable() {
	req := find_func('vlang')?
	fun := req('options')
	println(fun)
	assert fun == 'options'
}

fn test_ifguard() {
	if req2 := find_func('vlang') {
		assert req2('options') == 'options'
	}
}

type MyFn = fn ()

fn hello() {
	println(@FN)
}

fn get_ptr() ?&MyFn {
	return &hello
}

fn test_optional_function_pointer_guard() {
	if p := get_ptr() {
		assert voidptr(*p) == voidptr(hello)
		dump(p)
		w := *p
		w()
	}

	p2 := get_ptr() or { return }
	w2 := *p2
	w2()
	assert voidptr(*p2) == voidptr(hello)
}

type Foo = fn (bar string)

fn test_optional_function_alias_values() {
	mut func := ?Foo(none)
	res := dump(func)
	assert res == none

	mut func2 := ?Foo(fn (bar string) {})
	res2 := dump(func2)
	assert res2 != none
	assert res2?.str() == 'fn (string)'
}
