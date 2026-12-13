type HandlerFn = fn ()

fn new_static_router(route_not_found_handler ?fn ()) fn () {
	return route_not_found_handler or {
		fn () {}
	}
}

fn new_static_router2(route_not_found_handler ?HandlerFn) fn () {
	return route_not_found_handler or {
		fn () {}
	}
}

fn test_option_fn_alias_decl_with_none() {
	b := new_static_router2(none)
	$if b is $function {
		assert true
	} $else {
		assert false
	}
}

fn test_option_fn_decl_with_none() {
	a := new_static_router(none)
	$if a is $function {
		assert true
	} $else {
		assert false
	}
}

fn test_option_fn_passing_normal() {
	anon_1 := fn () {
		println(1)
	}
	c := new_static_router(anon_1)
	assert c == anon_1
}

fn test_option_fn_passing_to_alias() {
	anon_2 := fn () {
		println(2)
	}
	d := new_static_router(anon_2)
	assert d == anon_2
}

struct Foo {
mut:
	func ?fn (voidptr) ?bool = unsafe { nil }
}

fn callback(foo &Foo) ?bool {
	return foo.func? == callback
}

fn test_optional_callback_with_voidptr_argument() {
	t := Foo{
		func: callback
	}
	assert t.func? == callback
	assert callback == t.func?
	assert !(t.func? != callback)
	assert !(callback != t.func?)
	call_fn := t.func?
	assert call_fn(&t)?

	mut a := Foo{}
	a.func = callback
	assert a.func? == callback
	assert callback == a.func?
	call_fn2 := a.func?
	assert call_fn2(&a)?
}

type DataFn = fn (name string) string

fn which_lang(name string) string {
	return name
}

fn find_func(name string) ?DataFn {
	a := ?DataFn(which_lang)
	return a
}

fn find_func2(name string) ?DataFn {
	a := if name == 'vlang' { ?DataFn(which_lang) } else { none }
	return a
}

fn test_optional_function_assignment() {
	if a := find_func('foo') {
		assert a('bar') == 'bar'
	}
	if b := find_func('foo') {
		assert b('bar') == 'bar'
	}
}
