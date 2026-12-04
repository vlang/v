fn f[T]() int {
	$if T is int {
		return 1
	}
	$if T !is int {
		return -1
	}
	assert false
	return 0
}

fn test_generic_is() {
	assert f[int]() == 1
	assert f[bool]() == -1
}

fn g[T](t T) int {
	$if T is u8 || T is i8 {
		return 1
	}
	return 2
}

fn test_is_or() {
	assert g(u8(1)) == 1
	assert g(i8(1)) == 1
	assert g(1) == 2
}

fn test_i32_is_int() {
	a := i32(33)
	$if a !is $int {
		assert false
	}
}

fn check_pointer_kind[T](x T, is_pointer bool, is_voidptr bool) {
	println('type: ${typeof[T]().name}, isreftype(T): ${isreftype(T)}')
	$if T is $pointer {
		println('T is \$pointer')
		assert is_pointer
	} $else {
		println('T is NOT a \$pointer')
		assert !is_pointer
	}
	$if T is $voidptr {
		println('T is \$voidptr')
		assert is_voidptr
	} $else {
		println('T is NOT a \$voidptr')
		assert !is_voidptr
	}
	println('--------------------------')
}

struct Abc {}

fn test_is_pointer_and_is_voidptr() {
	unsafe {
		check_pointer_kind(voidptr(123), true, true)
		check_pointer_kind(&char(456), true, false)
		//
		check_pointer_kind(int(1000), false, false)
		check_pointer_kind(&int(1001), true, false)
		check_pointer_kind(&&int(1002), true, false)
		check_pointer_kind(&&&int(1003), true, false)
		//
		check_pointer_kind(Abc{}, false, false)
		check_pointer_kind(&Abc(10001), true, false)
		check_pointer_kind(&&Abc(10002), true, false)
		check_pointer_kind(&&&Abc(10003), true, false)
	}
}

struct Context {}

struct RequestApp {
mut:
	called bool
}

fn (mut app RequestApp) before_request(mut ctx Context) {
	app.called = true
}

interface HasBeforeRequest[X] {
mut:
	before_request(mut ctx X)
}

fn check_before_request[A, X](mut app A) bool {
	mut ctx := Context{}
	$if A is HasBeforeRequest[X] {
		app.before_request(mut ctx)
		return true
	} $else {
		return false
	}
}

fn test_comptime_if_is_generic_interface_with_generic_type_param() {
	mut app := RequestApp{}
	assert check_before_request[RequestApp, Context](mut app)
	assert app.called
}

interface Something {
	i int
}

struct Some {
	i int
}

struct App {
mut:
	count u8
}

fn (mut self App) next[T](input T) string {
	$if T is Something {
		return 'Something'
	} $else $if T is f64 {
		return 'f64'
	} $else {
		panic('${typeof(T.typ).name} is not supported')
	}
	panic('Unreachable')
}

fn test_comptime_if_is_interface() {
	mut app := App{}
	assert app.next(Something(Some{1})) == 'Something'
	assert app.next(1.0) == 'f64'
}

fn type_kind[T](_ T) string {
	$if T is $enum {
		return 'enum'
	} $else $if T is $option {
		return 'option'
	} $else $if T is $pointer {
		return 'pointer'
	} $else {
		return 'other'
	}
}

struct MultiPointers {
	a ?&&int
	b ?&&&string
	c &&int = unsafe { nil }
}

// The `&&` of a substituted `?&&int` is part of the type, not a logical AND.
fn test_comptime_conditions_on_option_multi_pointer_types() {
	value := 1
	ptr := &value
	ptr_ptr := &ptr
	holder := MultiPointers{
		a: ptr_ptr
		c: ptr_ptr
	}
	assert type_kind(holder.a) == 'option'
	assert type_kind(holder.b) == 'option'
	assert type_kind(holder.c) == 'pointer'
}

type IntMapper = fn (int) int

type StringMapper = fn (string) string

fn is_int_mapper[T]() bool {
	$if T is fn(int) int {
		return true
	} $else {
		return false
	}
}

fn is_ref_int_mapper[T]() bool {
	$if T is &fn(int) int {
		return true
	} $else {
		return false
	}
}

fn forwarded_is_int_mapper[T]() bool {
	return is_int_mapper[T]()
}

fn accepts_fixed_array_param_mapper[T]() bool {
	return true
}

fn test_comptime_if_fn_type_signature() {
	assert is_int_mapper[IntMapper]()
	assert !is_int_mapper[StringMapper]()
	assert is_int_mapper[fn (int) int]()
	assert !is_int_mapper[&fn (int) int]()
	assert !is_int_mapper[fn (string) string]()
}

fn test_comptime_if_fn_type_signature_with_shared_modifier() {
	assert is_ref_int_mapper[&fn (int) int]()
	assert !is_ref_int_mapper[shared fn (int) int]()
	assert !is_int_mapper[atomic fn (int) int]()
}

fn test_comptime_if_fn_type_signature_with_forwarded_modifier() {
	assert forwarded_is_int_mapper[fn (int) int]()
	assert !forwarded_is_int_mapper[shared fn (int) int]()
	assert !forwarded_is_int_mapper[atomic fn (int) int]()
}

fn test_fn_type_generic_call_detection_with_fixed_array_param() {
	assert accepts_fixed_array_param_mapper[fn ([4]int) bool]()
}

fn type_name_of[U]() string {
	return typeof[U]().name
}

fn pointee_name[T](val T) string {
	_ = val
	$if T is &V {
		return type_name_of[V]()
	} $else {
		return typeof[T]().name
	}
}

fn test_comptime_if_pointer_binding() {
	x := 123
	px := &x
	ppx := &px
	assert pointee_name(px) == 'int'
	assert pointee_name(ppx) == '&int'
}
