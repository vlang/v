struct SSS[T] {
mut:
	x T
}

fn (s SSS[T]) inner() T {
	return s.x
}

fn (s SSS[T]) outer() string {
	ret := s.inner[T]()
	println(ret)
	return '${ret}'
}

fn test_generics_with_assign_nested_generic_method_call() {
	s1 := SSS[int]{100}
	assert s1.outer() == '100'

	s2 := SSS[string]{'hello'}
	assert s2.outer() == 'hello'
}

fn fn_inner[T](t T) T {
	return t
}

fn fn_outer[T](t T) string {
	ret := fn_inner[T](t)
	println(ret)
	return '${ret}'
}

fn test_generics_with_assign_nested_generic_fn_call() {
	assert fn_outer(100) == '100'
	assert fn_outer('hello') == 'hello'
}

fn test_generics_with_nested_generic_fn_inst_call() {
	value := [u8(105), 116, 32, 119, 111, 114, 107, 115, 33, 33]
	decoded := decode_arr[string](value)
	dump(decoded)
	assert decoded.len == 4
	assert decoded[0] == 'it works!!'
	assert decoded[1] == 'it works!!'
	assert decoded[2] == 'it works!!'
	assert decoded[3] == 'it works!!'
}

fn decode_arr[T](buf []u8) []T {
	arr_size := decode[u32](buf[0..4])
	mut ret := []T{cap: int(arr_size)}

	for _ in 0 .. arr_size {
		ret << decode[T](buf[..])
	}
	return ret
}

fn decode[T](buf []u8) T {
	$if T is u32 {
		return u32(buf.len)
	} $else $if T is string {
		return buf.bytestr()
	} $else {
		panic('"${T.name}" is not supported for `decode`')
	}
}

struct Test {}

fn unmarshal[T]() ! {
	get_number[int]()!
}

fn get_number[T]() !T {
	return T(42)
}

fn test_generic_fn_with_nested_generic_fn_call() {
	unmarshal[Test]()!
	assert true
}

fn gfn1[T](var T) T {
	return var
}

fn gfn2[T](var T) T {
	return gfn1[T](var)
}

fn gfn3[T](var T) T {
	return gfn2[T](var)
}

fn gfn4[T](var T) T {
	return gfn3[T](var)
}

// don't give concrete types
fn gfn2_infer[T](var T) T {
	return gfn1(var)
}

fn gfn3_infer[T](var T) T {
	return gfn2_infer(var)
}

fn gfn4_infer[T](var T) T {
	return gfn3_infer(var)
}

fn test_generics_with_cascaded_multiple_nested_generics_fn() {
	println(gfn4(1234))
	assert gfn4(1234) == 1234
	println(gfn4_infer(1234))
	assert gfn4_infer(1234) == 1234
}

pub struct Reptile {}

pub struct Insect {}

fn test_generics_with_nested_generic_fn_infer_call() {
	mut r := Reptile{}
	mut i := Insect{}

	ret1 := node_search(mut r)
	println(ret1)
	assert ret1 == Reptile{}

	ret2 := node_search(mut i)
	println(ret2)
	assert ret2 == Insect{}
}

pub fn node_search[T](mut t T) T {
	return hydrate(mut t)
}

fn hydrate[T](mut t T) T {
	return t
}

struct NestedGeneric {
}

struct Context {
}

struct App {
mut:
	context Context
}

fn (ng NestedGeneric) nested_test[T](mut app T) {
	app.context = Context{}
}

fn method_test[T](mut app T) int {
	ng := NestedGeneric{}
	ng.nested_test[T](mut app)
	return 22
}

fn test_generics_with_generics_fn() {
	mut app := App{}
	ret := method_test(mut app)
	println('result = ${ret}')
	assert ret == 22
}
