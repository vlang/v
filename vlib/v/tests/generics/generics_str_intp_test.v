module main

import strings

pub struct MyStruct[T] {
pub mut:
	result T
}

pub fn (it MyStruct[T]) indent_str[T]() string {
	mut res := strings.new_builder(32)
	res.write_string('${it.result}')
	return res.str()
}

fn test_generics_str_intp() {
	x := MyStruct[int]{
		result: 100
	}

	y := MyStruct[string]{
		result: 'hello'
	}

	assert x.indent_str() == '100'
	assert y.indent_str() == 'hello'
}

struct Foo[T] {
	bar T
}

fn (b Foo[T]) str() string {
	return '${b.bar:b}/${b.bar:o}/${b.bar:d}/${b.bar:x}'
}

fn generic_int_format[T](value T) string {
	return '${value:b}/${value:o}/${value:d}/${value:x}'
}

fn generic_int_padded_format[T](value T) string {
	return '${value:08x}/${value:+d}'
}

// vfmt off
fn generic_default_format[T](value T) string {
	return '${value:_}'
}
// vfmt on

fn test_generic_string_interpolation_explicit_int_formats() {
	assert generic_int_format[int](42) == '101010/52/42/2a'
	assert generic_int_padded_format[int](42) == '0000002a/+42'
	assert generic_default_format[int](42) == '42'
	assert generic_default_format[string]('ok') == 'ok'

	baz := Foo[int]{
		bar: 42
	}
	assert baz.str() == '101010/52/42/2a'

	baz_inferred := Foo{
		bar: 56
	}
	assert baz_inferred.str() == '111000/70/56/38'
}

struct Gen[G] {
	data G
	id   int
	size int
}

fn (g Gen[G]) str() string {
	return 'Gen<${G.name}>{${g.id}, ${g.data}, ${g.size}}'
}

fn test_generics_method_str_overload() {
	mut g1 := Gen[string]{'aaa', 0, 10}
	println(g1)
	assert '${g1}' == 'Gen<string>{0, aaa, 10}'

	mut g2 := Gen[int]{22, 0, 10}
	println(g2)
	assert '${g2}' == 'Gen<int>{0, 22, 10}'

	mut g3 := Gen[f64]{2.22, 0, 10}
	println(g3)
	assert '${g3}' == 'Gen<f64>{0, 2.22, 10}'

	mut g4 := Gen[bool]{true, 0, 10}
	println(g4)
	assert '${g4}' == 'Gen<bool>{0, true, 10}'
}

struct Client {}

fn add_handler[T](handler fn (mut Client, T)) string {
	return typeof(handler).name
}

fn on_message(mut client Client, event string) {
	println(event)
}

fn test_generics_fn_typeof_name() {
	ret := add_handler[string](on_message)
	println(ret)
	assert ret == 'fn (mut Client, string)'
}

// test no paras generics fn typeof name
struct Test1 {}

struct Test2 {}

fn print_type[T]() string {
	name := T.name
	println(name)
	return name
}

fn test_no_paras_generics_fn_typeof_name() {
	mut ret := print_type[Test1]()
	assert ret == 'Test1'

	ret = print_type[Test2]()
	assert ret == 'Test2'

	ret = print_type[int]()
	assert ret == 'int'

	ret = print_type[f32]()
	assert ret == 'f32'

	ret = print_type[bool]()
	assert ret == 'bool'
}

// test generic method receiver typeof name
struct Num[T] {
	num T
}

fn (num Num[T]) test(v T) {
	println(typeof(num).name)
	assert typeof(num).name == 'Num[int]'
	println(typeof(v).name)
	assert typeof(v).name == 'int'
}

fn test_generic_method_receiver_typeof_name() {
	num := Num[int]{3}
	num.test(100)
}

struct BuildData {
	x int
}

struct Tensor {
	x int
}

fn new_tensor[T](data BuildData) Tensor {
	println('data: ${data}')
	x := T(data.x)
	println(x)
	return Tensor{data.x}
}

fn test_generic_function_returning_type_starting_with_t() {
	ft := new_tensor[f64](x: 123)
	println(ft)
	assert typeof(ft).name == 'Tensor'
	assert '${ft}' == 'Tensor{\n    x: 123\n}'

	it := new_tensor[int](x: 456)
	println(it)
	assert typeof(it).name == 'Tensor'
	assert '${it}' == 'Tensor{\n    x: 456\n}'
}

// the following verifies that returning a generic type T
// works at the same time as returning a type starting with T
fn new_t[T](o T) T {
	x := T(o)
	return x
}

fn test_generic_function_returning_t_type() {
	f := new_t[f64](1.23)
	i := new_t[int](456)
	assert '${f}' == '1.23'
	assert '${i}' == '456'
}
