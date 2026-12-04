struct Foo {
	immutable int
mut:
	test string
	name string
}

enum TestEnum {
	one = 1
}

struct TestStruct {
	test TestEnum
}

fn comptime_field_selector_read[T]() []string {
	mut t := T{}
	t.name = '2'
	t.test = '1'
	mut value_list := []string{}
	$for f in T.fields {
		$if f.typ is string {
			value_list << t.$(f.name)
		}
	}
	return value_list
}

fn test_comptime_field_selector_read() {
	assert comptime_field_selector_read[Foo]() == ['1', '2']
}

fn comptime_field_selector_write[T]() T {
	mut t := T{}
	$for f in T.fields {
		$if f.typ is string {
			t.$(f.name) = '1'
		}
		$if f.typ is int {
			t.$(f.name) = 1
		}
	}
	return t
}

fn test_comptime_field_selector_write() {
	res := comptime_field_selector_write[Foo]()
	assert res.immutable == 1
	assert res.test == '1'
	assert res.name == '1'
}

fn test_comptime_field_selector_write_enum() {
	mut t := TestStruct{}

	$for field in TestStruct.fields {
		t.$(field.name) = 1
	}
	assert t.test == .one
}

struct Foo2 {
	f Foo
}

fn nested_with_parentheses[T]() T {
	mut t := T{}
	$for f in T.fields {
		$if f.typ is Foo {
			t.$(f.name).test = '1'
		}
	}
	return t
}

fn test_nested_with_parentheses() {
	res := nested_with_parentheses[Foo2]()
	assert res.f.test == '1'
}

fn print_field_values[T](s T) {
	mut value_list := []string{}
	mut value_type_list := []string{}
	mut var_value_list := []string{}
	mut var_intp_value_list := []string{}

	$for field in T.fields {
		println(s.$(field.name))
		value_list << s.$(field.name).str()

		println(typeof(s.$(field.name)).name)
		value_type_list << typeof(s.$(field.name)).name

		val := s.$(field.name)
		println(val)
		var_value_list << val.str()
		var_intp_value_list << 'field value: ${val}'
	}
	assert value_list.len == 4
	assert value_list[0] == 'Simon'
	assert value_list[1] == 'simon1234'
	assert value_list[2] == 'simon@gmail.com'
	assert value_list[3] == '15'

	assert value_type_list.len == 4
	assert value_type_list[0] == 'string'
	assert value_type_list[1] == 'string'
	assert value_type_list[2] == 'string'
	assert value_type_list[3] == 'int'

	assert var_value_list.len == 4
	assert var_value_list[0] == 'Simon'
	assert var_value_list[1] == 'simon1234'
	assert var_value_list[2] == 'simon@gmail.com'
	assert var_value_list[3] == '15'

	assert var_intp_value_list.len == 4
	assert var_intp_value_list[0] == 'field value: Simon'
	assert var_intp_value_list[1] == 'field value: simon1234'
	assert var_intp_value_list[2] == 'field value: simon@gmail.com'
	assert var_intp_value_list[3] == 'field value: 15'
}

struct FieldOrderProfile {
	name     string
	password string @['this_will_not_change_the_order']
	email    string
	age      int
}

fn test_comptime_for_in_field_selector() {
	bar := FieldOrderProfile{
		name:     'Simon'
		password: 'simon1234'
		email:    'simon@gmail.com'
		age:      15
	}
	print_field_values[FieldOrderProfile](bar)
}

struct Ab {
	a []int
}

struct ComplexStruct {
	a int
	b []Ab
	c string
	d map[string]int
}

fn test_typeof_in_comptime_for_in_fields() {
	out := encode_struct(ComplexStruct{})
	dump(out)
	assert out[0] == 'a'
	assert out[1] == typeof[int]().idx.str()
	assert out[2] == 'int'

	assert out[3] == 'b'
	assert out[4] == typeof[[]Ab]().idx.str()
	assert out[5] == '[]Ab'

	assert out[6] == 'c'
	assert out[7] == typeof[string]().idx.str()
	assert out[8] == 'string'

	assert out[9] == 'd'
	assert out[10] == typeof[map[string]int]().idx.str()
	assert out[11] == 'map[string]int'
}

fn encode_struct[T](val T) []string {
	mut out := []string{}
	$for field in T.fields {
		out << field.name
		out << typeof(val.$(field.name)).idx.str()
		out << typeof(val.$(field.name)).name
	}
	return out
}

// exploring `decode` options with nested structs

struct Parent {
	name  string
	age   int
	child Child
}

struct Child {
	name string
	age  int
}

fn inspect[T](t T) string {
	mut output_str := ''
	println('${T.name}')
	$for field in T.fields {
		val := t.$(field.name)
		$if field.typ is string {
			println('  ${field.name} = ${val}')
			output_str += '  ${field.name} = ${val}\n'
		} $else $if field.typ is int {
			println('  ${field.name} = ${val}')
			output_str += '  ${field.name} = ${val}\n'
		} $else {
			str := inspect(val)
			output_str += str
		}
	}
	return output_str
}

fn test_comptime_for_in_field_with_generic_fn() {
	p := Parent{
		name:  'parent'
		age:   30
		child: Child{
			name: 'child'
			age:  5
		}
	}
	ret := inspect(p)
	assert ret.contains('name = parent')
	assert ret.contains('age = 30')
	assert ret.contains('name = child')
	assert ret.contains('age = 5')
}

struct MyStruct {
	f_array_int    []int
	f_array_u8     []u8
	f_array_string []string
}

fn arrarr[T](x []T) string {
	$if T is $string {
		return 'arrarr string => ${x}'
	} $else $if T is u8 {
		return 'arrarr u8  => ${x}'
	} $else $if T is $int {
		return 'arrarr int  => ${x}'
	} $else {
		return 'arrarr unknown  => ${x}'
	}
}

fn test_comptime_for_selector_array() {
	x := MyStruct{
		f_array_int:    [10244]
		f_array_u8:     [u8(13)]
		f_array_string: ['hello', 'world']
	}
	mut out := ''
	$for f in MyStruct.fields {
		out += arrarr(x.$(f.name))
	}
	assert out == "arrarr int  => [10244]arrarr u8  => [13]arrarr string => ['hello', 'world']"
}

struct Test {
	b ?[]int
}

fn call_generic[U](val U) int {
	mut out := 0
	$for field in U.fields {
		variable := val.$(field.name)
		println(variable)
		for element in val.$(field.name) {
			dump(element)
			out += element
		}
	}
	return out
}

fn test_main() {
	test := Test{
		b: [1, 2, 3]
	}
	assert call_generic(test) == 6
}

struct StructWithFixedArrays {
	number u64
	bytes  [8]u8
	floats [4]f32
	name   string
	matrix [2][3]int
}

fn collect_field_info[T](t T) []string {
	mut info := []string{}
	$for f in T.fields {
		v := t.$(f.name)
		info << '${f.name}: ${v}'
	}
	return info
}

fn count_accessible_fields[T](t T) int {
	mut count := 0
	$for f in T.fields {
		_ := t.$(f.name)
		count++
	}
	return count
}

fn test_fixed_array_field_access() {
	test := StructWithFixedArrays{
		number: 42
		bytes:  [u8(1), 2, 3, 4, 5, 6, 7, 8]!
		floats: [f32(1.0), 2.0, 3.0, 4.0]!
		name:   'test'
		matrix: [[1, 2, 3]!, [4, 5, 6]!]!
	}

	info := collect_field_info(test)

	assert info.len == 5
	assert info[0].contains('number: 42')
	assert info[1].contains('bytes: [1, 2, 3, 4, 5, 6, 7, 8]')
	assert info[2].contains('floats: [1.0, 2.0, 3.0, 4.0]')
	assert info[3].contains('name: test')
	assert info[4].contains('matrix: [[1, 2, 3], [4, 5, 6]]')
}

fn test_nested_fixed_arrays() {
	test := StructWithFixedArrays{
		number: 100
		bytes:  [u8(10), 20, 30, 40, 50, 60, 70, 80]!
		floats: [f32(0.1), 0.2, 0.3, 0.4]!
		name:   'nested'
		matrix: [[10, 20, 30]!, [40, 50, 60]!]!
	}

	assert count_accessible_fields(test) == 5
}

fn test_fixed_array_comptime_iteration() {
	test := StructWithFixedArrays{
		number: 999
		bytes:  [u8(0), 1, 2, 3, 4, 5, 6, 7]!
		floats: [f32(1.1), 2.2, 3.3, 4.4]!
		name:   'iteration'
		matrix: [[100, 200, 300]!, [400, 500, 600]!]!
	}

	mut field_names := []string{}
	mut field_values := []string{}

	$for f in StructWithFixedArrays.fields {
		field_names << f.name
		val := test.$(f.name)
		field_values << '${val}'
	}
	assert field_names.len == 5
	assert field_values.len == 5

	assert 'number' in field_names
	assert 'bytes' in field_names
	assert 'floats' in field_names
	assert 'name' in field_names
	assert 'matrix' in field_names

	assert field_values[0].contains('999')
	assert field_values[3].contains('iteration')
}

struct GenericOptionFilter[T] {
mut:
	selector  ?T
	selector2 ?[]T
	selector3 ?[1]T
}

fn process_generic_option_field[T](val T) {
	_ = val
}

fn count_generic_option_fields[T](val T) int {
	mut count := 0
	$for f in T.fields {
		process_generic_option_field(val.$(f.name))
		count++
	}
	return count
}

fn test_comptime_for_generic_option_array_fields() {
	t := GenericOptionFilter[string]{
		selector:  'aa'
		selector2: ['a', 'b']
		selector3: ['z']!
	}
	assert count_generic_option_fields(t) == 3
}
