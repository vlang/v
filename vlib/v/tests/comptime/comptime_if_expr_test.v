import os

const version = 123
const disable_opt_features = true

// Note: the `unknown_fn()` calls are here on purpose, to make sure that anything
// that doesn't match a compile-time condition is not even parsed.
fn test_ct_expressions() {
	mut result := ''
	foo := version
	bar := foo
	$if bar == 123 {
		result += 'a'
		assert true
	} $else {
		unknown_fn()
	}

	$if bar != 123 {
		unknown_fn()
	} $else $if bar != 124 {
		result += 'b'
		assert true
	} $else {
		unknown_fn()
	}

	$if !disable_opt_features {
		unknown_fn()
	} $else {
		result += 'c'
		assert true
	}
	assert result == 'abc'
}

fn generic_t_is[O]() O {
	$if O is string {
		return "It's a string!"
	} $else {
		return O{}
	}
	return O{}
}

struct GenericTIsTest {}

fn test_generic_t_is() {
	assert generic_t_is[string]() == "It's a string!"
	assert generic_t_is[GenericTIsTest]() == GenericTIsTest{}
}

fn generic_t_is2[T]() ?T {
	$if T is string {
		return "It's a string!"
	} $else {
		return T{}
	}
}

fn test_generic_t_is2() {
	res := generic_t_is2[string]() or {
		assert false
		''
	}
	res2 := generic_t_is2[GenericTIsTest]() or {
		assert false
		GenericTIsTest{}
	}
	assert res == "It's a string!"
	assert res2 == GenericTIsTest{}
}

fn generic_t_is3[T](raw_data string) ?T {
	$if T is string {
		return ''
	}
	return T{}
}

fn test_generic_t_is3() {
	res := generic_t_is3[GenericTIsTest]('') or {
		assert false
		GenericTIsTest{}
	}
	assert res == GenericTIsTest{}
}

fn generic_t_is_with_else[T](raw_data string) ?T {
	$if T is string {
		return raw_data
	} $else {
		return T{}
	}
}

fn test_generic_t_is_with_else() {
	res := generic_t_is_with_else[GenericTIsTest]('') or {
		assert false
		GenericTIsTest{}
	}
	assert res == GenericTIsTest{}
	str := generic_t_is_with_else[string]('test') or {
		assert false
		''
	}
	assert str == 'test'
}

fn generic_t_is_with_else_if[T]() []string {
	mut fields := []string{}
	$for field in T.fields {
		$if field.typ is string {
			fields << field.name
		} $else $if field.typ is int {
			fields << field.name
		}
	}
	return fields
}

struct User {
	name string
	age  int
}

fn test_generic_t_is_with_else_if() {
	x := generic_t_is_with_else_if[User]()
	assert x == ['name', 'age']
}

struct EmptyStruct {
	b []string
pub:
	a int
}

fn encode_struct[T](val T) {
	mut result := map[string][]string{}
	$for field in T.fields {
		result[field.name] = []string{}
		$if field.is_array == false {
			result[field.name] << '> is not array'
		} $else {
			result[field.name] << '> is array'
		}
		$if !field.is_array {
			result[field.name] << '>> is not array'
		} $else $if field.is_pub {
			result[field.name] << '>> is public'
		} $else {
			result[field.name] << '>> is array'
		}
		$if field.is_array {
			result[field.name] << '>>> is array'
		} $else {
			result[field.name] << '>>> is not array'
		}
		$if field.is_shared {
			result[field.name] << '>>>> is shared'
		} $else $if field.is_pub {
			result[field.name] << '>>>> is pub'
		}
	}
	result['bool'] = []string{}
	$if !false {
		result['bool'] << '1'
	}
	$if !true {
		result['bool'] << '2'
	}
	$if true {
		result['bool'] << '3'
	}
	$if false {
		result['bool'] << '4'
	}

	assert result['a'].len == 4
	assert result['b'].len == 3
	assert result['bool'].len == 2

	assert result['a'][0] == '> is not array'
	assert result['a'][1] == '>> is not array'
	assert result['a'][2] == '>>> is not array'
	assert result['a'][3] == '>>>> is pub'

	assert result['b'][0] == '> is array'
	assert result['b'][1] == '>> is array'
	assert result['b'][2] == '>>> is array'

	assert result['bool'][0] == '1'
	assert result['bool'][1] == '3'
}

fn test_main() {
	encode_struct(EmptyStruct{})
}

fn write[T](out T) string {
	$if T.typ is bool {
		println('FOO')
		return 'FOO'
	} $else $if T.typ !is bool {
		println('BAR')
		return 'BAR'
	}
	return 'EMPTY'
}

fn test_comptime_if_expr_generic_typ_is_type() {
	mut val := false
	ret := write[bool](val)
	assert ret == 'FOO'
}

const msg = $if windows {
	'windows, eh?'
} $else {
	'ok, then'
}

fn test_comptime_if_in_const_decl() {
	println(msg)
	assert msg.len > 0
}

struct Foo {
	text string = $if linux {
		'linux'
	} $else {
		println('else')
		'else'
	}
}

fn test_comptime_if_expr_in_struct_field_default() {
	f := Foo{}
	println(f)
	assert f.text.len > 0
}

fn test_comptime_if_expr_with_result_call() {
	config_dir := $if windows {
		os.home_dir()
	} $else {
		os.config_dir() or { os.home_dir() }
	}
	println(config_dir)
	assert true
}
