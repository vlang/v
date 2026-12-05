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

fn ret[T](str string) !T {
	val := $if T is i8 {
		T(123)
	} $else {
		T(123)
	}
	return val
}

fn test_comptime_if_assigns_generic_result() {
	x := ret[f32]('1.0')!
	assert x == 123.0
}

struct CtType1 {
	item f32
}

struct CtType2 {
	item int
}

struct CtGenericThing[T] {
	part1 T
	part2 T
}

struct CtAnotherGenericThing[T] {
	part3 T
}

fn (thing CtGenericThing[T]) inline_weird() CtAnotherGenericThing[int] {
	$if T is CtType2 {
		return CtAnotherGenericThing[int]{thing.part1.item + thing.part2.item}
	} $else $if T is CtType1 {
		return CtAnotherGenericThing[int]{int(thing.part1.item + thing.part2.item)}
	} $else {
		$compile_error('unrecognised type')
	}
}

fn (thing CtGenericThing[T]) temp_var_weird() CtAnotherGenericThing[int] {
	result := thing.part1.item + thing.part2.item
	$if T is CtType2 {
		return CtAnotherGenericThing[int]{result}
	} $else $if T is CtType1 {
		return CtAnotherGenericThing[int]{int(result)}
	} $else {
		$compile_error('unrecognised type')
	}
}

fn test_comptime_if_generic_struct_init_selector() {
	thing1 := CtGenericThing{CtType1{1}, CtType1{2}}
	assert thing1.inline_weird().part3 == 3
	assert thing1.temp_var_weird().part3 == 3

	thing2 := CtGenericThing{CtType2{1}, CtType2{2}}
	assert thing2.inline_weird().part3 == 3
	assert thing2.temp_var_weird().part3 == 3
}

struct Symbol {
	name string
	file string
}

// the expected values come from the same `$if` forms with no local named after a
// flag, so the assertions hold on every host OS
fn expected_pick() string {
	return $if windows { 'win.c.v' } $else { 'nix.c.v' }
}

fn expected_chain() string {
	mut f := 'none'
	$if windows {
		f = 'win.c.v'
	} $else $if macos {
		f = 'macos.c.v'
	} $else {
		f = 'nix.c.v'
	}
	return f
}

fn test_flag_expr_with_struct_values_and_local_named_windows() {
	win := Symbol{'win', 'win.c.v'}
	nix := Symbol{'nix', 'nix.c.v'}
	windows := Symbol{'local', 'local.c.v'}
	own := $if windows { win } $else { nix }
	assert windows.name == 'local'
	assert own.file == expected_pick()
}

fn test_flag_expr_with_local_named_macos() {
	win := Symbol{'win', 'win.c.v'}
	nix := Symbol{'nix', 'nix.c.v'}
	want := $if macos { win.file } $else { nix.file }
	macos := 42
	own := $if macos { win } $else { nix }
	assert macos == 42
	assert own.file == want
}

fn test_flag_chain_statement_with_local_named_windows() {
	windows := true
	mut own_name := 'none'
	$if windows {
		own_name = 'win.c.v'
	} $else $if macos {
		own_name = 'macos.c.v'
	} $else {
		own_name = 'nix.c.v'
	}
	assert windows
	assert own_name == expected_chain()
}

fn test_flag_chain_statement_with_local_named_linux() {
	linux := 'local'
	mut own_name := 'none'
	$if windows {
		own_name = 'win.c.v'
	} $else $if linux {
		own_name = 'linux.c.v'
	} $else {
		own_name = 'nix.c.v'
	}
	assert linux == 'local'
	mut want := 'none'
	$if windows {
		want = 'win.c.v'
	} $else $if linux {
		want = 'linux.c.v'
	} $else {
		want = 'nix.c.v'
	}
	assert own_name == want
}
