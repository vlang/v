struct Struct {
	s string
	i int
	f f64
}

fn test_for_if_fields_check() {
	tst := Struct{
		s: 'tst-s'
		i: 42
	}

	mut result := ''
	$for field in Struct.fields {
		$if field.typ is string || field.typ is string {
			if tst.$(field.name) == 'tst-s' {
				result += '|s'
			}
		} $else $if field.typ is int {
			if tst.$(field.name) == 42 {
				result += '|i'
			}
		} $else {
			result += '|f'
		}
	}
	println(result)

	assert result == '|s|i|f'
}

// A `$if` in a reflection loop is decided per item, also when a string literal in its
// condition contains brackets, operators or commas.
struct QuotedLiteralRoutes {}

fn (r QuotedLiteralRoutes) get_user() int {
	return 1
}

fn (r QuotedLiteralRoutes) list_users() int {
	return 2
}

fn test_literal_with_brackets() {
	mut hits := []string{}
	$for method in QuotedLiteralRoutes.methods {
		$if (method.name == 'a)b') {
			hits << 'close'
		}
		$if 'get(' != method.name && method.name == 'get_user' {
			hits << method.name
		}
		$if method.name !in ['x]', 'get_user'] {
			hits << method.name
		}
	}
	assert hits == ['get_user', 'list_users']
}

fn test_literal_with_operators() {
	mut hits := []string{}
	$for method in QuotedLiteralRoutes.methods {
		$if method.name == 'x || y' || method.name == 'list_users' {
			hits << method.name
		}
		$if method.name != 'a && b' && method.name == 'get_user' {
			hits << method.name
		}
	}
	assert hits == ['get_user', 'list_users']
}

fn test_literal_with_commas() {
	mut hits := []string{}
	$for method in QuotedLiteralRoutes.methods {
		$if method.name in ['x,get_user,y', 'none'] {
			hits << 'joined'
		}
		$if method.name in ['a,b', 'list_users'] {
			hits << method.name
		}
	}
	assert hits == ['list_users']
}

// A `$if` in a reflection loop can test the loop variable's string metadata with `.len`,
// `.starts_with()`, `.ends_with()` and `.contains()`.
@[table: 'users']
struct User {
	id    int
	name  string
	email string
}

struct Routes {}

fn (r Routes) get_user() int {
	return 1
}

fn (r Routes) list_users() int {
	return 2
}

fn (r Routes) delete_user(id int) int {
	return id
}

enum Color {
	red
	green
	dark_red
}

fn test_field_names() {
	mut names := []string{}
	$for field in User.fields {
		$if field.name.starts_with('e') || field.name.ends_with('d') {
			names << field.name
		}
	}
	assert names == ['id', 'email']
}

fn test_method_names() {
	mut names := []string{}
	$for method in Routes.methods {
		$if method.name.contains('user') && !method.name.starts_with('delete') {
			names << method.name
		}
	}
	assert names == ['get_user', 'list_users']
}

fn test_param_names() {
	mut names := []string{}
	$for method in Routes.methods {
		$for param in method.params {
			$if param.name.contains('i') {
				names << '${method.name}:${param.name}'
			}
		}
	}
	assert names == ['delete_user:id']
}

fn test_attribute_and_enum_value_names() {
	mut args := []string{}
	$for attr in User.attributes {
		$if attr.arg.ends_with('ers') {
			args << attr.arg
		}
	}
	assert args == ['users']
	mut reds := []string{}
	$for value in Color.values {
		$if value.name.ends_with('red') {
			reds << value.name
		} $else $if value.name.contains("'") {
			reds << 'quote'
		}
	}
	assert reds == ['red', 'dark_red']
}

fn test_name_len() {
	mut names := []string{}
	$for field in User.fields {
		$if field.name.len > 2 && field.name.len != 5 {
			names << field.name
		}
	}
	assert names == ['name']
	mut short := []string{}
	$for value in Color.values {
		$if value.name.len == 3 || value.name.len in [8] {
			short << value.name
		}
	}
	assert short == ['red', 'dark_red']
}

fn test_literals_with_brackets() {
	mut hits := []string{}
	$for method in Routes.methods {
		$if method.name.contains('(') || method.name.starts_with('get') {
			hits << method.name
		}
		$if (method.name.ends_with('s)')) {
			hits << 'paren'
		}
	}
	assert hits == ['get_user']
}

// A `$if` in a nested reflection loop can use the variables of both loops, also when
// the outer loop is over enum values or sum type variants.
struct Point {
	x int
	y string
}

enum Axis {
	x
	z
}

type Value = int | string

fn test_enum_value_and_field() {
	mut hits := []string{}
	$for v in Axis.values {
		$for dev in Point.fields {
			$if v.name == dev.name && dev.name != 'v.name' {
				hits << '${v.name}:${dev.name}'
			}
		}
	}
	assert hits == ['x:x']
}

fn test_variant_and_field() {
	mut hits := []string{}
	$for variant in Value.variants {
		$for field in Point.fields {
			$if variant.typ is int && field.name == 'x' {
				hits << 'int:${field.name}'
			} $else $if variant.typ is string && field.name.starts_with('y') {
				hits << 'string:${field.name}'
			}
		}
	}
	assert hits == ['int:x', 'string:y']
}

fn test_field_and_variant() {
	mut hits := []string{}
	$for field in Point.fields {
		$for variant in Value.variants {
			$if variant.typ is string && field.name == 'y' {
				hits << field.name
			}
		}
	}
	assert hits == ['y']
}

struct StringFieldHolder {
	a     int
	txt   string
	array []string
}

fn get_string[T](s T) string {
	$for field in T.fields {
		$if field.name == 'txt' {
			println(field.name)
			return s.$(field.name)
		}
	}
	return ''
}

fn test_comptime_if_selects_field_by_name() {
	s := StringFieldHolder{
		txt: 'hello'
	}
	assert get_string(s) == 'hello'
}

pub type Any = string | []Any | map[string]Any

pub fn decode_struct[T](value map[string]Any, mut t T) ! {
	$for f in T.fields {
		key := f.name
		vals := value[key] or { '' }
		if vals is string && vals != '' {
			$if f is string {
				t.$(f.name) = vals
			}
		} else if vals is map[string]Any {
			if f.is_struct {
				decode_struct(vals, mut t.$(f.name))!
			}
		} else if vals is []Any {
			$if f is $array {
				for val in vals {
					if val is map[string]Any {
						mut elem := array_element(t.$(f.name))
						$if elem is $struct {
							decode_struct(val, mut elem)!
							t.$(f.name) << elem
						}
					}
				}
			}
		}
	}
}

fn array_element[T](a []T) T {
	return T{}
}

struct Element {
	name string
}

struct Set {
	name  string
	elems []Element
}

struct Tree {
	name     string
	children []Tree
}

const set_any = {
	'name':  Any('1')
	'elems': Any([
		Any({
			'name': Any('2')
		}),
		{
			'name': Any('3')
		},
	])
}
const tree_any = {
	'name':     Any('1')
	'children': Any([
		Any({
			'name': Any('2')
		}),
		{
			'name': Any('3')
		},
	])
}

fn test_comptime_for_decodes_nested_struct_fields() {
	mut set := Set{}
	decode_struct(set_any, mut set)!
	assert set.name == '1'
	assert set.elems[0].name == '2'
	assert set.elems[1].name == '3'

	mut tree := Tree{}
	decode_struct(tree_any, mut tree)!
	assert tree.name == '1'
	assert tree.children[0].name == '2'
	assert tree.children[1].name == '3'
}

struct NamedMemberUser {
	name string
	age  int
}

fn (u NamedMemberUser) a() {}

fn (u NamedMemberUser) b() {}

fn (u NamedMemberUser) c() {}

fn test_method_name() {
	mut out := []string{}
	$for field in NamedMemberUser.methods {
		$if field.name == 'b' {
			out << 'ok'
		}
	}
	assert out.len == 1
}

fn test_field_name() {
	mut out := []string{}
	$for field in NamedMemberUser.fields {
		$if field.name == 'name' {
			out << 'ok'
		}
	}
	assert out.len == 1
}

struct SlicedNames {
	id   int
	name string
}

// A slice can stand on the left side of an operator.
fn test_for_if_sliced_field_name() {
	mut result := []string{}
	$for field in SlicedNames.fields {
		$if field.name[0..1] == 'i' {
			result << '${field.name} =='
		}
		$if field.name[0..1] != 'i' {
			result << '${field.name} !='
		}
		$if field.name[..2] in ['id', 'xy'] {
			result << '${field.name} in'
		}
		$if field.name[0..1] == 'n' && field.name.len == 4 {
			result << '${field.name} &&'
		}
	}
	assert result == ['id ==', 'id in', 'name !=', 'name &&']
}
