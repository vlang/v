interface Abc {}

enum EnumTest {
	a
	b
}

type Alias = Abc

type Sumtype = int | string

struct Foo {}

fn dummy_fn() {}

struct Test {
	a Abc
	b map[string]string
	c []int
	d EnumTest
	e int
	f f64
	g Alias
	h Foo
	i fn () = dummy_fn
	j Sumtype
	k ?int
}

fn test_comptime_types() {
	mut i := 0
	mut a := 0
	mut m := 0
	mut e := 0
	mut c_int := 0
	mut c_float := 0
	mut c_alias := 0
	mut c_struct := 0
	mut c_fn := 0
	mut c_sum := 0
	mut c_option := 0
	mut fixeda := 0
	$for f in Test.fields {
		$if f.typ is $alias {
			c_alias++
		} $else $if f.typ is $interface {
			i++
		} $else $if f.typ is $array_fixed {
			fixeda++
		} $else $if f.typ is $array {
			a++
		} $else $if f.typ is $map {
			m++
		} $else $if f.typ is $enum {
			e++
		} $else $if f.typ is $int {
			c_int++
		} $else $if f.typ is $float {
			c_float++
		} $else $if f.typ is $struct {
			c_struct++
		} $else $if f.typ is $function {
			c_fn++
		} $else $if f.typ is $sumtype {
			c_sum++
		} $else $if f.typ is $option {
			c_option++
		}
	}
	assert i == 1
	assert a == 1
	assert m == 1
	assert e == 1
	assert fixeda == 0
	assert c_int == 1
	assert c_float == 1
	assert c_alias == 1
	assert c_struct == 1
	assert c_fn == 1
	assert c_sum == 1
	assert c_option == 1
}

struct TestStruct {
	test string
}

fn test[T](val T) string {
	$if T is $struct {
		$for attribute in T.fields {
			$if attribute.name == 'test' {
				$if val.test in [u32, i32, $int] {
					return 'struct field ${typeof(val.test).name}'
				} $else {
					return 'got type: ${typeof(val.test).name}'
				}
			}
		}
		return 'no test field in struct'
	} $else {
		return 'empty'
	}
}

fn test_comptime_reflected_value_type_membership() {
	assert test(TestStruct{'7'}) == 'got type: string'
}

struct Another {
	a [3]int
	b [4]u8
	c [2]u32
}

fn test_comptime_reflection_over_fixed_array_fields() {
	$for f in Another.fields {
	}
	assert true
}

struct OptionalFields {
	a ?int
	b ?f64
	c ?string
	d int
	e f64
	f string
}

fn test_option_comptime() {
	mut opts := []string{}
	$for f in OptionalFields.fields {
		$if f.typ is $option {
			opts << f.name
		}
	}
	assert opts == ['a', 'b', 'c']
}

struct Options {
	a ?string
	b ?int
	c ?f64
}

fn unwrap_not_none_field_types[T](t T) []string {
	mut arr := []string{}
	$for f in T.fields {
		v := t.$(f.name)
		$if f is $option {
			if v != none {
				arr << '${typeof(v).name}:${f.name}=`${v}`'

				w := v // assign

				$if w is string {
					t_string(w) // fn call with string value
				}

				t_generic(w) // fn call with generic value
			}
		}
	}
	return arr
}

fn t_string(s string) {
	assert s == 'x'
}

fn t_generic[T](t T) {
	$if t is int {
		assert t == 1
		return
	}
	$if t is f64 {
		assert t == 2.3
		return
	}
	$if t is string {
		t_string(t)
		return
	}
	assert false
}

fn test_comptime_unwrap_typed_option_fields() {
	arr := unwrap_not_none_field_types(Options{
		a: 'x'
		b: 1
		c: 2.3
	})
	assert arr.join(' ') == 'string:a=`x` int:b=`1` f64:c=`2.3`'
}

type TypeCheckSum = f64 | int

struct TypeMembershipFields {
	a int
	b []string
	c f64
	d TypeCheckSum
	e map[string]string
	f struct {}
}

fn check[T](val T) string {
	$if T in [$array, $struct] {
		return 'array or struct'
	} $else $if T in [u8, u16, u32] {
		return 'unsigned int'
	} $else $if T in [int, $int] {
		return 'int'
	} $else $if T in [$float, f64, f32] {
		return 'f64'
	} $else $if T in [$map, map] {
		return 'map'
	} $else $if T in [TypeCheckSum, TypeCheckSum] {
		return 'Abc'
	} $else $if T in [$sumtype, TypeCheckSum] {
		return 'sumtype'
	}

	return ''
}

fn check_not[T](val T) string {
	mut str := string{}
	$if T !in [$array, $array] {
		str += '1'
	}
	$if T !in [u8, u16, u32] {
		str += '2'
	}
	$if T !in [int, $int] {
		str += '3'
	}
	$if T !in [$float, f64, f32] {
		str += '4'
	} $else $if T !in [$map, map] {
		str += '5'
	} $else $if T !in [TypeCheckSum, TypeCheckSum] {
		str += '6'
	} $else $if T !in [$sumtype, TypeCheckSum] {
		str += '7'
	}

	return str
}

fn test_in() {
	var := TypeMembershipFields{
		a: 1
		b: ['foo']
		c: 1.2
		d: 1
		e: {
			'a': 'b'
		}
	}
	assert check(var) == 'array or struct'
	assert check(var.a) == 'int'
	assert check(var.b) == 'array or struct'
	assert check(var.c) == 'f64'
	assert check(var.d) == 'Abc'
	assert check(var.e) == 'map'
	assert check(var.f) == 'array or struct'
	assert check(TypeMembershipFields{}) == 'array or struct'
}

fn test_not_in() {
	var := TypeMembershipFields{
		a: 1
		b: ['foo']
		c: 1.2
		d: 1
		e: {
			'a': 'b'
		}
	}
	assert check_not(var) == '1234'
	assert check_not(var.a) == '124'
	assert check_not(var.b) == '234'
	assert check_not(var.c) == '1235'
	assert check_not(var.d) == '1234'
	assert check_not(var.e) == '1234'
	assert check_not(var.f) == '1234'
	assert check_not(TypeMembershipFields{}) == '1234'
}

struct Aa {
	sub AliasType
}

type AliasType = Bb

struct Bb {
	a int
}

fn encode_struct[U](val U, mut out []string) []string {
	$for field in U.fields {
		encode_struct(val.$(field.name), mut out)
		out << field.str()
	}
	return out
}

fn test_comptime_reflection_recurses_into_alias_fields() {
	aa := Aa{}
	mut out := []string{}
	assert encode_struct(aa, mut out).len == 2
}

type StringAlias = string
type BoolAlias = bool
type IntAlias = int

struct Decoder {
	json string
}

// decode selects the parser using the unaliased type of T.
pub fn decode[T](val string) !T {
	mut decoder := Decoder{
		json: val
	}

	mut result := T{}
	decoder.decode_value(mut result)!
	return result
}

fn (mut decoder Decoder) decode_value[T](mut val T) ! {
	$if T.unaliased_typ is string {
	} $else $if T.unaliased_typ in [$int, $float, $enum] {
		bytes := unsafe { decoder.json.str.vbytes(decoder.json.len) }
		unsafe {
			string_buffer_to_generic_number(mut val, bytes)
		}
	} $else {
		return error('cannot encode value with ${typeof(val).name} type')
	}
}

// string_buffer_to_generic_number parses an integer into the requested type.
@[direct_array_access; unsafe]
pub fn string_buffer_to_generic_number[T](mut result T, data []u8) {
	$if T is $option {
	} $else $if T.unaliased_typ is string {
		panic('should not happens')
	} $else $if T.unaliased_typ is $int {
		mut is_negative := false
		for ch in data {
			if ch == `-` {
				is_negative = true
				continue
			}
			digit := T(ch - `0`)
			result = T(*result * 10 + digit)
		}
		if is_negative {
			result *= -1
		}
	} $else {
		panic('unsupported type ${typeof[T]().name}')
	}
}

fn test_comptime_unaliased_types_in_decoder() {
	value := '1234567890123456789'
	_ := decode[int](value)!
	_ := decode[IntAlias](value)!
	_ := decode[StringAlias]('"abcd"')!
	_ := decode[int](value)!
	_ := decode[string]('"abcd"')!

	assert true
}
