struct Struct {
mut:
	a string
	b int
}

fn decode_string[T](mut value T) {
	value = 'gg'
}

fn decode_string_int[T](mut value T) {
	value = 123
}

fn decode[T]() T {
	key := 'a'
	mut result := T{}
	$for field in T.fields {
		$if field.typ is string {
			decode_string(mut result.$(field.name))
		} $else $if field.typ is int {
			decode_string_int(mut result.$(field.name))
		}
	}
	return result
}

fn test_main() {
	assert decode[Struct]() == Struct{
		a: 'gg'
		b: 123
	}
}

struct OptionStruct {
mut:
	v ?int
}

fn decode_option_int[T](mut value T) {
	$if T is int {
		value = 42
	}
}

fn decode_option[T]() T {
	mut result := T{}
	$for field in T.fields {
		$if field.typ is $option {
			decode_option_int(mut result.$(field.name)?)
		}
	}
	return result
}

fn test_comptime_option_payload_mut_generic() {
	result := decode_option[OptionStruct]()
	assert result.v? == 42
}

struct AnyStruct[T] {
	val T
}

fn decode_struct[T]() T {
	mut typ := T{}
	$for field in T.fields {
		typ.$(field.name) = decode_field(typ.$(field.name))
	}
	return typ
}

fn decode_field[T](_ T) T {
	mut field := T{}
	return field
}

type Any = int | string | []Any

fn test_comptime_assigns_generic_return_to_reflected_field() {
	decode_struct[AnyStruct[Any]]()
	decode_struct[AnyStruct[[]Any]]()
}

struct TestObj {
mut:
	a int
	b int
}

fn test_comptime_mutates_reflected_field_in_closure() {
	x := &TestObj{
		a: 1
		b: 1
	}
	$for field in TestObj.fields {
		run_fn(fn [x, field] () {
			(*x).$(field.name) += 1
		})
	}
	assert x.a == 2
	assert x.b == 2
}

fn run_fn(f fn ()) {
	f()
}
