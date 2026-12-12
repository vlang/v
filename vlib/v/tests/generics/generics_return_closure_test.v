fn vectorize[T](op fn (T) T) fn ([]T) []T {
	return fn [op] [T](values []T) []T {
		mut result := []T{len: values.len}
		for i in 0 .. values.len {
			result[i] = op(values[i])
		}
		return result
	}
}

fn add_one1(x f64) f64 {
	return x + 1
}

fn add_one2(x int) int {
	return x + 1
}

fn test_generic_return_generic_closure() {
	vadd1 := vectorize[f64](add_one1)
	v1 := [1.0, 2, 3, 4]
	println(vadd1(v1))
	assert vadd1(v1) == [2.0, 3, 4, 5]

	vadd2 := vectorize[int](add_one2)
	v2 := [1, 2, 3, 4]
	println(vadd2(v2))
	assert vadd2(v2) == [2, 3, 4, 5]
}

fn result_closure_u64_source() !u64 {
	return u64(0)
}

fn result_closure_enabled() bool {
	return true
}

fn result_closure_disabled() bool {
	return false
}

fn result_closure_choice() int {
	return 0
}

struct ResultClosureField[T] {
	value   u64
	payload T
}

fn make_result_closure_with_local_if_propagation[T]() fn () !T {
	return fn [T]() !T {
		x := if result_closure_enabled() {
			u64(0)
		} else {
			result_closure_u64_source()!
		}
		assert x == u64(0)
		return T(0)
	}
}

fn make_result_closure_with_local_if_or_block[T]() fn () !T {
	return fn [T]() !T {
		x := if result_closure_disabled() {
			u64(1)
		} else {
			result_closure_u64_source() or { u64(1) }
		}
		assert x == u64(0)
		return T(0)
	}
}

fn make_result_closure_with_local_match_propagation[T]() fn () !T {
	return fn [T]() !T {
		x := match result_closure_choice() {
			0 { u64(0) }
			else { result_closure_u64_source()! }
		}

		assert x == u64(0)
		return T(0)
	}
}

fn make_result_closure_returning_if[T]() fn () !T {
	return fn [T]() !T {
		return if result_closure_enabled() {
			T(0)
		} else {
			T(1)
		}
	}
}

fn make_result_closure_returning_match[T]() fn () !T {
	return fn [T]() !T {
		return match result_closure_choice() {
			0 { T(0) }
			else { T(1) }
		}
	}
}

fn make_result_struct_returning_if_field[T](payload T) !ResultClosureField[T] {
	return ResultClosureField[T]{
		value:   if result_closure_enabled() {
			u64(0)
		} else {
			result_closure_u64_source()!
		}
		payload: payload
	}
}

fn make_result_struct_returning_if_field_or_block[T](payload T) !ResultClosureField[T] {
	return ResultClosureField[T]{
		value:   if result_closure_disabled() {
			u64(1)
		} else {
			result_closure_u64_source() or { u64(1) }
		}
		payload: payload
	}
}

fn test_generic_result_closure_local_if_with_propagation() {
	f_int := make_result_closure_with_local_if_propagation[int]()
	assert f_int()! == 0

	f_u64 := make_result_closure_with_local_if_propagation[u64]()
	assert f_u64()! == u64(0)
}

fn test_generic_result_closure_local_if_with_or_block() {
	f := make_result_closure_with_local_if_or_block[int]()
	assert f()! == 0
}

fn test_generic_result_closure_local_match_with_propagation() {
	f := make_result_closure_with_local_match_propagation[int]()
	assert f()! == 0
}

fn test_generic_result_closure_return_if_and_match() {
	if_int := make_result_closure_returning_if[int]()
	assert if_int()! == 0
	if_u64 := make_result_closure_returning_if[u64]()
	assert if_u64()! == u64(0)

	match_int := make_result_closure_returning_match[int]()
	assert match_int()! == 0
	match_u64 := make_result_closure_returning_match[u64]()
	assert match_u64()! == u64(0)
}

fn test_generic_result_struct_return_if_field() {
	field_int := make_result_struct_returning_if_field[int](1)!
	assert field_int.value == u64(0)
	assert field_int.payload == 1

	field_u64 := make_result_struct_returning_if_field_or_block[u64](u64(2))!
	assert field_u64.value == u64(0)
	assert field_u64.payload == u64(2)
}

fn vectorize_f64(op fn (f64) f64) fn ([]f64) []f64 {
	return fn [op] (values []f64) []f64 {
		mut result := []f64{len: values.len}
		for i in 0 .. values.len {
			result[i] = op(values[i])
		}
		return result
	}
}

fn add_one_f64(x f64) f64 {
	return x + 1
}

fn test_return_generic_closure_f64() {
	vadd1 := vectorize_f64(add_one_f64)
	v1 := [1.0, 2, 3, 4]
	println(vadd1(v1))
	assert vadd1(v1) == [2.0, 3, 4, 5]
}

fn vectorize_int(op fn (int) int) fn ([]int) []int {
	return fn [op] (values []int) []int {
		mut result := []int{len: values.len}
		for i in 0 .. values.len {
			result[i] = op(values[i])
		}
		return result
	}
}

fn add_one_int(x int) int {
	return x + 1
}

fn test_return_generic_closure_int() {
	vadd1 := vectorize_int(add_one_int)
	v1 := [1, 2, 3, 4]
	println(vadd1(v1))
	assert vadd1(v1) == [2, 3, 4, 5]
}

struct ParserResult[O] {
	i []u8
	o O
}

type Parser[O] = fn ([]u8) !ParserResult[O]

type Mapper[O] = fn ([]u8) O

fn take_part(count int) Parser[[]u8] {
	return fn [count] (i []u8) !ParserResult[[]u8] {
		if i.len < count {
			return error('invalid input length')
		}
		return ParserResult[[]u8]{
			i: i[count..]
			o: i[..count]
		}
	}
}

fn map_parser[O](p Parser[[]u8], f Mapper[O]) Parser[O] {
	return fn [p, f] [O](i []u8) !ParserResult[O] {
		r := p(i)!
		return ParserResult[O]{
			i: r.i
			o: f[O](r.o)
		}
	}
}

fn first_byte_value(input []u8) int {
	return int(input[0])
}

fn test_return_closure_generic_struct_result() {
	parser := map_parser[int](take_part(2), first_byte_value)
	result := parser('ab_rest'.bytes()) or {
		assert false
		return
	}
	assert result.o == int(`a`)
	assert result.i == '_rest'.bytes()
}

fn setter[T](mut m map[T]int) fn (T, int) {
	return fn [mut m] [T](x T, k int) {
		m[x] = k
	}
}

fn test_generics_closure_fn() {
	mut m := {
		f32(0.1): 1
	}

	f := setter(mut m)
	f(0.2, 2)

	println(m)
	assert m == {
		f32(0.1): 1
		0.2:      2
	}
}

fn abc[T](x T) fn (p T) T {
	return fn [x] [T](p T) T {
		return p * x
	}
}

fn test_generic_closures_with_different_generic_types() {
	f := abc[int](12345)
	a := f(2)
	dump(a)
	assert a == 24690

	g := abc[u8](5)
	b := g(2)
	dump(b)
	assert b == 10
}

struct ParseResult[T] {
	result T
	rest   string
}

type ParseFunction[T] = fn (string) !ParseResult[T]

fn literal(l string) ParseFunction[string] {
	return fn [l] (input string) !ParseResult[string] {
		if !input.starts_with(l) {
			return error(input)
		}
		return ParseResult[string]{
			result: l
			rest:   input.all_after_first(l)
		}
	}
}

fn wrap_parser[T](parser ParseFunction[T]) ParseFunction[T] {
	return fn [parser] [T](input string) !ParseResult[T] {
		return parser[T](input)
	}
}

fn test_function_parameter_inside_generic_closure() {
	parser := literal('ab')
	wrapped := wrap_parser[string](parser)
	result := wrapped('abcd')!
	assert result.result == 'ab'
	assert result.rest == 'cd'
}
