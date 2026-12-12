struct LiteralError {
	Error
	code int
}

fn (e LiteralError) msg() string {
	return 'literal error ${e.code}'
}

fn (e LiteralError) code() int {
	return e.code
}

struct BareError {
	Error
}

fn (e BareError) msg() string {
	return 'bare error'
}

struct MethodsOnlyError {}

fn (e MethodsOnlyError) msg() string {
	return 'methods only'
}

fn (e MethodsOnlyError) code() int {
	return 7
}

type LiteralErrorAlias = IError

struct ErrorBag {
mut:
	errs []IError
}

fn test_append_struct_literal_to_ierror_array() {
	mut out := []IError{}
	out << BareError{}
	out << LiteralError{
		code: 1
	}
	out << &LiteralError{
		code: 2
	}
	out << MethodsOnlyError{}
	assert out.map(it.msg()) == ['bare error', 'literal error 1', 'literal error 2', 'methods only']
	assert out.map(it.code()) == [0, 1, 2, 7]
	err := out[1]
	if err is LiteralError {
		assert err.code == 1
	} else {
		assert false
	}
}

fn test_append_struct_literal_to_ierror_array_field_and_alias() {
	mut bag := ErrorBag{}
	bag.errs << LiteralError{
		code: 3
	}
	assert bag.errs[0].msg() == 'literal error 3'
	mut aliased := []LiteralErrorAlias{}
	aliased << LiteralError{
		code: 4
	}
	assert aliased[0].msg() == 'literal error 4'
}

fn test_insert_prepend_and_append_many_struct_literals_to_ierror_array() {
	mut out := []IError{}
	out.insert(0, LiteralError{ code: 5 })
	out.prepend(LiteralError{ code: 6 })
	out << [LiteralError{
		code: 7
	}]
	assert out.map(it.msg()) == ['literal error 6', 'literal error 5', 'literal error 7']
}

fn test_ierror_array_literals_with_struct_literal_elements() {
	errs := [IError(LiteralError{ code: 8 }), LiteralError{
		code: 9
	}]
	assert errs[1].msg() == 'literal error 9'
	fixed := [IError(LiteralError{ code: 10 }), LiteralError{
		code: 11
	}]!
	assert fixed[1].msg() == 'literal error 11'
}

fn test_ierror_map_values_from_struct_literals() {
	mut by_name := map[string]IError{}
	by_name['a'] = LiteralError{
		code: 12
	}
	assert by_name['a'] or { panic('missing') }.msg() == 'literal error 12'
	literal := {
		'b': IError(LiteralError{ code: 13 })
		'c': LiteralError{
			code: 14
		}
	}
	assert literal['c'] or { panic('missing') }.msg() == 'literal error 14'
}
