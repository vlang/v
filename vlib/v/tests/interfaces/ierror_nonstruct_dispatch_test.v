type NumericError = int

fn (err NumericError) msg() string {
	return 'code ${int(err)}'
}

fn (err NumericError) code() int {
	return int(err)
}

type InheritedNumericError = NumericError

enum NamedError {
	missing = 19
}

fn (err NamedError) msg() string {
	return err.str()
}

fn (err NamedError) code() int {
	return int(err)
}

enum WideError as i64 {
	huge = 4294967296
}

fn (err WideError) msg() string {
	return '${i64(err)}'
}

fn (err WideError) code() int {
	return 17
}

struct PointerError {
	value int
}

fn (err PointerError) msg() string {
	return 'pointer ${err.value}'
}

fn (err PointerError) code() int {
	return err.value
}

type PointerErrorAlias = &PointerError

fn fail_with_numeric_error() ! {
	return IError(NumericError(7))
}

fn fail_with_implicit_numeric_error() !string {
	return NumericError(8)
}

fn fail_with_enum_error() ! {
	return NamedError.missing
}

fn numeric_error_as_success() !NumericError {
	return NumericError(11)
}

fn test_nonstruct_ierror_method_dispatch() {
	numeric := IError(NumericError(7))
	assert numeric.msg() == 'code 7'
	assert numeric.code() == 7
	assert numeric is NumericError

	inherited := IError(InheritedNumericError(9))
	assert inherited.msg() == 'code 9'
	assert inherited.code() == 9
	assert inherited is InheritedNumericError

	named := IError(NamedError.missing)
	assert named.msg() == 'missing'
	assert named.code() == 19
	assert named is NamedError

	wide := IError(WideError.huge)
	assert wide.msg() == '4294967296'
	assert wide.code() == 17
	assert wide is WideError

	pointer := PointerErrorAlias(&PointerError{ value: 42 })
	boxed_pointer := IError(pointer)
	assert boxed_pointer.msg() == 'pointer 42'
	assert boxed_pointer.code() == 42
}

fn test_nonstruct_ierror_result_return() {
	mut failed := false
	fail_with_numeric_error() or {
		failed = true
		assert err.msg() == 'code 7'
		assert err.code() == 7
	}
	assert failed
	failed = false
	_ := fail_with_implicit_numeric_error() or {
		failed = true
		assert err.msg() == 'code 8'
		assert err.code() == 8
		''
	}
	assert failed
	failed = false
	fail_with_enum_error() or {
		failed = true
		assert err.msg() == 'missing'
		assert err.code() == 19
	}
	assert failed

	value := numeric_error_as_success() or { panic(err) }
	assert value == NumericError(11)
}

type FirstErrorAlias = PointerError
type SecondErrorAlias = FirstErrorAlias

fn box_inherited_error(value SecondErrorAlias) IError {
	return IError(value)
}

fn test_nested_alias_inherits_struct_error_methods() {
	boxed := box_inherited_error(SecondErrorAlias(FirstErrorAlias(PointerError{ value: 23 })))
	assert boxed.msg() == 'pointer 23'
	assert boxed.code() == 23
}
