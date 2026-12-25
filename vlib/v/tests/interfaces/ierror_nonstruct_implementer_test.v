type ErrorCode = int

fn (value ErrorCode) msg() string {
	return 'code ${int(value)}'
}

fn (value ErrorCode) code() int {
	return int(value)
}

type InheritedErrorCode = ErrorCode

enum ErrorKind {
	failed = 9
}

fn (value ErrorKind) msg() string {
	return 'kind ${int(value)}'
}

fn (value ErrorKind) code() int {
	return int(value)
}

fn explicit_alias_error() ! {
	return IError(ErrorCode(7))
}

fn implicit_alias_error() !string {
	return ErrorCode(8)
}

fn enum_error() ! {
	return ErrorKind.failed
}

fn test_nonstruct_ierror_result_returns() {
	mut failures := 0
	explicit_alias_error() or {
		assert err.msg() == 'code 7'
		assert err.code() == 7
		failures++
	}
	value := implicit_alias_error() or {
		assert err.msg() == 'code 8'
		assert err.code() == 8
		'fallback'
	}
	assert value == 'fallback'
	enum_error() or {
		assert err.msg() == 'kind 9'
		assert err.code() == 9
		failures++
	}
	assert failures == 2
}

fn test_nonstruct_ierror_casts_and_array_dispatch() {
	code := ErrorCode(11)
	errors := [IError(code), IError(&code), IError(InheritedErrorCode(12)), IError(ErrorKind.failed)]
	assert errors.map(it.msg()) == ['code 11', 'code 11', 'code 12', 'kind 9']
	assert errors.map(it.code()) == [11, 11, 12, 9]
}

fn test_error_alias_tag_in_array() {
	code := ErrorCode(7)
	values := [IError(code), IError(&code), IError(ErrorCode(9))]
	for i, value in values {
		assert value is ErrorCode
		assert value.code() == if i == 2 { 9 } else { 7 }
	}
}
