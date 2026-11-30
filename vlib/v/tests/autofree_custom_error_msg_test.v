// vtest vflags: -autofree
// Regression test for https://github.com/vlang/v/issues/33088. Under `-autofree`,
// main-module methods are emitted as `main__Recv_method`, but the `IError__msg` and
// `IError__code` dispatchers called `Recv__method`, an undeclared C function.

struct ParseError {
	Error
	pos int
}

fn (e ParseError) msg() string {
	return 'parse error at ${e.pos}'
}

fn (e ParseError) code() int {
	return e.pos
}

struct WrappedError {
	ParseError
}

fn fail(n int) ! {
	if n == 0 {
		return ParseError{
			pos: 3
		}
	}
	return WrappedError{
		ParseError: ParseError{
			pos: n
		}
	}
}

fn test_custom_error_msg_and_code() {
	fail(0) or {
		assert err.msg() == 'parse error at 3'
		assert err.code() == 3
		assert '${err}' == 'parse error at 3; code: 3'
	}
	fail(7) or {
		assert err.msg() == 'parse error at 7'
		assert err.code() == 7
	}
}
