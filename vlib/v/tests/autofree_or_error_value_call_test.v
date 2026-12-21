// vtest vflags: -autofree -gc none

// An or block whose value is the error to return keeps the statements that
// its call needs, such as the temporary of a built string argument.
fn mk(msg string, pos int) IError {
	return error('${msg} at ${pos}')
}

fn parse(s string) !int {
	if s == '' {
		return error('empty')
	}
	return s.len
}

fn wrap(s string) !int {
	return parse(s) or { mk('bad: ${err.msg()}', 3) }
}

fn test_or_error_value_with_built_argument() {
	assert wrap('ab') or { -1 } == 2
	wrap('') or {
		assert err.msg() == 'bad: empty at 3'
		return
	}
	assert false
}
