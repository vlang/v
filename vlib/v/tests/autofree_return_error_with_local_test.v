// vtest vflags: -autofree -gc none
// A local passed to `error()` or `error_with_code()` in a return moves into the returned
// error: it must not be freed at the return.
fn text(s string) string {
	return s.repeat(2)
}

fn parse(s string) !int {
	if s.len < 2 {
		return error('p1: bad')
	}
	return s.len
}

fn run(s string) !int {
	n := parse(s) or {
		mut message := err.msg()
		message = message.replace('p1:', 'line 7:')
		return error(message)
	}
	return n
}

fn run_loop(s string, names []string) !int {
	n := parse(s) or {
		mut message := err.msg()
		for name in names {
			message = message.replace('p1', name)
		}
		return error_with_code(message, 3)
	}
	return n
}

fn fail(s string) ! {
	mut message := text(s)
	message = message.replace('a', 'b')
	return error(message)
}

fn make_error(s string) IError {
	message := text(s)
	return error(message)
}

fn test_or_block_returns_error_with_local() {
	run('x') or {
		assert err.msg() == 'line 7: bad'
		return
	}
	assert false
}

fn test_or_block_changes_local_in_loop() {
	run_loop('x', [text('q')]) or {
		assert err.msg() == 'qq: bad'
		assert err.code() == 3
		return
	}
	assert false
}

fn test_return_error_with_local() {
	fail('a') or {
		assert err.msg() == 'bb'
		return
	}
	assert false
}

fn test_return_ierror_with_local() {
	e := make_error('m')
	assert e.msg() == 'mm'
}
