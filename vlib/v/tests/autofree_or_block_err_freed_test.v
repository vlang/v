// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree -gc none
// An or block frees the error it handles when it only reads `err`. A block that keeps
// the error, by returning or storing it, leaves it alone.
struct DetailError {
	Error
	detail string
}

fn (e DetailError) msg() string {
	return 'detail: ${e.detail}'
}

const eof_error = error('eof')

fn text(s string) string {
	return s.repeat(2)
}

fn next(i int) !int {
	if i >= 3 {
		return error('stop ${i}')
	}
	return i
}

fn detailed(i int) !int {
	if i >= 3 {
		return DetailError{
			detail: text('d')
		}
	}
	return i
}

fn eof(i int) !int {
	if i >= 1 {
		return eof_error
	}
	return i
}

fn maybe(i int) ?int {
	if i >= 1 {
		return none
	}
	return i
}

fn test_unused_error_on_break_and_value() {
	mut n := 0
	for i in 0 .. 10 {
		x := next(i) or { break }
		n += x
	}
	assert n == 3
	for i in 0 .. 5 {
		assert (next(i) or { 7 }) == if i >= 3 { 7 } else { i }
		assert (eof(i) or { 9 }) == if i >= 1 { 9 } else { 0 }
		assert (maybe(i) or { 8 }) == if i >= 1 { 8 } else { 0 }
	}
	assert eof_error.msg() == 'eof'
}

fn kind(i int) int {
	return detailed(i) or {
		if err is DetailError {
			1
		} else {
			2
		}
	}
}

fn test_error_checked_with_is() {
	for i in 3 .. 6 {
		assert kind(i) == 1
	}
}

fn wrapped(i int) !int {
	return next(i) or { return error('wrapped: ${err}') }
}

fn test_error_read_in_an_interpolation() {
	for i in 3 .. 6 {
		x := wrapped(i) or {
			assert err.msg() == 'wrapped: stop ${i}'
			assert '${err.code()}' == '0'
			-1
		}
		assert x == -1
	}
}

fn passed(i int) !int {
	return next(i) or { return err }
}

fn kept(i int, mut errs []IError) int {
	return next(i) or {
		errs << err
		-1
	}
}

fn detail_of(i int) string {
	detailed(i) or {
		if err is DetailError {
			return err.detail
		}
		return ''
	}
	return ''
}

fn test_error_kept_by_the_block() {
	mut errs := []IError{}
	for i in 3 .. 6 {
		x := passed(i) or {
			println('passed: ${err}')
			0
		}
		assert x == 0
		assert kept(i, mut errs) == -1
		assert detail_of(i) == 'dd'
	}
	assert errs.map(it.msg()) == ['stop 3', 'stop 4', 'stop 5']
}

fn borrowed_error(e IError) !int {
	return e
}

fn test_or_block_preserves_borrowed_error() {
	e := error('hey'.repeat(2))
	for _ in 0 .. 2 {
		borrowed_error(e) or { println(err.msg()) }
	}
	assert e.msg() == 'heyhey'
}
