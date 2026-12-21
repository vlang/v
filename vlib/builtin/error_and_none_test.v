// Tests for the error and none helpers in chan_option_result.v.
module builtin

fn test_error_message_and_code() {
	e := error('boom')
	assert e.msg() == 'boom'
	assert e.code() == 0
	assert e.str() == 'boom'
	e2 := error_with_code('bad', 7)
	assert e2.msg() == 'bad'
	assert e2.code() == 7
	assert e2.str() == 'bad; code: 7'
	m := MessageError{
		msg:  'direct'
		code: 3
	}
	assert m.str() == 'direct; code: 3'
	assert m.msg() == 'direct'
	assert m.code() == 3
	m0 := MessageError{
		msg: 'plain'
	}
	assert m0.str() == 'plain'
}

fn test_empty_error_and_none_str() {
	e := Error{}
	assert e.msg() == ''
	assert e.code() == 0
	assert IError(e).str() == ''
	assert none__.str() == 'none'
	assert none__ is None__
}

fn test_message_error_free() {
	mut m := MessageError{
		msg: 'a' + 'b'
	}
	unsafe { m.free() }
}
