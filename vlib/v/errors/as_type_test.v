module errors

struct CustomError {
	code int
}

fn (e CustomError) msg() string {
	return 'custom error ${e.code}'
}

fn (e CustomError) code() int {
	return e.code
}

// OtherError embeds MessageError and implements msg on its pointer receiver,
// matching how V represents pointer-based custom errors.
struct OtherError {
	MessageError
	text string
}

fn (e &OtherError) msg() string {
	return e.text
}

fn fail_other() ! {
	return &OtherError{ text: 'nope' }
}

fn fail_plain() ! {
	return error('plain')
}

fn test_as_type_extracts_matching_error() {
	err := IError(CustomError{ code: 42 })
	got := as_type[CustomError](err) or {
		assert false, 'expected CustomError'
		return
	}
	assert got.code == 42
	if _ := as_type[OtherError](err) {
		assert false, 'unexpected OtherError'
	}
}

fn test_as_type_pointer_and_plain_error() {
	fail_other() or {
		got := as_type[&OtherError](err) or {
			assert false, 'expected &OtherError'
			return
		}
		assert got.text == 'nope'
		if _ := as_type[CustomError](err) {
			assert false, 'unexpected CustomError'
		}
		return
	}
	assert false, 'expected error from fail_other'
	fail_plain() or {
		if _ := as_type[CustomError](err) {
			assert false, 'unexpected CustomError for plain error'
		}
		return
	}
	assert false, 'expected error from fail_plain'
}
