// A generic error type that embeds Error and overrides msg() and code() keeps
// its overrides through IError, after a smartcast, and inside generic code.
struct GenericFailure[T] {
	Error
	val T
}

fn (e GenericFailure[T]) msg() string {
	return 'failed on ${e.val}'
}

fn (e GenericFailure[T]) code() int {
	return 7
}

fn fail_with[T](val T) ! {
	return GenericFailure[T]{
		val: val
	}
}

fn fail_with_int() ! {
	return GenericFailure[int]{
		val: 1
	}
}

fn fail_with_array() ! {
	return GenericFailure[[]int]{
		val: [1, 2]
	}
}

fn smartcast_msg[T](val T) string {
	fail_with[T](val) or {
		if err is GenericFailure[T] {
			return err.msg()
		}
		return 'not a GenericFailure'
	}
	return 'no error'
}

fn test_generic_error_msg_through_ierror() {
	fail_with_int() or {
		assert err.msg() == 'failed on 1'
		assert err.code() == 7
		assert '${err}' == 'failed on 1; code: 7'
		return
	}
	assert false
}

fn test_generic_error_msg_with_array_argument() {
	fail_with_array() or {
		assert err.msg() == 'failed on [1, 2]'
		return
	}
	assert false
}

fn test_generic_error_msg_after_smartcast() {
	fail_with_int() or {
		if err is GenericFailure[int] {
			assert err.msg() == 'failed on 1'
			assert err.code() == 7
			return
		}
	}
	assert false
}

fn test_generic_error_msg_in_match() {
	fail_with_int() or {
		match err {
			GenericFailure[int] {
				assert err.msg() == 'failed on 1'
				return
			}
			else {}
		}
	}
	assert false
}

fn test_generic_error_msg_after_smartcast_in_generic_fn() {
	assert smartcast_msg(3) == 'failed on 3'
	assert smartcast_msg('s') == 'failed on s'
}
