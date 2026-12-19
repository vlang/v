// A generic function that returns a generic error type through a local keeps
// the type's msg() and code() through IError. No function here returns the
// error as a struct literal: that alone would make every instance work.
struct LocalFailure[T] {
	Error
	val T
}

fn (e LocalFailure[T]) msg() string {
	return 'failed on ${e.val}'
}

fn (e LocalFailure[T]) code() int {
	return 3
}

fn make_failure[T](val T) LocalFailure[T] {
	return LocalFailure[T]{
		val: val
	}
}

fn maybe_failure[T](val T) ?LocalFailure[T] {
	return make_failure[T](val)
}

fn search[T](val T) (int, ?LocalFailure[T]) {
	return 1, maybe_failure[T](val)
}

fn return_local[T](val T) !int {
	f := make_failure[T](val)
	return f
}

fn return_if_guard[T](val T) !int {
	if f := maybe_failure[T](val) {
		return f
	}
	return 0
}

// return_unwrapped_tuple_local returns a failure taken from a multi-value call
// and unwrapped by an if-guard, as a property-testing runner does.
fn return_unwrapped_tuple_local[T](val T) !int {
	runs, failure := search[T](val)
	if f := failure {
		return f
	}
	return runs
}

fn test_returned_local() {
	return_local(1) or {
		assert err.msg() == 'failed on 1'
		assert err.code() == 3
		return
	}
	assert false
}

fn test_returned_local_with_array_argument() {
	return_local([1, 2]) or {
		assert err.msg() == 'failed on [1, 2]'
		return
	}
	assert false
}

fn test_returned_if_guard_value() {
	return_if_guard('s') or {
		assert err.msg() == 'failed on s'
		return
	}
	assert false
}

fn test_returned_if_guard_value_from_a_multi_value_call() {
	return_unwrapped_tuple_local([3]) or {
		assert err.msg() == 'failed on [3]'
		assert '${err}' == 'failed on [3]; code: 3'
		return
	}
	assert false
}
