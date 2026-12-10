struct OrPayloadScalar[T] {}

fn (s OrPayloadScalar[T]) pop(fail bool) !T {
	if fail { return error('fail') }
	return T{}
}

struct OrPayloadPair[T] {}

fn (s OrPayloadPair[T]) pop(fail bool) !(T, bool) {
	if fail { return error('fail') }
	return T{}, true
}

fn record_or_payload_cleanup(err IError, mut calls []bool) {
	assert err.msg() == 'fail'
	unsafe { err.free() }
	calls << true
}

fn test_result_or_payload_shape() {
	a := OrPayloadScalar[bool]{}
	b := OrPayloadScalar[int]{}
	p := OrPayloadPair[int]{}
	mut calls := []bool{cap: 4}
	defer { unsafe { calls.free() } }
	for fail in [true, false] {
		_ = a.pop(fail) or {
			record_or_payload_cleanup(err, mut calls)
			false
		}
		_ = b.pop(fail) or {
			record_or_payload_cleanup(err, mut calls)
			0
		}
		_, _ = p.pop(fail) or {
			record_or_payload_cleanup(err, mut calls)
			2, false
		}
		n, ok := p.pop(fail) or {
			record_or_payload_cleanup(err, mut calls)
			3, false
		}
		assert n == if fail { 3 } else { 0 }
		assert ok == !fail
	}
	assert calls.len == 4
}
