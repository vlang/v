import time

struct Clock {
	now fn () (time.Time, i16) @[required]
}

fn test_module_qualified_fn_is_not_typed_as_a_struct_field() {
	clock := Clock{
		now: fn () (time.Time, i16) {
			return time.utc(), i16(7)
		}
	}
	now, code := clock.now()
	assert now.year > 0
	assert code == 7
	println('${time.now()}')
	println('${clock.now()}')
}
