module main

fn generic_asm[T](var &T) T {
	ret := unsafe { T(14) }
	return ret
}

fn test_main() {
	v1 := unsafe { bool(1) }
	v10 := unsafe { bool(10) }

	assert v1 == true
	assert v10 == true

	v2 := false
	assert int(v2) == 0
	v3 := true
	assert int(v3) == 1

	assert generic_asm[bool](v1) == true
}

@[noinline]
fn runtime_bool_cast(value int) bool {
	return unsafe { bool(value) }
}

fn test_nonzero_runtime_integer_casts_to_true() {
	assert runtime_bool_cast(10)
	assert runtime_bool_cast(-2)
	assert !runtime_bool_cast(0)
	assert int(runtime_bool_cast(10)) == 1
}
