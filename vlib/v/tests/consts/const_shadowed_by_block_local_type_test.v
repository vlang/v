struct Limits {
mut:
	size  int
	sides []int
}

const limits = Limits{
	size: 1
}

fn grow[T](item &T) {
	if item.size == 0 {
		limits := unsafe { item }
		unsafe {
			limits.size += 5
		}
	}
	println(limits.size)
}

// The functions that shadow the constant are generic: elsewhere the compiler warns about it,
// which is an error with `-W` and `-prod`.
fn read_after_block[T](item &T) int {
	if true {
		limits := item
		assert limits.size == 0
	}
	return limits.size
}

fn read_after_loop[T](item &T) int {
	for i in 0 .. 2 {
		limits := item
		assert limits.size + i < 2
	}
	return limits.size
}

fn read_after_match[T](item &T, v int) int {
	match v {
		1 {
			limits := item
			assert limits.size == 0
		}
		else {}
	}
	return limits.size
}

fn test_constant_keeps_its_type_after_a_block_in_a_generic_function() {
	own := Limits{}
	grow(&own)
	assert own.size == 5
	assert limits.size == 1
}

fn test_constant_keeps_its_type_after_a_block() {
	other := Limits{}
	assert read_after_block(&other) == 1
	assert read_after_loop(&other) == 1
	assert read_after_match(&other, 1) == 1
}
