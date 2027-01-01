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

fn read_after_block() int {
	if true {
		limits := 'text'
		assert limits == 'text'
	}
	return limits.size
}

fn read_after_loop() int {
	for i in 0 .. 2 {
		limits := i
		assert limits == i
	}
	return limits.size
}

fn read_after_match(v int) int {
	match v {
		1 {
			limits := 'text'
			assert limits == 'text'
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
	assert read_after_block() == 1
	assert read_after_loop() == 1
	assert read_after_match(1) == 1
}
