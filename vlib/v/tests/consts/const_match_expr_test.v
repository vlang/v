enum Level {
	low
	high
}

type Val = int | string

const level = 3
const picked = Level.high
const val = Val(5)

const limit = match level {
	1 { 10 }
	else { 20 }
}

const name = match level {
	1 { 'one' }
	3 { 'three' }
	else { 'many' }
}

const weight = match picked {
	.low { 1 }
	.high { 2 }
}

const described = match val {
	int { 'int ${val}' }
	string { 'string' }
}

const sizes = match level {
	3 { [1, 2, 3] }
	else { []int{} }
}

const computed = match level {
	3 {
		x := double(4)
		x + 1
	}
	else {
		0
	}
}

const in_unsafe = unsafe {
	match level {
		3 { 'unsafe' }
		else { 'other' }
	}
}

const after_limit = limit + 1

fn double(n int) int {
	return n * 2
}

fn read_limit() int {
	return limit
}

fn test_a_const_initialized_by_a_match() {
	assert limit == 20
	assert name == 'three'
	assert weight == 2
	assert described == 'int 5'
	assert sizes == [1, 2, 3]
	assert computed == 9
}

fn test_a_const_initialized_by_a_match_in_an_unsafe_block() {
	assert in_unsafe == 'unsafe'
}

fn test_a_const_initialized_by_a_match_is_used_by_other_code() {
	assert after_limit == 21
	assert read_limit() == 20
}
