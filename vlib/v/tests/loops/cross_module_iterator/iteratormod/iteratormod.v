module iteratormod

pub struct Result {
mut:
	idx int
pub:
	rows []int
}

pub fn (mut result Result) next() ?int {
	if result.idx >= result.rows.len {
		return none
	}
	defer {
		result.idx++
	}
	return result.rows[result.idx]
}

pub fn collect(result Result) []int {
	mut values := []int{}
	for value in result {
		values << value
	}
	return values
}

pub fn collect_indexed(result Result) []int {
	mut values := []int{}
	for index, value in result {
		values << index + value
	}
	return values
}

pub struct GenericResult[T] {
mut:
	idx int
pub:
	rows []T
}

pub fn (mut result GenericResult[T]) next() ?T {
	if result.idx >= result.rows.len {
		return none
	}
	defer {
		result.idx++
	}
	return result.rows[result.idx]
}

pub fn collect_generic[T](result GenericResult[T]) []T {
	mut values := []T{}
	for value in result {
		values << value
	}
	return values
}
