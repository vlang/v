@[has_globals]
module defaults

__global (
	source_calls  int
	source_values = [3, 1, 2]
)

pub struct Values {
pub mut:
	ascending  []int = source().sorted()
	descending []int = source().sorted(a > b)
}

pub struct Wrapper {
pub:
	child Values = Values{}
}

pub fn source() []int {
	source_calls++
	return source_values
}

pub fn reset_calls() {
	source_calls = 0
}

pub fn calls() int {
	return source_calls
}

pub fn original() []int {
	return source_values
}
