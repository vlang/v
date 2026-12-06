// A generic struct whose only instance comes from a spread of another struct type used to
// be left undeclared: a program without other generics skipped specialization.
struct Link[T] {
	value T
}

struct Owner[T] {
	Link[T]
	width int
}

struct Config {
	width int
}

fn test_spread_into_generic_struct() {
	config := Config{
		width: 31
	}
	owner := Owner[int]{
		...config
		value: 17
	}
	assert owner.width == 31
	assert owner.value == 17
}
