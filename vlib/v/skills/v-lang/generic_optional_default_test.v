// Backs the optional default example in "Required fields in generic literals".
struct Config {
	count int = 42
}

fn present_default[T]() ?T {
	return $zero(T)
}

fn empty_literal[T]() ?T {
	return ?T{}
}

fn test_generic_optional_default() {
	assert empty_literal[Config]() == none
	value := present_default[Config]() or { panic('missing value') }
	assert value.count == 42
}
