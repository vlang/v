// The prototypes of these headers are not compatible with the functions below.
#include <stdlib.h>
#include <time.h>

fn time(parts ...string) []string {
	return parts
}

fn rand[T](value T) T {
	return value
}

fn atoi(s string) !int {
	if s == '' {
		return error('empty')
	}
	return s.int()
}

const link = 'a const'

fn link(s string) string {
	return 'a function: ' + s
}

fn drand48(n int) int {
	return n + 1
}

fn main__drand48(n int) int {
	return n + 2
}

fn test_names_that_main_uses_too() {
	assert link == 'a const'
	assert link('x') == 'a function: x'
	assert drand48(1) == 2
	assert main__drand48(1) == 3
}

fn test_functions_named_like_functions_of_the_included_headers() {
	assert time('a', 'b') == ['a', 'b']
	assert rand(1.5) == 1.5
	assert atoi('12')! == 12
	assert atoi('') or { -1 } == -1
}
