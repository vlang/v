// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// A function that compares a string parameter (`s == ''`), slices it or calls
// a builtin string method with a scalar result only reads it. The argument
// does not escape, so a temporary that holds it is freed after the call.
__global freed_sum int

struct Tag {
	a int
}

fn (t &Tag) free() {
	unsafe {
		freed_sum += t.a
	}
}

struct Chain {
	name string
	tag  Tag
}

fn chain(n int) Chain {
	return Chain{n.str(), Tag{n}}
}

fn upper(s string) string {
	if s == '' {
		return 'empty'
	}
	return s.to_upper()
}

fn first(s string) string {
	if s.contains('x') {
		return 'x'
	}
	return s[0..1]
}

fn col(n int) string {
	return upper(chain(n).name)
}

fn head(n int) string {
	return first(chain(n).name)
}

fn test_string_param_compare_read() {
	unsafe {
		freed_sum = 0
	}
	assert col(1) == '1'
	assert unsafe { freed_sum } == 1
	assert head(20) == '2'
	assert unsafe { freed_sum } == 21
}
