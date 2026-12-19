// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// The discarded result of a method that returns an element of its by-value
// receiver is a copy, so it is freed, the same as a result that is assigned.
__global freed_sum int

struct Test {
	a int
}

fn (t &Test) free() {
	unsafe {
		freed_sum += t.a
	}
}

fn (t &Test) clone() Test {
	return Test{t.a * 10}
}

struct Table {
	tests []Test
}

fn (t Table) first() Test {
	return t.tests[0]
}

fn (t Table) find(a int) !Test {
	for i in 0 .. t.tests.len {
		if t.tests[i].a == a {
			return t.tests[i]
		}
	}
	return error('not found')
}

fn has(t Table) bool {
	t.first()
	t.find(2) or { return false }
	return true
}

fn test_discarded_receiver_element() {
	t := Table{[Test{1}, Test{2}]}
	unsafe {
		freed_sum = 0
	}
	assert has(t)
	assert unsafe { freed_sum } == 30
}
