// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// An `if` expression with more than one value does not shift the cleanup of the
// blocks after it.
__global freed_sum int

struct Test {
	a int
}

fn (t &Test) free() {
	unsafe {
		freed_sum += t.a
	}
}

fn make(a int) Test {
	return Test{a}
}

fn pick(right bool, l int, r int) int {
	outer, inner := if right {
		r, l
	} else {
		l, r
	}
	mut total := outer * 10 + inner
	if total > 0 {
		t := make(1)
		total += t.a
	}
	if total > 1 {
		t := make(10)
		total += t.a
	}
	return total
}

fn test_multi_value_if_cleanup() {
	unsafe {
		freed_sum = 0
	}
	assert pick(true, 1, 2) == 32
	assert unsafe { freed_sum } == 11
}

// A multi-value `match` keeps the values of each branch in their own block,
// and a branch may declare locals before its values.
fn match_pick(k int) int {
	x, y := match k {
		0 {
			t := make(1000)
			t.a, 1
		}
		1 {
			2, 3
		}
		else {
			4, 5
		}
	}
	mut total := x + y
	if total > 0 {
		t := make(10000)
		total += t.a
	}
	{
		u := make(100000)
		total += u.a
	}
	return total
}

fn test_multi_value_match_with_branch_locals_cleanup() {
	for k, want in [111001, 110005, 110009] {
		unsafe {
			freed_sum = 0
		}
		assert match_pick(k) == want
		freed := if k == 0 { 111000 } else { 110000 }
		assert unsafe { freed_sum } == freed
	}
}

struct Plan {
	name string
}

fn match_names(k int, l Plan, r Plan) int {
	a, b := match k {
		0 {
			l.name, r.name
		}
		1 {
			z := 'zz${k}'
			z, l.name
		}
		else {
			r.name, l.name
		}
	}
	mut total := a.len + b.len
	if total > 0 {
		t := 'y${total}'
		total += t.len
	}
	{
		u := 'u${total}'
		total += u.len
	}
	return total
}

fn if_names(k int, l Plan, r Plan) int {
	a, b := if k == 0 {
		w := 'w${k}'
		w, l.name
	} else if k == 1 {
		v := 'v${k}'
		l.name, v
	} else {
		r.name, l.name
	}
	mut total := a.len + b.len
	if total > 0 {
		t := 'y${total}'
		total += t.len
	}
	{
		u := 'u${total}'
		total += u.len
	}
	return total
}

fn test_multi_value_branches_with_string_locals_cleanup() {
	l := Plan{'abc'}
	r := Plan{'de'}
	assert match_names(0, l, r) == 9
	assert match_names(1, l, r) == 10
	assert match_names(2, l, r) == 9
	assert if_names(0, l, r) == 9
	assert if_names(1, l, r) == 9
	assert if_names(2, l, r) == 9
}

fn if_pick(k int) int {
	x, y := if k == 0 {
		t := make(1000)
		t.a, 1
	} else if k == 1 {
		t := make(2000)
		t.a, 2
	} else {
		4, 5
	}
	mut total := x + y
	if total > 0 {
		t := make(10000)
		total += t.a
	}
	return total
}

fn test_multi_value_if_with_branch_locals_cleanup() {
	for k, want in [11001, 12002, 10009] {
		unsafe {
			freed_sum = 0
		}
		assert if_pick(k) == want
		freed := [11000, 12000, 10000][k]
		assert unsafe { freed_sum } == freed
	}
}
