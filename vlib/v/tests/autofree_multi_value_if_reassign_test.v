// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// A multi-value `if` or `match` assigned to existing variables copies the named
// values of its branches. Those locals are still freed at the end of their
// branch or scope, so the targets must not keep their storage.
__global next_id int
__global live map[int]bool
__global double_frees int

struct Res {
	id int
}

fn new_res() Res {
	unsafe {
		next_id++
		live[next_id] = true
	}
	return Res{
		id: next_id
	}
}

fn (r &Res) clone() Res {
	return new_res()
}

fn (r &Res) free() {
	unsafe {
		if !live[r.id] {
			double_frees++
		}
		live[r.id] = false
	}
}

fn is_live(r Res) bool {
	return unsafe { live[r.id] }
}

fn reset() {
	unsafe {
		next_id = 0
		live = map[int]bool{}
		double_frees = 0
	}
}

fn branch_locals(c bool) bool {
	mut x := new_res()
	mut y := new_res()
	x, y = if c {
		p := new_res()
		q := new_res()
		p, q
	} else {
		new_res(), new_res()
	}
	return is_live(x) && is_live(y)
}

fn test_branch_locals_are_copied() {
	reset()
	assert branch_locals(true)
	assert unsafe { double_frees } == 0
	reset()
	assert branch_locals(false)
	assert unsafe { double_frees } == 0
}

fn else_if_branch_locals(k int) bool {
	mut x := new_res()
	mut y := new_res()
	x, y = if k == 0 {
		new_res(), new_res()
	} else if k == 1 {
		p := new_res()
		p, new_res()
	} else {
		q := new_res()
		new_res(), q
	}
	return is_live(x) && is_live(y)
}

fn test_else_if_branch_locals_are_copied() {
	for k in 0 .. 3 {
		reset()
		assert else_if_branch_locals(k)
		assert unsafe { double_frees } == 0
	}
}

fn outer_locals(c bool) bool {
	a := new_res()
	b := new_res()
	mut x := new_res()
	mut y := new_res()
	x, y = if c {
		a, b
	} else {
		new_res(), new_res()
	}
	return is_live(a) && is_live(b) && is_live(x) && is_live(y) && x.id != a.id
		&& y.id != b.id
}

fn test_outer_locals_are_copied() {
	reset()
	assert outer_locals(true)
	assert unsafe { double_frees } == 0
}

fn match_branch_locals(k int) bool {
	mut x := new_res()
	mut y := new_res()
	x, y = match k {
		0 {
			p := new_res()
			p, new_res()
		}
		else {
			new_res(), new_res()
		}
	}
	return is_live(x) && is_live(y)
}

fn test_match_branch_locals_are_copied() {
	for k in 0 .. 2 {
		reset()
		assert match_branch_locals(k)
		assert unsafe { double_frees } == 0
	}
}

fn swap(c bool) (int, int) {
	mut x := new_res()
	mut y := new_res()
	x, y = if c {
		y, x
	} else {
		x, y
	}
	assert is_live(x) && is_live(y)
	return x.id, y.id
}

fn test_swap_keeps_the_values() {
	reset()
	x, y := swap(true)
	assert x == 2 && y == 1
	assert unsafe { double_frees } == 0
	reset()
	x2, y2 := swap(false)
	assert x2 == 1 && y2 == 2
	assert unsafe { double_frees } == 0
}
