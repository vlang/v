// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

__global (
	freed_none_cmp int
)

struct NoneCmpExt {
	n int
}

fn (e &NoneCmpExt) free() {
	unsafe {
		freed_none_cmp += e.n
	}
}

fn find_none_cmp(n int) ?NoneCmpExt {
	if n > 0 {
		return NoneCmpExt{n}
	}
	return none
}

fn tick_none_cmp(mut calls []int, n int) ?NoneCmpExt {
	calls << n
	return find_none_cmp(n)
}

fn reset_freed_none_cmp() {
	unsafe {
		freed_none_cmp = 0
	}
}

fn test_autofree_frees_option_compared_with_none() {
	reset_freed_none_cmp()
	mut c := 0
	for i in 0 .. 3 {
		if find_none_cmp(i + 1) == none {
			c++
		}
	}
	assert c == 0
	assert unsafe { freed_none_cmp } == 1 + 2 + 3
}

fn test_autofree_frees_option_compared_with_none_in_other_forms() {
	reset_freed_none_cmp()
	mut c := 0
	for i in 0 .. 3 {
		if (find_none_cmp(i)) != none {
			c++
		}
		if none == find_none_cmp(i * 10) {
			c += 10
		}
	}
	is_some := find_none_cmp(100) != none
	assert is_some
	assert c == 2 + 10
	assert unsafe { freed_none_cmp } == (1 + 2) + (10 + 20) + 100
}

fn test_autofree_option_none_cmp_keeps_evaluation_order() {
	reset_freed_none_cmp()
	mut calls := []int{cap: 4}
	mut c := 0
	for i in 0 .. 2 {
		if i > 0 && tick_none_cmp(mut calls, i) != none {
			c++
		} else if tick_none_cmp(mut calls, i + 4) == none {
			c += 100
		}
	}
	mut n := 3
	for find_none_cmp(n) != none {
		n--
	}
	assert c == 1
	assert calls == [4, 1]
	assert n == 0
	assert unsafe { freed_none_cmp } == 4 + 1 + (3 + 2 + 1)
}

fn local_none_cmp(n int) ?NoneCmpExt {
	value := NoneCmpExt{n}
	return value
}

fn test_autofree_option_none_cmp_frees_local_payload() {
	reset_freed_none_cmp()
	assert local_none_cmp(4) != none
	assert unsafe { freed_none_cmp } == 4
}

fn borrow_none_cmp(value NoneCmpExt) ?NoneCmpExt {
	return value
}

fn test_autofree_option_none_cmp_preserves_borrowed_payload() {
	reset_freed_none_cmp()
	value := NoneCmpExt{7}
	assert borrow_none_cmp(value) != none
	assert unsafe { freed_none_cmp } == 0
	assert value.n == 7
}

@[manualfree]
fn manual_none_cmp() bool {
	return find_none_cmp(9) != none
}

fn test_manualfree_option_none_cmp_leaves_cleanup_to_caller() {
	reset_freed_none_cmp()
	assert manual_none_cmp()
	assert unsafe { freed_none_cmp } == 0
}
