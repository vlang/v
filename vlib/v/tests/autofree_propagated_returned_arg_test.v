// vtest vflags: -autofree
@[has_globals]
module main

// A local set from `f()!`, `f()?` or `f() or { return err }`, where `f` can return
// its argument, must not free the caller's array when the element type has a custom
// free() but no clone(), since -autofree cannot give the local a copy.
__global freed_count int

struct Elem {
	a int
}

fn (e &Elem) free() {
	unsafe {
		freed_count++
	}
}

fn id_result(a []Elem) ![]Elem {
	return a
}

fn id_option(a []Elem) ?[]Elem {
	return a
}

fn len_result(a []Elem) !int {
	x := id_result(a)!
	return x.len
}

fn len_option(a []Elem) ?int {
	x := id_option(a)?
	return x.len
}

fn len_or_return(a []Elem) !int {
	x := id_result(a) or { return err }
	return x.len
}

fn test_propagated_result_keeps_argument() {
	a := [Elem{7}, Elem{8}]
	unsafe {
		freed_count = 0
	}
	assert len_result(a)! == 2
	assert unsafe { freed_count } == 0
	assert a[0].a == 7
	assert a[1].a == 8
}

fn test_propagated_option_keeps_argument() {
	a := [Elem{7}, Elem{8}]
	unsafe {
		freed_count = 0
	}
	assert len_option(a)? == 2
	assert unsafe { freed_count } == 0
	assert a[0].a == 7
	assert a[1].a == 8
}

fn test_or_return_keeps_argument() {
	a := [Elem{7}, Elem{8}]
	unsafe {
		freed_count = 0
	}
	assert len_or_return(a)! == 2
	assert unsafe { freed_count } == 0
	assert a[0].a == 7
	assert a[1].a == 8
}

fn owned_local_result() !int {
	a := [Elem{1}, Elem{2}]
	x := id_result(a)!
	return x.len + a[1].a
}

fn owned_local_option() ?int {
	a := [Elem{1}, Elem{2}]
	x := id_option(a)?
	return x.len + a[1].a
}

fn len_nested_result(a []Elem) !int {
	x := id_result(id_result(a)!)!
	return x.len
}

fn len_nested_option(a []Elem) ?int {
	x := id_option(id_option(a)?)?
	return x.len
}

fn test_propagated_owned_local_is_freed_once() {
	assert owned_local_result()! == 4
	assert owned_local_option()? == 4
}

fn test_propagated_nested_call_keeps_argument() {
	a := [Elem{9}]
	unsafe {
		freed_count = 0
	}
	assert len_nested_result(a)! == 1
	assert len_nested_option(a)? == 1
	assert unsafe { freed_count } == 0
	assert a[0].a == 9
}
