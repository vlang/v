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

fn fresh_result() ![]Elem {
	return [Elem{1}, Elem{2}]
}

fn fresh_option() ?[]Elem {
	return [Elem{1}, Elem{2}]
}

struct ElemHolder {
	arr []Elem
}

fn field_result(h ElemHolder) ![]Elem {
	return h.arr
}

fn len_if_result(a []Elem) !int {
	x := if a.len > 0 { id_result(a)! } else { fresh_result()! }
	return x.len
}

fn len_if_option(a []Elem) ?int {
	x := if a.len > 0 { id_option(a)? } else { fresh_option()? }
	return x.len
}

fn len_if_field(a []Elem) !int {
	x := if a.len > 1 { id_result(a)! } else { field_result(ElemHolder{ arr: a })! }
	return x.len
}

fn len_match_result(a []Elem) !int {
	x := match a.len {
		0 { fresh_result()! }
		else {
			if a.len > 5 { fresh_result()! } else { id_result(a)! }
		}
	}
	return x.len
}

fn test_conditional_propagated_branch_keeps_argument() {
	a := [Elem{5}]
	unsafe {
		freed_count = 0
	}
	assert len_if_result(a)! == 1
	assert len_if_option(a)? == 1
	assert len_if_field(a)! == 1
	assert len_match_result(a)! == 1
	assert unsafe { freed_count } == 0
	assert a[0].a == 5
	assert len_if_result([]Elem{})! == 2
	assert len_if_option([]Elem{})? == 2
}

type ElemChoice = int | &Elem

fn choose_elem(a &Elem, fresh bool) !ElemChoice {
	if fresh {
		return ElemChoice(&Elem{9})
	}
	return ElemChoice(a)
}

fn read_elem(a &Elem, fresh bool) !int {
	value := choose_elem(a, fresh)!
	alias := ElemChoice(value)
	return (alias as &Elem).a
}

fn test_propagated_pointer_sum_drops_only_fresh_payload() {
	a := Elem{7}
	unsafe {
		freed_count = 0
	}
	assert read_elem(&a, false)! == 7
	assert unsafe { freed_count } == 0
	assert read_elem(&a, true)! == 9
	assert unsafe { freed_count } == 1
	assert a.a == 7
}
