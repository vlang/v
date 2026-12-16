// vtest vflags: -autofree -gc none
@[has_globals]
module main

__global (
	update_base_frees  int
	update_base_clones int
)

// UpdateBaseRes owns a heap int and counts how often it is released.
struct UpdateBaseRes {
mut:
	p &int = unsafe { nil }
}

fn (mut r UpdateBaseRes) free() {
	if !isnil(r.p) {
		unsafe {
			free(r.p)
			update_base_frees++
		}
		r.p = unsafe { nil }
	}
}

fn (r UpdateBaseRes) clone() UpdateBaseRes {
	update_base_clones++
	return UpdateBaseRes{
		p: &int{*r.p}
	}
}

struct UpdateBaseInner {
	c string
}

// A sum with a pointer variant keeps the base from being cloned, so it is moved.
type UpdateBasePSum = &UpdateBaseInner | int

struct UpdateBaseS {
mut:
	a UpdateBaseRes
	b string
	p UpdateBasePSum = 0
}

struct UpdateBaseT {
	z string
}

type UpdateBaseNode = UpdateBaseS | UpdateBaseT

struct UpdateBaseW {
	s UpdateBaseS
}

fn update_base_res(v int) UpdateBaseRes {
	return UpdateBaseRes{
		p: &int{v}
	}
}

fn update_base_make(v int) UpdateBaseS {
	return UpdateBaseS{
		a: update_base_res(v)
		b: 'b'.repeat(v)
	}
}

fn update_base_rename(v int) UpdateBaseS {
	x := update_base_make(v)
	return UpdateBaseS{
		...x
		a: update_base_res(v + 10)
	}
}

fn update_base_rename_smartcast(v int) UpdateBaseW {
	x := UpdateBaseNode(update_base_make(v))
	if x is UpdateBaseS {
		return UpdateBaseW{
			s: UpdateBaseS{
				...x
				a: update_base_res(v + 10)
			}
		}
	}
	return UpdateBaseW{}
}

fn update_base_decl(v int) int {
	x := update_base_make(v)
	y := UpdateBaseS{
		...x
		a: update_base_res(v + 10)
	}
	return *y.a.p + y.b.len
}

fn update_base_read_after(v int) int {
	x := update_base_make(v)
	y := UpdateBaseS{
		...x
		a: update_base_res(v + 10)
	}
	// `x.a` is still read below, so the update must not release it.
	assert update_base_frees == 0
	return *x.a.p + *y.a.p
}

fn update_base_return_pointer(v int) &int {
	x := update_base_make(v)
	y := UpdateBaseS{
		...x
		a: update_base_res(v + 10)
	}
	assert *y.a.p == v + 10
	return x.a.p
}

fn test_struct_update_keeps_an_escaping_pointer_from_the_old_field() {
	update_base_frees = 0
	p := update_base_return_pointer(7)
	assert update_base_frees == 1
	assert *p == 7
	// The returned allocation was transferred to this caller.
	unsafe { free(p) }
}

fn update_base_later_value_reads_base(v int) string {
	x := update_base_make(v)
	y := UpdateBaseS{
		...x
		a: update_base_res(v + 10)
		b: (*x.a.p).str()
	}
	// A later value reads the replaced `x.a`, so the update must not release it first.
	assert update_base_frees == 0
	return y.b
}

fn update_base_branches_read_after(v int, first bool) int {
	x := update_base_make(v)
	mut y := UpdateBaseS{}
	if first {
		y = UpdateBaseS{
			...x
			a: update_base_res(v + 10)
		}
	} else {
		y = UpdateBaseS{
			...x
			a: update_base_res(v + 20)
		}
	}
	// Either update may have run, and `x.a` is still read below.
	assert update_base_frees == 0
	return *x.a.p + *y.a.p
}

fn update_base_check_return() {
	s := update_base_rename(2)
	assert *s.a.p == 12
	assert s.b == 'bb'
	// The update releases the replaced field of the moved base.
	assert update_base_frees == 1
}

fn update_base_check_smartcast() {
	w := update_base_rename_smartcast(3)
	assert *w.s.a.p == 13
	assert w.s.b == 'bbb'
	assert update_base_frees == 1
}

fn test_struct_update_moving_its_base_releases_the_replaced_field() {
	update_base_frees = 0
	update_base_check_return()
	assert update_base_frees == 2
}

fn test_struct_update_of_a_smartcast_base_releases_the_replaced_field() {
	update_base_frees = 0
	update_base_check_smartcast()
	assert update_base_frees == 2
}

fn test_struct_update_stored_in_a_local_releases_the_replaced_field() {
	update_base_frees = 0
	assert update_base_decl(4) == 18
	assert update_base_frees == 2
}

fn test_struct_update_keeps_fields_of_a_base_read_afterwards() {
	update_base_frees = 0
	assert update_base_read_after(5) == 20
	assert update_base_frees == 2
}

fn test_struct_update_keeps_fields_read_by_later_values() {
	update_base_frees = 0
	assert update_base_later_value_reads_base(6) == '6'
}

fn test_struct_updates_in_branches_keep_fields_of_a_base_read_afterwards() {
	update_base_frees = 0
	assert update_base_branches_read_after(8, true) == 26
	assert update_base_frees == 2
	update_base_frees = 0
	assert update_base_branches_read_after(8, false) == 36
	assert update_base_frees == 2
}

struct UpdateAliasResource {
	value int
}

fn (mut r UpdateAliasResource) free() {
	if r.value == 1 {
		update_base_frees++
	}
}

struct UpdateAliasBox {
	a UpdateAliasResource
}

fn test_struct_update_preserves_earlier_shallow_alias() {
	update_base_frees = 0
	first := UpdateAliasBox{ a: UpdateAliasResource{1} }
	second := first
	third := second
	last := UpdateAliasBox{
		...third
		a: UpdateAliasResource{2}
	}
	assert update_base_frees == 0
	assert first.a.value == 1
	assert last.a.value == 2
}

fn update_base_read_whole(v int) int {
	x := update_base_make(v)
	y := UpdateBaseS{ ...x, a: update_base_res(v + 10) }
	z := x
	assert *y.a.p == v + 10
	return *z.a.p
}

fn update_base_read_copy(v int) int {
	x := update_base_make(v)
	y := UpdateBaseS{ ...x, a: update_base_res(v + 10) }
	z := x.a
	assert *y.a.p == v + 10
	return *z.p
}

fn update_base_read_partial(v int, first bool) int {
	x := update_base_make(v)
	mut y := UpdateBaseS{}
	if first {
		y = UpdateBaseS{ ...x, a: update_base_res(v + 10) }
	} else {
		y = UpdateBaseS{ ...x, b: 'ignored' }
	}
	return *x.a.p + *y.a.p
}

fn test_struct_update_releases_only_fields_replaced_in_the_taken_branch() {
	update_base_frees = 0
	assert update_base_read_partial(3, true) == 16
	assert update_base_frees == 2
	update_base_frees = 0
	assert update_base_read_partial(3, false) == 6
	assert update_base_frees == 1
}

fn test_struct_update_releases_fields_read_through_local_copies() {
	update_base_frees = 0
	update_base_clones = 0
	assert update_base_read_copy(3) == 3
	assert update_base_frees == 2 + update_base_clones
	update_base_frees = 0
	update_base_clones = 0
	assert update_base_read_whole(3) == 3
	assert update_base_frees == 2 + update_base_clones
}

fn update_base_saved_pointer(v int) &int {
	x := update_base_make(v)
	p := x.a.p
	y := UpdateBaseS{ ...x, a: update_base_res(v + 10) }
	assert *y.a.p == v + 10
	assert update_base_frees == 0
	return p
}

fn update_base_saved_local(v int) int {
	x := update_base_make(v)
	p := x.a.p
	y := UpdateBaseS{ ...x, a: update_base_res(v + 10) }
	assert *y.a.p == v + 10
	assert update_base_frees == 0
	return *p
}

fn test_struct_update_preserves_an_earlier_field_alias() {
	update_base_frees = 0
	p := update_base_saved_pointer(3)
	assert update_base_frees == 1
	assert *p == 3
	// The returned allocation now belongs to this caller.
	unsafe { free(p) }
	update_base_frees = 0
	assert update_base_saved_local(4) == 4
	assert update_base_frees == 2
}

fn update_base_mutated_field(v int) int {
	mut x := update_base_make(v)
	x.b = 'abc'
	y := UpdateBaseS{ ...x, a: update_base_res(v + 10) }
	return *x.a.p + *y.a.p
}

fn test_struct_update_releases_replaced_fields_after_an_earlier_assignment() {
	update_base_frees = 0
	assert update_base_mutated_field(5) == 20
	assert update_base_frees == 2
}

fn test_struct_update_releases_replaced_fields_on_inner_scope_exit() {
	update_base_frees = 0
	if update_base_frees == 0 {
		x := update_base_make(3)
		y := UpdateBaseS{ ...x, a: update_base_res(13) }
		assert *x.a.p + *y.a.p == 16
	}
	assert update_base_frees == 2
}
