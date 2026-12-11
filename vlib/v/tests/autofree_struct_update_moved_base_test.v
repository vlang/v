// vtest vflags: -autofree -gc none
@[has_globals]
module main

__global (
	update_base_frees int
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
}
