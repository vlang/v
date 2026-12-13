// vtest vflags: -autofree -gc none
@[has_globals]
module main

__global (
	manualfree_alias_allocs int
	manualfree_alias_clones int
	manualfree_alias_frees  int
)

// ManualAliasRes owns a heap int, released by its own `free()` and copied by its own `clone()`.
struct ManualAliasRes {
mut:
	p &int = unsafe { nil }
}

fn new_manual_alias_res(value int) ManualAliasRes {
	unsafe { manualfree_alias_allocs++ }
	return ManualAliasRes{
		p: &int{value}
	}
}

@[unsafe]
fn (mut r ManualAliasRes) free() {
	if !isnil(r.p) {
		unsafe {
			free(r.p)
			manualfree_alias_frees++
		}
		r.p = unsafe { nil }
	}
}

fn (r ManualAliasRes) clone() ManualAliasRes {
	unsafe { manualfree_alias_clones++ }
	return new_manual_alias_res(*r.p)
}

fn (a ManualAliasRes) * (b ManualAliasRes) ManualAliasRes {
	return new_manual_alias_res(*a.p * *b.p)
}

// A `@[manualfree]` body releases its values itself, so `x = next_x` moves the product:
// a clone would leave an owner that nothing releases.
@[manualfree]
fn manualfree_alias_square(base ManualAliasRes, rounds int) ManualAliasRes {
	mut x := base.clone()
	defer {
		unsafe { x.free() }
	}
	for _ in 0 .. rounds {
		next_x := x * x
		unsafe { x.free() }
		x = next_x
	}
	return x.clone()
}

fn test_manualfree_body_moves_custom_free_aliases() {
	unsafe {
		manualfree_alias_allocs = 0
		manualfree_alias_clones = 0
		manualfree_alias_frees = 0
	}
	mut base := new_manual_alias_res(2)
	mut result := manualfree_alias_square(base, 3)
	assert *result.p == 256
	unsafe {
		result.free()
		base.free()
	}
	// Two explicit clones and three products; every allocation is released exactly once.
	assert unsafe { manualfree_alias_clones } == 2
	assert unsafe { manualfree_alias_allocs } == 6
	assert unsafe { manualfree_alias_frees } == 6
}
