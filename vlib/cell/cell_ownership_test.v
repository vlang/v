// vtest ownership
// vtest vflags: -ownership -gc none
import cell

// Tracked counts its drops instead of freeing memory, so a duplicated owner is
// observable as a count of two rather than as a crash.
struct Tracked implements Drop {
	id    int
	drops &int
}

fn (mut t Tracked) drop() {
	unsafe {
		*t.drops += 1
	}
}

// The cell itself is a heap reference that ownership does not release here, so
// no drop is expected at all: every drop counted would belong to a copy that
// the accessor handed out as an owner.
fn test_try_borrow_returns_a_borrow_not_an_owning_copy() {
	mut drops := 0
	{
		mut c := cell.new_ref_cell(Tracked{
			id:    7
			drops: &drops
		})
		a := c.try_borrow() or { panic('borrowed') }
		b := c.try_borrow() or { panic('borrowed') }
		assert a.id == 7
		assert b.id == 7
	}
	assert drops == 0, 'try_borrow must not hand out owning copies, got ${drops} drops'
}
