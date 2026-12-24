// vtest ownership
// vtest vflags: -ownership -gc none
import sync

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
fn test_once_lock_get_returns_a_borrow_not_an_owning_copy() {
	mut drops := 0
	{
		mut cell := sync.new_once_lock[Tracked]()
		_ := cell.set(Tracked{
			id:    7
			drops: &drops
		})
		a := cell.get() or { panic('unset') }
		b := cell.get() or { panic('unset') }
		assert a.id == 7
		assert b.id == 7
	}
	assert drops == 0, 'get must not hand out owning copies, got ${drops} drops'
}

fn test_lazy_lock_get_returns_a_borrow_not_an_owning_copy() {
	mut drops := 0
	{
		drops_ptr := &drops
		mut lazy := sync.new_lazy_lock[Tracked](fn [drops_ptr] () Tracked {
			return Tracked{
				id:    7
				drops: drops_ptr
			}
		})
		a := lazy.get()
		b := lazy.get()
		assert a.id == 7
		assert b.id == 7
	}
	assert drops == 0, 'get must not hand out owning copies, got ${drops} drops'
}
