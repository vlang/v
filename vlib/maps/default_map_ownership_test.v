// vtest ownership
// vtest vflags: -ownership -gc none
import maps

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

fn zero_tracked() Tracked {
	return Tracked{
		id:    0
		drops: unsafe { nil }
	}
}

fn test_default_map_get_returns_the_created_value() {
	mut m := maps.new_default_map[string, int](fn () int {
		return 42
	})
	created := m.get('a')
	assert *created == 42, 'get must return the value it stored'
}

fn test_default_map_get_opt_returns_a_borrow_not_an_owning_copy() {
	mut drops := 0
	{
		mut m := maps.new_default_map[string, Tracked](zero_tracked)
		m.set('a', Tracked{
			id:    7
			drops: &drops
		})
		got := m.get_opt('a') or { panic('missing') }
		assert got.id == 7
	}
	assert drops == 1, 'the stored value must be dropped exactly once, got ${drops}'
}
