// vtest ownership
// vtest vflags: -ownership -gc none
import datatypes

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

fn (a Tracked) < (b Tracked) bool {
	return a.id < b.id
}

fn test_slot_map_get_returns_a_borrow_not_an_owning_copy() {
	mut drops := 0
	{
		mut m := datatypes.new_slot_map[Tracked]()
		key := m.insert(Tracked{
			id:    7
			drops: &drops
		})
		got := m.get(key) or { panic('missing') }
		assert got.id == 7
	}
	assert drops == 1, 'the stored value must be dropped exactly once, got ${drops}'
}

fn test_indexed_priority_queue_priority_returns_a_borrow_not_an_owning_copy() {
	mut drops := 0
	{
		mut q := datatypes.new_indexed_priority_queue[string, Tracked]()
		q.push('a', Tracked{
			id:    7
			drops: &drops
		}) or { panic(err) }
		got := q.priority('a') or { panic('missing') }
		assert got.id == 7
	}
	assert drops == 1, 'the stored priority must be dropped exactly once, got ${drops}'
}
