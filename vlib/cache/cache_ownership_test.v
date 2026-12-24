// vtest ownership
// vtest vflags: -ownership -gc none
import cache
import time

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

fn test_lru_get_returns_a_borrow_not_an_owning_copy() {
	mut drops := 0
	{
		mut c := cache.new_lru[string, Tracked](2)
		c.put('a', Tracked{
			id:    7
			drops: &drops
		})
		got := c.get('a') or { panic('missing') }
		assert got.id == 7
	}
	assert drops == 1, 'the cached value must be dropped exactly once, got ${drops}'
}

fn test_lru_get_or_compute_returns_a_borrow_not_an_owning_copy() {
	mut drops := 0
	{
		drops_ptr := &drops
		mut c := cache.new_lru[string, Tracked](2)
		got := c.get_or_compute('a', fn [drops_ptr] () Tracked {
			return Tracked{
				id:    7
				drops: drops_ptr
			}
		})
		assert got.id == 7
	}
	assert drops == 1, 'the computed value must be dropped exactly once, got ${drops}'
}

fn test_ttl_get_returns_a_borrow_not_an_owning_copy() {
	mut drops := 0
	{
		mut t := cache.new_ttl_with_clock[string, Tracked](time.second, fn () i64 {
			return 0
		})
		t.set('a', Tracked{
			id:    7
			drops: &drops
		})
		got := t.get('a') or { panic('missing') }
		assert got.id == 7
	}
	assert drops == 1, 'the cached value must be dropped exactly once, got ${drops}'
}
