// vtest vflags: -gc none -d builtin_arena
module closure

const nested_arenas = 40

fn add_one(x int) int {
	return x + 1
}

// The bookkeeping of closures (the live closures and the lifetime frames)
// outlives the arenas that are active when a closure is made, so none of it is
// allocated in any of them, however deeply they're nested. It's still usable
// once they're freed.
fn test_closure_bookkeeping_is_not_allocated_in_an_arena() {
	mut closures := []voidptr{cap: 100}
	mut arenas := []voidptr{cap: nested_arenas}
	for _ in 0 .. nested_arenas {
		arenas << v_arena_new(0)
	}
	for a in arenas {
		unsafe { v_arena_push(a) }
	}
	mut lifetime := new_lifetime()
	token := lifetime.begin_frame()!
	for _ in 0 .. 100 {
		closures << closure_create_with_data_and_drop(voidptr(add_one), unsafe { nil },
			false, unsafe { nil })
	}
	assert v_arena_current() == arenas.last()
	for i := arenas.len - 1; i >= 0; i-- {
		unsafe { v_arena_pop(arenas[i]) }
	}
	for a in arenas {
		used, _ := v_arena_stats(a)
		assert used == 0
		unsafe { v_arena_free(a) }
	}
	lifetime.end_frame(token)!
	lifetime.reclaim(0)!
	for c in closures {
		closure_try_destroy(c)
	}
	token2 := lifetime.begin_frame()!
	c := closure_create_with_data_and_drop(voidptr(add_one), unsafe { nil }, false,
		unsafe { nil })
	lifetime.end_frame(token2)!
	closure_try_destroy(c)
	lifetime.dispose()!
}
