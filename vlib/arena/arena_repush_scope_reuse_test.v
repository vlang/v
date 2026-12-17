// Regression test: pushing an arena that was already pushed and popped must
// continue its prealloc scope instead of leaking it or rewinding it. A fresh
// scope per push leaves the old blocks mapped but unreachable, and a rewound
// scope hands out memory that earlier allocations still use.
// vtest vflags: -prealloc -gc none
import arena

fn test_arena_repush_continues_prealloc_scope() {
	$if prealloc {
		mut a := arena.new()
		a.push()
		first := unsafe { malloc(100) }
		unsafe { vmemset(first, 7, 100) }
		assert a.owns(first)
		used := a.used()
		a.pop()
		a.push()
		// Popped memory stays valid until reset(): the repushed arena continues
		// after it in the same scope.
		second := unsafe { malloc(100) }
		unsafe { vmemset(second, 9, 100) }
		assert second != first
		assert a.owns(first)
		assert a.owns(second)
		assert a.used() > used
		unsafe {
			assert first[0] == 7
			assert first[99] == 7
		}
		a.pop()
		// reset() rewinds the scope, so its storage is served again.
		a.reset()
		assert a.used() == 0
		a.push()
		third := unsafe { malloc(100) }
		assert third == first
		a.pop()
		a.free()
	}
}
