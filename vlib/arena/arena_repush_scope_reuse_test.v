// Regression test: pushing an arena that was already pushed and popped must
// reuse its prealloc scope instead of leaking it. A fresh scope per push
// leaves the old blocks mapped but unreachable, and the arena stops
// recognizing its own earlier allocations.
// vtest vflags: -prealloc -gc none
import arena

fn test_arena_repush_reuses_prealloc_scope() {
	$if prealloc {
		mut a := arena.new()
		a.push()
		first := unsafe { malloc(100) }
		assert a.owns(first)
		a.pop()
		a.push()
		// The rewound scope serves the same storage again; a fresh scope
		// would map new blocks and leak the old ones.
		second := unsafe { malloc(100) }
		assert second == first
		assert a.owns(second)
		a.pop()
		a.free()
	}
}
