// Temporary marks and allocator selections of arenas backed by prealloc scopes.
// vtest vflags: -prealloc -gc none
import arena
import os

fn runtime_len(base int) int {
	return base + os.args.len - os.args.len
}

fn test_prealloc_temp_end_rewinds_the_scope() {
	$if prealloc {
		mut a := arena.new(chunk_size: 4096)
		defer {
			a.free()
		}
		a.push()
		defer {
			a.pop()
		}
		first := 'before'.repeat(runtime_len(2))
		before := a.used()
		mark := a.temp_begin()
		assert a.used() == before
		// Grow past the first block so the rewind spans blocks.
		big := []u8{len: runtime_len(1_000_000)}
		assert a.owns(big.data)
		text := 'temporary'.repeat(runtime_len(100))
		assert a.owns(text.str)
		assert a.used() > before
		a.temp_end(mark)
		assert a.used() == before
		assert first == 'beforebefore'
		// The rewound storage is reused.
		again := 'again'.repeat(runtime_len(2))
		assert a.owns(again.str)
		assert first == 'beforebefore'
	}
}

fn test_prealloc_nested_marks_and_keep() {
	$if prealloc {
		mut a := arena.new()
		defer {
			a.free()
		}
		a.push()
		defer {
			a.pop()
		}
		outer := a.temp_begin()
		kept := 'outer'.repeat(runtime_len(3))
		outer_used := a.used()
		inner := a.temp_begin()
		_ := 'inner'.repeat(runtime_len(3))
		assert a.used() > outer_used
		a.temp_end(inner)
		assert a.used() == outer_used
		keep := a.temp_begin()
		message := 'kept'.repeat(runtime_len(2))
		a.temp_keep(keep)
		assert a.used() > outer_used
		assert message == 'keptkept'
		assert kept == 'outerouterouter'
		a.temp_end(outer)
		assert a.used() == 0
	}
}

fn test_prealloc_mark_spans_pop_and_push() {
	$if prealloc {
		mut a := arena.new()
		defer {
			a.free()
		}
		a.push()
		first := 'first'.repeat(runtime_len(2))
		before := a.used()
		a.pop()
		mark := a.temp_begin()
		a.push()
		_ := 'scratch'.repeat(runtime_len(10))
		a.pop()
		assert a.used() > before
		a.temp_end(mark)
		assert a.used() == before
		assert first == 'firstfirst'
	}
}

fn test_prealloc_realloc_across_mark_preserves_earlier_storage() {
	$if prealloc {
		mut a := arena.new()
		defer {
			a.free()
		}
		a.push()
		defer {
			a.pop()
		}
		p := unsafe { malloc(64) }
		unsafe { vmemset(p, 7, 64) }
		before := a.used()
		mark := a.temp_begin()
		// Shrinking or growing the pre-mark buffer in place would let scratch
		// memory overwrite it after temp_end.
		small := unsafe { realloc_data(p, 64, 16) }
		assert small != p
		unsafe { vmemset(malloc(64), 9, 64) }
		a.temp_end(mark)
		assert a.used() == before
		unsafe { assert p[63] == 7 }
	}
}

fn test_prealloc_mark_is_stale_after_reset() {
	$if prealloc {
		mut a := arena.new()
		defer {
			a.free()
		}
		a.push()
		_ := 'x'.repeat(runtime_len(10))
		a.pop()
		mark := a.temp_begin()
		a.reset()
		mut msg := PanicMessage{}
		end_stale(mut a, mark, mut msg)
		assert msg.text.contains('stale')
	}
}

struct PanicMessage {
mut:
	text string
}

fn end_stale(mut a arena.Arena, mark arena.Temp, mut msg PanicMessage) {
	defer {
		if r := recover() {
			msg.text = r
		}
	}
	a.temp_end(mark)
}

struct Job {
mut:
	out []u8
}

fn fill_bytes(mut job Job) {
	job.out = []u8{len: runtime_len(64), init: u8(index)}
}

fn grow_and_fill_bytes(mut job Job) {
	// Grow the selected scope past its block while the inner one is suspended.
	_ := []u8{len: runtime_len(1_000_000)}
	fill_bytes(mut job)
}

fn test_prealloc_allocator_run_selects_inactive_arena() {
	$if prealloc {
		mut current := arena.new()
		mut selected := arena.new()
		defer {
			current.free()
			selected.free()
		}
		current.push()
		defer {
			current.pop()
		}
		mut job := Job{}
		unsafe { selected.allocator().run(mut job, fill_bytes) }
		assert current.is_current()
		assert selected.owns(job.out.data)
		assert !current.owns(job.out.data)
		assert job.out[63] == 63
		after := 'after'.repeat(runtime_len(2))
		assert current.owns(after.str)
	}
}

fn test_prealloc_allocator_run_heap_escapes_the_arena() {
	$if prealloc {
		mut a := arena.new()
		a.push()
		inside := 'inside'.repeat(runtime_len(2))
		mut job := Job{}
		unsafe { arena.heap_allocator().run(mut job, fill_bytes) }
		assert a.is_current()
		assert a.owns(inside.str)
		assert !a.owns(job.out.data)
		after := 'after'.repeat(runtime_len(2))
		assert a.owns(after.str)
		a.pop()
		a.free()
		// The heap allocation survives the arena.
		assert job.out.len == 64
		assert job.out[63] == 63
	}
}

fn test_prealloc_allocator_run_selects_ancestor() {
	$if prealloc {
		mut outer := arena.new()
		mut inner := arena.new()
		defer {
			inner.free()
			outer.free()
		}
		outer.push()
		inner.push()
		before := 'inner'.repeat(runtime_len(2))
		mut job := Job{}
		unsafe { outer.allocator().run(mut job, grow_and_fill_bytes) }
		assert inner.is_current()
		assert outer.owns(job.out.data)
		assert !inner.owns(job.out.data)
		after := 'after'.repeat(runtime_len(2))
		assert inner.owns(after.str)
		assert before == 'innerinner'
		inner.pop()
		assert outer.is_current()
		last := 'last'.repeat(runtime_len(2))
		assert outer.owns(last.str)
		outer.pop()
		assert job.out[63] == 63
	}
}

fn test_prealloc_explicit_calloc_in_inactive_and_parent_arenas() {
	$if prealloc {
		mut parent := arena.new()
		mut child := arena.new()
		mut idle := arena.new()
		defer {
			child.free()
			parent.free()
			idle.free()
		}
		parent.push()
		child.push()
		in_parent := unsafe { parent.allocator().calloc(32) }
		in_idle := unsafe { idle.allocator().calloc(32) }
		on_heap := unsafe { arena.heap_allocator().calloc(32) }
		in_child := 'child'.repeat(runtime_len(2))
		assert parent.owns(in_parent)
		assert idle.owns(in_idle)
		assert !idle.is_current()
		assert child.is_current()
		assert child.owns(in_child.str)
		assert !child.owns(on_heap) && !parent.owns(on_heap)
		p := unsafe { idle.allocator().try_calloc(16) } or { panic('try_calloc failed') }
		assert idle.owns(p)
		child.pop()
		parent.pop()
	}
}
