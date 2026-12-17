import arena
import strings

struct PanicMessage {
mut:
	text string
}

fn capture_panic(f fn (), mut msg PanicMessage) {
	defer {
		if r := recover() {
			msg.text = r
		}
	}
	f()
}

fn panic_message(f fn ()) string {
	mut msg := PanicMessage{}
	capture_panic(f, mut msg)
	return msg.text
}

fn test_temp_end_reclaims_allocations_since_the_mark() {
	mut a := arena.new(chunk_size: 4096, limits: arena.ChunkLimits{ max_live_bytes: 1_000_000 })
	defer {
		a.free()
	}
	a.push()
	defer {
		a.pop()
	}
	first := 'before ${1}'
	assert a.owns(first.str)
	usage_before := a.used()
	budget_before := a.chunk_usage() or { panic('missing budget') }
	mark := a.temp_begin()
	assert a.used() == usage_before
	mut sb := strings.new_builder(256)
	for i in 0 .. 100 {
		sb.write_string('temporary ${i} ')
	}
	text := sb.str()
	assert a.owns(text.str)
	big := []u8{len: 100_000}
	assert a.owns(big.data)
	assert a.used() > usage_before
	assert (a.chunk_usage() or { panic('missing budget') }).live_bytes > budget_before.live_bytes
	a.temp_end(mark)
	assert a.used() == usage_before
	assert (a.chunk_usage() or { panic('missing budget') }).live_bytes == budget_before.live_bytes
	// Memory allocated before the mark is untouched.
	assert first == 'before 1'
}

fn test_nested_marks_end_in_lifo_order() {
	mut a := arena.new(chunk_size: 4096)
	defer {
		a.free()
	}
	a.push()
	defer {
		a.pop()
	}
	outer := a.temp_begin()
	first := 'outer ${1}'
	outer_used := a.used()
	assert outer_used > 0
	inner := a.temp_begin()
	second := 'inner ${2}'
	assert a.owns(second.str)
	assert a.used() > outer_used
	a.temp_end(inner)
	assert a.used() == outer_used
	assert first == 'outer 1'
	a.temp_end(outer)
	assert a.used() == 0
}

fn test_temp_keep_retains_memory_and_spends_the_mark() {
	assert panic_message(fn () {
		mut b := arena.new()
		defer {
			b.free()
		}
		spent := b.temp_begin()
		b.temp_keep(spent)
		b.temp_end(spent)
	}).contains('already ended or kept')
	mut a := arena.new(chunk_size: 4096)
	defer {
		a.free()
	}
	a.push()
	defer {
		a.pop()
	}
	mark := a.temp_begin()
	message := 'kept ${42}'
	kept_used := a.used()
	assert kept_used > 0
	a.temp_keep(mark)
	assert a.used() == kept_used
	assert a.owns(message.str)
	assert message == 'kept 42'
	// A new scope can be opened and ended above the kept memory.
	next := a.temp_begin()
	extra := 'next ${7}'
	assert a.owns(extra.str)
	a.temp_end(next)
	assert a.used() == kept_used
	assert message == 'kept 42'
}

fn test_ending_marks_out_of_order_panics_and_names_them() {
	message := panic_message(fn () {
		mut a := arena.new()
		defer {
			a.free()
		}
		outer := a.temp_begin()
		inner := a.temp_begin()
		a.temp_end(outer)
		a.temp_end(inner)
	})
	assert message.contains('LIFO')
	assert message.contains('mark #1')
	assert message.contains('mark #2')
}

fn test_mark_is_stale_after_reset() {
	message := panic_message(fn () {
		mut a := arena.new()
		defer {
			a.free()
		}
		mark := a.temp_begin()
		a.reset()
		a.temp_end(mark)
	})
	assert message.contains('stale')
}

fn test_mark_is_stale_after_free() {
	message := panic_message(fn () {
		mut a := arena.new()
		mark := a.temp_begin()
		a.free()
		a.temp_end(mark)
	})
	assert message.contains('freed')
}

fn test_mark_of_another_arena_panics() {
	message := panic_message(fn () {
		mut a := arena.new()
		mut b := arena.new()
		defer {
			a.free()
			b.free()
		}
		mark := a.temp_begin()
		b.temp_end(mark)
	})
	assert message.contains('another arena')
}

fn test_mark_from_freed_arena_cannot_close_new_scope() {
	message := panic_message(fn () {
		mut a := arena.new()
		old := a.temp_begin()
		a.free()
		mut b := arena.new()
		defer {
			b.free()
		}
		current := b.temp_begin()
		b.temp_keep(old)
		b.temp_end(current)
	})
	// A fresh arena can reuse the control block address and the first token.
	assert message.contains('stale') || message.contains('another arena')
}

fn test_realloc_across_mark_preserves_earlier_storage() {
	mut a := arena.new()
	defer {
		a.free()
	}
	a.push()
	defer {
		a.pop()
	}
	// Shrinking the pre-mark buffer in place would let scratch memory overwrite it.
	p := unsafe { malloc(64) }
	unsafe { vmemset(p, 7, 64) }
	before := a.used()
	mark := a.temp_begin()
	small := unsafe { realloc_data(p, 64, 16) }
	assert small != p
	unsafe { vmemset(malloc(64), 9, 64) }
	a.temp_end(mark)
	assert a.used() == before
	unsafe { assert p[63] == 7 }
}

fn hold_active_arena(a arena.Arena, ready chan bool, done chan bool) {
	a.push()
	defer {
		a.pop()
	}
	ready <- true
	_ := <-done
}

fn test_temp_begin_rejects_an_arena_active_on_another_thread() {
	message := panic_message(fn () {
		mut a := arena.new()
		defer {
			a.free()
		}
		ready := chan bool{}
		done := chan bool{}
		worker := spawn hold_active_arena(a, ready, done)
		_ := <-ready
		defer {
			done <- true
			worker.wait()
		}
		mark := a.temp_begin()
		a.temp_end(mark)
	})
	assert message.contains('active on another thread')
}
