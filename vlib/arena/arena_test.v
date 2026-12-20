import arena
import strings

struct Point {
	x int
	y int
}

fn test_scope_allocations_come_from_the_arena() {
	mut a := arena.new()
	defer {
		a.free()
	}
	assert !arena.active()
	a.push()
	assert arena.active()
	assert a.is_current()
	s := 'number: ${42}'
	mut arr := []int{}
	for i in 0 .. 1000 {
		arr << i
	}
	mut m := map[string]int{}
	for i in 0 .. 200 {
		m['key${i}'] = i
	}
	mut sb := strings.new_builder(8)
	for i in 0 .. 100 {
		sb.write_string('${i},')
	}
	joined := sb.str()
	p := &Point{1, 2}
	a.pop()
	assert !arena.active()
	assert !a.is_current()
	assert a.owns(s.str)
	assert a.owns(arr.data)
	assert a.owns(joined.str)
	assert a.owns(p)
	assert a.used() > 0
	assert a.used() <= a.capacity()
	// Arena memory stays valid after pop, until the arena is reset or freed.
	assert s == 'number: 42'
	assert arr.len == 1000
	assert arr[999] == 999
	assert m.len == 200
	assert m['key199'] == 199
	assert joined.starts_with('0,1,2,3,')
	assert p.y == 2
	// After pop, allocations use the default allocator again: clone() copies
	// values out of the arena.
	s2 := s.clone()
	arr2 := arr.clone()
	m2 := m.clone()
	joined2 := joined.clone()
	assert !a.owns(s2.str)
	assert !a.owns(arr2.data)
	assert !a.owns(joined2.str)
	a.reset()
	assert a.used() == 0
	assert s2 == 'number: 42'
	assert arr2.len == 1000
	assert arr2[500] == 500
	assert m2.len == 200
	assert m2['key7'] == 7
	assert joined2.starts_with('0,1,2,3,')
}

fn test_nested_scopes() {
	mut outer := arena.new()
	mut inner := arena.new()
	defer {
		inner.free()
		outer.free()
	}
	outer.push()
	s1 := 'outer ${1}'
	inner.push()
	assert inner.is_current()
	assert !outer.is_current()
	s2 := 'inner ${2}'
	inner.pop()
	assert outer.is_current()
	s3 := 'outer ${3}'
	outer.pop()
	assert !arena.active()
	assert outer.owns(s1.str)
	assert !inner.owns(s1.str)
	assert inner.owns(s2.str)
	assert !outer.owns(s2.str)
	assert outer.owns(s3.str)
	inner.reset()
	assert inner.used() == 0
	assert s1 == 'outer 1'
	assert s3 == 'outer 3'
}

fn test_free_is_a_noop_for_arena_memory() {
	heap_ptr := unsafe { malloc(64) }
	mut a := arena.new()
	defer {
		a.free()
	}
	a.push()
	// Memory from the default allocator can still be freed in a scope.
	unsafe { free(heap_ptr) }
	p := unsafe { malloc(64) }
	unsafe { vmemset(p, 0x5a, 64) }
	q := unsafe { malloc(64) }
	unsafe { vmemset(q, 0x33, 64) }
	unsafe { free(p) }
	mut words := ['a', 'b', 'c']
	unsafe { words.free() }
	a.pop()
	// free() after pop is still a no-op for arena memory.
	unsafe { free(q) }
	assert a.owns(p)
	assert a.owns(q)
	unsafe {
		assert p[0] == 0x5a
		assert p[63] == 0x5a
		assert q[0] == 0x33
		assert q[63] == 0x33
	}
}

fn test_noslices_array_growth_and_free_preserve_arena_owned_buffers() {
	mut a := arena.new(chunk_size: 4096)
	defer {
		a.free()
	}
	a.push()
	marker := unsafe { malloc(32) }
	unsafe { vmemset(marker, 0x5a, 32) }
	mut values := []u8{len: 8, cap: 8, init: u8(index)}
	unsafe { values.flags.set(.noslices) }
	assert a.owns(values.data)
	for i in 8 .. 512 {
		values << u8(i % 251)
	}
	assert a.owns(values.data)
	for i in 0 .. values.len {
		assert values[i] == u8(i % 251)
	}
	unsafe { values.free() }
	mut offset_values := []u64{len: 4, cap: 4, init: u64(index)}
	unsafe { offset_values.flags.set(.noslices) }
	assert offset_values.pop_left() == 0
	for i in 4 .. 128 {
		offset_values << u64(i)
	}
	assert a.owns(offset_values.data)
	assert offset_values[0] == 1
	assert offset_values.last() == 127
	a.pop()
	// Unique buffers still belong to their arena after it is popped.
	unsafe { offset_values.free() }
	assert a.owns(marker)
	// Arena storage remains valid until the explicit bulk reset.
	unsafe { assert marker[0] == 0x5a && marker[31] == 0x5a }
	a.reset()
	assert a.used() == 0
}

fn test_realloc_copies_arena_memory_out_after_pop() {
	mut a := arena.new()
	defer {
		a.free()
	}
	a.push()
	p := unsafe { malloc(64) }
	unsafe { vmemset(p, 7, 64) }
	// The newest allocation of the current arena grows in place.
	grown := unsafe { realloc_data(p, 64, 128) }
	assert grown == p
	r := unsafe { malloc(32) }
	unsafe { vmemset(r, 9, 32) }
	mut m := map[int]int{}
	m[-1] = -1
	a.pop()
	q := unsafe { realloc_data(p, 128, 4096) }
	assert q != p
	assert !a.owns(q)
	assert a.owns(p)
	unsafe {
		assert q[0] == 7
		assert q[63] == 7
		free(q)
	}
	// v_realloc does not know the old size; the data is copied all the same.
	r2 := unsafe { v_realloc(r, 100) }
	assert !a.owns(r2)
	unsafe {
		assert r2[0] == 9
		assert r2[31] == 9
		free(r2)
	}
	// A map that was created in the arena keeps working when it grows after pop.
	for i in 0 .. 5000 {
		m[i] = i * 2
	}
	assert m.len == 5001
	assert m[-1] == -1
	assert m[4999] == 9998
}

fn test_v_realloc_of_an_older_block_in_the_current_arena() {
	mut a := arena.new()
	defer {
		a.free()
	}
	a.push()
	p := unsafe { malloc(16) }
	unsafe { vmemset(p, 1, 16) }
	q := unsafe { malloc(16) }
	unsafe { vmemset(q, 2, 16) }
	// `p` is not the newest allocation, so it is copied to a new block of the
	// arena right after `q`; without the old size, the copy must not overlap it.
	r := unsafe { v_realloc(p, 100) }
	a.pop()
	assert r != p
	assert a.owns(r)
	unsafe {
		for i in 0 .. 16 {
			assert r[i] == 1
			assert q[i] == 2
		}
	}
}

fn worker(id int) int {
	if arena.active() {
		// Spawned threads must start with the default allocator.
		return -1
	}
	mut a := arena.new(chunk_size: 4096)
	defer {
		a.free()
	}
	mut total := 0
	for round in 0 .. 50 {
		a.push()
		mut parts := []string{}
		for i in 0 .. 100 {
			parts << 'w${id}-r${round}-i${i}'
		}
		joined := parts.join(',')
		in_arena := a.owns(joined.str) && a.owns(parts.data)
		a.pop()
		if !in_arena {
			return -2
		}
		total += joined.len
		a.reset()
	}
	return total
}

fn expected_worker_total(id int) int {
	mut total := 0
	for round in 0 .. 50 {
		mut parts := []string{}
		for i in 0 .. 100 {
			parts << 'w${id}-r${round}-i${i}'
		}
		total += parts.join(',').len
	}
	return total
}

fn release_elsewhere(p &u8) bool {
	if arena.active() {
		return false
	}
	// Memory of another thread's arena: free() is a no-op, realloc copies it.
	unsafe { free(p) }
	q := unsafe { realloc_data(p, 16, 64) }
	ok := q != p && unsafe { q[0] == 42 && q[15] == 42 }
	unsafe { free(q) }
	return ok
}

fn test_spawned_threads_have_their_own_arenas() {
	mut main_arena := arena.new()
	defer {
		main_arena.free()
	}
	main_arena.push()
	p := unsafe { malloc(16) }
	unsafe { vmemset(p, 42, 16) }
	mut threads := []thread int{cap: 4}
	for id in 0 .. 4 {
		threads << spawn worker(id)
	}
	other := spawn release_elsewhere(p)
	main_arena.pop()
	results := threads.wait()
	other_ok := other.wait()
	assert other_ok
	assert results.len == 4
	for id, total in results {
		assert total == expected_worker_total(id)
	}
	assert main_arena.owns(p)
	assert unsafe { p[15] } == 42
}

fn churn_arenas(rounds int) int {
	mut total := 0
	for round in 0 .. rounds {
		mut a := arena.new(chunk_size: 1024)
		a.push()
		mut parts := []string{}
		for i in 0 .. 32 {
			parts << 'r${round}-i${i}-' + 'x'.repeat(i)
		}
		total += parts.join(',').len
		a.pop()
		a.free()
	}
	return total
}

fn release_repeatedly(p &u8, rounds int) bool {
	for _ in 0 .. rounds {
		unsafe { free(p) }
		q := unsafe { realloc_data(p, 16, 64) }
		if q == p || unsafe { q[0] != 42 || q[15] != 42 } {
			return false
		}
		unsafe { free(q) }
	}
	return true
}

fn test_other_threads_recognize_arena_memory_while_arenas_change() {
	mut main_arena := arena.new()
	defer {
		main_arena.free()
	}
	main_arena.push()
	p := unsafe { malloc(16) }
	unsafe { vmemset(p, 42, 16) }
	main_arena.pop()
	// The registry of chunks changes on some threads, while others look up
	// arena memory in it.
	mut churners := []thread int{cap: 3}
	for _ in 0 .. 3 {
		churners << spawn churn_arenas(100)
	}
	mut releasers := []thread bool{cap: 3}
	for _ in 0 .. 3 {
		releasers << spawn release_repeatedly(p, 2000)
	}
	totals := churners.wait()
	released := releasers.wait()
	assert released.all(it)
	assert totals.all(it == churn_arenas(100))
	assert main_arena.owns(p)
	assert unsafe { p[15] } == 42
}

fn test_arena_memory_is_reused_in_loops() {
	mut a := arena.new(chunk_size: 4096)
	defer {
		a.free()
	}
	mut warm_capacity := int(0)
	for i in 0 .. 2000 {
		a.push()
		mut sb := strings.new_builder(64)
		for j in 0 .. 100 {
			sb.write_string('line ${i} ${j}\n')
		}
		s := sb.str()
		in_arena := a.owns(s.str)
		a.pop()
		assert in_arena
		assert s.ends_with('line ${i} 99\n')
		a.reset()
		if i == 20 {
			warm_capacity = a.capacity()
		} else if i > 20 {
			// The kept chunk is big enough: no new memory is needed.
			assert a.capacity() == warm_capacity
		}
	}
	assert warm_capacity > 0
	assert warm_capacity <= 256 * 1024
}

@[unsafe]
fn test_gc_objects_referenced_from_arena_memory_survive() {
	mut a := arena.new()
	defer {
		a.free()
	}
	a.push()
	mut holder := []&Point{len: 200, init: unsafe { nil }}
	a.pop()
	assert a.owns(holder.data)
	for i in 0 .. holder.len {
		holder[i] = &Point{i, i * 2}
	}
	gc_collect()
	mut garbage := 0
	for i in 0 .. 20000 {
		g := &Point{i, i}
		garbage += g.x
	}
	gc_collect()
	assert garbage > 0
	for i in 0 .. holder.len {
		assert holder[i].x == i
		assert holder[i].y == i * 2
	}
}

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

fn test_misuse_panics_with_a_clear_message() {
	assert panic_message(fn () {
		mut a := arena.new()
		defer {
			a.free()
		}
		a.pop()
	}).contains('pop() without an active arena')
	assert panic_message(fn () {
		mut a := arena.new()
		mut b := arena.new()
		a.push()
		b.push()
		defer {
			b.pop()
			a.pop()
			b.free()
			a.free()
		}
		a.pop()
	}).contains('not the innermost active arena')
	assert panic_message(fn () {
		mut a := arena.new()
		a.push()
		defer {
			a.pop()
			a.free()
		}
		a.push()
	}).contains('already active')
	assert panic_message(fn () {
		mut a := arena.new()
		a.push()
		defer {
			a.pop()
			a.free()
		}
		a.reset()
	}).contains('reset() of an active arena')
	assert panic_message(fn () {
		mut a := arena.new()
		a.push()
		defer {
			a.pop()
			a.free()
		}
		a.free()
	}).contains('free() of an active arena')
	assert panic_message(fn () {
		mut a := arena.new()
		a.free()
		a.free() // freeing twice is fine
		a.push()
	}).contains('freed')
	assert !arena.active()
}

struct Attempt {
mut:
	denied bool
	ptr    voidptr
}

fn allocate(a &arena.Arena, bytes int, mut result Attempt) {
	defer {
		if message := recover() {
			if (arena.allocation_failure() or { panic(message) }) != .chunk_limit { panic(message) }
			result.denied = true
		}
	}
	a.push()
	defer { a.pop() }
	result.ptr = unsafe { vcalloc(bytes) }
}

fn try_allocate(a &arena.Arena, bytes int) bool {
	mut result := Attempt{}
	allocate(a, bytes, mut result)
	return !result.denied && !isnil(result.ptr)
}

fn inherited(a &arena.Arena, limits ?arena.ChunkLimits) arena.Arena {
	a.push()
	defer { a.pop() }
	return arena.new(chunk_size: 128, limits: limits)
}

fn test_zero_budget_denies_every_first_chunk_without_selecting_another_allocator() {
	mut a := arena.new(limits: arena.ChunkLimits{ max_live_bytes: 0 })
	defer { a.free() }
	assert !try_allocate(a, 1)
	assert !arena.active()
	assert a.capacity() == 0
	assert (a.chunk_usage() or { panic('missing budget') }) == arena.ChunkUsage{}
}

fn test_budget_clamps_growth_and_keeps_live_and_cumulative_counts_distinct() {
	mut root := arena.new(limits: arena.ChunkLimits{ max_live_bytes: 512, max_total_bytes: 768 })
	defer { root.free() }
	mut first := inherited(&root, none)
	assert try_allocate(&first, 8)
	initial := root.chunk_usage() or { panic('missing parent budget') }
	assert initial.live_bytes == initial.total_bytes
	assert initial.live_bytes > 128 && initial.live_bytes <= 512
	assert (first.chunk_usage() or { panic('missing budget') }) == initial
	assert !try_allocate(&root, 512)
	assert (root.chunk_usage() or { panic('missing budget') }) == initial
	first.reset()
	assert (root.chunk_usage() or { panic('missing budget') }) == initial
	first.free()
	assert (root.chunk_usage() or { panic('missing budget') }) == arena.ChunkUsage{
		peak_bytes:  initial.live_bytes
		total_bytes: initial.live_bytes
	}
	mut remaining := inherited(&root, none)
	defer { remaining.free() }
	assert try_allocate(&root, 8)
	assert (root.chunk_usage() or { panic('missing budget') }).live_bytes == 512
	assert !try_allocate(&remaining, 1)
	root.reset()
	assert !try_allocate(&remaining, 1)
}

fn test_child_inherits_parent_limits_and_keeps_the_budget_alive_after_parent_free() {
	mut root := arena.new(limits: arena.ChunkLimits{ max_total_bytes: 220 })
	mut child := inherited(&root, arena.ChunkLimits{ max_live_bytes: 200 })
	mut leaf := inherited(&child, none)
	root.free()
	child.free()
	defer { leaf.free() }
	assert try_allocate(&leaf, 15)
	assert !try_allocate(&leaf, 64 * 1024)
	usage := leaf.chunk_usage() or { panic('missing child budget') }
	assert usage.total_bytes <= 200
}

fn test_nested_budget_rejection_does_not_consume_parent_capacity() {
	mut root := arena.new(limits: arena.ChunkLimits{ max_total_bytes: 384 })
	defer { root.free() }
	mut child := inherited(&root, arena.ChunkLimits{ max_total_bytes: 64 })
	defer { child.free() }
	assert !try_allocate(&child, 512)
	assert (root.chunk_usage() or { panic('missing budget') }) == arena.ChunkUsage{}
	assert try_allocate(&root, 8)
	assert (root.chunk_usage() or { panic('missing budget') }).total_bytes == 384
	assert !try_allocate(&child, 1)
}

fn test_cumulative_limit_survives_release_even_when_no_chunks_are_live() {
	mut root := arena.new(limits: arena.ChunkLimits{ max_total_bytes: 384 })
	defer { root.free() }
	mut child := inherited(&root, none)
	assert try_allocate(&child, 320)
	child.free()
	before := root.chunk_usage() or { panic('missing budget') }
	assert before.live_bytes == 0 && before.total_bytes > 320
	assert !try_allocate(&root, 64)
	assert (root.chunk_usage() or { panic('missing budget') }) == before
}

fn competing_child(a &arena.Arena, start chan bool) bool {
	_ := <-start
	return try_allocate(a, 48)
}

fn test_concurrent_children_compete_for_the_same_last_chunk() {
	mut root := arena.new(limits: arena.ChunkLimits{ max_live_bytes: 160 })
	defer { root.free() }
	mut left := inherited(&root, none)
	mut right := inherited(&root, none)
	defer { left.free() }
	defer { right.free() }
	start := chan bool{cap: 2}
	first := spawn competing_child(&left, start)
	second := spawn competing_child(&right, start)
	start <- true
	start <- true
	did_first := first.wait()
	did_second := second.wait()
	assert did_first != did_second
	usage := root.chunk_usage() or { panic('missing budget') }
	assert usage.peak_bytes == usage.live_bytes && usage.total_bytes == usage.live_bytes
	assert usage.live_bytes <= 160
}

fn recover_with_arena_still_selected(bytes int, mut result Attempt) {
	defer {
		if message := recover() {
			result.denied = (arena.allocation_failure() or { panic(message) }) == .chunk_limit
		}
	}
	result.ptr = unsafe { vcalloc(bytes) }
}

fn test_quota_failure_can_be_recovered_while_the_same_exhausted_arena_is_current() {
	mut a := arena.new(limits: arena.ChunkLimits{ max_total_bytes: 0 })
	defer { a.free() }
	mut result := Attempt{}
	a.push()
	recover_with_arena_still_selected(1, mut result)
	a.pop()
	assert result.denied
	assert arena.allocation_failure() == none
}

fn ordinary_allocator_message(mut result Attempt) {
	defer {
		if _ := recover() { result.denied = arena.allocation_failure() == none }
	}
	panic('arena: chunk reservation limit exceeded')
}

fn test_a_host_panic_with_the_same_message_is_distinguishable() {
	mut result := Attempt{}
	ordinary_allocator_message(mut result)
	assert result.denied
}
