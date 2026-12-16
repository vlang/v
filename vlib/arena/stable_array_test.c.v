import arena

struct StableArrayItem {
mut:
	number int
}

fn test_stable_array_growth_preserves_addresses() {
	mut values := &arena.StableArray[StableArrayItem]{}
	defer {
		values.free()
		// Release the test's heap-allocated handle as well as its pages.
		unsafe { free(values) }
	}
	count := 10_000
	assert values.len() == 0
	assert values.get(0) == none
	mut saved := []&StableArrayItem{cap: count}
	defer { unsafe { saved.free() } }
	for i in 0 .. count {
		item := values.push(StableArrayItem{ number: i })
		saved << item
	}
	assert values.len() == count
	assert values.get(-1) == none
	assert values.get(values.len()) == none
	for i in 0 .. values.len() {
		mut item := values.get(i) or { panic('missing value') }
		assert voidptr(item) == voidptr(saved[i])
		assert item.number == i
		item.number++
		assert saved[i].number == i + 1
	}
}

@[aligned: 64]
struct StableArrayAlignedItem {
mut:
	number int
}

fn test_stable_array_aligns_every_element() {
	mut values := arena.StableArray[StableArrayAlignedItem]{}
	defer { values.free() }
	mut source := StableArrayAlignedItem{}
	for i in 0 .. 256 {
		source.number = i + 1
		item := values.push_ref(&source)
		assert u64(item) % 64 == 0
		assert item.number == i + 1
	}
	source.number = -1
	for i in 0 .. values.len() {
		item := values.get(i) or { panic('missing aligned value') }
		assert item.number == i + 1
	}
}

fn push_aligned_value(mut values arena.StableArray[StableArrayAlignedItem]) {
	defer {
		if message := recover() {
			assert message == 'arena: use StableArray.push_ref for alignment over 16 bytes with TinyCC on Linux amd64'
			// recover returns an owned copy of the panic message.
			unsafe { message.free() }
		}
	}
	second := values.push(StableArrayAlignedItem{ number: 42 })
	assert second.number == 42
}

fn test_push_overaligned_value_by_value() {
	mut values := arena.StableArray[StableArrayAlignedItem]{}
	defer { values.free() }
	source := StableArrayAlignedItem{ number: 7 }
	first := values.push_ref(&source)
	push_aligned_value(mut values)
	$if tinyc && linux && amd64 {
		assert values.len() == 1
		assert values.get(1) == none
	} $else {
		assert values.len() == 2
		second := values.get(1) or { panic('missing aligned copy') }
		assert second.number == 42
	}
	assert first.number == 7
}

@[aligned: 16]
struct StableArrayStackAlignedItem {
	words [3]int
}

fn test_push_at_16_byte_stack_alignment() {
	mut values := arena.StableArray[StableArrayStackAlignedItem]{}
	defer { values.free() }
	item := values.push(StableArrayStackAlignedItem{ words: [11, 22, 33]! })
	assert u64(item) % 16 == 0
	assert item.words == [11, 22, 33]!
}

fn test_push_fixed_array_of_overaligned_elements() {
	mut values := &arena.StableArray[[2]StableArrayAlignedItem]{}
	defer {
		values.free()
		// The test also owns the heap-allocated array handle.
		unsafe { free(values) }
	}
	mut source := [StableArrayAlignedItem{ number: 11 }, StableArrayAlignedItem{ number: 22 }]!
	first := values.push(source)
	second := values.push_ref(first)
	source[0].number = 33
	assert u64(first) % 64 == 0 && u64(second) % 64 == 0
	assert (*first)[0].number == 11 && (*first)[1].number == 22
	assert (*second)[0].number == 11 && (*second)[1].number == 22
}

fn test_stable_array_owns_its_storage() {
	mut ambient := arena.new()
	ambient.push()
	mut values := arena.StableArray[int]{}
	mut other := arena.StableArray[int]{}
	defer {
		values.free()
		other.free()
	}
	first := values.push(42)
	second := other.push(7)
	assert ambient.is_current()
	assert ambient.used() == 0
	ambient.pop()
	ambient.free()
	first_lifetime := arena.lifetime_token(first) or { panic('expected arena storage') }
	second_lifetime := arena.lifetime_token(second) or { panic('expected arena storage') }
	assert !first_lifetime.matches(second)
	assert *first == 42
	values.free()
	values.free()
	assert !first_lifetime.matches(first)
	assert second_lifetime.matches(second)
	assert *second == 7
	assert values.len() == 0
	assert values.get(0) == none
	reused := values.push(12)
	assert *reused == 12
	assert !first_lifetime.matches(reused)
	assert voidptr(values.get(0) or { panic('missing reused value') }) == voidptr(reused)
}

struct EmptyStableArrayItem {
}

fn test_zero_sized_items_have_distinct_stable_addresses() {
	mut values := arena.StableArray[EmptyStableArrayItem]{}
	defer { values.free() }
	first := values.push(EmptyStableArrayItem{})
	second := values.push(EmptyStableArrayItem{})
	assert voidptr(first) != voidptr(second)
	assert voidptr(values.get(0) or { panic('missing first item') }) == voidptr(first)
	assert voidptr(values.get(1) or { panic('missing second item') }) == voidptr(second)
}

fn test_push_copies_large_fixed_array_values() {
	mut values := arena.StableArray[[4097]u8]{}
	defer { values.free() }
	mut source := [4097]u8{init: u8(index % 251)}
	first := values.push(source)
	source[0] = 255
	source[4096] = 255
	for _ in 0 .. 16 {
		values.push(source)
	}
	stored := values.get(0) or { panic('missing first block') }
	assert voidptr(stored) == voidptr(first)
	for i in 0 .. 4097 {
		assert (*stored)[i] == u8(i % 251)
	}
	last := values.get(16) or { panic('missing last block') }
	assert (*last)[0] == 255 && (*last)[4096] == 255
}

fn test_fixed_arrays_with_an_uneven_page_stride() {
	mut values := arena.StableArray[[3]u8]{}
	defer { values.free() }
	for i in 0 .. 5000 {
		values.push([u8(i >> 8), u8(i), u8(0xa5)]!)
	}
	for i in 0 .. values.len() {
		item := values.get(i) or { panic('missing three-byte value') }
		assert (*item) == [u8(i >> 8), u8(i), u8(0xa5)]!
	}
}

fn test_push_keeps_borrowed_references() {
	mut targets := arena.StableArray[StableArrayItem]{}
	defer { targets.free() }
	mut target := targets.push(StableArrayItem{ number: 7 })
	mut refs := arena.StableArray[&StableArrayItem]{}
	defer { refs.free() }
	first := refs.push(target)
	for _ in 0 .. 2000 {
		refs.push(target)
	}
	target.number = 42
	copied := refs.push_ref(first)
	assert voidptr(*copied) == voidptr(target)
	stored := refs.get(0) or { panic('missing reference') }
	assert voidptr(stored) == voidptr(first)
	assert voidptr(*stored) == voidptr(target)
	assert (*stored).number == 42
	refs.free()
	assert target.number == 42
}

fn test_absent_slot_and_stored_none() {
	mut values := arena.StableArray[?int]{}
	defer { values.free() }
	empty := values.push(none)
	full := values.push(?int(42))
	for _ in 0 .. 1000 {
		values.push(none)
	}
	stored_empty := values.get(0) or { panic('missing slot for none') }
	assert voidptr(stored_empty) == voidptr(empty)
	assert *stored_empty == none
	stored_full := values.get(1) or { panic('missing slot for 42') }
	assert voidptr(stored_full) == voidptr(full)
	number := *stored_full
	assert (number or { panic('expected a value') }) == 42
	copied := values.push_ref(full)
	copied_number := *copied
	assert (copied_number or { panic('expected a copy') }) == 42
	copied_empty := values.push_ref(empty)
	assert *copied_empty == none
	assert values.get(values.len()) == none
}

fn populate_stable_strings(mut values arena.StableArray[string]) {
	for i in 0 .. 2048 {
		text := if i % 2 == 0 { 'even' } else { 'odd' }
		values.push(text.clone())
	}
}

fn test_strings_survive_worker_exit_and_collection() {
	mut values := &arena.StableArray[string]{}
	defer {
		values.free()
		// The mutable handle was allocated on the heap for the worker.
		unsafe { free(values) }
	}
	worker := spawn populate_stable_strings(mut values)
	worker.wait()
	gc_collect()
	for i in 0 .. values.len() {
		item := values.get(i) or { panic('missing string') }
		expected := if i % 2 == 0 { 'even' } else { 'odd' }
		assert *item == expected
		$if !gcboehm ? {
			// Each stored string owns a separate heap allocation.
			unsafe { item.free() }
		}
	}
	assert values.len() == 2048
}

fn push_with_chunk_limit(mut values arena.StableArray[int], count int) {
	defer {
		if message := recover() {
			assert (arena.allocation_failure() or { panic(message) }) == .chunk_limit
		}
	}
	for _ in 0 .. count {
		values.push(values.len())
	}
}

fn test_denied_first_push_and_later_growth_can_be_retried() {
	limit := 48 * 1024
	mut owner := arena.new(
		chunk_size: 1024
		limits:     arena.ChunkLimits{ max_live_bytes: u64(limit) }
	)
	owner.push()
	defer {
		owner.pop()
		owner.free()
	}
	mut values := arena.StableArray[int]{}
	defer { values.free() }
	// Leave room in the caller's chunk for recover() to return its message.
	unsafe { owner.allocator().calloc(1) }
	caller_usage := owner.chunk_usage() or { panic('missing budget') }
	// Temporarily reserve the shared budget in a sibling arena.
	mut blocker := arena.new(chunk_size: limit)
	unsafe { blocker.allocator().calloc(1) }
	push_with_chunk_limit(mut values, 1)
	assert values.len() == 0 && values.get(0) == none
	assert owner.is_current()
	blocker.free()

	first := values.push(0)
	blocker = arena.new(chunk_size: limit)
	unsafe { blocker.allocator().calloc(1) }
	push_with_chunk_limit(mut values, limit)
	accepted := values.len()
	assert accepted > 1 && accepted < limit
	assert owner.is_current()
	assert values.get(accepted) == none
	assert voidptr(values.get(0) or { panic('lost first value') }) == voidptr(first)
	for i in 0 .. accepted {
		item := values.get(i) or { panic('lost value after failed push') }
		assert *item == i
	}
	blocker.free()
	retried := values.push(accepted)
	assert *retried == accepted && values.len() == accepted + 1
	assert voidptr(values.get(accepted) or { panic('lost retried value') }) == voidptr(retried)
	values.free()
	assert (owner.chunk_usage() or { panic('missing budget') }).live_bytes == caller_usage.live_bytes
}
