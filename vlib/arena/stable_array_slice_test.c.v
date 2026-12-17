import arena

fn test_slice_chunks_keep_their_addresses_after_growth() {
	page_len := 4096 / int(sizeof(int))
	mut values := arena.StableArray[int]{}
	defer { values.free() }
	initial_end := 3 * page_len + 2
	for i in 0 .. initial_end {
		values.push(i)
	}
	start := 2 * page_len - 2
	slice := values.slice(start, values.len()) or { panic('missing slice') }
	assert slice.len() == page_len + 4
	assert slice.get(-1) == none && slice.get(slice.len()) == none
	mut before_growth := slice.chunks()
	first_chunk := before_growth.next() or { panic('missing first chunk') }
	first := first_chunk.get(0) or { panic('missing first element') }

	// Grow far enough to replace the page table and fill the last original page.
	for i in initial_end .. 32 * page_len {
		values.push(i)
	}
	assert first_chunk.len() == 2
	original := values.get(start) or { panic('missing original element') }
	assert voidptr(first) == voidptr(original)
	assert *original == start

	next := before_growth.next() or { panic('missing second chunk') }
	assert next.len() == page_len
	last := before_growth.next() or { panic('missing last chunk') }
	assert last.len() == 2
	assert before_growth.next() == none
	assert before_growth.next() == none

	mut count := 0
	for chunk in slice.chunks() {
		assert chunk.get(-1) == none && chunk.get(chunk.len()) == none
		head := chunk.get(0) or { panic('empty chunk') }
		for i in 0 .. chunk.len() {
			value := chunk.get(i) or { panic('missing chunk element') }
			indexed := slice.get(count) or { panic('missing slice element') }
			assert *value == start + count
			assert voidptr(value) == voidptr(indexed)
			assert u64(value) == u64(head) + u64(i) * sizeof(int)
			count++
		}
	}
	assert count == slice.len()
}

fn test_slice_bounds() {
	mut values := arena.StableArray[int]{}
	defer { values.free() }
	empty_slice := values.slice(0, 0) or { panic('missing empty slice') }
	mut empty := empty_slice.chunks()
	assert empty_slice.len() == 0 && empty_slice.get(0) == none
	assert empty.next() == none
	assert values.slice(0, 1) == none
	values.push(10)
	values.push(20)
	values.push(30)
	assert values.slice(-1, 0) == none
	assert values.slice(2, 1) == none
	assert values.slice(0, 4) == none
	assert values.slice(max_int, max_int) == none
	single := values.slice(1, 2) or { panic('missing single-element slice') }
	assert single.len() == 1
	second := single.get(0) or { panic('missing element') }
	assert *second == 20
	tail := values.slice(3, 3) or { panic('missing empty slice at end') }
	mut at_end := tail.chunks()
	assert at_end.next() == none
}

fn test_exact_page_slice_borrows_without_allocating() {
	page_len := 4096 / 3
	mut values := arena.StableArray[[3]u8]{}
	defer { values.free() }
	for i in 0 .. 3 * page_len {
		values.push([u8(i >> 8), u8(i), u8(0xa5)]!)
	}
	mut ambient := arena.new()
	ambient.push()
	defer {
		ambient.pop()
		ambient.free()
	}
	view := values.slice(page_len, 2 * page_len) or { panic('missing page') }
	mut chunks := view.chunks()
	chunk := chunks.next() or { panic('missing chunk') }
	assert chunk.len() == page_len
	assert chunks.next() == none
	first := chunk.get(0) or { panic('missing first element') }
	last := view.get(page_len - 1) or { panic('missing last element') }
	assert voidptr(first) == voidptr(values.get(page_len) or { panic('missing original') })
	assert voidptr(last) == voidptr(values.get(2 * page_len - 1) or { panic('missing original') })
	assert ambient.used() == 0
}

fn test_slice_chunks_can_hold_oversized_elements() {
	mut values := arena.StableArray[[4097]u8]{}
	defer { values.free() }
	mut source := [4097]u8{}
	source[4096] = 17
	first := values.push(source)
	source[4096] = 29
	second := values.push(source)
	slice := values.slice(0, values.len()) or { panic('missing oversized slice') }
	mut chunks := slice.chunks()
	first_chunk := chunks.next() or { panic('missing oversized chunk') }
	second_chunk := chunks.next() or { panic('missing oversized chunk') }
	assert first_chunk.len() == 1 && second_chunk.len() == 1
	a := first_chunk.get(0) or { panic('missing first oversized value') }
	b := second_chunk.get(0) or { panic('missing second oversized value') }
	assert voidptr(a) == voidptr(first) && (*a)[4096] == 17
	assert voidptr(b) == voidptr(second) && (*b)[4096] == 29
	assert chunks.next() == none
}

struct EmptySliceItem {}

fn test_slice_chunks_preserve_distinct_zero_sized_items() {
	mut values := arena.StableArray[EmptySliceItem]{}
	defer { values.free() }
	first := values.push(EmptySliceItem{})
	second := values.push(EmptySliceItem{})
	view := values.slice(0, 2) or { panic('missing slice') }
	expected := [voidptr(first), voidptr(second)]!
	mut count := 0
	for chunk in view.chunks() {
		for i in 0 .. chunk.len() {
			element := chunk.get(i) or { panic('missing empty element') }
			assert voidptr(element) == expected[count]
			count++
		}
	}
	assert count == 2
	assert voidptr(first) != voidptr(second)
}
