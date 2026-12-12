module arena

// StableArraySlice is a fixed range of elements borrowed from a StableArray.
// The view remains valid through growth and expires when the array is freed.
pub struct StableArraySlice[T] {
	pages  &&StableArraySlot[T] = unsafe { nil }
	offset int
	length int
}

// StableArrayChunks iterates over the contiguous portions of a StableArraySlice.
pub struct StableArrayChunks[T] {
	pages &&StableArraySlot[T] = unsafe { nil }
mut:
	page      int
	offset    int
	remaining int
}

// StableArrayChunk is a contiguous span of a StableArraySlice, within one page.
// It borrows the same storage as the slice.
pub struct StableArrayChunk[T] {
	first  &StableArraySlot[T] = unsafe { nil }
	length int
}

// slice borrows the half-open range [start, end), or returns none for invalid bounds.
pub fn (a &StableArray[T]) slice(start int, end int) ?StableArraySlice[T] {
	if start < 0 || end < start || end > a.length {
		return none
	}
	if start == end {
		return StableArraySlice[T]{}
	}
	page_len := stable_array_page_len[T]()
	// Directory growth leaves the old entries live in the array's private arena.
	first := unsafe { &a.pages[start / page_len] }
	return StableArraySlice[T]{
		pages:  first
		offset: start % page_len
		length: end - start
	}
}

// len returns the number of elements in the slice.
pub fn (s StableArraySlice[T]) len() int {
	return s.length
}

// get returns the address of the element at the given slice-relative index, or none.
pub fn (s StableArraySlice[T]) get(index int) ?&T {
	if index < 0 || index >= s.len() {
		return none
	}
	return stable_array_value_at(s.pages, s.offset + index)
}

// chunks returns an independent iterator over the slice's contiguous spans.
pub fn (s StableArraySlice[T]) chunks() StableArrayChunks[T] {
	return StableArrayChunks[T]{ pages: s.pages, offset: s.offset, remaining: s.length }
}

// next returns the next contiguous chunk, or none once the slice is exhausted.
pub fn (mut iter StableArrayChunks[T]) next() ?StableArrayChunk[T] {
	if iter.remaining == 0 {
		return none
	}
	page_available := stable_array_page_len[T]() - iter.offset
	length := if iter.remaining < page_available { iter.remaining } else { page_available }
	// Only the live elements within the current page belong to this chunk.
	first := unsafe { iter.pages[iter.page] + iter.offset }
	iter.page++
	iter.offset = 0
	iter.remaining -= length
	return StableArrayChunk[T]{ first: first, length: length }
}

// len returns the number of elements in the chunk.
pub fn (c StableArrayChunk[T]) len() int {
	return c.length
}

// get returns the address of the element at the given chunk-relative index, or none.
pub fn (c StableArrayChunk[T]) get(index int) ?&T {
	if index < 0 || index >= c.length {
		return none
	}
	// Chunk construction guarantees that the full span fits in one page.
	return unsafe { &c.first[index].value }
}
