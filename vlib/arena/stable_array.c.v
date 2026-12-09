module arena

const stable_array_page_bytes = 4096

// StableArray is a grow-only array with its own lazily allocated arena.
// Pushing values preserves all existing element addresses. Free the array
// when its references are no longer needed. Pass it by reference and
// synchronize access when sharing it between threads.
pub struct StableArray[T] {
mut:
	storage   Arena
	pages     []&StableArraySlot[T]
	next      &StableArraySlot[T] = unsafe { nil }
	remaining int
	length    int
}

// Keep T as an addressable field, including when T is an option or a fixed array.
struct StableArraySlot[T] {
mut:
	value T
}

// The offset of value after a byte gives T's alignment, including nested fields.
struct StableArrayAlignment[T] {
	padding u8
	value   T
}

@[inline]
fn stable_array_page_len[T]() int {
	size := sizeof(StableArraySlot[T])
	// A zero-sized T has a zero pointer stride. Give each such value its own page.
	return if size == 0 || size > stable_array_page_bytes {
		1
	} else {
		stable_array_page_bytes / int(size)
	}
}

// len returns the number of pushed values.
pub fn (a &StableArray[T]) len() int {
	return a.length
}

// push appends a value and returns its address, which stays valid until free.
// The value is copied by assignment, so any references it contains keep their
// original lifetimes. On TinyCC on Linux amd64, use push_ref for aggregate
// values with alignment greater than 16 bytes.
pub fn (mut a StableArray[T]) push(value T) &T {
	$if tinyc && linux && amd64 {
		// Fixed-array parameters already pass by address.
		$if T !is $array_fixed {
			// TinyCC mispasses over-aligned aggregates on the amd64 stack.
			if int(__offsetof(StableArrayAlignment[T], value)) > 16 {
				panic('arena: use StableArray.push_ref for alignment over 16 bytes with TinyCC on Linux amd64')
			}
		}
	}
	mut slot := a.next_slot()
	slot.value = value
	return a.finish_push(slot)
}

// push_ref copies the referenced value into the array and returns its stable address.
pub fn (mut a StableArray[T]) push_ref(value &T) &T {
	mut slot := a.next_slot()
	slot.value = *value
	return a.finish_push(slot)
}

@[inline]
fn (mut a StableArray[T]) next_slot() &StableArraySlot[T] {
	if a.length == max_int {
		panic('arena: StableArray length overflow')
	}
	if a.remaining == 0 {
		if a.storage.handle == unsafe { nil } {
			a.storage = new(chunk_size: 2 * stable_array_page_bytes)
		}
		// Select the private arena for both the page and the page table.
		unsafe { a.storage.allocator().run(mut a, stable_array_add_page[T]) }
	}
	return a.next
}

@[inline]
fn (mut a StableArray[T]) finish_push(slot &StableArraySlot[T]) &T {
	// Advance only after the value was written. One past the page is never dereferenced.
	a.next = unsafe { slot + 1 }
	a.remaining--
	a.length++
	return &slot.value
}

// get returns the address of the value at index, or none if it is out of bounds.
// The address stays valid until free.
pub fn (a &StableArray[T]) get(index int) ?&T {
	if index < 0 || index >= a.length {
		return none
	}
	// A valid index guarantees the directory has at least one entry.
	return stable_array_value_at(unsafe { &a.pages[0] }, index)
}

@[inline]
fn stable_array_value_at[T](pages &&StableArraySlot[T], index int) &T {
	page_len := stable_array_page_len[T]()
	// Both get methods check their logical bounds before indexing into a page.
	return unsafe { &pages[index / page_len][index % page_len].value }
}

// free releases all storage and invalidates every reference returned by the
// array. It leaves an empty array that can be used again.
pub fn (mut a StableArray[T]) free() {
	a.pages = []&StableArraySlot[T]{}
	a.storage.free()
	a.next = unsafe { nil }
	a.remaining = 0
	a.length = 0
}

fn stable_array_add_page[T](mut a StableArray[T]) {
	// A failed table allocation must not strand an unpublished page in the arena.
	a.pages.ensure_cap(a.pages.len + 1)
	// Reserve correctly aligned storage for T. Only the table of page pointers grows.
	page_len := stable_array_page_len[T]()
	page := []StableArraySlot[T]{cap: page_len}
	first := unsafe { &StableArraySlot[T](page.data) }
	a.pages << first
	a.next = first
	a.remaining = page_len
}
