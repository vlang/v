// Written by flopetautschnig (floscodes) (c) 2022

module datatypes

// RingBuffer represents a ring buffer also known as a circular buffer.
pub struct RingBuffer[T] {
mut:
	reader  int // index of the tail where data is going to be read
	writer  int // index of the head where data is going to be written
	content []T
}

// new_ringbuffer creates an empty ring buffer of size `s`.
pub fn new_ringbuffer[T](s int) RingBuffer[T] {
	return RingBuffer[T]{
		content: []T{len: s + 1, cap: s + 1}
	} // increasing custom set size by one element in order to make ring flow possible, so that writer cannot equal reader before reader-index has been read.
}

// push adds an element to the ring buffer.
pub fn (mut rb RingBuffer[T]) push(element T) ! {
	if rb.is_full() {
		return error('Buffer overflow')
	} else {
		rb.content[rb.writer] = element
		rb.move_writer()
	}
}

// pop returns the oldest element in the buffer.
// The vacated slot no longer retains the removed value.
pub fn (mut rb RingBuffer[T]) pop() !T {
	if rb.is_empty() {
		return error('Buffer is empty')
	}
	item := rb.content[rb.reader]
	// Move the value out bitwise: zeroing the slot directly avoids the assignment
	// freeing/dropping the old value, which `item` still shares (-autofree, -ownership).
	unsafe { vmemset(&rb.content[rb.reader], 0, int(sizeof(T))) }
	rb.move_reader()
	return item
}

// push_many pushes an array to the buffer.
pub fn (mut rb RingBuffer[T]) push_many(elements []T) ! {
	for v in elements {
		rb.push(v) or { return err }
	}
}

// pop_many returns `n` elements of the buffer starting with the oldest one.
pub fn (mut rb RingBuffer[T]) pop_many(n u64) ![]T {
	mut elements := []T{}
	for _ in 0 .. n {
		elements << rb.pop() or { return err }
	}
	return elements
}

// is_empty returns `true` if the ring buffer is empty, `false` otherwise.
pub fn (rb &RingBuffer[T]) is_empty() bool {
	return rb.reader == rb.writer // if reader equals writer it means that no value to read has been written before. It follows that the buffer is empty.
}

// is_full returns `true` if the ring buffer is full, `false` otherwise.
pub fn (rb &RingBuffer[T]) is_full() bool {
	if rb.writer + 1 == rb.reader {
		return true
	} else if rb.writer == rb.content.len - 1 && rb.reader == 0 {
		return true
	} else {
		return false
	}
}

// capacity returns the capacity of the ring buffer.
pub fn (rb &RingBuffer[T]) capacity() int {
	return rb.content.cap - 1 // reduce by one because of the extra element explained in function `new_ringbuffer()`
}

// clear empties the ring buffer and all pushed elements.
pub fn (mut rb RingBuffer[T]) clear() {
	rb = RingBuffer[T]{
		content: []T{len: rb.content.len, cap: rb.content.cap}
	}
}

// occupied returns the number of buffered elements in constant time.
pub fn (rb &RingBuffer[T]) occupied() int {
	if rb.writer >= rb.reader {
		return rb.writer - rb.reader
	}
	return rb.content.len - rb.reader + rb.writer
}

// remaining returns the remaining capacity of the buffer.
pub fn (rb &RingBuffer[T]) remaining() int {
	return rb.capacity() - rb.occupied()
}

// head an tail-pointer move methods
// these methods are not public, they are just an eneasement for handling the pointer-movement process.
fn (mut rb RingBuffer[T]) move_reader() {
	rb.reader++
	if rb.reader > rb.content.len - 1 {
		rb.reader = 0
	}
}

fn (mut rb RingBuffer[T]) move_writer() {
	rb.writer++
	if rb.writer > rb.content.len - 1 {
		rb.writer = 0
	}
}
