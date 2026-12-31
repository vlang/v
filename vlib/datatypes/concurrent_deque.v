module datatypes

import sync

@[heap]
struct ConcurrentDequeState[T] {
mut:
	mu    &sync.Mutex = sync.new_mutex()
	deque Deque[T]
}

// ConcurrentDeque is a thread-safe double-ended queue. Every operation locks an
// internal mutex, so one deque can be shared between threads.
@[heap; send; sync]
pub struct ConcurrentDeque[T] {
mut:
	state &ConcurrentDequeState[T]
}

// new_concurrent_deque creates an empty ConcurrentDeque.
pub fn new_concurrent_deque[T]() &ConcurrentDeque[T] {
	return &ConcurrentDeque[T]{
		state: &ConcurrentDequeState[T]{}
	}
}

// push_back appends item at the back.
pub fn (d &ConcurrentDeque[T]) push_back(item T) {
	mut state := d.state
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	state.deque.push_back(item)
}

// push_front prepends item at the front.
pub fn (d &ConcurrentDeque[T]) push_front(item T) {
	mut state := d.state
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	state.deque.push_front(item)
}

// pop_front removes and returns the front element, or an error when empty.
pub fn (d &ConcurrentDeque[T]) pop_front() !T {
	mut state := d.state
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	return state.deque.pop_front()
}

// pop_back removes and returns the back element, or an error when empty.
pub fn (d &ConcurrentDeque[T]) pop_back() !T {
	mut state := d.state
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	return state.deque.pop_back()
}

// peek_front returns the front element without removing it, or an error when empty.
pub fn (d &ConcurrentDeque[T]) peek_front() !T {
	mut state := d.state
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	return state.deque.peek_front()
}

// peek_back returns the back element without removing it, or an error when empty.
pub fn (d &ConcurrentDeque[T]) peek_back() !T {
	mut state := d.state
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	return state.deque.peek_back()
}

// len returns the number of elements.
pub fn (d &ConcurrentDeque[T]) len() int {
	mut state := d.state
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	return state.deque.len
}

// is_empty reports whether the deque holds no elements.
pub fn (d &ConcurrentDeque[T]) is_empty() bool {
	return d.len() == 0
}

// array returns a snapshot of the elements in front-to-back order.
pub fn (d &ConcurrentDeque[T]) array() []T {
	mut state := d.state
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	return state.deque.array()
}

// clear removes all elements.
pub fn (d &ConcurrentDeque[T]) clear() {
	mut state := d.state
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	state.deque = new_deque[T]()
}
