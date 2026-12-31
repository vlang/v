module datatypes

import sync

@[heap]
struct ConcurrentStackState[T] {
mut:
	mu    &sync.Mutex = sync.new_mutex()
	items []T
}

// ConcurrentStack is a thread-safe LIFO stack. Every operation locks an
// internal mutex, so a single stack can be shared between threads.
@[heap; send; sync]
pub struct ConcurrentStack[T] {
mut:
	state &ConcurrentStackState[T]
}

// new_concurrent_stack creates an empty ConcurrentStack.
pub fn new_concurrent_stack[T]() &ConcurrentStack[T] {
	return &ConcurrentStack[T]{
		state: &ConcurrentStackState[T]{}
	}
}

// push adds an element to the top of the stack.
pub fn (s &ConcurrentStack[T]) push(item T) {
	mut state := s.state
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	state.items << item
}

// pop removes and returns the top element, or an error when empty.
pub fn (s &ConcurrentStack[T]) pop() !T {
	mut state := s.state
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	if state.items.len == 0 {
		return error('datatypes: pop from empty ConcurrentStack')
	}
	return state.items.pop()
}

// peek returns the top element without removing it, or an error when empty.
pub fn (s &ConcurrentStack[T]) peek() !T {
	mut state := s.state
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	if state.items.len == 0 {
		return error('datatypes: peek on empty ConcurrentStack')
	}
	return state.items.last()
}

// len returns the number of elements.
pub fn (s &ConcurrentStack[T]) len() int {
	mut state := s.state
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	return state.items.len
}

// is_empty reports whether the stack holds no elements.
pub fn (s &ConcurrentStack[T]) is_empty() bool {
	return s.len() == 0
}

// array returns a snapshot of the elements from bottom to top.
pub fn (s &ConcurrentStack[T]) array() []T {
	mut state := s.state
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	return state.items.clone()
}

// clear removes all elements.
pub fn (s &ConcurrentStack[T]) clear() {
	mut state := s.state
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	state.items.clear()
}
