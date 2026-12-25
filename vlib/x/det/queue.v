module det

// Queue is a simple FIFO mailbox used as shared state in deterministic models.
// It is ordinary value-like state: the scheduler does not intercept operations
// on it. Tasks express waiting by returning step_yield() when pop() is none.
pub struct Queue[T] {
mut:
	items []T
}

// push appends one item to the back of the queue.
pub fn (mut q Queue[T]) push(item T) {
	q.items << item
}

// pop removes and returns the oldest item, or none when the queue is empty.
pub fn (mut q Queue[T]) pop() ?T {
	if q.items.len == 0 {
		return none
	}
	first := q.items[0]
	q.items.delete(0)
	return first
}

// len returns the number of queued items.
pub fn (q &Queue[T]) len() int {
	return q.items.len
}

// empty reports whether the queue has no items.
pub fn (q &Queue[T]) empty() bool {
	return q.items.len == 0
}
