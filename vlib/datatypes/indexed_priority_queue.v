module datatypes

// IndexedPriorityQueue is a minimum-priority queue with unique keys. Every key
// has one priority and can be looked up, updated, or removed in O(log n).
// Keys must be valid V map key types; priorities must support `<` with a
// consistent total order (floating-point NaN priorities are unsupported).
pub struct IndexedPriorityQueue[K, P] {
mut:
	keys       []K
	priorities []P
	positions  map[K]int
}

// new_indexed_priority_queue creates an empty IndexedPriorityQueue.
pub fn new_indexed_priority_queue[K, P]() IndexedPriorityQueue[K, P] {
	return IndexedPriorityQueue[K, P]{
		positions: map[K]int{}
	}
}

// len returns the number of queued keys.
pub fn (q &IndexedPriorityQueue[K, P]) len() int {
	return q.keys.len
}

// is_empty reports whether the queue holds no keys.
pub fn (q &IndexedPriorityQueue[K, P]) is_empty() bool {
	return q.keys.len == 0
}

// contains reports whether key is currently in the queue.
pub fn (q &IndexedPriorityQueue[K, P]) contains(key K) bool {
	return key in q.positions
}

// priority returns a reference to the current priority of key, or none if key
// is not queued. The reference is valid while the queue is not mutated.
pub fn (q &IndexedPriorityQueue[K, P]) priority(key K) ?&P {
	if key in q.positions {
		return &q.priorities[q.positions[key]]
	}
	return none
}

// push inserts a new key with the given priority.
// It returns an error if key is already present.
pub fn (mut q IndexedPriorityQueue[K, P]) push(key K, priority P) ! {
	if key in q.positions {
		return error('datatypes: IndexedPriorityQueue key already exists')
	}
	index := q.keys.len
	q.keys << key
	q.priorities << priority
	q.positions[key] = index
	q.sift_up(index)
}

// update changes the priority of an existing key and restores heap order.
// It returns an error if key is not present.
pub fn (mut q IndexedPriorityQueue[K, P]) update(key K, priority P) ! {
	if key !in q.positions {
		return error('datatypes: IndexedPriorityQueue key not found')
	}
	index := q.positions[key]
	q.priorities[index] = priority
	moved := q.sift_up(index)
	if moved == index {
		q.sift_down(index)
	}
}

// peek returns the key with the minimum priority without removing it.
pub fn (q &IndexedPriorityQueue[K, P]) peek() !K {
	if q.keys.len == 0 {
		return error('datatypes: IndexedPriorityQueue is empty')
	}
	return q.keys[0]
}

// pop removes and returns the key with the minimum priority.
// It returns an error if the queue is empty.
pub fn (mut q IndexedPriorityQueue[K, P]) pop() !K {
	if q.keys.len == 0 {
		return error('datatypes: IndexedPriorityQueue is empty')
	}
	key := q.keys[0]
	q.remove_at(0)
	return key
}

// remove deletes key and its priority, returning true if key was present.
pub fn (mut q IndexedPriorityQueue[K, P]) remove(key K) bool {
	if key !in q.positions {
		return false
	}
	q.remove_at(q.positions[key])
	return true
}

// clear removes all keys from the queue.
pub fn (mut q IndexedPriorityQueue[K, P]) clear() {
	q.keys.clear()
	q.priorities.clear()
	q.positions.clear()
}

fn (mut q IndexedPriorityQueue[K, P]) remove_at(index int) {
	key := q.keys[index]
	last := q.keys.len - 1
	if index != last {
		moved_key := q.keys[last]
		q.keys[index] = moved_key
		q.priorities[index] = q.priorities[last]
		q.positions[moved_key] = index
	}
	q.keys.pop()
	q.priorities.pop()
	q.positions.delete(key)
	if index < q.keys.len {
		moved := q.sift_up(index)
		if moved == index {
			q.sift_down(index)
		}
	}
}

fn (mut q IndexedPriorityQueue[K, P]) swap(i int, j int) {
	if i == j {
		return
	}
	q.keys[i], q.keys[j] = q.keys[j], q.keys[i]
	q.priorities[i], q.priorities[j] = q.priorities[j], q.priorities[i]
	q.positions[q.keys[i]] = i
	q.positions[q.keys[j]] = j
}

fn (mut q IndexedPriorityQueue[K, P]) sift_up(index int) int {
	mut child := index
	for child > 0 {
		parent := (child - 1) / 2
		if q.priorities[child] < q.priorities[parent] {
			q.swap(child, parent)
			child = parent
		} else {
			break
		}
	}
	return child
}

fn (mut q IndexedPriorityQueue[K, P]) sift_down(index int) {
	mut parent := index
	n := q.keys.len
	for {
		left := 2 * parent + 1
		if left >= n {
			break
		}
		right := left + 1
		smallest := if right < n && q.priorities[right] < q.priorities[left] {
			right
		} else {
			left
		}
		if !(q.priorities[smallest] < q.priorities[parent]) {
			break
		}
		q.swap(parent, smallest)
		parent = smallest
	}
}
