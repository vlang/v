module datatypes

fn test_indexed_priority_queue_initial_state() {
	q := new_indexed_priority_queue[string, int]()
	assert q.len() == 0
	assert q.is_empty() == true
	assert q.contains('missing') == false
	assert q.priority('missing') == none
}

fn test_indexed_priority_queue_empty_errors() ! {
	mut q := new_indexed_priority_queue[string, int]()
	if _ := q.peek() {
		return error('expected peek on empty queue to fail')
	} else {
		assert err.msg() == 'datatypes: IndexedPriorityQueue is empty'
	}
	if _ := q.pop() {
		return error('expected pop on empty queue to fail')
	} else {
		assert err.msg() == 'datatypes: IndexedPriorityQueue is empty'
	}
	assert q.remove('missing') == false
}

fn test_indexed_priority_queue_push_peek_and_pop() ! {
	mut q := new_indexed_priority_queue[string, int]()
	q.push('c', 30)!
	q.push('a', 10)!
	q.push('b', 20)!
	assert q.len() == 3
	assert q.is_empty() == false
	assert q.contains('a') == true
	assert q.contains('d') == false
	assert *(q.priority('a') or { panic('missing') }) == 10
	assert *(q.priority('b') or { panic('missing') }) == 20
	assert *(q.priority('c') or { panic('missing') }) == 30
	assert q.priority('d') == none

	assert q.peek()! == 'a'
	assert q.pop()! == 'a'
	assert q.len() == 2
	assert q.contains('a') == false
	assert q.priority('a') == none
	assert q.peek()! == 'b'
	assert q.pop()! == 'b'
	assert q.pop()! == 'c'
	assert q.is_empty() == true
	assert q.len() == 0
}

fn test_indexed_priority_queue_duplicate_and_missing_key_errors() ! {
	mut q := new_indexed_priority_queue[string, int]()
	q.push('a', 10)!
	if _ := q.push('a', 99) {
		return error('expected duplicate key to fail')
	} else {
		assert err.msg() == 'datatypes: IndexedPriorityQueue key already exists'
	}
	assert q.len() == 1
	assert *(q.priority('a') or { panic('missing') }) == 10
	if _ := q.update('missing', 1) {
		return error('expected update of missing key to fail')
	} else {
		assert err.msg() == 'datatypes: IndexedPriorityQueue key not found'
	}
	assert q.len() == 1
	assert q.peek()! == 'a'
}

fn test_indexed_priority_queue_update_restores_order() ! {
	mut q := new_indexed_priority_queue[string, int]()
	q.push('a', 10)!
	q.push('b', 20)!
	q.push('c', 30)!
	q.push('d', 40)!
	assert q.peek()! == 'a'

	// Update to the same priority is a no-op.
	q.update('a', 10)!
	assert q.peek()! == 'a'

	// Raising the root priority moves it down.
	q.update('a', 45)!
	assert *(q.priority('a') or { panic('missing') }) == 45
	assert q.peek()! == 'b'

	// Lowering a leaf priority moves it to the root.
	q.update('d', 5)!
	assert *(q.priority('d') or { panic('missing') }) == 5
	assert q.peek()! == 'd'
	assert q.pop()! == 'd'

	q.update('c', 15)!
	assert q.peek()! == 'c'
	assert q.pop()! == 'c'

	q.update('b', 25)!
	assert q.peek()! == 'b'
	q.update('a', 1)!
	assert q.peek()! == 'a'
	assert q.pop()! == 'a'
	assert q.pop()! == 'b'
	assert q.is_empty()
}

fn test_indexed_priority_queue_remove() ! {
	mut q := new_indexed_priority_queue[string, int]()
	q.push('a', 1)!
	q.push('b', 2)!
	q.push('c', 3)!
	q.push('d', 4)!
	q.push('e', 5)!

	assert q.remove('missing') == false
	assert q.remove('c') == true
	assert q.remove('c') == false
	assert q.len() == 4
	assert q.contains('c') == false
	assert q.priority('c') == none

	// Removing the root moves the last key into the root position.
	assert q.remove('a') == true
	assert q.len() == 3
	assert q.contains('a') == false
	assert q.peek()! == 'b'

	assert q.remove('e') == true
	assert q.len() == 2
	q.update('d', 0)!
	assert q.peek()! == 'd'
	assert q.pop()! == 'd'
	assert q.pop()! == 'b'
	assert q.is_empty() == true
}

fn test_indexed_priority_queue_clear_and_reuse() ! {
	mut q := new_indexed_priority_queue[string, int]()
	q.push('a', 1)!
	q.push('b', 2)!
	q.clear()
	assert q.is_empty() == true
	assert q.len() == 0
	assert q.contains('a') == false
	assert q.contains('b') == false
	assert q.priority('a') == none
	if _ := q.peek() {
		return error('expected peek after clear to fail')
	} else {
		assert err.msg() == 'datatypes: IndexedPriorityQueue is empty'
	}
	q.push('c', 3)!
	assert q.len() == 1
	assert q.peek()! == 'c'
	assert q.pop()! == 'c'
}

fn test_indexed_priority_queue_other_generic_types() ! {
	mut strings := new_indexed_priority_queue[int, string]()
	strings.push(1, 'beta')!
	strings.push(2, 'alpha')!
	strings.push(3, 'gamma')!
	assert strings.peek()! == 2
	assert strings.pop()! == 2
	assert strings.pop()! == 1
	assert strings.pop()! == 3

	mut floats := new_indexed_priority_queue[string, f64]()
	floats.push('x', 1.5)!
	floats.push('y', -2.5)!
	floats.push('z', 0.0)!
	assert floats.peek()! == 'y'
	assert floats.pop()! == 'y'
	assert floats.pop()! == 'z'
	assert floats.pop()! == 'x'
}

fn test_indexed_priority_queue_equal_priorities() ! {
	mut q := new_indexed_priority_queue[string, int]()
	q.push('a', 7)!
	q.push('b', 7)!
	q.push('c', 7)!
	q.push('d', 7)!
	mut seen := []string{}
	for _ in 0 .. 4 {
		seen << q.pop()!
	}
	seen.sort()
	assert seen == ['a', 'b', 'c', 'd']
	assert q.is_empty() == true
}

fn test_indexed_priority_queue_randomized_order_against_reference() ! {
	mut q := new_indexed_priority_queue[int, int]()
	mut expected := map[int]int{}
	for key in 0 .. 100 {
		priority := (key * 37) % 53
		q.push(key, priority)!
		expected[key] = priority
	}
	assert q.len() == 100

	for key in 0 .. 100 {
		if key % 2 == 0 {
			priority := expected[key] - 20
			q.update(key, priority)!
			expected[key] = priority
		}
	}
	for key in 0 .. 100 {
		if key % 3 == 0 {
			assert q.remove(key) == true
			expected.delete(key)
		}
	}
	assert q.len() == expected.len
	for key, _ in expected {
		assert q.contains(key) == true
		assert *(q.priority(key) or { panic('missing') }) == expected[key]
	}

	mut last_priority := -1000
	mut popped := 0
	for !q.is_empty() {
		key := q.peek()!
		priority := *(q.priority(key) or { panic('missing') })
		assert priority >= last_priority
		assert expected[key] == priority
		assert q.pop()! == key
		last_priority = priority
		popped++
	}
	assert popped == expected.len
	assert q.is_empty() == true
}
