module datatypes

fn test_is_empty() {
	mut queue := Queue[int]{}
	assert queue.is_empty() == true
	queue.push(1)
	assert queue.is_empty() == false
}

fn test_len() {
	mut queue := Queue[int]{}
	assert queue.len() == 0
	queue.push(1)
	assert queue.len() == 1
	queue.pop()!
	assert queue.len() == 0
}

fn test_peek() {
	mut queue := Queue[int]{}
	queue.push(1)
	assert queue.peek()! == 1
	queue.push(2)
	assert queue.peek()! == 1
	queue = Queue[int]{}
	queue.peek() or { return }
	assert false
}

fn test_last() {
	mut queue := Queue[int]{}
	queue.push(1)
	assert queue.last()! == 1
	queue.push(2)
	assert queue.last()! == 2
	queue = Queue[int]{}
	queue.last() or { return }
	assert false
}

fn test_index() {
	mut queue := Queue[int]{}
	queue.push(1)
	assert queue.index(0)! == 1
	queue.push(2)
	assert queue.index(1)! == 2
	queue.pop()!
	queue.index(1) or { return }
	assert false
}

fn test_push() {
	mut queue := Queue[int]{}
	queue.push(1)
	queue.push(2)
	assert queue.peek()! == 1
}

fn test_pop() {
	mut queue := Queue[int]{}
	queue.push(1)
	queue.push(2)
	queue.push(3)
	assert queue.pop()! == 1
	queue.push(4)
	assert queue.pop()! == 2
	assert queue.pop()! == 3
	queue = Queue[int]{}
	queue.pop() or { return }
	assert false
}

fn test_array() {
	mut queue := Queue[int]{}
	queue.push(1)
	queue.push(2)
	assert queue.array() == [1, 2]
}

fn test_deque_interleaved() {
	mut d := new_deque[int]()
	assert d.is_empty() && d.len() == 0
	d.push_back(1)
	d.push_front(0)
	d.push_back(2)
	assert d.len() == 3
	assert d.array() == [0, 1, 2]
	assert d.peek_front()! == 0
	assert d.peek_back()! == 2
	assert d.pop_front()! == 0
	assert d.pop_back()! == 2
	assert d.pop_front()! == 1
	assert d.is_empty()
}

fn test_deque_empty_pop_front_errors() {
	mut d := new_deque[int]()
	d.pop_front() or {
		assert err.msg() == 'datatypes: pop_front from empty Deque'
		return
	}
	assert false, 'pop_front on empty must error'
}

fn test_deque_empty_pop_back_errors() {
	mut d := new_deque[int]()
	d.pop_back() or {
		assert err.msg() == 'datatypes: pop_back from empty Deque'
		return
	}
	assert false, 'pop_back on empty must error'
}

fn test_deque_empty_peek_front_errors() {
	d := new_deque[int]()
	d.peek_front() or {
		return
	}
	assert false, 'peek_front on empty must error'
}

fn test_deque_empty_peek_back_errors() {
	d := new_deque[int]()
	d.peek_back() or {
		return
	}
	assert false, 'peek_back on empty must error'
}

fn test_deque_popped_values_are_not_retained() {
	mut d := new_deque[string]()
	d.push_back('front payload')
	d.push_back('back payload')
	assert d.pop_front()! == 'front payload'
	assert d.pop_back()! == 'back payload'
	for value in d.buf {
		assert value == ''
	}
	d.push_front('reused')
	assert d.array() == ['reused']
}

fn test_deque_array_snapshot_is_independent() {
	mut d := new_deque[int]()
	d.push_back(1)
	d.push_back(2)
	mut snapshot := d.array()
	snapshot[0] = 9
	d.push_front(0)
	assert snapshot == [9, 2]
	assert d.array() == [0, 1, 2]
}

struct DequeRefPayload {
	value int
}

fn test_deque_reference_and_array_values_survive_pop() {
	mut refs := new_deque[&DequeRefPayload]()
	refs.push_back(&DequeRefPayload{ value: 7 })
	assert refs.pop_back()!.value == 7
	assert isnil(refs.buf[0])
	mut arrays := new_deque[[]int]()
	arrays.push_front([1, 2, 3])
	assert arrays.pop_front()! == [1, 2, 3]
	for value in arrays.buf {
		assert value.len == 0
	}
}

fn test_deque_wrap_and_growth() {
	mut d := new_deque[int]()
	// fill, drain from the front to move head mid-ring, then keep pushing
	// so the ring wraps around before it grows
	for i in 0 .. 6 {
		d.push_back(i)
	}
	for _ in 0 .. 4 {
		d.pop_front()!
	}
	for i in 6 .. 20 {
		d.push_back(i)
	}
	d.push_front(-1)
	mut expected := [-1, 4, 5]
	for i in 6 .. 20 {
		expected << i
	}
	assert d.array() == expected
	assert d.len() == expected.len
	mut drained := []int{}
	for !d.is_empty() {
		drained << d.pop_back()!
	}
	mut rev := expected.clone()
	rev.reverse_in_place()
	assert drained == rev, 'pop_back must drain in reverse order'
}

fn test_deque_as_stack_and_queue() {
	mut s := new_deque[string]()
	s.push_back('a')
	s.push_back('b')
	assert s.pop_back()! == 'b'
	assert s.pop_back()! == 'a'
	mut q := new_deque[string]()
	q.push_back('a')
	q.push_back('b')
	assert q.pop_front()! == 'a'
	assert q.pop_front()! == 'b'
}

fn test_push_and_pop() {
	mut r := new_ringbuffer[int](2)

	r.push(3) or { panic(err) }
	r.push(4) or { panic(err) }

	mut oldest_value := r.pop() or { 0 }

	assert oldest_value == 3

	r.push(5) or { panic(err) }

	oldest_value = r.pop() or { 0 }

	assert oldest_value == 4
}

fn test_clear_and_empty() {
	mut r := new_ringbuffer[int](4)
	r.push(3) or { panic(err) }
	r.push(4) or { panic(err) }

	oldest_value := r.pop() or { 0 }
	assert oldest_value == 3

	r.clear()

	assert r.is_empty() == true
}

fn test_capacity_and_is_full() {
	mut r := new_ringbuffer[int](4)

	assert r.capacity() == 4

	r.push(3) or { panic(err) }
	r.push(4) or { panic(err) }
	r.push(5) or { panic(err) }
	r.push(6) or { panic(err) }

	assert r.is_full() == true
}

fn test_occupied_and_remaining() {
	mut r := new_ringbuffer[int](4)

	r.push(3) or { panic(err) }
	r.push(4) or { panic(err) }

	assert r.occupied() == r.remaining()
}

fn test_push_and_pop_many() {
	mut r := new_ringbuffer[int](4)
	a := [1, 2, 3, 4]
	r.push_many(a) or { panic(err) }

	assert r.is_full() == true

	b := r.pop_many(4) or { panic(err) }

	assert a == b
}

fn test_a_fresh_buffer_is_empty_but_not_full() {
	mut rb := new_ringbuffer[int](4)
	assert rb.is_empty() == true
	assert rb.is_full() == false
	assert rb.occupied() == 0
	assert rb.remaining() == rb.capacity()
}

fn test_capacity_is_the_size_the_buffer_was_created_with() {
	assert new_ringbuffer[int](4).capacity() == 4
	assert new_ringbuffer[int](1).capacity() == 1
	assert new_ringbuffer[int](0).capacity() == 0
}

fn test_push_and_pop_preserve_fifo_order() {
	mut rb := new_ringbuffer[int](4)
	rb.push_many([1, 2, 3, 4]) or { panic(err) }
	assert rb.is_full() == true
	assert rb.occupied() == 4
	assert rb.remaining() == 0
	popped := rb.pop_many(4) or { panic(err) }
	assert popped == [1, 2, 3, 4]
	assert rb.is_empty() == true
	assert rb.occupied() == 0
	assert rb.remaining() == rb.capacity()
}

fn test_push_past_the_capacity_reports_an_overflow() ! {
	mut rb := new_ringbuffer[int](2)
	rb.push(1) or { panic(err) }
	rb.push(2) or { panic(err) }
	if _ := rb.push(3) {
		return error('expected a third push into a two-slot buffer to fail')
	} else {
		assert err.msg() == 'Buffer overflow'
	}
	assert rb.occupied() == 2
	assert rb.remaining() == 0
}

fn test_pop_from_an_empty_buffer_reports_an_error() ! {
	mut rb := new_ringbuffer[int](2)
	if _ := rb.pop() {
		return error('expected a pop from an empty buffer to fail')
	} else {
		assert err.msg() == 'Buffer is empty'
	}
	assert rb.is_empty() == true
	assert rb.remaining() == rb.capacity()
}

// push_many keeps whatever it wrote before the overflow: it does not roll the
// buffer back to the state it started in.
fn test_push_many_stops_at_the_first_overflow() ! {
	mut rb := new_ringbuffer[int](3)
	if _ := rb.push_many([1, 2, 3, 4, 5]) {
		return error('expected five values in a three-slot buffer to fail')
	} else {
		assert err.msg() == 'Buffer overflow'
	}
	assert rb.occupied() == 3
	kept := rb.pop_many(3) or { panic(err) }
	assert kept == [1, 2, 3]
}

// NOTE: the values pop_many already removed before the buffer ran dry are
// discarded with the error, so the caller cannot recover them.
fn test_pop_many_asking_for_more_than_it_holds_empties_the_buffer() ! {
	mut rb := new_ringbuffer[int](3)
	rb.push_many([1, 2, 3]) or { panic(err) }
	if _ := rb.pop_many(5) {
		return error('expected five pops from a three-slot buffer to fail')
	} else {
		assert err.msg() == 'Buffer is empty'
	}
	assert rb.is_empty() == true
	assert rb.occupied() == 0
	assert rb.remaining() == rb.capacity()
}

// The reader index has to wrap from the end of `content` back to the start
// while the writer is still moving forward, which the earlier tests never
// exercise because they drain the buffer before refilling it.
fn test_the_read_index_wraps_past_the_end_of_the_content_slice() {
	mut rb := new_ringbuffer[int](4)
	rb.push_many([1, 2, 3, 4]) or { panic(err) }
	rb.pop_many(3) or { panic(err) }
	assert rb.occupied() == 1
	assert rb.remaining() == 3
	rb.push_many([5, 6, 7]) or { panic(err) }
	assert rb.is_full() == true
	assert rb.occupied() == 4
	assert rb.remaining() == 0
	popped := rb.pop_many(4) or { panic(err) }
	assert popped == [4, 5, 6, 7]
	assert rb.is_empty() == true
	drained := rb.pop_many(3) or { []int{} }
	assert drained == []int{}
}

fn test_clear_resets_both_indices_and_zeroes_the_slots() {
	mut rb := new_ringbuffer[string](3)
	rb.push_many(['a', 'b', 'c']) or { panic(err) }
	rb.clear()
	assert rb.is_empty() == true
	assert rb.is_full() == false
	assert rb.occupied() == 0
	assert rb.remaining() == rb.capacity()
	assert rb.capacity() == 3
	rb.push('d') or { panic(err) }
	kept := rb.pop() or { panic(err) }
	assert kept == 'd'
	rb.pop() or { return }
	assert false, 'a cleared buffer should not yield a second value'
}

// NOTE: a buffer of size zero reports is_empty() and is_full() at the same
// time, and accepts neither a push nor a pop.
fn test_a_zero_sized_buffer_is_both_empty_and_full() ! {
	mut rb := new_ringbuffer[int](0)
	assert rb.is_empty() == true
	assert rb.is_full() == true
	assert rb.capacity() == 0
	if _ := rb.push(1) {
		return error('expected a push into a zero-sized buffer to fail')
	} else {
		assert err.msg() == 'Buffer overflow'
	}
	if _ := rb.pop() {
		return error('expected a pop from a zero-sized buffer to fail')
	} else {
		assert err.msg() == 'Buffer is empty'
	}
}

// A linear congruential generator rather than rand, so the sequence is the same
// on every run and a failure can be reproduced from the step number alone.
fn test_an_interleaved_sequence_matches_a_naive_reference() {
	for size in [1, 3, 7] {
		mut rb := new_ringbuffer[int](size)
		mut reference := []int{}
		mut seed := 1
		mut deepest := 0
		for i in 0 .. 200 {
			seed = (seed * 75 + 74) % 65537
			if seed % 3 != 0 {
				if rb.remaining() > 0 {
					rb.push(i) or { panic(err) }
					reference << i
				}
			} else if rb.occupied() > 0 {
				popped := rb.pop() or { panic(err) }
				assert popped == reference[0], 'size ${size}, step ${i}: got ${popped}, want ${reference[0]}'
				reference.delete(0)
			}
			assert rb.occupied() == reference.len, 'size ${size}, step ${i}'
			assert rb.remaining() == rb.capacity() - reference.len, 'size ${size}, step ${i}'
			assert rb.is_full() == (reference.len == size), 'size ${size}, step ${i}'
			assert rb.is_empty() == (reference.len == 0), 'size ${size}, step ${i}'
			if reference.len > deepest {
				deepest = reference.len
			}
		}
		// the reference and the buffer must have been driven to both extremes,
		// otherwise the loop proved nothing about wraparound
		assert deepest == size, 'size ${size} never filled up'
		assert reference.len == rb.occupied()
	}
}
