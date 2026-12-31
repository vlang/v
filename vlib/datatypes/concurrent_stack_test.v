module datatypes

fn test_concurrent_stack_basic() {
	s := new_concurrent_stack[int]()
	assert s.is_empty()
	assert s.len() == 0
	assert s.array() == []int{}
	if _ := s.pop() {
		assert false, 'pop from empty stack must fail'
	} else {
		assert err.msg().contains('empty ConcurrentStack')
	}
	if _ := s.peek() {
		assert false, 'peek on empty stack must fail'
	} else {
		assert err.msg().contains('empty ConcurrentStack')
	}

	s.push(1)
	s.push(2)
	s.push(3)
	assert !s.is_empty()
	assert s.len() == 3
	assert s.peek()! == 3
	assert s.array() == [1, 2, 3]
	assert s.pop()! == 3
	assert s.peek()! == 2
	assert s.len() == 2
	assert s.array() == [1, 2]
	s.clear()
	assert s.is_empty()
	assert s.array() == []int{}
}

fn test_concurrent_stack_hammer() {
	s := new_concurrent_stack[int]()
	$if ownership ? {
		// Raw pointers cannot cross ownership thread boundaries without an Arc.
		for i in 0 .. 1000 {
			s.push(i)
		}
	} $else {
		done := chan bool{cap: 4}
		defer {
			done.close()
		}
		for worker in 0 .. 4 {
			spawn fn [s, worker, done] () {
				for i in 0 .. 250 {
					s.push(worker * 250 + i)
				}
				done <- true
			}()
		}
		for _ in 0 .. 4 {
			_ := <-done
		}
	}
	assert s.len() == 1000
	mut sum := 0
	for _ in 0 .. 1000 {
		sum += s.pop()!
	}
	assert sum == 1000 * 999 / 2
	assert s.is_empty()
}
