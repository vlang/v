module datatypes

fn test_concurrent_deque_basic() {
	d := new_concurrent_deque[int]()
	assert d.is_empty()
	assert d.len() == 0
	assert d.array() == []int{}
	if _ := d.pop_front() {
		assert false, 'pop_front from empty deque must fail'
	} else {
		assert err.msg().contains('empty Deque')
	}
	if _ := d.pop_back() {
		assert false, 'pop_back from empty deque must fail'
	} else {
		assert err.msg().contains('empty Deque')
	}
	if _ := d.peek_front() {
		assert false, 'peek_front on empty deque must fail'
	} else {
		assert err.msg().contains('empty Deque')
	}
	if _ := d.peek_back() {
		assert false, 'peek_back on empty deque must fail'
	} else {
		assert err.msg().contains('empty Deque')
	}

	d.push_back(2)
	d.push_back(3)
	d.push_front(1)
	assert !d.is_empty()
	assert d.len() == 3
	assert d.peek_front()! == 1
	assert d.peek_back()! == 3
	assert d.array() == [1, 2, 3]
	assert d.pop_front()! == 1
	assert d.pop_back()! == 3
	assert d.len() == 1
	assert d.array() == [2]
	d.clear()
	assert d.is_empty()
	assert d.array() == []int{}
}

fn test_concurrent_deque_hammer() {
	d := new_concurrent_deque[int]()
	$if ownership ? {
		// Raw pointers cannot cross ownership thread boundaries without an Arc.
		for i in 0 .. 1000 {
			if i % 2 == 0 {
				d.push_back(i)
			} else {
				d.push_front(i)
			}
		}
	} $else {
		done := chan bool{cap: 4}
		defer {
			done.close()
		}
		for worker in 0 .. 4 {
			spawn fn [d, worker, done] () {
				for i in 0 .. 250 {
					value := worker * 250 + i
					if i % 2 == 0 {
						d.push_back(value)
					} else {
						d.push_front(value)
					}
				}
				done <- true
			}()
		}
		for _ in 0 .. 4 {
			_ := <-done
		}
	}
	assert d.len() == 1000
	mut sum := 0
	for _ in 0 .. 1000 {
		sum += d.pop_front()!
	}
	assert sum == 1000 * 999 / 2
	assert d.is_empty()
}
