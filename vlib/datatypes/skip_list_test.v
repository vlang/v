module datatypes

fn test_skip_list_empty_and_basic_operations() {
	mut l := new_skip_list[int, string]()
	assert l.len() == 0
	assert l.is_empty()
	if _ := l.get(1) {
		assert false, 'empty skip list must not contain keys'
	}
	assert !l.exists(1)
	assert !l.delete(1)
	assert l.keys() == []int{}
	assert l.values() == []string{}

	l.set(2, 'two')
	l.set(1, 'one')
	l.set(3, 'three')
	assert l.len() == 3
	assert !l.is_empty()
	assert l.exists(1)
	assert l.exists(2)
	assert l.exists(3)
	assert l.get(1)? == 'one'
	assert l.get(2)? == 'two'
	assert l.get(3)? == 'three'
	assert l.keys() == [1, 2, 3]
	assert l.values() == ['one', 'two', 'three']

	l.set(2, 'TWO')
	assert l.len() == 3
	assert l.get(2)? == 'TWO'
	assert l.keys() == [1, 2, 3]
	assert l.values() == ['one', 'TWO', 'three']
	assert l.delete(2)
	assert !l.delete(2)
	assert !l.exists(2)
	assert l.len() == 2
	assert l.keys() == [1, 3]
	assert l.values() == ['one', 'three']
	assert l.delete(1)
	assert l.delete(3)
	assert l.is_empty()
	assert l.len() == 0
	assert l.keys() == []int{}
	l.set(1, 'again')
	assert l.get(1)? == 'again'
	l.clear()
	assert l.is_empty()
	assert !l.exists(1)
	l.set(5, 'five')
	assert l.get(5)? == 'five'
}

fn test_skip_list_string_keys() {
	mut l := new_skip_list[string, int]()
	l.set('delta', 4)
	l.set('alpha', 1)
	l.set('gamma', 3)
	l.set('beta', 2)
	assert l.keys() == ['alpha', 'beta', 'delta', 'gamma']
	assert l.values() == [1, 2, 4, 3]
	assert l.get('gamma')? == 3
	assert l.delete('delta')
	assert l.delete('alpha')
	assert l.keys() == ['beta', 'gamma']
	assert l.values() == [2, 3]
}

fn test_skip_list_many_entries_and_reuse() {
	mut l := new_skip_list[int, int]()
	for i in 0 .. 200 {
		key := (i * 73) % 200
		l.set(key, key * 10)
	}
	assert l.len() == 200
	mut expected := []int{len: 200}
	for i in 0 .. 200 {
		expected[i] = i
	}
	assert l.keys() == expected
	for i in 0 .. 200 {
		assert l.get(i)? == i * 10
		assert l.exists(i)
	}
	mut removed := 0
	for key in 0 .. 200 {
		if key % 3 == 0 {
			assert l.delete(key)
			removed++
		}
	}
	assert l.len() == 200 - removed
	assert !l.exists(0)
	assert l.exists(1)
	assert !l.delete(0)
	mut remaining := []int{}
	for i in 0 .. 200 {
		if i % 3 != 0 {
			remaining << i
		}
	}
	assert l.keys() == remaining
	for i in 0 .. 200 {
		if i % 3 == 0 {
			l.set(i, i * 10)
		}
	}
	assert l.len() == 200
	assert l.keys() == expected
	l.clear()
	assert l.is_empty()
	assert l.keys() == []int{}
	for i in 0 .. 20 {
		l.set(i, i)
	}
	assert l.len() == 20
	assert l.get(19)? == 19
}

fn test_skip_list_updates_existing_values() {
	mut l := new_skip_list[int, []int]()
	for i in 0 .. 50 {
		l.set(i, [i])
	}
	for i in 0 .. 50 {
		l.set(i, [i * 2])
	}
	assert l.len() == 50
	for i in 0 .. 50 {
		value := l.get(i)?
		assert value == [i * 2]
	}
	assert l.keys().len == 50
	assert l.values().len == 50
}
