module datatypes

fn segment_add(a int, b int) int {
	return a + b
}

fn segment_min(a int, b int) int {
	return if a < b { a } else { b }
}

fn segment_max(a int, b int) int {
	return if a > b { a } else { b }
}

fn segment_concat(a string, b string) string {
	return a + b
}

fn test_segment_tree_empty_errors() ! {
	mut st := new_segment_tree[int]([]int{}, segment_add)
	assert st.len() == 0
	assert st.is_empty() == true
	if _ := st.query(0, 0) {
		return error('expected an empty query to fail')
	} else {
		assert err.msg() == 'datatypes: SegmentTree query range [0, 0) is invalid'
	}
	if _ := st.query(-1, 0) {
		return error('expected a negative query to fail')
	} else {
		assert err.msg() == 'datatypes: SegmentTree query range [-1, 0) is invalid'
	}
	if _ := st.query(0, 1) {
		return error('expected an out-of-range query to fail')
	} else {
		assert err.msg() == 'datatypes: SegmentTree query range [0, 1) is invalid'
	}
	if _ := st.update(0, 1) {
		return error('expected an update on an empty tree to fail')
	} else {
		assert err.msg() == 'datatypes: SegmentTree index 0 out of bounds for length 0'
	}
}

fn test_segment_tree_query_ranges_for_sum_min_max() ! {
	values := [3, 1, 4, 1, 5, 9, 2, 6]
	mut sum_tree := new_segment_tree[int](values, segment_add)
	mut min_tree := new_segment_tree[int](values, segment_min)
	mut max_tree := new_segment_tree[int](values, segment_max)
	assert sum_tree.len() == values.len
	assert sum_tree.is_empty() == false
	assert sum_tree.query(0, values.len)! == 31
	assert sum_tree.query(0, 4)! == 9
	assert sum_tree.query(1, 3)! == 5
	assert sum_tree.query(7, 8)! == 6
	assert min_tree.query(0, values.len)! == 1
	assert min_tree.query(4, 8)! == 2
	assert max_tree.query(0, values.len)! == 9
	assert max_tree.query(1, 4)! == 4

	for left in 0 .. values.len {
		for right in left + 1 .. values.len + 1 {
			mut expected_sum := 0
			mut expected_min := values[left]
			mut expected_max := values[left]
			for i in left .. right {
				expected_sum += values[i]
				if values[i] < expected_min {
					expected_min = values[i]
				}
				if values[i] > expected_max {
					expected_max = values[i]
				}
			}
			assert sum_tree.query(left, right)! == expected_sum
			assert min_tree.query(left, right)! == expected_min
			assert max_tree.query(left, right)! == expected_max
		}
	}
}

fn test_segment_tree_preserves_left_to_right_order() ! {
	values := ['a', 'b', 'c', 'd']
	mut tree := new_segment_tree[string](values, segment_concat)
	assert tree.query(0, 4)! == 'abcd'
	assert tree.query(1, 3)! == 'bc'
	assert tree.query(0, 3)! == 'abc'
	assert tree.query(1, 4)! == 'bcd'
	assert tree.query(2, 3)! == 'c'
}

fn test_segment_tree_update_and_errors() ! {
	mut tree := new_segment_tree[int]([1, 2, 3, 4], segment_add)
	assert tree.query(0, 4)! == 10
	tree.update(1, 10)!
	assert tree.query(0, 4)! == 18
	assert tree.query(0, 2)! == 11
	assert tree.query(1, 3)! == 13
	assert tree.query(1, 2)! == 10
	tree.update(0, -5)!
	assert tree.query(0, 1)! == -5
	assert tree.query(0, 4)! == 12
	if _ := tree.update(-1, 0) {
		return error('expected a negative update index to fail')
	} else {
		assert err.msg() == 'datatypes: SegmentTree index -1 out of bounds for length 4'
	}
	if _ := tree.update(4, 0) {
		return error('expected an out-of-range update index to fail')
	} else {
		assert err.msg() == 'datatypes: SegmentTree index 4 out of bounds for length 4'
	}
	assert tree.query(0, 4)! == 12
	if _ := tree.query(2, 2) {
		return error('expected an empty query range to fail')
	} else {
		assert err.msg() == 'datatypes: SegmentTree query range [2, 2) is invalid'
	}
	if _ := tree.query(3, 5) {
		return error('expected a reversed query range to fail')
	} else {
		assert err.msg() == 'datatypes: SegmentTree query range [3, 5) is invalid'
	}
}

fn test_segment_tree_single_element_and_negative_values() ! {
	mut single := new_segment_tree[int]([7], segment_max)
	assert single.len() == 1
	assert single.query(0, 1)! == 7
	single.update(0, -3)!
	assert single.query(0, 1)! == -3

	mut negatives := new_segment_tree[int]([-5, -2, -9, -1], segment_max)
	assert negatives.query(0, 4)! == -1
	assert negatives.query(0, 3)! == -2
	assert negatives.query(1, 4)! == -1
	negatives.update(1, -10)!
	assert negatives.query(0, 2)! == -5
	assert negatives.query(1, 3)! == -9
}

fn test_segment_tree_larger_updates_match_reference() ! {
	mut values := []int{cap: 100}
	for i in 0 .. 100 {
		values << (i * 17) % 23
	}
	mut tree := new_segment_tree[int](values, segment_add)
	for step in 0 .. 30 {
		index := (step * 37) % values.len
		value := step * 11 - 100
		values[index] = value
		tree.update(index, value)!
	}

	for left in 0 .. 10 {
		for right in left + 1 .. 101 {
			if (left * 13 + right * 7) % 5 != 0 {
				continue
			}
			mut expected := 0
			for i in left .. right {
				expected += values[i]
			}
			assert tree.query(left, right)! == expected
		}
	}
}
