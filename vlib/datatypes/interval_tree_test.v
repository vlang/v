module datatypes

fn test_interval_tree_remove_single_child_and_rotations() ! {
	mut tree := new_interval_tree[string]()
	assert !tree.remove(5, 4, 'invalid')
	// Inserting 10, 5, 7 creates a right-left imbalance at 10.
	tree.insert(10, 20, 'root')!
	tree.insert(5, 15, 'left')!
	tree.insert(7, 17, 'middle')!
	assert tree.query(0, 100)! == ['left', 'middle', 'root']
	assert tree.remove(10, 20, 'root')
	assert tree.query(0, 100)! == ['left', 'middle']

	// Removing a node with only a left child promotes that child.
	mut right := new_interval_tree[string]()
	right.insert(10, 20, 'root')!
	right.insert(5, 15, 'left')!
	right.insert(15, 25, 'right')!
	right.insert(12, 18, 'inner')!
	assert right.remove(10, 20, 'root')
	assert right.query(-100, 100)! == ['left', 'inner', 'right']

	mut single := new_interval_tree[string]()
	single.insert(10, 20, 'root')!
	single.insert(5, 15, 'left')!
	assert single.remove(10, 20, 'root')
	assert single.query(0, 100)! == ['left']
}

fn test_interval_tree_empty_state_and_errors() ! {
	mut tree := new_interval_tree[string]()
	assert tree.len() == 0
	assert tree.is_empty()
	assert tree.query(0, 1)! == []string{}
	assert tree.query(-10, -5)! == []string{}
	removed := tree.remove(0, 1, 'missing')
	assert !removed

	if _ := tree.insert(6, 5, 'x') {
		return error('expected reversed interval insert to fail')
	} else {
		assert err.msg() == 'datatypes: IntervalTree interval [6, 5] is invalid'
	}
	assert tree.query(5, 5)! == []string{}
	if _ := tree.query(6, 5) {
		return error('expected reversed query range to fail')
	} else {
		assert err.msg() == 'datatypes: IntervalTree query range [6, 5] is invalid'
	}
	assert tree.len() == 0
	assert tree.is_empty()
}

fn test_interval_tree_overlap_and_half_open_boundaries() ! {
	mut tree := new_interval_tree[string]()
	tree.insert(1, 5, 'a')!
	tree.insert(5, 10, 'b')!
	tree.insert(3, 8, 'c')!
	assert tree.len() == 3
	assert !tree.is_empty()

	// Closed intervals: [1,5], [5,10] and [3,8] all overlap at endpoint 5.
	assert tree.query(4, 5)! == ['a', 'c', 'b']
	assert tree.query(5, 6)! == ['a', 'c', 'b']
	assert tree.query(4, 6)! == ['a', 'c', 'b']
	assert tree.query(0, 0)! == []string{}
	assert tree.query(0, 1)! == ['a']
	assert tree.query(0, 2)! == ['a']
	assert tree.query(9, 20)! == ['b']
	assert tree.query(11, 20)! == []string{}
	assert tree.query(0, 20)! == ['a', 'c', 'b']
	// Point queries include intervals that touch the point, and the query range
	// may contain an interval or be contained by it.
	assert tree.query(1, 1)! == ['a']
	assert tree.query(5, 5)! == ['a', 'c', 'b']
	assert tree.query(10, 10)! == ['b']
	assert tree.query(2, 3)! == ['a', 'c']
	assert tree.query(0, 100)! == ['a', 'c', 'b']
	assert tree.query(6, 7)! == ['c', 'b']
}

fn test_interval_tree_same_start_duplicates_and_removal() ! {
	mut tree := new_interval_tree[string]()
	tree.insert(2, 6, 'first')!
	tree.insert(2, 6, 'second')!
	tree.insert(2, 4, 'short')!
	tree.insert(2, 10, 'long')!
	assert tree.query(3, 5)! == ['first', 'second', 'short', 'long']
	assert tree.query(7, 9)! == ['long']

	mut removed := tree.remove(2, 6, 'first')
	assert removed
	removed = tree.remove(2, 6, 'first')
	assert !removed
	assert tree.query(3, 5)! == ['second', 'short', 'long']
	removed = tree.remove(2, 6, 'second')
	assert removed
	assert tree.query(3, 5)! == ['short', 'long']
	removed = tree.remove(2, 4, 'short')
	assert removed
	assert tree.query(3, 5)! == ['long']
	removed = tree.remove(2, 10, 'long')
	assert removed
	assert tree.is_empty()
	assert tree.query(0, 100)! == []string{}

	// Reusing freed nodes after removals must keep queries correct.
	tree.insert(7, 9, 'again')!
	tree.insert(-5, -2, 'negative')!
	assert tree.query(6, 10)! == ['again']
	assert tree.query(-4, -3)! == ['negative']
	assert tree.query(-10, 10)! == ['negative', 'again']
}

fn test_interval_tree_point_intervals() ! {
	mut tree := new_interval_tree[string]()
	tree.insert(5, 5, 'point')!
	tree.insert(4, 5, 'left')!
	tree.insert(5, 6, 'right')!
	tree.insert(6, 6, 'far')!
	assert tree.len() == 4
	assert tree.query(5, 5)! == ['left', 'point', 'right']
	assert tree.query(4, 4)! == ['left']
	assert tree.query(6, 6)! == ['right', 'far']
	assert tree.query(5, 6)! == ['left', 'point', 'right', 'far']
	removed := tree.remove(5, 5, 'point')
	assert removed
	assert tree.query(5, 5)! == ['left', 'right']
	if _ := tree.insert(7, 6, 'bad') {
		return error('expected reversed interval insert to fail')
	} else {
		assert err.msg() == 'datatypes: IntervalTree interval [7, 6] is invalid'
	}
}

fn test_interval_tree_negative_coordinates_and_max_end() ! {
	mut tree := new_interval_tree[int]()
	tree.insert(-100, -90, 1)!
	tree.insert(-70, -60, 2)!
	tree.insert(-65, -10, 3)!
	tree.insert(-30, -20, 4)!
	tree.insert(-15, -5, 5)!
	assert tree.query(-80, -75)! == []int{}
	assert tree.query(-101, -100)! == [1]
	assert tree.query(-100, -99)! == [1]
	assert tree.query(-62, -61)! == [2, 3]
	assert tree.query(-61, -60)! == [2, 3]
	assert tree.query(-10, -9)! == [3, 5]
	assert tree.query(-25, 0)! == [3, 4, 5]
	assert tree.query(-1000, 0)! == [1, 2, 3, 4, 5]

	tree.insert(-80, -75, 6)!
	removed := tree.remove(-80, -75, 6)
	assert removed
	assert tree.query(-80, -75)! == []int{}
}

fn test_interval_tree_removes_nodes_with_two_children_and_rebalances() ! {
	mut tree := new_interval_tree[string]()
	// Insert sorted starts to exercise AVL rotations.
	for i in 0 .. 64 {
		tree.insert(i64(i * 4), i64(i * 4 + 10), 'v${i}')!
	}
	for i in 0 .. 64 {
		assert tree.query(i64(i * 4 + 2), i64(i * 4 + 3))!.contains('v${i}')
		assert tree.query(i64(i * 4 + 1), i64(i * 4 + 2))!.contains('v${i}')
	}
	// Remove all even-start nodes first, including two-child internal nodes.
	for i in 0 .. 32 {
		removed := tree.remove(i64(i * 8), i64(i * 8 + 10), 'v${i * 2}')
		assert removed
	}
	assert tree.len() == 32
	for i in 0 .. 32 {
		assert !tree.query(i64(i * 8 + 1), i64(i * 8 + 2))!.contains('v${i * 2}')
		assert tree.query(i64(i * 8 + 5), i64(i * 8 + 6))!.contains('v${i * 2 + 1}')
	}
	// Values moved into a node by a two-child removal must stay intact.
	assert tree.query(5, 6)! == ['v1']
	for i in 1 .. 32 {
		assert tree.query(i64(i * 8 + 5), i64(i * 8 + 6))! == ['v${i * 2 - 1}', 'v${i * 2 + 1}']
	}
	for i in 0 .. 32 {
		removed := tree.remove(i64(i * 8 + 4), i64(i * 8 + 14), 'v${i * 2 + 1}')
		assert removed
	}
	assert tree.is_empty()
	assert tree.len() == 0
	assert tree.query(-1, 1000)! == []string{}
}

fn test_interval_tree_larger_operations_match_reference() ! {
	mut tree := new_interval_tree[string]()
	mut expected := []IntervalEntry[string]{}
	mut inserted := 0
	for i in 0 .. 200 {
		start := i64((i * 37) % 101) - 30
		end := start + i64((i * 13) % 17) + 1
		value := 'i${i}_${start}_${end}'
		tree.insert(start, end, value)!
		expected << IntervalEntry[string]{
			end:   end
			value: value
		}
		inserted++
	}
	assert tree.len() == inserted
	// Values are unique, so membership checks validate the result set.
	for step in 0 .. 80 {
		query_start := i64((step * 29) % 120) - 35
		query_end := query_start + i64((step * 11) % 25) + 1
		actual := tree.query(query_start, query_end)!
		mut expected_count := 0
		for i in 0 .. inserted {
			start := i64((i * 37) % 101) - 30
			if start <= query_end && expected[i].end >= query_start {
				expected_count++
				assert actual.contains(expected[i].value), 'missing ${expected[i].value} for [${query_start}, ${query_end}]'
			}
		}
		assert actual.len == expected_count
	}
	// Remove every third entry and verify all queries again.
	mut remaining := inserted
	for i in 0 .. inserted {
		if i % 3 != 0 {
			continue
		}
		start := i64((i * 37) % 101) - 30
		end := expected[i].end
		value := expected[i].value.clone()
		mut removed := tree.remove(start, end, value.clone())
		assert removed
		removed = tree.remove(start, end, value)
		assert !removed
		remaining--
	}
	assert tree.len() == remaining
	for step in 0 .. 40 {
		query_start := i64((step * 19) % 100) - 30
		query_end := query_start + i64(step % 15) + 2
		actual := tree.query(query_start, query_end)!
		mut expected_count := 0
		for i in 0 .. inserted {
			if i % 3 == 0 {
				continue
			}
			start := i64((i * 37) % 101) - 30
			if start <= query_end && expected[i].end >= query_start {
				expected_count++
				assert actual.contains(expected[i].value)
			}
		}
		assert actual.len == expected_count
	}
}
