module datatypes

fn test_fenwick_tree_empty_state_and_errors() ! {
	mut empty := new_fenwick_tree[int]([]int{})
	assert empty.len() == 0
	assert empty.is_empty() == true
	assert empty.prefix_sum(0)! == 0
	assert empty.range_sum(0, 0)! == 0
	if _ := empty.point(0) {
		return error('expected point on empty tree to fail')
	} else {
		assert err.msg() == 'datatypes: FenwickTree index 0 out of bounds for length 0'
	}
	if _ := empty.add(0, 1) {
		return error('expected add on empty tree to fail')
	} else {
		assert err.msg() == 'datatypes: FenwickTree index 0 out of bounds for length 0'
	}
	if _ := empty.update(0, 1) {
		return error('expected update on empty tree to fail')
	} else {
		assert err.msg() == 'datatypes: FenwickTree index 0 out of bounds for length 0'
	}
	if _ := empty.prefix_sum(-1) {
		return error('expected negative prefix end to fail')
	} else {
		assert err.msg() == 'datatypes: FenwickTree prefix end -1 out of bounds for length 0'
	}
	if _ := empty.prefix_sum(1) {
		return error('expected prefix end beyond length to fail')
	} else {
		assert err.msg() == 'datatypes: FenwickTree prefix end 1 out of bounds for length 0'
	}
	if _ := empty.range_sum(0, 1) {
		return error('expected invalid range to fail')
	} else {
		assert err.msg() == 'datatypes: FenwickTree range [0, 1) is invalid'
	}
}

fn test_fenwick_tree_build_prefix_and_ranges() ! {
	values := [3, 1, 4, 1, 5, 9, 2, 6]
	tree := new_fenwick_tree[int](values)
	assert tree.len() == values.len
	assert tree.is_empty() == false

	mut prefix_expected := []int{cap: values.len + 1}
	prefix_expected << 0
	for value in values {
		prefix_expected << prefix_expected.last() + value
	}
	for end in 0 .. values.len + 1 {
		assert tree.prefix_sum(end)! == prefix_expected[end]
	}
	for left in 0 .. values.len + 1 {
		for right in left .. values.len + 1 {
			expected := prefix_expected[right] - prefix_expected[left]
			assert tree.range_sum(left, right)! == expected
		}
	}
	for i, value in values {
		assert tree.point(i)! == value
		assert tree.range_sum(i, i + 1)! == value
	}
}

fn test_fenwick_tree_add_and_update() ! {
	mut tree := new_fenwick_tree[int]([1, 2, 3, 4])
	assert tree.range_sum(0, 4)! == 10
	tree.add(1, 10)!
	assert tree.point(1)! == 12
	assert tree.range_sum(0, 4)! == 20
	assert tree.range_sum(1, 3)! == 15
	tree.update(0, -5)!
	assert tree.point(0)! == -5
	assert tree.range_sum(0, 1)! == -5
	assert tree.range_sum(0, 4)! == 14
	tree.update(3, 0)!
	assert tree.point(3)! == 0
	assert tree.range_sum(2, 4)! == 3
	assert tree.prefix_sum(0)! == 0

	if _ := tree.add(-1, 1) {
		return error('expected negative add index to fail')
	} else {
		assert err.msg() == 'datatypes: FenwickTree index -1 out of bounds for length 4'
	}
	if _ := tree.add(4, 1) {
		return error('expected out-of-range add index to fail')
	} else {
		assert err.msg() == 'datatypes: FenwickTree index 4 out of bounds for length 4'
	}
	if _ := tree.update(-1, 0) {
		return error('expected negative update index to fail')
	} else {
		assert err.msg() == 'datatypes: FenwickTree index -1 out of bounds for length 4'
	}
	if _ := tree.update(4, 0) {
		return error('expected out-of-range update index to fail')
	} else {
		assert err.msg() == 'datatypes: FenwickTree index 4 out of bounds for length 4'
	}
	if _ := tree.point(4) {
		return error('expected out-of-range point to fail')
	} else {
		assert err.msg() == 'datatypes: FenwickTree index 4 out of bounds for length 4'
	}
	if _ := tree.range_sum(3, 2) {
		return error('expected reversed range to fail')
	} else {
		assert err.msg() == 'datatypes: FenwickTree range [3, 2) is invalid'
	}
	if _ := tree.range_sum(-1, 2) {
		return error('expected negative range start to fail')
	} else {
		assert err.msg() == 'datatypes: FenwickTree range [-1, 2) is invalid'
	}
	if _ := tree.range_sum(0, 5) {
		return error('expected out-of-range range end to fail')
	} else {
		assert err.msg() == 'datatypes: FenwickTree range [0, 5) is invalid'
	}
	// Failed mutations leave the values unchanged.
	assert tree.range_sum(0, 4)! == 10
}

fn test_fenwick_tree_single_element_and_negative_values() ! {
	mut single := new_fenwick_tree[int]([7])
	assert single.prefix_sum(1)! == 7
	assert single.point(0)! == 7
	single.add(0, -10)!
	assert single.point(0)! == -3
	single.update(0, 42)!
	assert single.point(0)! == 42
	assert single.range_sum(0, 1)! == 42

	mut negatives := new_fenwick_tree[int]([-5, -2, -9, -1])
	assert negatives.prefix_sum(4)! == -17
	assert negatives.range_sum(1, 3)! == -11
	assert negatives.range_sum(2, 2)! == 0
	negatives.update(2, 5)!
	assert negatives.prefix_sum(4)! == -3
	assert negatives.point(2)! == 5
}

fn test_fenwick_tree_float_values() ! {
	mut tree := new_fenwick_tree[f64]([0.5, 1.5, 2.0, 3.0])
	assert tree.prefix_sum(4)! == 7.0
	assert tree.range_sum(1, 3)! == 3.5
	assert tree.point(2)! == 2.0
	tree.add(1, 0.25)!
	assert tree.point(1)! == 1.75
	assert tree.range_sum(0, 2)! == 2.25
	tree.update(0, 1.0)!
	assert tree.prefix_sum(4)! == 7.75
	assert tree.range_sum(0, 1)! == 1.0
}

fn test_fenwick_tree_larger_operations_match_reference() ! {
	mut values := []int{cap: 100}
	for i in 0 .. 100 {
		values << (i * 17) % 23 - 5
	}
	mut tree := new_fenwick_tree[int](values)
	for step in 0 .. 40 {
		index := (step * 37) % values.len
		if step % 2 == 0 {
			delta := step * 3 - 20
			values[index] += delta
			tree.add(index, delta)!
		} else {
			value := step * 11 - 100
			values[index] = value
			tree.update(index, value)!
		}
	}
	mut prefix := []int{cap: values.len + 1}
	prefix << 0
	for value in values {
		prefix << prefix.last() + value
	}
	for end in 0 .. values.len + 1 {
		assert tree.prefix_sum(end)! == prefix[end]
	}
	for left in 0 .. 10 {
		for right in left + 1 .. 101 {
			if (left * 13 + right * 7) % 5 != 0 {
				continue
			}
			assert tree.range_sum(left, right)! == prefix[right] - prefix[left]
		}
	}
	for index in 0 .. values.len {
		assert tree.point(index)! == values[index]
	}
}
