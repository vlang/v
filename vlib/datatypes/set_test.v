module datatypes

fn test_set_initial_state() {
	mut set := Set[string]{}
	assert set.len() == 0
	assert set.size() == 0
	assert set.is_empty() == true
	assert set.exists('missing') == false
	assert set.array().len == 0
	assert set.copy().is_empty() == true
}

fn test_set_add_remove_and_insertion_order() {
	mut set := Set[string]{}
	set.add('foo')
	set.add('bar')
	set.add('foo')
	assert set.len() == 2
	assert set.size() == 2
	assert set.is_empty() == false
	assert set.exists('foo')
	assert set.exists('bar')
	assert set.exists('baz') == false
	assert set.array() == ['foo', 'bar']

	// Removing an existing element updates both membership and length.
	set.remove('foo')
	assert set.len() == 1
	assert set.exists('foo') == false
	assert set.exists('bar') == true
	assert set.array() == ['bar']

	// Removing an absent element is a no-op.
	set.remove('missing')
	assert set.len() == 1
	assert set.array() == ['bar']

	// Re-adding a removed element adds it at the end.
	set.add('foo')
	assert set.array() == ['bar', 'foo']
}

fn test_set_int_and_empty_values() {
	mut ints := Set[int]{}
	ints.add(0)
	ints.add(-1)
	ints.add(42)
	ints.add(0)
	assert ints.len() == 3
	assert ints.exists(0)
	assert ints.exists(-1)
	assert ints.exists(42)
	assert ints.array() == [0, -1, 42]

	mut strings := Set[string]{}
	strings.add('')
	strings.add('')
	assert strings.len() == 1
	assert strings.exists('')
	assert strings.array() == ['']
	assert strings.pick() or { 'missing' } == ''
}

fn test_set_add_all() {
	mut set := Set[int]{}
	set.add_all([3, 1, 2, 1, 3])
	assert set.len() == 3
	assert set.array() == [3, 1, 2]
	assert set.exists(1) && set.exists(2) && set.exists(3)
	set.add_all([])
	assert set.len() == 3
}

fn test_set_pick_pop_and_rest() {
	mut set := Set[string]{}
	set.add('alpha')
	set.add('beta')
	set.add('gamma')
	assert set.len() == 3

	picked := set.pick() or { panic('pick failed') }
	assert picked in ['alpha', 'beta', 'gamma']
	assert set.len() == 3
	assert set.exists(picked)

	rest := set.rest() or { panic('rest failed') }
	assert rest.len == 2
	assert picked !in rest
	for element in ['alpha', 'beta', 'gamma'] {
		if element != picked {
			assert element in rest
		}
	}
	// rest does not remove the picked element.
	assert set.len() == 3
	assert set.exists(picked)

	popped := set.pop() or { panic('pop failed') }
	assert popped in ['alpha', 'beta', 'gamma']
	assert set.len() == 2
	assert set.exists(popped) == false

	mut single := Set[string]{}
	single.add('only')
	rest_single := single.rest() or { panic('rest on singleton failed') }
	assert rest_single.len == 0
	assert single.pop() or { panic('pop on singleton failed') } == 'only'
	assert single.is_empty() == true
}

fn test_set_empty_errors() ! {
	mut set := Set[int]{}
	if _ := set.pick() {
		return error('expected pick on empty set to fail')
	} else {
		assert err.msg() == 'Set is empty.'
	}
	if _ := set.pop() {
		return error('expected pop on empty set to fail')
	} else {
		assert err.msg() == 'Set is empty.'
	}
	if _ := set.rest() {
		return error('expected rest on empty set to fail')
	} else {
		assert err.msg() == 'Set is empty.'
	}
	assert set.len() == 0

	set.add(1)
	_ := set.pop() or { panic('pop failed') }
	if _ := set.pop() {
		return error('expected pop after removing the only element to fail')
	} else {
		assert err.msg() == 'Set is empty.'
	}
}

fn test_set_copy_is_independent() {
	mut original := Set[string]{}
	original.add_all(['a', 'b'])
	mut copied := original.copy()
	assert copied == original
	assert copied.len() == 2

	copied.add('c')
	assert copied.len() == 3
	assert original.len() == 2
	assert original.exists('c') == false

	copied.remove('a')
	assert copied.exists('a') == false
	assert original.exists('a') == true
	assert original.array() == ['a', 'b']

	copied.clear()
	assert copied.is_empty() == true
	assert original.len() == 2
}

fn test_set_equality() {
	mut a := Set[string]{}
	mut b := Set[string]{}
	assert a == b
	a.add_all(['x', 'y'])
	assert a != b
	b.add_all(['y', 'x'])
	assert a == b
	assert b == a
	assert a == b.copy()
	b.add('z')
	assert a != b
	a.clear()
	b.clear()
	assert a == b
}

fn test_set_algebra_and_operands_unchanged() {
	mut a := Set[string]{}
	mut b := Set[string]{}
	a.add_all(['a', 'b', 'c'])
	b.add_all(['b', 'c', 'd'])
	a_before := a.array()
	b_before := b.array()

	joined := a.@union(b)
	assert joined.len() == 4
	assert joined.array() == ['a', 'b', 'c', 'd']
	assert a.array() == a_before
	assert b.array() == b_before

	common := a.intersection(b)
	assert common.len() == 2
	assert common.exists('b') && common.exists('c')
	assert common.exists('a') == false
	assert common.exists('d') == false
	assert common.array() == ['b', 'c']
	assert a.array() == a_before
	assert b.array() == b_before

	diff_ab := a - b
	assert diff_ab.len() == 1
	assert diff_ab.exists('a')
	assert diff_ab.array() == ['a']
	diff_ba := b - a
	assert diff_ba.len() == 1
	assert diff_ba.exists('d')
	assert a.array() == a_before
	assert b.array() == b_before

	assert a.@union(a) == a
	assert a.intersection(a) == a
	assert (a - a).is_empty()

	mut empty := Set[string]{}
	assert a.@union(empty) == a
	assert empty.@union(a) == a
	assert a.intersection(empty).is_empty()
	assert empty.intersection(a).is_empty()
	assert (a - empty) == a
	assert (empty - a).is_empty()
}

fn test_set_subset_and_superset() {
	mut empty := Set[int]{}
	mut small := Set[int]{}
	mut big := Set[int]{}
	mut other := Set[int]{}
	small.add_all([1, 2])
	big.add_all([1, 2, 3])
	other.add_all([2, 4])

	assert small.is_subset_of(big)
	assert small.is_subset_of(small)
	assert !big.is_subset_of(small)
	assert empty.is_subset_of(empty)
	assert empty.is_subset_of(small)
	assert !small.is_subset_of(empty)

	assert big.is_superset_of(small)
	assert big.is_superset_of(big)
	assert !small.is_superset_of(big)
	assert empty.is_superset_of(empty)
	assert small.is_superset_of(empty)
	assert !empty.is_superset_of(small)

	assert !small.is_subset_of(other)
	assert !small.is_superset_of(other)

	// Legacy subset(r) reports whether r is a subset of the receiver.
	assert big.subset(small)
	assert big.subset(big)
	assert !small.subset(big)
	assert small.subset(empty)
	assert empty.subset(empty)
}

fn test_set_clear_and_reuse() {
	mut set := Set[int]{}
	set.add_all([1, 2, 3])
	assert set.len() == 3
	set.clear()
	assert set.is_empty() == true
	assert set.len() == 0
	assert set.size() == 0
	assert set.array().len == 0
	assert !set.exists(1) && !set.exists(2) && !set.exists(3)
	set.clear()
	assert set.is_empty() == true

	set.add(4)
	assert set.len() == 1
	assert set.exists(4)
	assert set.array() == [4]
}

fn test_set_larger_operations() {
	mut set := Set[int]{}
	for i in 0 .. 500 {
		set.add(i)
		set.add(i)
	}
	assert set.len() == 500
	for i in 0 .. 500 {
		assert set.exists(i)
	}
	for i in 0 .. 500 {
		if i % 2 == 0 {
			set.remove(i)
		}
	}
	assert set.len() == 250
	for i in 0 .. 500 {
		if i % 2 == 0 {
			assert !set.exists(i)
		} else {
			assert set.exists(i)
		}
	}
	copied := set.copy()
	assert copied == set
	mut evens := Set[int]{}
	for i in 0 .. 500 {
		if i % 2 == 0 {
			evens.add(i)
		}
	}
	assert evens.is_subset_of(set) == false
	assert evens.is_superset_of(set) == false
	assert set.@union(evens).len() == 500
	assert set.intersection(evens).is_empty()
}

fn test_set_equality_compares_contents() {
	mut a := Set[int]{}
	mut b := Set[int]{}
	a.add_all([1, 2])
	b.add(1)
	assert (a == b) == false, 'different sizes are not equal'
	b.add(2)
	assert a == b
	b.remove(2)
	b.add(3)
	assert (a == b) == false, 'same size, different elements are not equal'
}
