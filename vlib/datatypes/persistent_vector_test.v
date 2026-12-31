module datatypes

fn test_persistent_vector_empty_and_basic() {
	empty := new_persistent_vector[int]()
	assert empty.len() == 0
	assert empty.is_empty()
	assert empty.to_array() == []int{}
	if _ := empty.get(0) {
		assert false, 'empty vector must not contain elements'
	}
	if _ := empty.get(-1) {
		assert false, 'negative index must be absent'
	}
	if _ := empty.pop() {
		assert false, 'pop from empty vector must fail'
	} else {
		assert err.msg().contains('empty PersistentVector')
	}
	if _ := empty.set(0, 1) {
		assert false, 'set on empty vector must fail'
	} else {
		assert err.msg().contains('out of bounds')
	}

	v1 := empty.push(10)
	assert empty.is_empty()
	assert v1.len() == 1
	assert !v1.is_empty()
	assert v1.get(0)? == 10
	if _ := v1.get(1) {
		assert false, 'index past end must be absent'
	}
	if _ := v1.set(1, 20) {
		assert false, 'out-of-bounds set must fail'
	} else {
		assert err.msg().contains('out of bounds')
	}
	if _ := v1.set(-1, 20) {
		assert false, 'negative set must fail'
	} else {
		assert err.msg().contains('out of bounds')
	}
	v2 := v1.set(0, 11)!
	assert v1.get(0)? == 10
	assert v2.get(0)? == 11
	assert v2.to_array() == [11]
	popped := v2.pop()!
	assert popped.is_empty()
	assert v2.get(0)? == 11
}

fn test_persistent_vector_structural_sharing() {
	mut v := new_persistent_vector[string]()
	v = v.push('alpha')
	v = v.push('beta')
	original := v
	updated := v.set(1, 'BETA')!
	assert original.get(0)? == 'alpha'
	assert original.get(1)? == 'beta'
	assert updated.get(0)? == 'alpha'
	assert updated.get(1)? == 'BETA'
	assert original.to_array() == ['alpha', 'beta']
	assert updated.to_array() == ['alpha', 'BETA']
	popped := original.pop()!
	assert original.to_array() == ['alpha', 'beta']
	assert popped.to_array() == ['alpha']
	again := popped.push('gamma')
	assert popped.to_array() == ['alpha']
	assert again.to_array() == ['alpha', 'gamma']
}

fn test_persistent_vector_growth_and_shrink() {
	mut v := new_persistent_vector[int]()
	for i in 0 .. 1100 {
		v = v.push(i)
	}
	assert v.len() == 1100
	for i in 0 .. 1100 {
		assert v.get(i)? == i
	}
	values := v.to_array()
	assert values.len == 1100
	assert values[0] == 0
	assert values[31] == 31
	assert values[32] == 32
	assert values[1023] == 1023
	assert values[1024] == 1024
	assert values[1099] == 1099

	changed := v.set(1050, -5)!
	assert changed.get(1050)? == -5
	assert changed.get(1049)? == 1049
	assert changed.get(1051)? == 1051
	assert v.get(1050)? == 1050

	mut trimmed := v
	for _ in 0 .. 100 {
		trimmed = trimmed.pop()!
	}
	assert trimmed.len() == 1000
	assert trimmed.to_array().len == 1000
	assert trimmed.get(0)? == 0
	assert trimmed.get(999)? == 999
	if _ := trimmed.get(1000) {
		assert false, 'removed tail must be absent'
	}
	for i in 0 .. 1000 {
		assert trimmed.get(i)? == i
	}
	mut single := trimmed
	for _ in 0 .. 1000 {
		single = single.pop()!
	}
	assert single.is_empty()
	assert single.to_array() == []int{}
	assert trimmed.len() == 1000
}
