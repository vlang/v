module datatypes

fn cuckoo_hash_unique(x int) u32 {
	return (u32(x) << 16) | u32(x)
}

fn cuckoo_hash_constant(_ int) u32 {
	return u32(0xffff0001)
}

fn cuckoo_hash_same_bucket(x int) u32 {
	return u32(x) << 16
}

fn test_cuckoo_filter_capacity_validation() {
	if _ := new_cuckoo_filter[int](cuckoo_hash_unique, 0) {
		assert false, 'zero capacity must fail'
	} else {
		assert err.msg().contains('capacity must be positive')
	}
	if _ := new_cuckoo_filter[int](cuckoo_hash_unique, -3) {
		assert false, 'negative capacity must fail'
	} else {
		assert err.msg().contains('capacity must be positive')
	}
	if _ := new_cuckoo_filter[int](cuckoo_hash_unique, max_int) {
		assert false, 'oversized capacity must fail'
	} else {
		assert err.msg().contains('capacity is too large')
	}
	small := new_cuckoo_filter[int](cuckoo_hash_unique, 1)!
	assert small.capacity() == 8
	exact := new_cuckoo_filter[int](cuckoo_hash_unique, 8)!
	assert exact.capacity() == 8
	rounded := new_cuckoo_filter[int](cuckoo_hash_unique, 9)!
	assert rounded.capacity() == 16
}

fn test_cuckoo_filter_add_contains_remove() {
	mut f := new_cuckoo_filter[int](cuckoo_hash_unique, 16)!
	assert f.is_empty()
	assert f.len() == 0
	assert f.capacity() == 16
	assert f.add(1)
	assert f.add(2)
	assert f.add(3)
	assert f.len() == 3
	assert f.contains(1)
	assert f.contains(2)
	assert f.contains(3)
	assert f.remove(2)
	assert !f.remove(2)
	assert f.len() == 2
	assert f.contains(1)
	assert !f.contains(2)
	assert f.contains(3)
	f.clear()
	assert f.is_empty()
	assert f.len() == 0
	assert !f.contains(1)
}

fn test_cuckoo_filter_duplicates_and_removal() {
	mut f := new_cuckoo_filter[int](cuckoo_hash_unique, 16)!
	assert f.add(7)
	assert f.add(7)
	assert f.len() == 2
	assert f.contains(7)
	assert f.remove(7)
	assert f.contains(7)
	assert f.len() == 1
	assert f.remove(7)
	assert !f.contains(7)
	assert !f.remove(7)
	assert f.is_empty()
}

fn test_cuckoo_filter_many_elements() {
	mut f := new_cuckoo_filter[int](cuckoo_hash_unique, 256)!
	for i in 1 .. 101 {
		assert f.add(i)
	}
	assert f.len() == 100
	for i in 1 .. 101 {
		assert f.contains(i), 'missing ${i}'
	}
	for i in 1 .. 101 {
		assert f.remove(i), 'could not remove ${i}'
	}
	assert f.is_empty()
	assert f.len() == 0
	for i in 1 .. 101 {
		assert !f.contains(i), 'stale ${i}'
	}
}

fn test_cuckoo_filter_full_rolls_back() {
	mut f := new_cuckoo_filter[int](cuckoo_hash_constant, 1)!
	assert f.capacity() == 8
	for i in 0 .. 8 {
		assert f.add(i)
	}
	assert f.len() == 8
	assert !f.add(100)
	assert f.len() == 8
	for slot in 0 .. 8 {
		assert f.buckets[slot] == 0xffff
	}
	assert f.remove(0)
	assert f.len() == 7
	assert f.add(100)
	assert f.len() == 8
	f.clear()
	assert f.is_empty()
}

fn test_cuckoo_filter_same_candidate_buckets() {
	mut f := new_cuckoo_filter[int](cuckoo_hash_same_bucket, 8)!
	assert f.add(2)
	assert f.contains(2)
	assert f.len() == 1
	assert f.remove(2)
	assert !f.remove(2)
	assert f.is_empty()
}
