module securemap

fn test_securemap_basic_operations() ! {
	mut m := new[int]()!
	assert m.len() == 0
	assert !m.contains('a')
	assert m.get('a') or { -1 } == -1
	m.set('a', 1)
	m.set('b', 2)
	assert m.len() == 2
	assert m.contains('a')
	assert m.get('a') or { panic('missing a') } == 1
	assert m.get('b') or { panic('missing b') } == 2
	m.set('a', 42)
	assert m.len() == 2
	assert m.get('a') or { panic('missing a') } == 42
	assert m.delete('a')
	assert !m.delete('a')
	assert m.len() == 1
	assert !m.contains('a')
	assert m.get('a') or { -1 } == -1
	assert m.keys() == ['b']
	m.clear()
	assert m.len() == 0
	assert m.keys().len == 0
}

fn test_securemap_rejects_short_secret() {
	_ := with_secret[int]([u8(1), 2, 3]) or {
		assert err.msg().contains('at least 16 bytes'), err.msg()
		return
	}
	assert false, 'short secret must be rejected'
}

fn test_securemap_rejects_long_secret() {
	_ := with_secret[int]([]u8{len: 65}) or {
		assert err.msg().contains('at most 64 bytes'), err.msg()
		return
	}
	assert false, 'long secret must be rejected'
}

fn test_securemap_longest_secret() ! {
	mut m := with_secret[string]([]u8{len: 64, init: 7})!
	m.set('k', 'value')
	assert m.get('k') or { '' } == 'value'
}

fn test_securemap_secret_isolation() ! {
	secret_a := []u8{len: 16, init: 7}
	secret_b := []u8{len: 16, init: 9}
	a := with_secret[int](secret_a.clone())!
	b := with_secret[int](secret_b)!
	assert a.digest('hello') != b.digest('hello')
	assert a.digest('hello') == with_secret[int](secret_a)!.digest('hello')
}

fn test_securemap_many_keys_no_bucket_flooding() ! {
	secret := []u8{len: 16, init: 23}
	mut m := with_secret[int](secret)!
	mut keys := []string{cap: 2000}
	for i in 0 .. 2000 {
		// Sequential, suffix and prefix patterns that often stress naive hashes.
		batch := ['user-${i}', '${i}-user', 'a'.repeat(i % 32) + '-${i}']
		for key in batch {
			m.set(key, keys.len)
			keys << key
		}
	}
	assert m.len() == keys.len
	for bucket in m.buckets.values() {
		assert bucket.len == 1
	}
	for i, key in keys {
		assert m.get(key) or { panic('missing key') } == i
	}
	for key in keys {
		assert m.delete(key)
	}
	assert m.len() == 0
	assert m.buckets.len == 0
}
