module cache

import time

// Count is a heap counter: closures capture plain values by copy, so shared
// mutable test state must live behind a reference (same reason the sync
// tests use atomics).
struct Count {
mut:
	n int
}

// ManualClock is a settable millisecond clock for deterministic TTL tests.
struct ManualClock {
mut:
	now i64
}

// cached unwraps a cache read: the accessors return a borrowed reference.
fn cached[T](value ?&T) T {
	return *(value or { panic('expected a cached value') })
}

fn test_lru_basic_and_eviction() {
	mut c := new_lru[string, int](2)
	c.put('a', 1)
	c.put('b', 2)
	assert c.len() == 2
	assert cached(c.get('a')) == 1 // promotes a; b is now stalest
	c.put('c', 3) // evicts b
	assert c.len() == 2
	assert c.get('b') == none, 'least-recently-used entry must go first'
	assert cached(c.get('a')) == 1
	assert cached(c.get('c')) == 3
}

fn test_lru_get_or_compute_and_delete() {
	mut c := new_lru[string, int](4)
	mut calls := &Count{}
	first := c.get_or_compute('k', fn [mut calls] () int {
		calls.n++
		return 7
	})
	second := c.get_or_compute('k', fn [mut calls] () int {
		calls.n++
		return 8
	})
	assert *first == 7 && *second == 7, 'second call must hit the cache'
	assert calls.n == 1, 'factory must run once'
	assert c.delete('k') == true
	assert c.delete('k') == false
	assert c.get('k') == none
	assert c.contains('k') == false
}

fn test_lru_recency_order_and_updates() {
	mut c := new_lru[string, int](3)
	c.put('a', 1)
	c.put('b', 2)
	c.put('c', 3)
	// Promoting the head moves it to the MRU end: order becomes b, c, a.
	assert cached(c.get('a')) == 1
	c.put('d', 4) // evicts b
	assert c.len() == 3
	assert c.contains('b') == false
	assert c.get('b') == none
	assert cached(c.get('c')) == 3 // order a, d, c
	// Updating an existing key changes its value and promotes it without growing.
	c.put('a', 10)
	assert c.len() == 3
	assert c.contains('a') == true
	c.put('e', 5) // evicts d
	assert c.len() == 3
	assert c.contains('d') == false
	assert cached(c.get('a')) == 10
	assert cached(c.get('c')) == 3
	assert cached(c.get('e')) == 5
	// Reading the tail is a no-op for recency.
	assert cached(c.get('e')) == 5
	assert c.len() == 3
}

fn test_lru_delete_head_middle_tail_and_reuse() {
	mut c := new_lru[string, int](3)
	c.put('a', 1)
	c.put('b', 2)
	c.put('c', 3)
	assert c.delete('b') == true
	assert c.len() == 2
	assert c.contains('b') == false
	assert cached(c.get('a')) == 1 // order c, a
	c.put('d', 4) // order c, a, d
	c.put('e', 5) // evicts c
	assert c.len() == 3
	assert c.contains('c') == false
	assert cached(c.get('a')) == 1
	assert cached(c.get('d')) == 4
	assert cached(c.get('e')) == 5

	// Delete the head.
	assert c.delete('a') == true
	assert c.len() == 2
	c.put('f', 6) // order d, e, f
	c.put('g', 7) // evicts d
	assert c.contains('d') == false
	assert cached(c.get('e')) == 5 // order f, g, e
	// Delete the tail.
	assert c.delete('e') == true
	assert c.len() == 2
	c.put('h', 8) // order f, g, h
	assert c.len() == 3
	assert c.contains('e') == false
	assert c.contains('f') && c.contains('g') && c.contains('h')
	assert c.delete('missing') == false
}

fn test_lru_capacity_one_and_single_entry_delete() {
	mut c := new_lru[string, int](1)
	c.put('a', 1)
	assert cached(c.get('a')) == 1
	c.put('b', 2)
	assert c.len() == 1
	assert c.contains('a') == false
	assert c.contains('b') == true
	c.put('b', 3)
	assert c.len() == 1
	assert cached(c.get('b')) == 3
	assert c.delete('b') == true
	assert c.len() == 0
	assert c.contains('b') == false
	assert c.delete('b') == false
	c.put('c', 4)
	assert c.len() == 1
	assert cached(c.get('c')) == 4
}

fn test_lru_missing_get_and_contains_do_not_promote() {
	mut c := new_lru[string, int](3)
	c.put('a', 1)
	c.put('b', 2)
	assert c.get('missing') == none
	assert c.contains('a') == true
	assert c.contains('missing') == false
	// Neither call changed recency: a is still older than b.
	c.put('c', 3)
	c.put('d', 4) // evicts a
	assert c.contains('a') == false
	assert c.contains('b') == true
	assert c.contains('c') == true
	assert c.contains('d') == true
}

fn test_lru_get_or_compute_miss_eviction() {
	mut c := new_lru[string, int](2)
	mut calls := &Count{}
	first := c.get_or_compute('a', fn [mut calls] () int {
		calls.n++
		return 1
	})
	second := c.get_or_compute('b', fn [mut calls] () int {
		calls.n++
		return 2
	})
	assert *first == 1 && *second == 2
	assert calls.n == 2
	hit := c.get_or_compute('a', fn [mut calls] () int {
		calls.n++
		return 99
	})
	assert *hit == 1
	assert calls.n == 2 // a was promoted; order b, a
	miss := c.get_or_compute('c', fn [mut calls] () int {
		calls.n++
		return 3
	})
	assert *miss == 3
	assert calls.n == 3
	assert c.len() == 2
	assert c.contains('a') == true
	assert c.contains('b') == false
	assert c.contains('c') == true
}

fn test_lru_generic_keys_and_zero_values() {
	mut strings := new_lru[int, string](2)
	strings.put(0, '')
	assert strings.get(0) != none
	assert cached(strings.get(0)) == ''
	assert strings.contains(0)
	strings.put(1, 'value')
	assert strings.len() == 2

	mut ints := new_lru[string, int](2)
	ints.put('', 0)
	ints.put('zero', 0)
	assert cached(ints.get('')) == 0
	assert cached(ints.get('zero')) == 0
	ints.put('third', 3) // '' was least recently used after both reads, so it is evicted
	assert ints.len() == 2
	assert ints.contains('') == false
	assert ints.contains('zero') == true
}

fn test_lru_many_operations_keep_recency_bounded() {
	mut c := new_lru[int, int](8)
	for i in 0 .. 200 {
		key := i % 8
		if c.contains(key) {
			assert cached(c.get(key)) == key
		}
		c.put(i, i)
		assert c.len() <= 8
		assert c.contains(i)
	}
	assert c.len() == 8
	for i in 192 .. 200 {
		assert c.contains(i)
		assert cached(c.get(i)) == i
	}
}

fn test_ttl_expiry_with_fake_clock() {
	mut clk := &ManualClock{
		now: 1_000_000
	}
	clock := fn [clk] () i64 {
		return clk.now
	}
	mut t := new_ttl_with_clock[string, string](time.second, clock)
	t.set('k', 'v')
	assert cached(t.get('k')) == 'v'
	clk.now += 999
	assert cached(t.get('k')) == 'v', 'still fresh before ttl'
	clk.now += 1
	assert t.get('k') == none, 'expired exactly at ttl'
	assert t.len() == 0, 'expired entries are removed on access'
}

fn test_ttl_reset_and_purge() {
	mut clk := &ManualClock{}
	clock := fn [clk] () i64 {
		return clk.now
	}
	mut t := new_ttl_with_clock[string, int](time.second, clock)
	t.set('a', 1)
	t.set('b', 2)
	clk.now += 900
	t.set('a', 10) // re-set restarts a's ttl
	clk.now += 200
	assert cached(t.get('a')) == 10, 're-set must extend life'
	assert t.get('b') == none, 'b expired'
	assert t.purge_expired() == 0, 'access already removed b'
	t.set('c', 3)
	clk.now += 10_000
	assert t.purge_expired() == 2, 'a and c both expired'
	assert t.len() == 0
}

fn test_ttl_default_clock_constructor() {
	mut t := new_ttl[string, int](time.hour)
	t.set('key', 42)
	assert cached(t.get('key')) == 42
}
