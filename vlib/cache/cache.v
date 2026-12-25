module cache

import time

// Lru[K, V] is a capacity-bounded least-recently-used cache: reads promote
// entries and inserts beyond capacity evict the stalest entry first. It is
// single-threaded; share it across threads behind a mutex or channel.
// It covers the `functools.lru_cache` / .NET `MemoryCache` use case.
// Recency is maintained in O(1) through a map of keys to node indices and a
// doubly linked list of node indices.
pub struct Lru[K, V] {
mut:
	cap   int
	items map[K]int
	nodes []LruNode[K, V]
	free  []int
	head  int = -1 // least-recently-used node index
	tail  int = -1 // most-recently-used node index
}

struct LruNode[K, V] {
mut:
	key   K
	value V
	prev  int = -1
	next  int = -1
}

// new_lru creates an Lru holding at most cap entries.
pub fn new_lru[K, V](cap int) Lru[K, V] {
	assert cap > 0, 'cache.new_lru: cap must be positive'
	return Lru[K, V]{
		cap:   cap
		items: map[K]int{}
	}
}

// get returns a reference to the value for key and promotes it to
// most-recently-used, or none if absent. The reference is valid while the
// cache is not mutated; copy or clone the value for independent storage.
pub fn (mut c Lru[K, V]) get(key K) ?&V {
	if key !in c.items {
		return none
	}
	index := c.items[key]
	c.touch_index(index)
	return &c.nodes[index].value
}

// get_or_compute returns a reference to the cached value, computing and
// storing it on a miss. The reference is valid while the cache is not mutated.
pub fn (mut c Lru[K, V]) get_or_compute(key K, f fn () V) &V {
	if key in c.items {
		index := c.items[key]
		c.touch_index(index)
		return &c.nodes[index].value
	}
	v := f()
	c.put(key, v)
	return &c.nodes[c.items[key]].value
}

// put stores value, evicting least-recently-used entries while over capacity.
pub fn (mut c Lru[K, V]) put(key K, value V) {
	if key in c.items {
		index := c.items[key]
		c.nodes[index].value = value
		c.touch_index(index)
		return
	}
	mut index := 0
	if c.free.len > 0 {
		index = c.free.pop()
		c.nodes[index].key = key
		c.nodes[index].value = value
		c.nodes[index].prev = -1
		c.nodes[index].next = -1
	} else {
		index = c.nodes.len
		c.nodes << LruNode[K, V]{
			key:   key
			value: value
		}
	}
	c.items[key] = index
	c.append_to_tail(index)
	if c.items.len > c.cap {
		c.evict_oldest()
	}
}

// delete removes key, returning false if it was absent.
pub fn (mut c Lru[K, V]) delete(key K) bool {
	if key !in c.items {
		return false
	}
	index := c.items[key]
	c.unlink(index)
	c.items.delete(key)
	c.release_node(index)
	return true
}

// len returns the number of cached entries.
pub fn (c &Lru[K, V]) len() int {
	return c.items.len
}

// contains reports whether key is cached, without affecting recency.
pub fn (c &Lru[K, V]) contains(key K) bool {
	return key in c.items
}

// touch_index moves an existing node to the most-recently-used end.
fn (mut c Lru[K, V]) touch_index(index int) {
	if index == c.tail {
		return
	}
	c.unlink(index)
	c.append_to_tail(index)
}

fn (mut c Lru[K, V]) unlink(index int) {
	prev := c.nodes[index].prev
	next := c.nodes[index].next
	if prev != -1 {
		c.nodes[prev].next = next
	} else {
		c.head = next
	}
	if next != -1 {
		c.nodes[next].prev = prev
	} else {
		c.tail = prev
	}
	c.nodes[index].prev = -1
	c.nodes[index].next = -1
}

fn (mut c Lru[K, V]) append_to_tail(index int) {
	c.nodes[index].prev = c.tail
	c.nodes[index].next = -1
	if c.tail != -1 {
		c.nodes[c.tail].next = index
	} else {
		c.head = index
	}
	c.tail = index
}

fn (mut c Lru[K, V]) release_node(index int) {
	empty := [1]LruNode[K, V]{}
	c.nodes[index] = empty[0]
	c.free << index
}

fn (mut c Lru[K, V]) evict_oldest() {
	oldest := c.head
	key := c.nodes[oldest].key
	c.unlink(oldest)
	c.items.delete(key)
	c.release_node(oldest)
}

// TtlEntry is one cached value with its millisecond expiry timestamp.
struct TtlEntry[V] {
	value   V
	expires i64
}

// Ttl[K, V] is a time-to-live cache: entries disappear after ttl elapses.
// Expiry uses millisecond timestamps from now (a monotonic clock by default), so a
// fake clock can be injected for deterministic tests. Single-threaded.
pub struct Ttl[K, V] {
mut:
	items map[K]TtlEntry[V]
	ttl   time.Duration
	now   fn () i64 @[required]
}

// new_ttl creates a Ttl expiring entries ttl after each set.
pub fn new_ttl[K, V](ttl time.Duration) Ttl[K, V] {
	return new_ttl_with_clock[K, V](ttl, fn () i64 {
		return i64(time.sys_mono_now() / u64(time.millisecond))
	})
}

// new_ttl_with_clock is new_ttl with an injectable millisecond clock,
// for tests and custom time sources.
pub fn new_ttl_with_clock[K, V](ttl time.Duration, now fn () i64) Ttl[K, V] {
	return Ttl[K, V]{
		ttl: ttl
		now: now
	}
}

// set stores value, (re)starting its ttl.
pub fn (mut t Ttl[K, V]) set(key K, value V) {
	t.items[key] = TtlEntry[V]{value, t.now() + i64(t.ttl / time.millisecond)}
}

// get returns a reference to the value for key, or none if absent or expired
// (expired entries are removed on access). The reference is valid while the
// cache is not mutated; copy or clone the value for independent storage.
pub fn (mut t Ttl[K, V]) get(key K) ?&V {
	if key !in t.items {
		return none
	}
	if t.now() >= t.items[key].expires {
		t.items.delete(key)
		return none
	}
	// A map value can move when the map grows, so its address needs `unsafe`;
	// the caller must keep the cache unmodified while the reference is used.
	return unsafe { &t.items[key].value }
}

// delete removes key, returning false if it was absent.
pub fn (mut t Ttl[K, V]) delete(key K) bool {
	if key !in t.items {
		return false
	}
	t.items.delete(key)
	return true
}

// purge_expired removes all expired entries, returning how many were removed.
pub fn (mut t Ttl[K, V]) purge_expired() int {
	now := t.now()
	mut dead := []K{}
	for k, e in t.items {
		if now >= e.expires {
			dead << k
		}
	}
	for k in dead {
		t.items.delete(k)
	}
	return dead.len
}

// len returns the number of stored entries, including not-yet-purged expired
// ones (use purge_expired for an exact live count).
pub fn (t &Ttl[K, V]) len() int {
	return t.items.len
}
