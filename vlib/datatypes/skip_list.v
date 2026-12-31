module datatypes

const skip_list_max_level = 32

// SkipNode is one entry in a SkipList. The next array stores, for each level
// this node participates in, the index of the following node or -1 for none.
struct SkipNode[K, V] {
	key   K
	value V
	next  []int
}

// SkipList is a probabilistic ordered map. Keys must support consistent `<`
// and `==` with a total order; floating-point NaN keys are unsupported.
// Lookup, insertion and deletion take expected O(log n) time.
pub struct SkipList[K, V] {
mut:
	head   []int
	nodes  []SkipNode[K, V]
	free   []int
	length int
	rng    u32 = u32(0x9e3779b9)
}

// new_skip_list creates an empty ordered skip list.
pub fn new_skip_list[K, V]() SkipList[K, V] {
	return SkipList[K, V]{
		head: []int{len: 1, init: -1}
	}
}

fn skip_list_next_random(state u32) u32 {
	mut x := state
	x ^= x << 13
	x ^= x >> 17
	x ^= x << 5
	return x
}

fn (mut l SkipList[K, V]) random_level() int {
	mut level := 1
	for level < skip_list_max_level {
		l.rng = skip_list_next_random(l.rng)
		if (l.rng & 3) != 0 {
			break
		}
		level++
	}
	return level
}

// find_index returns the node index for key, or -1 when absent.
fn (l &SkipList[K, V]) find_index(key K) int {
	mut x := -1
	for level := l.head.len - 1; level >= 0; level-- {
		mut next := if x == -1 { l.head[level] } else { l.nodes[x].next[level] }
		for next != -1 && l.nodes[next].key < key {
			x = next
			next = l.nodes[x].next[level]
		}
	}
	next := if x == -1 { l.head[0] } else { l.nodes[x].next[0] }
	if next != -1 && l.nodes[next].key == key {
		return next
	}
	return -1
}

// set inserts or replaces key with value.
pub fn (mut l SkipList[K, V]) set(key K, value V) {
	mut x := -1
	mut update := []int{len: l.head.len, init: -1}
	for level := l.head.len - 1; level >= 0; level-- {
		mut next := if x == -1 { l.head[level] } else { l.nodes[x].next[level] }
		for next != -1 && l.nodes[next].key < key {
			x = next
			next = l.nodes[x].next[level]
		}
		update[level] = x
	}
	next := if x == -1 { l.head[0] } else { l.nodes[x].next[0] }
	if next != -1 && l.nodes[next].key == key {
		l.nodes[next].value = value
		return
	}

	node_level := l.random_level()
	for l.head.len < node_level {
		l.head << -1
		update << -1
	}
	mut node_next := []int{len: node_level, init: -1}
	for level := 0; level < node_level; level++ {
		prev := update[level]
		node_next[level] = if prev == -1 { l.head[level] } else { l.nodes[prev].next[level] }
	}
	mut index := l.nodes.len
	if l.free.len > 0 {
		index = l.free.pop()
		l.nodes[index] = SkipNode[K, V]{
			key:   key
			value: value
			next:  node_next
		}
	} else {
		l.nodes << SkipNode[K, V]{
			key:   key
			value: value
			next:  node_next
		}
	}
	for level := 0; level < node_level; level++ {
		prev := update[level]
		if prev == -1 {
			l.head[level] = index
		} else {
			l.nodes[prev].next[level] = index
		}
	}
	l.length++
}

// get returns the value stored for key, or none when key is absent.
pub fn (l &SkipList[K, V]) get(key K) ?V {
	index := l.find_index(key)
	if index == -1 {
		return none
	}
	return l.nodes[index].value
}

// exists reports whether key is present.
pub fn (l &SkipList[K, V]) exists(key K) bool {
	return l.find_index(key) != -1
}

// delete removes key and reports whether it was present.
pub fn (mut l SkipList[K, V]) delete(key K) bool {
	mut x := -1
	mut update := []int{len: l.head.len, init: -1}
	for level := l.head.len - 1; level >= 0; level-- {
		mut next := if x == -1 { l.head[level] } else { l.nodes[x].next[level] }
		for next != -1 && l.nodes[next].key < key {
			x = next
			next = l.nodes[x].next[level]
		}
		update[level] = x
	}
	candidate := if x == -1 { l.head[0] } else { l.nodes[x].next[0] }
	if candidate == -1 || l.nodes[candidate].key != key {
		return false
	}
	for level := 0; level < l.nodes[candidate].next.len; level++ {
		prev := update[level]
		if prev == -1 {
			l.head[level] = l.nodes[candidate].next[level]
		} else {
			l.nodes[prev].next[level] = l.nodes[candidate].next[level]
		}
	}
	l.free << candidate
	l.length--
	return true
}

// len returns the number of stored entries.
pub fn (l &SkipList[K, V]) len() int {
	return l.length
}

// is_empty reports whether the skip list has no entries.
pub fn (l &SkipList[K, V]) is_empty() bool {
	return l.length == 0
}

// keys returns all keys in ascending order.
pub fn (l &SkipList[K, V]) keys() []K {
	mut result := []K{cap: l.length}
	mut index := l.head[0]
	for index != -1 {
		result << l.nodes[index].key
		index = l.nodes[index].next[0]
	}
	return result
}

// values returns all values in ascending key order.
pub fn (l &SkipList[K, V]) values() []V {
	mut result := []V{cap: l.length}
	mut index := l.head[0]
	for index != -1 {
		result << l.nodes[index].value
		index = l.nodes[index].next[0]
	}
	return result
}

// clear removes all entries while keeping the skip list usable.
pub fn (mut l SkipList[K, V]) clear() {
	l.head = []int{len: 1, init: -1}
	l.nodes = []SkipNode[K, V]{}
	l.free = []int{}
	l.length = 0
}
