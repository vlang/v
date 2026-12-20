module datatypes

struct Slot[V] {
mut:
	value      V
	generation u64
	occupied   bool
}

// SlotKey is an opaque handle to a live entry in a SlotMap. A key becomes
// stale when its entry is removed or the map is cleared; reusing the same
// slot increments its generation so stale handles never resolve.
pub struct SlotKey {
pub:
	index      int
	generation u64
}

// SlotMap is a generational arena: values are stored in slots and accessed
// through stable keys. Removing a value invalidates its key, and later inserts
// reuse freed slots with a new generation. Slot indices are never compacted.
pub struct SlotMap[V] {
mut:
	slots []Slot[V]
	free  []int
	size  int
}

// new_slot_map creates an empty SlotMap.
pub fn new_slot_map[V]() SlotMap[V] {
	return SlotMap[V]{}
}

// len returns the number of live values.
pub fn (m &SlotMap[V]) len() int {
	return m.size
}

// is_empty reports whether the map holds no live values.
pub fn (m &SlotMap[V]) is_empty() bool {
	return m.size == 0
}

fn (m &SlotMap[V]) is_live(key SlotKey) bool {
	if key.index < 0 || key.index >= m.slots.len {
		return false
	}
	slot := m.slots[key.index]
	return slot.occupied && slot.generation == key.generation
}

// contains reports whether key refers to a live value.
pub fn (m &SlotMap[V]) contains(key SlotKey) bool {
	return m.is_live(key)
}

// get returns a reference to the value stored under key, or none if key is
// stale or invalid. The reference is valid while the map keeps the entry and
// is not mutated; copy or clone the value for independent storage.
pub fn (m &SlotMap[V]) get(key SlotKey) ?&V {
	if !m.is_live(key) {
		return none
	}
	return &m.slots[key.index].value
}

// insert stores value in a slot and returns its handle.
pub fn (mut m SlotMap[V]) insert(value V) SlotKey {
	mut index := 0
	mut generation := u64(1)
	if m.free.len > 0 {
		index = m.free.pop()
		generation = m.slots[index].generation
		m.slots[index].value = value
		m.slots[index].occupied = true
	} else {
		index = m.slots.len
		m.slots << Slot[V]{
			value:      value
			generation: generation
			occupied:   true
		}
	}
	m.size++
	return SlotKey{
		index:      index
		generation: generation
	}
}

// set replaces the value under a live key, returning false if key is stale or invalid.
pub fn (mut m SlotMap[V]) set(key SlotKey, value V) bool {
	if !m.is_live(key) {
		return false
	}
	m.slots[key.index].value = value
	return true
}

// remove deletes the value under key and returns it, or none if key is stale or invalid.
// The removed key becomes stale even if its slot is reused later.
pub fn (mut m SlotMap[V]) remove(key SlotKey) ?V {
	if !m.is_live(key) {
		return none
	}
	index := key.index
	value := m.slots[index].value
	empty := [1]V{}
	m.slots[index].value = empty[0]
	if m.slots[index].generation == max_u64 {
		panic('datatypes: SlotMap generation exhausted')
	}
	m.slots[index].generation++
	m.slots[index].occupied = false
	m.free << index
	m.size--
	return value
}

// clear removes all live values and invalidates every existing key.
pub fn (mut m SlotMap[V]) clear() {
	for i in 0 .. m.slots.len {
		if m.slots[i].occupied {
			empty := [1]V{}
			m.slots[i].value = empty[0]
			if m.slots[i].generation == max_u64 {
				panic('datatypes: SlotMap generation exhausted')
			}
			m.slots[i].generation++
			m.slots[i].occupied = false
		}
	}
	m.free.clear()
	for i := m.slots.len - 1; i >= 0; i-- {
		m.free << i
	}
	m.size = 0
}

// keys returns all live keys in slot order.
pub fn (m &SlotMap[V]) keys() []SlotKey {
	mut result := []SlotKey{cap: m.size}
	for i in 0 .. m.slots.len {
		if m.slots[i].occupied {
			result << SlotKey{
				index:      i
				generation: m.slots[i].generation
			}
		}
	}
	return result
}

// values returns all live values in slot order.
pub fn (m &SlotMap[V]) values() []V {
	mut result := []V{cap: m.size}
	for i in 0 .. m.slots.len {
		if m.slots[i].occupied {
			result << m.slots[i].value
		}
	}
	return result
}
