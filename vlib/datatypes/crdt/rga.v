module crdt

import rand

struct RGANode[T] {
mut:
	id        Dot
	after     Dot
	has_after bool
	value     T
	deleted   bool
}

// RGA is a Replicated Growable Array: a sequence CRDT where every inserted
// element has a unique Dot id and remembers the predecessor it was inserted
// after. The sequence is the pre-order traversal of the insertion tree, with
// sibling insertions ordered by descending Dot (counter, then actor). Deletions
// keep tombstones so concurrent insertions anchored on deleted elements remain
// valid and removals survive merges.
pub struct RGA[T] {
mut:
	replica_id string
	clock      u64
	nodes      []RGANode[T]
}

// new_rga creates a new empty RGA with a randomly generated replica identity.
pub fn new_rga[T]() RGA[T] {
	return new_rga_with_id[T](rand.ulid().str())
}

// new_rga_with_id creates a new empty RGA with the given replica identity.
pub fn new_rga_with_id[T](id string) RGA[T] {
	return RGA[T]{
		replica_id: id
	}
}

// id returns the replica identity of this RGA.
pub fn (r &RGA[T]) id() string {
	return r.replica_id
}

// len returns the number of live elements in the sequence.
pub fn (r &RGA[T]) len() int {
	mut count := 0
	for node in r.nodes {
		if !node.deleted {
			count++
		}
	}
	return count
}

// is_empty reports whether the sequence has no live elements.
pub fn (r &RGA[T]) is_empty() bool {
	return r.len() == 0
}

// values returns the live values in sequence order.
pub fn (r &RGA[T]) values() []T {
	mut result := []T{cap: r.len()}
	for node in r.nodes {
		if !node.deleted {
			result << clone_rga_value(node.value)
		}
	}
	return result
}

// ids returns the ids of live elements in sequence order.
pub fn (r &RGA[T]) ids() []Dot {
	mut result := []Dot{cap: r.len()}
	for node in r.nodes {
		if !node.deleted {
			result << clone_rga_dot(node.id)
		}
	}
	return result
}

// value_at returns the live value at index. It errors when index is out of bounds.
pub fn (r &RGA[T]) value_at(index int) !T {
	live_len := r.len()
	if index < 0 || index >= live_len {
		return error('crdt: RGA index ${index} out of bounds for length ${live_len}')
	}
	mut seen := 0
	for node in r.nodes {
		if node.deleted {
			continue
		}
		if seen == index {
			return clone_rga_value(node.value)
		}
		seen++
	}
	return error('crdt: RGA index ${index} out of bounds for length ${live_len}')
}

// insert inserts value at live position index, between 0 and len(), and returns
// the new element's Dot id. The inserted element becomes a child of the
// physical predecessor at that position, or of the sequence head at index 0.
pub fn (mut r RGA[T]) insert(index int, value T) !Dot {
	live_len := r.len()
	if index < 0 || index > live_len {
		return error('crdt: RGA insert index ${index} out of bounds for length ${live_len}')
	}
	mut physical_pos := r.nodes.len
	if index < live_len {
		mut seen := 0
		for i, node in r.nodes {
			if node.deleted {
				continue
			}
			if seen == index {
				physical_pos = i
				break
			}
			seen++
		}
	}
	if r.clock == max_u64 {
		panic('crdt: RGA logical clock exhausted for replica ${r.replica_id}')
	}
	r.clock++
	r.nodes.insert(physical_pos, RGANode[T]{
		id:        new_dot(r.replica_id.clone(), r.clock)
		after:     new_dot('', 0)
		has_after: false
		value:     clone_rga_value(value)
		deleted:   false
	}) or { return error('crdt: RGA insert failed') }
	if physical_pos > 0 {
		r.nodes[physical_pos].has_after = true
		r.nodes[physical_pos].after = clone_rga_dot(r.nodes[physical_pos - 1].id)
	}
	return new_dot(r.replica_id.clone(), r.clock)
}

// delete_at removes the live element at index, marks its node as a tombstone,
// and returns its value. It errors when index is out of bounds.
pub fn (mut r RGA[T]) delete_at(index int) !T {
	live_len := r.len()
	if index < 0 || index >= live_len {
		return error('crdt: RGA delete index ${index} out of bounds for length ${live_len}')
	}
	mut seen := 0
	for i, node in r.nodes {
		if node.deleted {
			continue
		}
		if seen == index {
			value := clone_rga_value(node.value)
			r.nodes[i].deleted = true
			return value
		}
		seen++
	}
	return error('crdt: RGA delete index ${index} out of bounds for length ${live_len}')
}

fn clone_rga_value[T](value T) T {
	$if T is string {
		return value.clone()
	} $else $if T is $array {
		return value.clone()
	} $else $if T is $map {
		return value.clone()
	} $else {
		return value
	}
}

fn zero_rga_value[T]() T {
	empty := [1]T{}
	return empty[0]
}

fn clone_rga_dot(dot Dot) Dot {
	return new_dot(dot.actor.clone(), dot.counter)
}

fn clone_rga_node[T](node &RGANode[T]) RGANode[T] {
	return RGANode[T]{
		id:        clone_rga_dot(node.id)
		after:     clone_rga_dot(node.after)
		has_after: node.has_after
		value:     clone_rga_value(node.value)
		deleted:   node.deleted
	}
}

fn rga_dot_key(dot Dot) string {
	return '${dot.actor}\x1f${dot.counter}'
}

fn rga_dot_precedes(a Dot, b Dot) bool {
	if a.counter != b.counter {
		return a.counter > b.counter
	}
	return a.actor > b.actor
}

fn rga_sort_siblings[T](mut list []int, nodes &[]RGANode[T]) {
	for i in 1 .. list.len {
		mut j := i
		for j > 0 && rga_dot_precedes(nodes[list[j]].id, nodes[list[j - 1]].id) {
			tmp := list[j]
			list[j] = list[j - 1]
			list[j - 1] = tmp
			j--
		}
	}
}

// merge combines another RGA into this one. Duplicate ids keep the tombstone if
// either side deleted them; new elements are integrated into the insertion tree
// using their predecessor ids and sibling dots are ordered deterministically.
// This operation is commutative, associative, and idempotent.
pub fn (mut r RGA[T]) merge(other &RGA[T]) {
	mut all := []RGANode[T]{cap: r.nodes.len + other.nodes.len}
	mut index_by_key := map[string]int{}
	for i in 0 .. r.nodes.len {
		cloned := clone_rga_node(&r.nodes[i])
		index_by_key[rga_dot_key(cloned.id)] = all.len
		all << cloned
	}
	for i in 0 .. other.nodes.len {
		key := rga_dot_key(other.nodes[i].id)
		if key in index_by_key {
			idx := index_by_key[key]
			if !all[idx].deleted && other.nodes[i].deleted {
				all[idx].deleted = true
				all[idx].value = zero_rga_value[T]()
			}
			continue
		}
		index_by_key[key] = all.len
		all << clone_rga_node(&other.nodes[i])
	}
	mut children := map[string][]int{}
	for i in 0 .. all.len {
		mut parent_key := ''
		if all[i].has_after {
			parent_key = rga_dot_key(all[i].after)
			if parent_key !in index_by_key {
				parent_key = ''
			}
		}
		mut siblings := children[parent_key].clone()
		siblings << i
		children[parent_key] = siblings
	}
	for key in children.keys() {
		mut siblings := children[key].clone()
		rga_sort_siblings[T](mut siblings, &all)
		children[key] = siblings
	}
	mut ordered := []RGANode[T]{cap: all.len}
	mut stack := []int{cap: all.len}
	if '' in children {
		roots := children[''].clone()
		for i := roots.len - 1; i >= 0; i-- {
			stack << roots[i]
		}
	}
	for stack.len > 0 {
		idx := stack.pop()
		node := clone_rga_node(&all[idx])
		ordered << node
		key := rga_dot_key(node.id)
		if key in children {
			kids := children[key].clone()
			for i := kids.len - 1; i >= 0; i-- {
				stack << kids[i]
			}
		}
	}
	r.nodes = ordered
	if other.clock > r.clock {
		r.clock = other.clock
	}
	for node in all {
		if node.id.counter > r.clock {
			r.clock = node.id.counter
		}
	}
}

// == checks whether two RGAs have identical ordered nodes, tombstones, and values.
pub fn (l &RGA[T]) == (r &RGA[T]) bool {
	if l.nodes.len != r.nodes.len {
		return false
	}
	for i, node in l.nodes {
		other := r.nodes[i]
		if node.id != other.id || node.after != other.after || node.has_after != other.has_after
			|| node.deleted != other.deleted {
			return false
		}
		if !node.deleted && node.value != other.value {
			return false
		}
	}
	return true
}
