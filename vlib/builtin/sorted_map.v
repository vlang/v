// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module builtin

// B-trees are balanced search trees with all leaves at
// the same level. B-trees are generally faster than
// binary search trees due to the better locality of
// reference, since multiple keys are stored in one node.

// The number for `degree` has been picked through vigor-
// ous benchmarking but can be changed to any number > 1.
// `degree` determines the maximum length of each node.
// TODO: the @[markused] tag here is needed as a workaround for
// compilation with `-cc clang -usecache`; added in https://github.com/vlang/v/pull/25034

@[markused]
const degree = 6
const mid_index = degree - 1
const max_len = 2 * degree - 1
const children_bytes = sizeof(voidptr) * (max_len + 1)

pub struct SortedMap {
	value_bytes int
mut:
	root &mapnode
pub mut:
	len int
}

struct mapnode {
mut:
	children &voidptr
	len      int
	keys     [11]string  // TODO: Should use `max_len`
	values   [11]voidptr // TODO: Should use `max_len`
}

fn new_sorted_map(n int, value_bytes int) SortedMap { // TODO: Remove `n`
	return SortedMap{
		value_bytes: value_bytes
		root:        new_node()
		len:         0
	}
}

fn new_sorted_map_init(n int, value_bytes int, keys &string, values voidptr) SortedMap {
	mut out := new_sorted_map(n, value_bytes)
	for i in 0 .. n {
					out.set(keys[i], &u8(values) + i * value_bytes)
		
	}
	return out
}

// The tree is initialized with an empty node as root to
// avoid having to check whether the root is null for
// each insertion.
fn new_node() &mapnode {
	return &mapnode{
		children:  nil 
		len:      0
	}
}

// This implementation does proactive insertion, meaning
// that splits are done top-down and not bottom-up.
fn (mut m SortedMap) set(key string, value voidptr) {
	mut node := m.root
	mut child_index := 0
	mut parent := &mapnode( nil )
	for {
		if node.len == max_len {
			if parent ==  nil  {
				parent = new_node()
				m.root = parent
			}
			parent.split_child(child_index, mut node)
			if key == parent.keys[child_index] {
									vmemcpy(parent.values[child_index], value, m.value_bytes)
				
				return
			}
			if key < parent.keys[child_index] {
				node =  &mapnode(parent.children[child_index]) 
			} else {
				node =  &mapnode(parent.children[child_index + 1]) 
			}
		}
		mut i := 0
		for i < node.len && key > node.keys[i] {
			i++
		}
		if i != node.len && key == node.keys[i] {
							vmemcpy(node.values[i], value, m.value_bytes)
			
			return
		}
		if node.children ==  nil  {
			mut j := node.len - 1
			for j >= 0 && key < node.keys[j] {
				node.keys[j + 1] = node.keys[j]
				node.values[j + 1] = node.values[j]
				j--
			}
			node.keys[j + 1] = key
							node.values[j + 1] = malloc(m.value_bytes)
				vmemcpy(node.values[j + 1], value, m.value_bytes)
			
			node.len++
			m.len++
			return
		}
		parent = node
		child_index = i
		node =  &mapnode(node.children[child_index]) 
	}
}

fn (mut n mapnode) split_child(child_index int, mut y mapnode) {
	mut z := new_node()
	z.len = mid_index
	y.len = mid_index
	for j := mid_index - 1; j >= 0; j-- {
		z.keys[j] = y.keys[j + degree]
		z.values[j] = y.values[j + degree]
	}
	if y.children !=  nil  {
		z.children =  &voidptr(malloc(int(children_bytes))) 
		for jj := degree - 1; jj >= 0; jj-- {
							z.children[jj] = y.children[jj + degree]
			
		}
	}
			if n.children == nil {
			n.children = &voidptr(malloc(int(children_bytes)))
		}
		n.children[n.len + 1] = n.children[n.len]
	
	for j := n.len; j > child_index; j-- {
		n.keys[j] = n.keys[j - 1]
		n.values[j] = n.values[j - 1]
					n.children[j] = n.children[j - 1]
		
	}
	n.keys[child_index] = y.keys[mid_index]
	n.values[child_index] = y.values[mid_index]
			n.children[child_index] = voidptr(y)
		n.children[child_index + 1] = voidptr(z)
	
	n.len++
}

@[direct_array_access]
fn (m SortedMap) get(key string, out voidptr) bool {
	mut node := m.root
	for {
		mut i := node.len - 1
		for i >= 0 && key < node.keys[i] {
			i--
		}
		if i != -1 && key == node.keys[i] {
							vmemcpy(out, node.values[i], m.value_bytes)
			
			return true
		}
		if node.children ==  nil  {
			break
		}
		node =  &mapnode(node.children[i + 1]) 
	}
	return false
}

fn (m SortedMap) exists(key string) bool {
	if m.root ==  nil  { // TODO: find out why root can be nil
		return false
	}
	mut node := m.root
	for {
		mut i := node.len - 1
		for i >= 0 && key < node.keys[i] {
			i--
		}
		if i != -1 && key == node.keys[i] {
			return true
		}
		if node.children ==  nil  {
			break
		}
		node =  &mapnode(node.children[i + 1]) 
	}
	return false
}

fn (n &mapnode) find_key(k string) int {
	mut idx := 0
	for idx < n.len && n.keys[idx] < k {
		idx++
	}
	return idx
}

fn (mut n mapnode) remove_key(k string) bool {
	idx := n.find_key(k)
	if idx < n.len && n.keys[idx] == k {
		if n.children ==  nil  {
			n.remove_from_leaf(idx)
		} else {
			n.remove_from_non_leaf(idx)
		}
		return true
	} else {
		if n.children ==  nil  {
			return false
		}
		flag := if idx == n.len { true } else { false }
		if  &mapnode(n.children[idx]) .len < degree {
			n.fill(idx)
		}

		mut node := &mapnode( nil )
		if flag && idx > n.len {
			node =  &mapnode(n.children[idx - 1]) 
		} else {
			node =  &mapnode(n.children[idx]) 
		}
		return node.remove_key(k)
	}
}

fn (mut n mapnode) remove_from_leaf(idx int) {
	for i := idx + 1; i < n.len; i++ {
		n.keys[i - 1] = n.keys[i]
		n.values[i - 1] = n.values[i]
	}
	n.len--
}

fn (mut n mapnode) remove_from_non_leaf(idx int) {
	k := n.keys[idx]
	if  &mapnode(n.children[idx]) .len >= degree {
		mut current :=  &mapnode(n.children[idx]) 
		for current.children !=  nil  {
			current =  &mapnode(current.children[current.len]) 
		}
		predecessor := current.keys[current.len - 1]
		n.keys[idx] = predecessor
		n.values[idx] = current.values[current.len - 1]
		mut node :=  &mapnode(n.children[idx]) 
		node.remove_key(predecessor)
	} else if  &mapnode(n.children[idx + 1]) .len >= degree {
		mut current :=  &mapnode(n.children[idx + 1]) 
		for current.children !=  nil  {
			current =  &mapnode(current.children[0]) 
		}
		successor := current.keys[0]
		n.keys[idx] = successor
		n.values[idx] = current.values[0]
		mut node :=  &mapnode(n.children[idx + 1]) 
		node.remove_key(successor)
	} else {
		n.merge(idx)
		mut node :=  &mapnode(n.children[idx]) 
		node.remove_key(k)
	}
}

fn (mut n mapnode) fill(idx int) {
	if idx != 0 &&  &mapnode(n.children[idx - 1]) .len >= degree {
		n.borrow_from_prev(idx)
	} else if idx != n.len &&  &mapnode(n.children[idx + 1]) .len >= degree {
		n.borrow_from_next(idx)
	} else if idx != n.len {
		n.merge(idx)
	} else {
		n.merge(idx - 1)
	}
}

fn (mut n mapnode) borrow_from_prev(idx int) {
	mut child :=  &mapnode(n.children[idx]) 
	mut sibling :=  &mapnode(n.children[idx - 1]) 
	for i := child.len - 1; i >= 0; i-- {
		child.keys[i + 1] = child.keys[i]
		child.values[i + 1] = child.values[i]
	}
	if child.children !=  nil  {
		for i := child.len; i >= 0; i-- {
							child.children[i + 1] = child.children[i]
			
		}
	}
	child.keys[0] = n.keys[idx - 1]
	child.values[0] = n.values[idx - 1]
	if child.children !=  nil  {
					child.children[0] = sibling.children[sibling.len]
		
	}
	n.keys[idx - 1] = sibling.keys[sibling.len - 1]
	n.values[idx - 1] = sibling.values[sibling.len - 1]
	child.len++
	sibling.len--
}

fn (mut n mapnode) borrow_from_next(idx int) {
	mut child :=  &mapnode(n.children[idx]) 
	mut sibling :=  &mapnode(n.children[idx + 1]) 
	child.keys[child.len] = n.keys[idx]
	child.values[child.len] = n.values[idx]
	if child.children !=  nil  {
					child.children[child.len + 1] = sibling.children[0]
		
	}
	n.keys[idx] = sibling.keys[0]
	n.values[idx] = sibling.values[0]
	for i := 1; i < sibling.len; i++ {
		sibling.keys[i - 1] = sibling.keys[i]
		sibling.values[i - 1] = sibling.values[i]
	}
	if sibling.children !=  nil  {
		for i := 1; i <= sibling.len; i++ {
							sibling.children[i - 1] = sibling.children[i]
			
		}
	}
	child.len++
	sibling.len--
}

fn (mut n mapnode) merge(idx int) {
	mut child :=  &mapnode(n.children[idx]) 
	sibling :=  &mapnode(n.children[idx + 1]) 
	child.keys[mid_index] = n.keys[idx]
	child.values[mid_index] = n.values[idx]
	for i in 0 .. sibling.len {
		child.keys[i + degree] = sibling.keys[i]
		child.values[i + degree] = sibling.values[i]
	}
	if child.children !=  nil  {
		for i := 0; i <= sibling.len; i++ {
							child.children[i + degree] = sibling.children[i]
			
		}
	}
	for i := idx + 1; i < n.len; i++ {
		n.keys[i - 1] = n.keys[i]
		n.values[i - 1] = n.values[i]
	}
	for i := idx + 2; i <= n.len; i++ {
					n.children[i - 1] = n.children[i]
		
	}
	child.len += sibling.len + 1
	n.len--
	// free(sibling)
}

pub fn (mut m SortedMap) delete(key string) {
	if m.root.len == 0 {
		return
	}

	removed := m.root.remove_key(key)
	if removed {
		m.len--
	}

	if m.root.len == 0 {
		// tmp := t.root
		if m.root.children ==  nil  {
			return
		} else {
			m.root =  &mapnode(m.root.children[0]) 
		}
		// free(tmp)
	}
}

// Insert all keys of the subtree into array `keys`
// starting at `at`. Keys are inserted in order.
fn (n &mapnode) subkeys(mut keys []string, at int) int {
	mut position := at
	if n.children !=  nil  {
		// Traverse children and insert
		// keys inbetween children
		for i in 0 .. n.len {
			child :=  &mapnode(n.children[i]) 
			position += child.subkeys(mut keys, position)
			keys[position] = n.keys[i]
			position++
		}
		// Insert the keys of the last child
		child :=  &mapnode(n.children[n.len]) 
		position += child.subkeys(mut keys, position)
	} else {
		// If leaf, insert keys
		for i in 0 .. n.len {
			keys[position + i] = n.keys[i]
		}
		position += n.len
	}
	// Return # of added keys
	return position - at
}

pub fn (m &SortedMap) keys() []string {
	mut keys := []string{len: m.len}
	if m.root ==  nil  || m.root.len == 0 {
		return keys
	}
	m.root.subkeys(mut keys, 0)
	return keys
}

fn (mut n mapnode) free() {
	// TODO
}

pub fn (mut m SortedMap) free() {
	if m.root ==  nil  {
		return
	}
	m.root.free()
}
