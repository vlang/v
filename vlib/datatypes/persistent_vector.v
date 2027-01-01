module datatypes

const pvector_bits = 5
const pvector_width = 32
const pvector_mask = pvector_width - 1

@[heap]
struct PersistentVectorNode[T] {
mut:
	children []&PersistentVectorNode[T]
	values   []T
}

// PersistentVector is an immutable vector backed by a 32-way trie. Operations
// return a new vector and share unchanged subtrees with the original.
pub struct PersistentVector[T] {
mut:
	root  &PersistentVectorNode[T] = unsafe { nil }
	len   int
	shift int
}

// new_persistent_vector creates an empty persistent vector.
pub fn new_persistent_vector[T]() PersistentVector[T] {
	return PersistentVector[T]{}
}

fn pv_node_is_empty[T](node &PersistentVectorNode[T], shift int) bool {
	if shift == 0 {
		return node.values.len == 0
	}
	return node.children.len == 0
}

fn pv_new_path[T](shift int, index int, value T) &PersistentVectorNode[T] {
	if shift == 0 {
		mut values := []T{cap: pvector_width}
		values << value
		return &PersistentVectorNode[T]{
			values: values
		}
	}
	child_index := (index >> shift) & pvector_mask
	mut children := []&PersistentVectorNode[T]{cap: pvector_width}
	for _ in 0 .. child_index {
		children << &PersistentVectorNode[T]{}
	}
	children << pv_new_path[T](shift - pvector_bits, index, value)
	return &PersistentVectorNode[T]{
		children: children
	}
}

fn pv_push_node[T](node &PersistentVectorNode[T], shift int, index int, value T) &PersistentVectorNode[T] {
	if shift == 0 {
		mut values := node.values.clone()
		values << value
		return &PersistentVectorNode[T]{
			values: values
		}
	}
	child_index := (index >> shift) & pvector_mask
	mut children := node.children.clone()
	if child_index == children.len {
		children << pv_new_path[T](shift - pvector_bits, index, value)
	} else {
		children[child_index] = pv_push_node[T](children[child_index], shift - pvector_bits,
			index, value)
	}
	return &PersistentVectorNode[T]{
		children: children
	}
}

fn pv_set_node[T](node &PersistentVectorNode[T], shift int, index int, value T) &PersistentVectorNode[T] {
	if shift == 0 {
		mut values := node.values.clone()
		values[index & pvector_mask] = value
		return &PersistentVectorNode[T]{
			values: values
		}
	}
	child_index := (index >> shift) & pvector_mask
	mut children := node.children.clone()
	children[child_index] = pv_set_node[T](children[child_index], shift - pvector_bits,
		index, value)
	return &PersistentVectorNode[T]{
		children: children
	}
}

fn pv_remove_last[T](node &PersistentVectorNode[T], shift int, index int) &PersistentVectorNode[T] {
	if shift == 0 {
		mut values := []T{cap: pvector_width}
		for i in 0 .. node.values.len - 1 {
			values << node.values[i]
		}
		return &PersistentVectorNode[T]{
			values: values
		}
	}
	child_index := (index >> shift) & pvector_mask
	mut children := []&PersistentVectorNode[T]{cap: pvector_width}
	for i, child in node.children {
		if i == child_index {
			updated := pv_remove_last[T](child, shift - pvector_bits, index)
			if !pv_node_is_empty[T](updated, shift - pvector_bits) {
				children << updated
			}
		} else {
			children << child
		}
	}
	return &PersistentVectorNode[T]{
		children: children
	}
}

fn pv_collect[T](node &PersistentVectorNode[T], shift int, mut out []T) {
	if shift == 0 {
		for value in node.values {
			out << value
		}
		return
	}
	for child in node.children {
		pv_collect[T](child, shift - pvector_bits, mut out)
	}
}

// len returns the number of elements.
pub fn (v &PersistentVector[T]) len() int {
	return v.len
}

// is_empty reports whether the vector holds no elements.
pub fn (v &PersistentVector[T]) is_empty() bool {
	return v.len == 0
}

// get returns the value at index, or none when index is out of bounds.
pub fn (v &PersistentVector[T]) get(index int) ?T {
	if index < 0 || index >= v.len {
		return none
	}
	mut node := v.root
	mut shift := v.shift
	for shift > 0 {
		child_index := (index >> shift) & pvector_mask
		if child_index >= node.children.len {
			return none
		}
		node = node.children[child_index]
		shift -= pvector_bits
	}
	slot := index & pvector_mask
	if slot >= node.values.len {
		return none
	}
	return node.values[slot]
}

// push returns a new vector with value appended at the end.
pub fn (v &PersistentVector[T]) push(value T) PersistentVector[T] {
	if v.len == 0 {
		return PersistentVector[T]{
			root:  pv_new_path[T](0, 0, value)
			len:   1
			shift: 0
		}
	}
	mut new_root := v.root
	mut new_shift := v.shift
	if v.len == (1 << (v.shift + pvector_bits)) {
		new_shift = v.shift + pvector_bits
		mut root := &PersistentVectorNode[T]{}
		root.children << v.root
		new_root = pv_push_node[T](root, new_shift, v.len, value)
	} else {
		new_root = pv_push_node[T](v.root, v.shift, v.len, value)
	}
	return PersistentVector[T]{
		root:  new_root
		len:   v.len + 1
		shift: new_shift
	}
}

// set returns a new vector with the value at index replaced. It errors when
// index is out of bounds.
pub fn (v &PersistentVector[T]) set(index int, value T) !PersistentVector[T] {
	if index < 0 || index >= v.len {
		return error('datatypes: PersistentVector index out of bounds: ${index} for length ${v.len}')
	}
	return PersistentVector[T]{
		root:  pv_set_node[T](v.root, v.shift, index, value)
		len:   v.len
		shift: v.shift
	}
}

// pop returns a new vector without the last element, or errors when empty.
pub fn (v &PersistentVector[T]) pop() !PersistentVector[T] {
	if v.len == 0 {
		return error('datatypes: pop from empty PersistentVector')
	}
	if v.len == 1 {
		return new_persistent_vector[T]()
	}
	mut new_root := pv_remove_last[T](v.root, v.shift, v.len - 1)
	mut new_shift := v.shift
	for new_shift > 0 && new_root.children.len == 1 {
		new_root = new_root.children[0]
		new_shift -= pvector_bits
	}
	return PersistentVector[T]{
		root:  new_root
		len:   v.len - 1
		shift: new_shift
	}
}

// to_array returns a snapshot of all elements in index order.
pub fn (v &PersistentVector[T]) to_array() []T {
	mut out := []T{cap: v.len}
	if v.len == 0 {
		return out
	}
	pv_collect[T](v.root, v.shift, mut out)
	return out
}
