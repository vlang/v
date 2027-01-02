module datatypes

// Internal representation of the tree node
@[heap]
struct BSTreeNode[T] {
mut:
	// Mark a node as initialized
	is_init bool
	// Value of the node
	value T
	// The parent of the node
	parent &BSTreeNode[T] = unsafe { 0 }
	// The left side with value less than the
	// value of this node
	left &BSTreeNode[T] = unsafe { 0 }
	// The right side with value grater than the
	// value of thiss node
	right &BSTreeNode[T] = unsafe { 0 }
}

// Create new root bst node
fn new_root_node[T](value T) &BSTreeNode[T] {
	return &BSTreeNode[T]{
		is_init: true
		value:   value
		parent:  new_none_node[T](true)
		left:    new_none_node[T](false)
		right:   new_none_node[T](false)
	}
}

// new_node creates a new bst node with a parent reference.
fn new_node[T](parent &BSTreeNode[T], value T) &BSTreeNode[T] {
	return &BSTreeNode[T]{
		is_init: true
		value:   value
		parent:  parent
	}
}

// new_none_node creates a dummy node.
fn new_none_node[T](init bool) &BSTreeNode[T] {
	return &BSTreeNode[T]{
		is_init: init
	}
}

// bind to an actual instance of a node.
fn (mut node BSTreeNode[T]) bind(mut to_bind BSTreeNode[T], _left bool) {
	node.left = to_bind.left
	node.right = to_bind.right
	node.value = to_bind.value
	node.is_init = to_bind.is_init
	to_bind = *new_none_node[T](false)
}

// Pure Binary Seach Tree implementation
//
// Pure V implementation of the Binary Search Tree
// Time complexity of main operation O(log N)
// Space complexity O(N)
// With -gc none, ownership and autofree cannot reclaim the nodes and values.
// The compiler warns about this when adding elements.
// All tree walks are iterative: the tree is unbalanced, so sorted input makes
// its depth linear in the number of nodes and recursion would overflow the
// native stack.
pub struct BSTree[T] {
mut:
	root &BSTreeNode[T] = unsafe { 0 }
}

// insert give the possibility to insert an element in the BST.
pub fn (mut bst BSTree[T]) insert(value T) bool {
	$if ownership ?&& !gcboehm ?&& !vgc ?&& !prealloc {
		$compile_warn('datatypes.BSTree nodes and values are not released automatically with -gc none')
	}
	if bst.is_empty() {
		bst.root = new_root_node(value)
		return true
	}
	mut cur := bst.root
	for {
		if cur.value < value {
			if cur.right != 0 && cur.right.is_init {
				cur = cur.right
				continue
			}
			cur.right = new_node(cur, value)
			return true
		} else if cur.value > value {
			if cur.left != 0 && cur.left.is_init {
				cur = cur.left
				continue
			}
			cur.left = new_node(cur, value)
			return true
		}
		return false
	}
}

// contains checks if an element with a given `value` is inside the BST.
pub fn (bst &BSTree[T]) contains(value T) bool {
	return bst.contains_helper(bst.root, value)
}

// contains_helper walks the tree, and returns the absence or presence of `value`.
fn (bst &BSTree[T]) contains_helper(node &BSTreeNode[T], value T) bool {
	mut cur := node
	for cur != 0 && cur.is_init {
		if cur.value < value {
			cur = cur.right
		} else if cur.value > value {
			cur = cur.left
		} else {
			assert cur.value == value
			return true
		}
	}
	return false
}

// remove removes an element with `value` from the BST.
pub fn (mut bst BSTree[T]) remove(value T) bool {
	if bst.is_empty() {
		return false
	}
	mut parent := bst.root.parent
	mut cur := bst.root
	mut from_left := false
	for cur != 0 && cur.is_init {
		if cur.value == value {
			if cur.left != 0 && cur.left.is_init {
				// In order to remove the element we need to bring up as parent the max of the
				// left sub-tree.
				mut max_node := bst.get_max_from_right(cur.left)
				cur.bind(mut max_node, true)
			} else if cur.right != 0 && cur.right.is_init {
				// Bring up the element with the minimum value in the right sub-tree.
				mut min_node := bst.get_min_from_left(cur.right)
				cur.bind(mut min_node, false)
			} else {
				if from_left {
					parent.left = new_none_node[T](false)
				} else {
					parent.right = new_none_node[T](false)
				}
				*cur = *new_none_node[T](false)
			}
			return true
		}
		parent = cur
		if cur.value < value {
			from_left = false
			cur = cur.right
		} else {
			from_left = true
			cur = cur.left
		}
	}
	return false
}

// get_max_from_right returns the max element of the BST following the right branch.
fn (bst &BSTree[T]) get_max_from_right(node &BSTreeNode[T]) &BSTreeNode[T] {
	mut cur := node
	if cur == 0 {
		return new_none_node[T](false)
	}
	for cur.right != 0 && cur.right.is_init {
		cur = cur.right
	}
	return cur
}

// get_min_from_left returns the min element of the BST by following the left branch.
fn (bst &BSTree[T]) get_min_from_left(node &BSTreeNode[T]) &BSTreeNode[T] {
	mut cur := node
	if cur == 0 {
		return new_none_node[T](false)
	}
	for cur.left != 0 && cur.left.is_init {
		cur = cur.left
	}
	return cur
}

// is_empty checks if the BST is empty
pub fn (bst &BSTree[T]) is_empty() bool {
	return bst.root == 0
}

// in_order_traversal traverses the BST in order, and returns the result as an array.
pub fn (bst &BSTree[T]) in_order_traversal() []T {
	mut result := []T{}
	mut stack := []&BSTreeNode[T]{}
	mut cur := bst.root
	for (cur != 0 && cur.is_init) || stack.len > 0 {
		for cur != 0 && cur.is_init {
			stack << cur
			cur = cur.left
		}
		if stack.len > 0 {
			cur = stack.pop()
			result << cur.value
			cur = cur.right
		}
	}
	return result
}

// post_order_traversal traverses the BST in post order, and returns the result in an array.
pub fn (bst &BSTree[T]) post_order_traversal() []T {
	mut result := []T{}
	mut stack := []&BSTreeNode[T]{}
	mut cur := bst.root
	mut last_visited := unsafe { &BSTreeNode[T](0) }
	for (cur != 0 && cur.is_init) || stack.len > 0 {
		for cur != 0 && cur.is_init {
			stack << cur
			cur = cur.left
		}
		peek := stack[stack.len - 1]
		if peek.right != 0 && peek.right.is_init && last_visited != peek.right {
			cur = peek.right
		} else {
			result << peek.value
			last_visited = stack.pop()
		}
	}
	return result
}

// pre_order_traversal traverses the BST in pre order, and returns the result as an array.
pub fn (bst &BSTree[T]) pre_order_traversal() []T {
	mut result := []T{}
	if bst.root == 0 || !bst.root.is_init {
		return result
	}
	mut stack := []&BSTreeNode[T]{cap: 64}
	stack << bst.root
	for stack.len > 0 {
		cur := stack.pop()
		if cur == 0 || !cur.is_init {
			continue
		}
		result << cur.value
		if cur.right != 0 && cur.right.is_init {
			stack << cur.right
		}
		if cur.left != 0 && cur.left.is_init {
			stack << cur.left
		}
	}
	return result
}

// get_node is a helper method to ge the internal representation of the node with the `value`.
fn (bst &BSTree[T]) get_node(node &BSTreeNode[T], value T) &BSTreeNode[T] {
	mut cur := node
	for cur != 0 && cur.is_init {
		if cur.value == value {
			return cur
		}
		if cur.value < value {
			cur = cur.right
		} else {
			cur = cur.left
		}
	}
	return new_none_node[T](false)
}

// to_left returns the value of the node to the left of the node with `value` specified if it exists
pub fn (bst &BSTree[T]) to_left(value T) !T {
	if bst.is_empty() {
		return error('BSTree is empty')
	}
	node := bst.get_node(bst.root, value)
	if !node.is_init {
		return error('BSTree is not initialized')
	}
	left_node := node.left
	if left_node == 0 || !left_node.is_init {
		return error('No left node exists for the given value')
	}
	return left_node.value
}

// to_right returns the value of the node to the right of the node with `value` specified if it exists
pub fn (bst &BSTree[T]) to_right(value T) !T {
	if bst.is_empty() {
		return error('BSTree is empty')
	}
	node := bst.get_node(bst.root, value)
	if !node.is_init {
		return error('BSTree is not initialized')
	}
	right_node := node.right
	if right_node == 0 || !right_node.is_init {
		return error('No right node exists for the given value')
	}
	return right_node.value
}

// max return the max element inside the BST.
// Time complexity O(N) if the BST is not balanced
pub fn (bst &BSTree[T]) max() !T {
	if bst.is_empty() {
		return error('BSTree is empty')
	}
	max := bst.get_max_from_right(bst.root)
	if !max.is_init {
		return error('BSTree is not initialized')
	}
	return max.value
}

// min return the minimum element in the BST.
// Time complexity O(N) if the BST is not balanced.
pub fn (bst &BSTree[T]) min() !T {
	if bst.is_empty() {
		return error('BSTree is empty')
	}
	min := bst.get_min_from_left(bst.root)
	if !min.is_init {
		return error('BSTree is not initialized')
	}
	return min.value
}
