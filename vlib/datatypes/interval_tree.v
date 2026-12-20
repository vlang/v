module datatypes

struct IntervalEntry[T] {
	end   i64
	value T
}

struct IntervalNode[T] {
mut:
	start   i64
	entries []IntervalEntry[T]
	max_end i64
	height  int = 1
	left    int = -1
	right   int = -1
}

// IntervalTree stores closed intervals [start, end] with a value attached to
// each interval. It is an augmented AVL tree keyed by interval start, so
// overlapping queries run in O(log n + k) for k reported intervals and updates
// take O(log n). Intervals with the same start are kept in insertion order.
pub struct IntervalTree[T] {
mut:
	nodes []IntervalNode[T]
	free  []int
	root  int = -1
	count int
}

// new_interval_tree creates an empty IntervalTree.
pub fn new_interval_tree[T]() IntervalTree[T] {
	return IntervalTree[T]{}
}

// len returns the number of stored intervals.
pub fn (t &IntervalTree[T]) len() int {
	return t.count
}

// is_empty reports whether the tree holds no intervals.
pub fn (t &IntervalTree[T]) is_empty() bool {
	return t.count == 0
}

// insert adds the interval [start, end] with value. It errors when start > end.
pub fn (mut t IntervalTree[T]) insert(start i64, end i64, value T) ! {
	if start > end {
		return error('datatypes: IntervalTree interval [${start}, ${end}] is invalid')
	}
	t.root = t.insert_node(t.root, start, end, value)
	t.count++
}

fn (mut t IntervalTree[T]) insert_node(idx int, start i64, end i64, value T) int {
	if idx < 0 {
		return t.alloc_node(start, end, value)
	}
	if start < t.nodes[idx].start {
		left := t.insert_node(t.nodes[idx].left, start, end, value)
		t.nodes[idx].left = left
	} else if start > t.nodes[idx].start {
		right := t.insert_node(t.nodes[idx].right, start, end, value)
		t.nodes[idx].right = right
	} else {
		t.nodes[idx].entries << IntervalEntry[T]{
			end:   end
			value: value
		}
		t.update(idx)
		return idx
	}
	t.update(idx)
	return t.rebalance(idx)
}

fn (mut t IntervalTree[T]) alloc_node(start i64, end i64, value T) int {
	idx := if t.free.len > 0 {
		t.free.pop()
	} else {
		t.nodes << IntervalNode[T]{}
		t.nodes.len - 1
	}
	t.nodes[idx] = IntervalNode[T]{
		start:   start
		entries: [IntervalEntry[T]{ end: end, value: value }]
		max_end: end
		height:  1
		left:    -1
		right:   -1
	}
	return idx
}

fn (mut t IntervalTree[T]) release_node(idx int) {
	t.nodes[idx] = IntervalNode[T]{
		left:  -1
		right: -1
	}
	t.free << idx
}

// remove removes one interval matching start, end and value. It returns false
// when no such interval is stored.
pub fn (mut t IntervalTree[T]) remove(start i64, end i64, value T) bool {
	if start > end {
		return false
	}
	new_root, removed := t.remove_node(t.root, start, end, value)
	if removed {
		t.root = new_root
		t.count--
	}
	return removed
}

fn (mut t IntervalTree[T]) remove_node(idx int, start i64, end i64, value T) (int, bool) {
	if idx < 0 {
		return -1, false
	}
	mut found := false
	if start < t.nodes[idx].start {
		left, removed := t.remove_node(t.nodes[idx].left, start, end, value)
		if removed {
			t.nodes[idx].left = left
			found = true
		}
	} else if start > t.nodes[idx].start {
		right, removed := t.remove_node(t.nodes[idx].right, start, end, value)
		if removed {
			t.nodes[idx].right = right
			found = true
		}
	} else {
		mut pos := -1
		for i, entry in t.nodes[idx].entries {
			if entry.end == end && entry.value == value {
				pos = i
				break
			}
		}
		if pos < 0 {
			return idx, false
		}
		t.nodes[idx].entries.delete(pos)
		if t.nodes[idx].entries.len == 0 {
			return t.remove_tree_node(idx), true
		}
		found = true
	}
	if !found {
		return idx, false
	}
	t.update(idx)
	return t.rebalance(idx), true
}

fn (mut t IntervalTree[T]) remove_tree_node(idx int) int {
	left := t.nodes[idx].left
	right := t.nodes[idx].right
	if left < 0 {
		t.release_node(idx)
		return right
	}
	if right < 0 {
		t.release_node(idx)
		return left
	}
	new_right, successor := t.remove_min_node(right)
	t.nodes[idx].start = t.nodes[successor].start
	// Copy instead of swapping: a shared buffer would be freed twice under
	// -autofree, once on reassignment and once by release_node.
	t.nodes[idx].entries = t.nodes[successor].entries.clone()
	t.nodes[idx].right = new_right
	t.release_node(successor)
	t.update(idx)
	return t.rebalance(idx)
}

// remove_min_node removes the leftmost node of a subtree and returns the new
// subtree root together with the removed node index.
fn (mut t IntervalTree[T]) remove_min_node(idx int) (int, int) {
	if t.nodes[idx].left < 0 {
		return t.nodes[idx].right, idx
	}
	new_left, removed := t.remove_min_node(t.nodes[idx].left)
	t.nodes[idx].left = new_left
	t.update(idx)
	return t.rebalance(idx), removed
}

// query returns values of intervals overlapping the closed range [start, end].
// Results are ordered by interval start and then insertion order. It errors when
// start > end.
pub fn (t &IntervalTree[T]) query(start i64, end i64) ![]T {
	if start > end {
		return error('datatypes: IntervalTree query range [${start}, ${end}] is invalid')
	}
	mut result := []T{}
	t.query_node(t.root, start, end, mut result)
	return result
}

fn (t &IntervalTree[T]) query_node(idx int, start i64, end i64, mut result []T) {
	if idx < 0 {
		return
	}
	node := t.nodes[idx]
	left := node.left
	if left >= 0 && t.nodes[left].max_end >= start {
		t.query_node(left, start, end, mut result)
	}
	if node.start > end {
		return
	}
	for entry in node.entries {
		if entry.end >= start {
			result << entry.value
		}
	}
	right := node.right
	if right >= 0 && t.nodes[right].max_end >= start {
		t.query_node(right, start, end, mut result)
	}
}

fn (t &IntervalTree[T]) node_height(idx int) int {
	if idx < 0 {
		return 0
	}
	return t.nodes[idx].height
}

fn (mut t IntervalTree[T]) update(idx int) {
	mut node := &t.nodes[idx]
	mut max_end := node.entries[0].end
	for entry in node.entries {
		if entry.end > max_end {
			max_end = entry.end
		}
	}
	left := node.left
	right := node.right
	if left >= 0 && t.nodes[left].max_end > max_end {
		max_end = t.nodes[left].max_end
	}
	if right >= 0 && t.nodes[right].max_end > max_end {
		max_end = t.nodes[right].max_end
	}
	node.max_end = max_end
	left_height := t.node_height(left)
	right_height := t.node_height(right)
	node.height = 1 + if left_height > right_height { left_height } else { right_height }
}

fn (mut t IntervalTree[T]) rebalance(idx int) int {
	balance := t.node_height(t.nodes[idx].left) - t.node_height(t.nodes[idx].right)
	if balance > 1 {
		left := t.nodes[idx].left
		if t.node_height(t.nodes[left].right) > t.node_height(t.nodes[left].left) {
			t.nodes[idx].left = t.rotate_left(left)
		}
		return t.rotate_right(idx)
	}
	if balance < -1 {
		right := t.nodes[idx].right
		if t.node_height(t.nodes[right].left) > t.node_height(t.nodes[right].right) {
			t.nodes[idx].right = t.rotate_right(right)
		}
		return t.rotate_left(idx)
	}
	return idx
}

fn (mut t IntervalTree[T]) rotate_left(idx int) int {
	right := t.nodes[idx].right
	middle := t.nodes[right].left
	t.nodes[right].left = idx
	t.nodes[idx].right = middle
	t.update(idx)
	t.update(right)
	return right
}

fn (mut t IntervalTree[T]) rotate_right(idx int) int {
	left := t.nodes[idx].left
	middle := t.nodes[left].right
	t.nodes[left].right = idx
	t.nodes[idx].left = middle
	t.update(idx)
	t.update(left)
	return left
}
