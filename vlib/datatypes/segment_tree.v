module datatypes

// SegmentTree supports range queries and point updates over an array using an
// associative binary operation. The operation is called in left-to-right order,
// so non-commutative operations such as string concatenation work as expected.
// Building takes O(n), while queries and updates take O(log n).
pub struct SegmentTree[T] {
mut:
	n    int
	tree []T
	op   fn (T, T) T @[required]
}

// new_segment_tree builds a SegmentTree over values using op as the associative
// binary operation. It builds in O(n); an empty input creates an empty tree.
pub fn new_segment_tree[T](values []T, op fn (T, T) T) SegmentTree[T] {
	mut tree := SegmentTree[T]{
		n:  values.len
		op: op
	}
	if values.len > 0 {
		tree.tree = []T{len: 4 * values.len}
		tree.build(1, 0, values.len, values)
	}
	return tree
}

fn (mut st SegmentTree[T]) build(node int, left int, right int, values []T) {
	if right - left == 1 {
		st.tree[node] = values[left]
		return
	}
	mid := (left + right) / 2
	st.build(node * 2, left, mid, values)
	st.build(node * 2 + 1, mid, right, values)
	st.tree[node] = st.op(st.tree[node * 2], st.tree[node * 2 + 1])
}

// len returns the number of stored elements.
pub fn (st &SegmentTree[T]) len() int {
	return st.n
}

// is_empty reports whether the tree has no elements.
pub fn (st &SegmentTree[T]) is_empty() bool {
	return st.n == 0
}

// query returns the aggregate over the half-open range [left, right).
// It errors when the range is empty or outside [0, len()].
pub fn (st &SegmentTree[T]) query(left int, right int) !T {
	if left < 0 || right > st.n || left >= right {
		return error('datatypes: SegmentTree query range [${left}, ${right}) is invalid')
	}
	return st.query_node(1, 0, st.n, left, right)
}

fn (st &SegmentTree[T]) query_node(node int, seg_left int, seg_right int, left int, right int) T {
	if left <= seg_left && seg_right <= right {
		return st.tree[node]
	}
	mid := (seg_left + seg_right) / 2
	if right <= mid {
		return st.query_node(node * 2, seg_left, mid, left, right)
	}
	if left >= mid {
		return st.query_node(node * 2 + 1, mid, seg_right, left, right)
	}
	left_value := st.query_node(node * 2, seg_left, mid, left, right)
	right_value := st.query_node(node * 2 + 1, mid, seg_right, left, right)
	return st.op(left_value, right_value)
}

// update replaces the value at index and recomputes affected aggregates.
// It errors when index is outside [0, len()].
pub fn (mut st SegmentTree[T]) update(index int, value T) ! {
	if index < 0 || index >= st.n {
		return error('datatypes: SegmentTree index ${index} out of bounds for length ${st.n}')
	}
	st.update_node(1, 0, st.n, index, value)
}

fn (mut st SegmentTree[T]) update_node(node int, seg_left int, seg_right int, index int, value T) {
	if seg_right - seg_left == 1 {
		st.tree[node] = value
		return
	}
	mid := (seg_left + seg_right) / 2
	if index < mid {
		st.update_node(node * 2, seg_left, mid, index, value)
	} else {
		st.update_node(node * 2 + 1, mid, seg_right, index, value)
	}
	st.tree[node] = st.op(st.tree[node * 2], st.tree[node * 2 + 1])
}
