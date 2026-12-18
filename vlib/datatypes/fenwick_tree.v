module datatypes

// FenwickTree is a binary indexed tree (BIT) supporting prefix sums, point adds,
// and absolute point updates in O(log n). It uses O(n) storage, smaller than a
// segment tree. T must support `+`, `-`, and a zero value (signed integers and
// floating-point values work).
pub struct FenwickTree[T] {
mut:
	n    int
	tree []T
}

// new_fenwick_tree builds a FenwickTree over values in O(n).
// An empty input creates an empty tree.
pub fn new_fenwick_tree[T](values []T) FenwickTree[T] {
	mut tree := []T{len: values.len + 1}
	for i, value in values {
		tree[i + 1] = tree[i + 1] + value
		parent := (i + 1) + ((i + 1) & -(i + 1))
		if parent <= values.len {
			tree[parent] = tree[parent] + tree[i + 1]
		}
	}
	return FenwickTree[T]{
		n:    values.len
		tree: tree
	}
}

// len returns the number of stored elements.
pub fn (ft &FenwickTree[T]) len() int {
	return ft.n
}

// is_empty reports whether the tree has no elements.
pub fn (ft &FenwickTree[T]) is_empty() bool {
	return ft.n == 0
}

fn (ft &FenwickTree[T]) prefix_value(end int) T {
	mut total := ft.tree[0]
	mut i := end
	for i > 0 {
		total = total + ft.tree[i]
		i -= i & -i
	}
	return total
}

// prefix_sum returns the sum of the first end elements (the half-open range
// [0, end)). It errors when end is outside [0, len()].
pub fn (ft &FenwickTree[T]) prefix_sum(end int) !T {
	if end < 0 || end > ft.n {
		return error('datatypes: FenwickTree prefix end ${end} out of bounds for length ${ft.n}')
	}
	return ft.prefix_value(end)
}

// range_sum returns the sum over the half-open range [left, right).
// An empty range returns the zero value of T. It errors on invalid bounds.
pub fn (ft &FenwickTree[T]) range_sum(left int, right int) !T {
	if left < 0 || right > ft.n || left > right {
		return error('datatypes: FenwickTree range [${left}, ${right}) is invalid')
	}
	return ft.prefix_value(right) - ft.prefix_value(left)
}

// point returns the value at index. It errors when index is out of bounds.
pub fn (ft &FenwickTree[T]) point(index int) !T {
	if index < 0 || index >= ft.n {
		return error('datatypes: FenwickTree index ${index} out of bounds for length ${ft.n}')
	}
	return ft.prefix_value(index + 1) - ft.prefix_value(index)
}

// add adds delta to the value at index. It errors when index is out of bounds.
pub fn (mut ft FenwickTree[T]) add(index int, delta T) ! {
	if index < 0 || index >= ft.n {
		return error('datatypes: FenwickTree index ${index} out of bounds for length ${ft.n}')
	}
	ft.add_unchecked(index, delta)
}

fn (mut ft FenwickTree[T]) add_unchecked(index int, delta T) {
	mut i := index + 1
	for i <= ft.n {
		ft.tree[i] = ft.tree[i] + delta
		i += i & -i
	}
}

// update replaces the value at index with value. It errors when index is out of bounds.
pub fn (mut ft FenwickTree[T]) update(index int, value T) ! {
	if index < 0 || index >= ft.n {
		return error('datatypes: FenwickTree index ${index} out of bounds for length ${ft.n}')
	}
	current := ft.prefix_value(index + 1) - ft.prefix_value(index)
	ft.add_unchecked(index, value - current)
}
