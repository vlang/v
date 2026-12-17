module datatypes

// UnionFind[T] is a disjoint-set data structure with path compression and
// union by size. Elements must be valid V map keys. Operations take almost
// constant amortized time.
pub struct UnionFind[T] {
mut:
	// Compare integer indices so identity always follows map key semantics,
	// even for floating-point keys such as NaNs and signed zeros.
	indices  map[T]int
	elements []T
	parent   []int
	size     []int
}

// new_union_find creates an empty UnionFind.
pub fn new_union_find[T]() UnionFind[T] {
	return UnionFind[T]{}
}

// add inserts element as a singleton set if it is not already present.
pub fn (mut uf UnionFind[T]) add(element T) {
	if element !in uf.indices {
		index := uf.elements.len
		uf.indices[element] = index
		uf.elements << element
		uf.parent << index
		uf.size << 1
	}
}

// contains reports whether element is present in the structure.
pub fn (uf &UnionFind[T]) contains(element T) bool {
	return element in uf.indices
}

// len returns the number of elements in the structure.
pub fn (uf &UnionFind[T]) len() int {
	return uf.parent.len
}

// is_empty reports whether the structure has no elements.
pub fn (uf &UnionFind[T]) is_empty() bool {
	return uf.parent.len == 0
}

// components returns the number of disjoint sets.
pub fn (uf &UnionFind[T]) components() int {
	mut count := 0
	for element, parent in uf.parent {
		if element == parent {
			count++
		}
	}
	return count
}

// clear removes all elements and their sets.
pub fn (mut uf UnionFind[T]) clear() {
	uf.indices.clear()
	uf.elements.clear()
	uf.parent.clear()
	uf.size.clear()
}

// find returns the representative of the set containing element, or none if
// element is not present. The path to the representative is compressed.
pub fn (mut uf UnionFind[T]) find(element T) ?T {
	if element !in uf.indices {
		return none
	}
	root := uf.root_of(element)
	return uf.elements[root]
}

// connected reports whether element_a and element_b belong to the same set.
// Returns false if either element is not present.
pub fn (mut uf UnionFind[T]) connected(element_a T, element_b T) bool {
	if element_a !in uf.indices || element_b !in uf.indices {
		return false
	}
	return uf.root_of(element_a) == uf.root_of(element_b)
}

// union merges the sets containing element_a and element_b. Missing elements
// are inserted as singletons first. Returns true if two distinct sets were
// merged, and false when both elements were already connected.
pub fn (mut uf UnionFind[T]) union(element_a T, element_b T) bool {
	uf.add(element_a)
	uf.add(element_b)
	mut root_a := uf.root_of(element_a)
	mut root_b := uf.root_of(element_b)
	if root_a == root_b {
		return false
	}
	if uf.size[root_a] < uf.size[root_b] {
		root_a, root_b = root_b, root_a
	}
	uf.parent[root_b] = root_a
	uf.size[root_a] = uf.size[root_a] + uf.size[root_b]
	return true
}

// root_of returns the representative index of element, which must be present, and
// compresses the path to it.
fn (mut uf UnionFind[T]) root_of(element T) int {
	index := uf.indices[element]
	mut root := index
	for {
		parent := uf.parent[root]
		if parent == root {
			break
		}
		root = parent
	}
	mut current := index
	for current != root {
		next := uf.parent[current]
		uf.parent[current] = root
		current = next
	}
	return root
}
