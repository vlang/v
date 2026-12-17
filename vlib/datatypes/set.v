module datatypes

// Set is a hash set of unique elements backed by V's built-in map. Elements
// must be valid V map key types. Insertion order is preserved by array().
// Assigning a Set shares its backing map; use copy() for an independent copy.
pub struct Set[T] {
pub mut:
	elements map[T]u8
}

// exists reports whether element is present in the set.
pub fn (set &Set[T]) exists(element T) bool {
	return element in set.elements
}

// add adds element to the set if it is not already present.
pub fn (mut set Set[T]) add(element T) {
	set.elements[element] = 1
}

// remove removes element from the set if it is present.
pub fn (mut set Set[T]) remove(element T) {
	set.elements.delete(element)
}

// pick returns an arbitrary element of the set, or an error if the set is empty.
pub fn (set &Set[T]) pick() !T {
	for k, _ in set.elements {
		return k
	}
	return error('Set is empty.')
}

// rest returns an array of all elements except the arbitrary element returned by pick().
// It returns an error when the set is empty.
pub fn (set &Set[T]) rest() ![]T {
	element := set.pick()!
	return set.elements.keys().filter(it != element)
}

// pop removes and returns an arbitrary element, or returns an error if the set is empty.
pub fn (mut set Set[T]) pop() !T {
	element := set.pick()!
	set.elements.delete(element)
	return element
}

// clear removes all elements from the set.
pub fn (mut set Set[T]) clear() {
	set.elements.clear()
}

// == checks whether two sets contain all and only the same elements.
pub fn (l &Set[T]) == (r &Set[T]) bool {
	if l.elements.len != r.elements.len {
		return false
	}
	for e, _ in r.elements {
		if e !in l.elements {
			return false
		}
	}
	return true
}

// is_empty reports whether the set has no elements.
pub fn (set &Set[T]) is_empty() bool {
	return set.len() == 0
}

// len returns the number of elements in the set.
pub fn (set &Set[T]) len() int {
	return set.elements.len
}

// size returns the number of elements in the set. It is an alias for len().
pub fn (set &Set[T]) size() int {
	return set.len()
}

// copy returns an independent copy of all elements in the set.
pub fn (set &Set[T]) copy() Set[T] {
	return Set[T]{
		elements: set.elements.clone()
	}
}

// add_all adds all elements from the array to the set.
pub fn (mut set Set[T]) add_all(elements []T) {
	for element in elements {
		set.add(element)
	}
}

// @union returns a new set containing elements from both sets.
pub fn (l &Set[T]) @union(r &Set[T]) Set[T] {
	mut set := l.copy()
	for e, _ in r.elements {
		set.add(e)
	}
	return set
}

// intersection returns a new set containing elements present in both sets.
pub fn (l &Set[T]) intersection(r &Set[T]) Set[T] {
	mut set := Set[T]{}
	for e, _ in l.elements {
		if e in r.elements {
			set.add(e)
		}
	}
	return set
}

// - returns a new set containing elements in l that are not in r.
pub fn (l &Set[T]) - (r &Set[T]) Set[T] {
	mut set := l.copy()
	for e, _ in l.elements {
		if r.exists(e) {
			set.remove(e)
		}
	}
	return set
}

// is_subset_of reports whether every element of l is present in r.
// Equal sets are subsets, and the empty set is a subset of any set.
pub fn (l &Set[T]) is_subset_of(r &Set[T]) bool {
	if l.elements.len > r.elements.len {
		return false
	}
	for e, _ in l.elements {
		if e !in r.elements {
			return false
		}
	}
	return true
}

// is_superset_of reports whether every element of r is present in l.
pub fn (l &Set[T]) is_superset_of(r &Set[T]) bool {
	return r.is_subset_of(l)
}

// subset is kept for backwards compatibility: it reports whether r is a subset of l,
// which is equivalent to l.is_superset_of(r). Use is_subset_of for the standard direction.
pub fn (l &Set[T]) subset(r &Set[T]) bool {
	return l.is_superset_of(r)
}

// array returns the set elements as an array in insertion order.
pub fn (l &Set[T]) array() []T {
	return l.elements.keys()
}
