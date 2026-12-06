struct Container[T] {
mut:
	items []T
}

fn (mut c Container[T]) pop() ?T {
	return c.items.pop()
}

struct Item {
	data     string
	priority int
}

fn test_generic_array_pop_call() {
	mut a1 := Container[int]{
		items: [11, 22]
	}
	println(a1)
	ret1 := a1.pop() or { 0 }
	println(ret1)
	assert ret1 == 22

	item1 := Item{'a', 1}
	item2 := Item{'b', 2}
	mut a2 := Container[Item]{
		items: [item1, item2]
	}
	println(a2)
	ret2 := a2.pop() or { Item{} }
	assert ret2 == item2
}

fn test_generic_array_clone() {
	encode([]int{len: 5, init: 5})
}

fn encode[U](val U) {
	new_val := val.clone()
	assert new_val == [5, 5, 5, 5, 5]
}

fn g[T](arr []T) {
	mut r := []T{}
	r << arr
	assert arr.len > 0
}

fn test_generic_array_append() {
	g([1, 2, 3])
	g([1.1, 2.2, 3.3])
	g(['aa', 'bb', 'cc'])
	gs[[]string]()!
}

fn gs[T]() !T {
	mut typ := T{
		cap: 10
	}
	if T.name == '[]string' {
		typ << 'strings'
	} else {
		return error('only string arrays are supported')
	}
	return typ
}

struct Set[T] {
mut:
	field []T
}

fn (mut s Set[T]) add[T](value T) bool {
	mut result := false

	if value !in s.field {
		s.field << value
		result = true
	}

	return result
}

fn (mut s Set[T]) remove[T](value T) bool {
	mut result := false

	if value in s.field {
		ndx := s.field.index(value)
		s.field.delete(ndx)
		result = true
	}

	return result
}

fn test_generics_array_delete() {
	// int
	mut set1 := Set[int]{}

	mut added := set1.add(4)
	println(added)
	assert added

	added = set1.add(3)
	println(added)
	assert added

	added = set1.add(3)
	println(added)
	assert !added

	println(set1)
	mut removed := set1.remove(4)
	println(removed)
	assert removed

	// f64
	mut set2 := Set[f64]{}

	added = set2.add(4.4)
	println(added)
	assert added

	added = set2.add(3.3)
	println(added)
	assert added

	added = set2.add(3.3)
	println(added)
	assert !added

	println(set2)
	removed = set2.remove(4.4)
	println(removed)
	assert removed

	// string
	mut set3 := Set[string]{}

	added = set3.add('aaa')
	println(added)
	assert added

	added = set3.add('bbb')
	println(added)
	assert added

	added = set3.add('bbb')
	println(added)
	assert !added

	println(set3)
	removed = set3.remove('aaa')
	println(removed)
	assert removed
}

fn shift[T](mut a []T) T {
	res := a.first()
	a.drop(1)
	return res
}

fn test_generic_array_drop() {
	mut a := ['x', 'y']
	assert shift(mut a) == 'x' // 'x'
	assert a == ['y'] // ['y']
}

fn include[T](a T, b []T) bool {
	return a in b
}

fn test_generics_multi_array_in() {
	println(include(1, [1]))
	assert include(1, [1])

	println(include([1], [[1]]))
	assert include([1], [[1]])

	println(include([[1]], [[[1]]]))
	assert include([[1]], [[[1]]])
}
