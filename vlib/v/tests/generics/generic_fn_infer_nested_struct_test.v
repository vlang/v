struct Item[T] {
	value T
}

fn (i Item[T]) unwrap() T {
	return i.value
}

fn process[T](i Item[T]) {
	n := i.unwrap()
	println(n)
	assert n == 5
}

fn test_generic_fn_infer_nested_struct() {
	item := Item[int]{
		value: 5
	}
	process(item)
}

struct Node[T] {
	data T
}

fn foo[T](n Node[T]) string {
	return '${n}'
}

fn test_generics_fn_infer_struct() {
	ret1 := foo(Node[int]{})
	println(ret1)
	assert ret1.contains('Node[int]{')
	assert ret1.contains('data: 0')

	ret2 := foo(Node[u8]{})
	println(ret2)
	assert ret2.contains('Node[u8]{')
	assert ret2.contains('data: 0')
}

struct People[T] {
	raw T
}

struct Man {
	name string
}

fn test_inferred_type_instantiates_generic_struct() {
	m1 := Man{
		name: 'Tom'
	}
	gen1(m1)
}

fn gen1[T](m T) {
	gen2[People[T]]()
}

fn gen2[T]() {
}

struct Foo[T, U] {
	a T
	b U
}

fn test_generic_struct_types_infer() {
	st11 := Foo{'two', 2}
	println(st11.a)
	println(st11.b)
	assert st11.a == 'two'
	assert st11.b == 2

	st12 := Foo{
		a: 'two'
		b: 2
	}
	println(st12.a)
	println(st12.b)
	assert st12.a == 'two'
	assert st12.b == 2

	st21 := Foo{1, 'one'}
	println(st21.a)
	println(st21.b)
	assert st21.a == 1
	assert st21.b == 'one'

	st22 := Foo{
		a: 1
		b: 'one'
	}
	println(st22.a)
	println(st22.b)
	assert st22.a == 1
	assert st22.b == 'one'
}

// Generic calls used directly as struct-init field values must keep the
// type inferred from their arguments, for every shape of the return type.
fn element_counts[T](array []T) map[T]int {
	mut counts := map[T]int{}
	for element in array {
		counts[element]++
	}
	return counts
}

fn first[T](array []T) T {
	return array[0]
}

fn same[T](array []T) []T {
	return array
}

struct Box[T] {
	items []T
}

fn boxed[T](array []T) Box[T] {
	return Box[T]{
		items: array
	}
}

struct Bag[T] {
	items []T
}

fn (b Bag[T]) counts() map[T]int {
	return element_counts(b.items)
}

struct Attribute {
mut:
	counts  map[string]int
	initial string
	all     []string
}

struct Holder[T] {
	counts map[T]int
	box    Box[T]
}

fn make_holder[T](array []T) Holder[T] {
	return Holder[T]{
		counts: element_counts(array)
		box:    boxed(array)
	}
}

fn test_generic_call_map_return_in_struct_init() {
	words := ['apple', 'banana', 'apple', 'pear', 'banana', 'apple']
	att := Attribute{
		counts:  element_counts(words)
		initial: first(words)
		all:     same(words)
	}
	assert att.counts == {
		'apple':  3
		'banana': 2
		'pear':   1
	}
	assert att.initial == 'apple'
	assert att.all == words
}

fn test_explicit_generic_call_in_struct_init_still_works() {
	words := ['x', 'y', 'x']
	att := Attribute{
		counts: element_counts[string](words)
	}
	assert att.counts == {
		'x': 2
		'y': 1
	}
}

fn test_generic_method_call_in_struct_init() {
	bag := Bag[string]{
		items: ['a', 'b', 'a']
	}
	att := Attribute{
		counts: bag.counts()
	}
	assert att.counts == {
		'a': 2
		'b': 1
	}
}

fn test_generic_struct_return_in_struct_init() {
	numbers := [3, 1, 2]
	holder := Holder[int]{
		counts: element_counts(numbers)
		box:    boxed(numbers)
	}
	assert holder.counts == {
		3: 1
		1: 1
		2: 1
	}
	assert holder.box.items == numbers
}

fn test_struct_init_inside_generic_fn() {
	holder := make_holder(['p', 'q', 'p'])
	assert holder.counts == {
		'p': 2
		'q': 1
	}
	assert holder.box.items == ['p', 'q', 'p']
}
