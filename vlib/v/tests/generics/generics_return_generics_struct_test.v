// test generics function that return generics struct
pub struct Optional[T] {
mut:
	value T
	some  bool
}

pub fn new_some[T](value T) Optional[T] {
	return Optional[T]{
		value: value
		some:  true
	}
}

pub fn some[T](opt Optional[T]) bool {
	return opt.some
}

pub fn get[T](opt Optional[T]) T {
	return opt.value
}

pub fn set[T](mut opt Optional[T], value T) {
	opt.value = value
	opt.some = true
}

fn test_generics_fn_return_generics_struct() {
	mut o := new_some[int](23)
	println(some[int](o))
	assert some[int](o) == true
	set[int](mut o, 42)
	println(get[int](o))
	assert get[int](o) == 42
}

// test generics method that return generics struct
pub struct Foo {
	foo int
}

pub fn (f Foo) new_some[T](value T) Optional[T] {
	return Optional[T]{
		value: value
		some:  true
	}
}

pub fn (f Foo) some[T](opt Optional[T]) bool {
	return opt.some
}

pub fn (f Foo) get[T](opt Optional[T]) T {
	return opt.value
}

pub fn (f Foo) set[T](mut opt Optional[T], value T) {
	opt.value = value
	opt.some = true
}

fn test_generics_method_return_generics_struct() {
	foo := Foo{}
	mut o := foo.new_some[int](23)
	println(foo.some[int](o))
	assert foo.some[int](o) == true
	foo.set[int](mut o, 42)
	println(foo.get[int](o))
	assert foo.get[int](o) == 42
}

// test generic struct str()
pub struct ArrayIterator[T] {
	data []T
mut:
	index int
}

pub fn iter[T](arr []T) ArrayIterator[T] {
	return ArrayIterator[T]{
		data:  arr
		index: 11
	}
}

fn test_generics_with_generics_struct_string() {
	data := ['foo', 'bar']
	it := iter[string](data)
	println(it)
	ret := '${it}'
	assert ret.contains('ArrayIterator[string]{')
	assert ret.contains("data: ['foo', 'bar']")
	assert ret.contains('index: 11')
}

fn test_generics_struct_insts_to_concrete() {
	ai := ArrayIterator[int]{
		data:  [11, 22]
		index: 22
	}
	println(ai)
	ret := '${ai}'
	assert ret.contains('ArrayIterator[int]{')
	assert ret.contains('data: [11, 22]')
	assert ret.contains('index: 22')
}

struct Iterator[T] {
	data []T
}

pub fn (mut i Iterator[T]) next[T]() ?T {
	return i.data[0]
}

pub fn iter_data[T](data []T) Iterator[T] {
	return Iterator[T]{
		data: data
	}
}

fn test_generics_return_generic_struct_from_fn() {
	mut it := iter_data[int]([1, 2, 3])
	println(it.next() or { -1 })
	assert '${it.next()}' == 'Option(1)'
}

struct ListNode[T] {
pub mut:
	val  T
	next &ListNode[T] = unsafe { nil }
}

fn (mut node ListNode[T]) test() &ListNode[T] {
	return node.next
}

fn test_generics_return_generic_struct_field() {
	mut node1 := &ListNode[int]{100, unsafe { nil }}
	mut node2 := &ListNode[int]{200, unsafe { nil }}
	node1.next = node2
	ret := node1.test()
	println(ret)
	assert ret.val == 200
}

struct Node[T] {
mut:
	val  T
	next &Node[T] = unsafe { nil }
}

fn make_node[T](val []T) Node[T] {
	return Node[T]{
		val: val[0]
	}
}

fn test_generics_return_recursive_generics_struct() {
	n1 := make_node([1, 2, 3])
	println(n1.val)
	assert n1.val == 1

	n2 := make_node([1.1, 2.2, 3.3])
	println(n2.val)
	assert n2.val == 1.1

	n3 := make_node([true, false, true])
	println(n3.val)
	assert n3.val == true

	n4 := make_node(['aa', 'bb', 'cc'])
	println(n4.val)
	assert n4.val == 'aa'
}

struct Thing[T] {
	count int
	items []T
}

fn new_thing[T](count int) Thing[T] {
	return Thing[T]{
		count: count
		items: []T{len: count}
	}
}

fn (t &Thing[T]) get(item int) T {
	return t.items[item]
}

fn specific(p int) int {
	thing := new_thing[int](2)
	thing.get(1)
	return p
}

fn generic[T](p T) int {
	thing := new_thing[f32](2)
	thing.get(1)
	return p
}

fn test_generic_struct_return_in_generic_and_plain_callers() {
	r1 := generic(0)
	r2 := specific(0)
	assert r1 == r2
}

struct Abcd[T] {
}

fn iterators_array[T]() []&Abcd[T] {
	return []&Abcd[T]{}
}

fn test_generic_fn_return_array_of_generic_struct() {
	a := iterators_array[f64]()
	println(a)
	assert '${a}' == '[]'
}

fn iterators_chan[T]() chan Abcd[T] {
	return chan Abcd[T]{}
}

fn test_generic_fn_return_chan_of_generic_struct() {
	a := iterators_chan[f64]()
	println(a)
	assert typeof(a).name == 'chan Abcd[f64]'
}

fn iterators_map[T]() map[string]&Abcd[T] {
	return map[string]&Abcd[T]{}
}

fn test_generic_fn_return_map_of_generic_struct() {
	a := iterators_map[f64]()
	println(a)
	assert '${a}' == '{}'
}

struct Issue22250Wrapper[T] {
	value T
}

fn issue_22250_wrap_in_array[T](item Issue22250Wrapper[T]) Issue22250Wrapper[[]T] {
	return Issue22250Wrapper[[]T]{
		value: [item.value]
	}
}

fn test_issue_22250_return_generic_struct_with_array_wrapped_type() {
	wrapped := issue_22250_wrap_in_array[string](Issue22250Wrapper[string]{
		value: 'a'
	})
	assert wrapped.value == ['a']
	assert typeof(wrapped).name == 'Issue22250Wrapper[[]string]'
}

struct ReferenceBuffer[T] {
	data []T
}

fn new_reference_buffer[T](len int) &ReferenceBuffer[T] {
	return &ReferenceBuffer[T]{
		data: []T{len: len}
	}
}

fn test_generics_return_reference_generics_struct() {
	f1 := new_reference_buffer[int](4)
	println(f1)
	assert f1.data == [0, 0, 0, 0]

	f2 := new_reference_buffer[bool](4)
	println(f2)
	assert f2.data == [false, false, false, false]

	f3 := new_reference_buffer[f64](4)
	println(f3)
	assert f3.data == [0.0, 0.0, 0.0, 0.0]
}

pub struct Time[T] {
pub mut:
	start T
	end   T
}

pub struct Transform[T] {
pub mut:
	time   Time[T]
	before []T
	after  []T
}

pub fn (t Transform[T]) clone() Transform[T] {
	return Transform[T]{
		...t
	}
}

pub fn (t Transform[T]) default() Transform[T] {
	return Transform[T]{}
}

fn test_generic_struct_init_with_update_expr() {
	a := Transform[f64]{
		before: [0.0, 0.0]
		after:  [320.0, 240.0]
	}

	b := a.clone()
	println(b)
	assert b.before == a.before
	assert b.after == a.after

	c := a.default()
	println(c)
	assert c.before.len == 0
	assert c.after.len == 0
}
