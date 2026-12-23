struct Doubler {
mut:
	val   int
	until int
}

fn (mut it Doubler) next() ?int {
	v := it.val
	if v > it.until {
		return none
	}
	it.val *= 2
	return v
}

fn doubler(start int, until int) Doubler {
	return Doubler{start, until}
}

fn test_for_in_iterator() {
	mut d := doubler(5, 30)
	mut vals := []int{}
	for val in d {
		vals << val
	}
	assert vals == [5, 10, 20]
}

fn test_for_in_empty_iterator() {
	mut d := doubler(5, 2)
	mut vals := []int{}
	for val in d {
		vals << val
	}
	assert vals == []
}

fn test_for_in_iterator_with_tmp_expr() {
	mut vals := []int{}
	for val in doubler(2, 64) {
		vals << val
	}
	assert vals == [2, 4, 8, 16, 32, 64]
}

struct Split[T] {
	arr  []T
	pred fn (T) bool @[required]
mut:
	idx int
}

fn (mut iter Split[T]) next() ?[]T {
	start := iter.idx
	for iter.idx < iter.arr.len {
		if iter.pred(iter.arr[iter.idx]) {
			iter.idx++
			return iter.arr[start..iter.idx]
		}
		iter.idx++
	}
	return none
}

fn split[T](arr []T, pred fn (T) bool) Split[T] {
	return Split[T]{arr, pred, 0}
}

fn test_generic_iterator_returning_slices() {
	items := [0, 1, 2, 3, 4, 5, 6, 7, 8]
	mut iter := split[int](items, fn (item int) bool {
		return item % 3 == 0
	})
	iter.next() or {}
	mut ret_list := [][]int{}
	for item in iter {
		dump(item)
		ret_list << item
	}
	println(ret_list)
	assert ret_list.len == 2
	assert ret_list[0] == [1, 2, 3]
	assert ret_list[1] == [4, 5, 6]
}

pub struct Item[V] {
pub:
	value V
}

pub struct Iter[V] {
	arr []V
mut:
	ix int
}

pub fn (mut iter Iter[V]) next() ?Item[V] {
	if iter.ix >= iter.arr.len {
		return none
	}

	val := iter.arr[iter.ix]
	iter.ix += 1
	return Item[V]{val}
}

fn iterator[V](arr []V) Iter[V] {
	return Iter[V]{arr, 0}
}

fn test_generic_iterator_returning_wrapped_items() {
	mut ret := []int{}
	mut x := iterator[int]([1, 2, 3, 4, 5])
	for item in x {
		println(item.value)
		ret << item.value
	}
	println(ret)
	assert ret == [1, 2, 3, 4, 5]
}

struct MyGenericArray[T] {
	arr []T
mut:
	idx int
}

fn (mut self MyGenericArray[T]) next() ?T {
	if self.arr.len <= self.idx {
		return none
	} else {
		defer {
			self.idx++
		}
		return self.arr[self.idx]
	}
}

fn test_generic_iterator_with_deferred_increment() {
	mut a := MyGenericArray{[4, 5, 6], 1}
	mut ret := []int{}
	for i in a {
		println(i)
		ret << i
	}
	assert ret.len == 2
	assert ret[0] == 5
	assert ret[1] == 6
}

const packets = {
	0: &Packet{
		pid: 2
	}
	1: &Packet{
		pid: 1
	}
}

struct Packet {
	pid        int
	handle     fn () string = unsafe { nil }
	restricted bool
}

struct Reader {
	foo int
	bar string
mut:
	index int
}

fn (mut p Reader) next() ?&Packet {
	if p.index + 1 > packets.len {
		return none
	}
	if p.index !in packets {
		return none
	}

	p.index++
	return unsafe { packets[p.index - 1] }
}

fn test_for_in_mut_iterator_val() {
	r := Reader{}
	mut rets := []string{}

	for mut packet in r {
		println(packet.pid)
		rets << '${packet.pid}'
	}

	println(rets)
	assert rets.len == 2
	assert rets[0] == '2'
	assert rets[1] == '1'
}

struct Struct {
mut:
	array [][]int
}

fn (s Struct) rows() StructsRowIterator {
	return StructsRowIterator{
		array:    s.array
		position: 0
	}
}

struct StructsRowIterator {
	Struct
mut:
	position int
}

fn (mut s StructsRowIterator) next() ?[]int {
	if s.position >= s.array.len {
		return none
	}
	defer {
		s.position++
	}
	return s.array[s.position]
}

fn test_for_in_mut_struct_val() {
	mut s := Struct{
		array: [[1, 2, 3], [4, 5, 6]]
	}
	println(s)
	mut si := s.rows()
	println(si)

	mut rets := []string{}
	for mut row in si {
		println(row)
		rets << '${row}'
	}
	assert rets.len == 2
	assert rets[0] == '[1, 2, 3]'
	assert rets[1] == '[4, 5, 6]'
}
