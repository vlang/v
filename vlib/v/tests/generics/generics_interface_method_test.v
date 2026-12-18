interface Iter[T] {
mut:
	next() ?T
}

fn (mut it Iter[T]) collect() []T {
	mut data := []T{}
	for {
		val := it.next() or { break }
		data << val
	}
	return data
}

struct ArrayIter[T] {
	data []T
mut:
	index int
}

fn (mut it ArrayIter[T]) next[T]() ?T {
	if it.index >= it.data.len {
		return none
	}
	defer {
		it.index++
	}
	return it.data[it.index]
}

fn test_generics_interface_method() {
	mut iter := Iter[int](ArrayIter[int]{
		data: [1, 2, 3]
	})
	assert iter.collect() == [1, 2, 3]
}

fn (it Iter[T]) skip[T](n int) Iter[T] {
	return SkipIter[T]{
		n: n
	}
}

struct SkipIter[T] {
mut:
	n    int
	iter Iter[T]
}

fn (mut it SkipIter[T]) next[T]() ?T {
	for it.n > 0 {
		it.iter.next()?
		it.n--
	}
	return it.iter.next()
}

fn test_generics_interface_with_multi_generic_structs() {
	mut x := Iter[int](ArrayIter[int]{
		data: [1, 2, 3]
	})
	println(x)

	mut ret := x.next() or { 0 }
	println(ret)
	assert ret == 1

	ret = x.next() or { 0 }
	println(ret)
	assert ret == 2

	ret = x.next() or { 0 }
	println(ret)
	assert ret == 3
}

struct PreincrementArrayIter[T] {
	data []T
mut:
	index int
}

fn (mut i PreincrementArrayIter[T]) next[T]() ?T {
	if i.data.len == 0 {
		return none
	}
	i.index += 1
	return i.data[i.index]
}

fn iter[T](arr []T) Iter[T] {
	return PreincrementArrayIter[T]{
		data:  arr
		index: 0
	}
}

fn test_generics_fn_return_generic_interface() {
	mut x := iter([1, 2, 3])
	println(x)
	y := x.next() or { 0 }
	println(y)
	assert y == 2
}

interface PairIter[T, U] {
mut:
	next() ?(T, U)
}

struct PairArrayIter[T, U] {
	t []T
	u []U
mut:
	index int
}

fn (mut it PairArrayIter[T, U]) next[T, U]() ?(T, U) {
	if it.index >= it.t.len || it.index >= it.u.len {
		return none
	}
	defer {
		it.index++
	}
	return it.t[it.index], it.u[it.index]
}

fn pair_iter[T, U](t []T, u []U) PairIter[T, U] {
	return PairArrayIter[T, U]{
		t: t
		u: u
	}
}

fn test_generics_interface_with_multi_generic_types() {
	mut x := pair_iter[int, string]([1, 2, 3], ['foo', 'bar', 'baz'])
	ret := 0
	a, b := x.next() or { ret, '' }
	println(a)
	println(b)
	assert a == 1
	assert b == 'foo'
}

pub struct Range[T] {
pub:
	from      T
	to        T
	inclusive bool
pub mut:
	step T = T(1)
	i    T
mut:
	started bool
}

pub fn (mut r Range[T]) next[T]() ?T {
	if !r.started {
		r.started = true
		assert r.step > 0
		if r.from > r.to {
			r.step = -r.step
		}
		r.i = r.from
	}
	i := r.i
	next_i := i + r.step
	if r.inclusive {
		if r.step < 0 && i < r.to {
			return none
		}
		if r.step > 0 && i > r.to {
			return none
		}
	} else {
		if r.step < 0 && i <= r.to {
			return none
		}
		if r.step > 0 && i >= r.to {
			return none
		}
	}
	r.i = next_i
	return i
}

pub interface Iterator[T] {
mut:
	next() ?T
}

pub struct Zip[A, B] {
mut:
	a Iterator[A]
	b Iterator[B]
}

pub struct Pair[A, B] {
	a A
	b B
}

pub fn (mut z Zip[A, B]) next[A, B]() ?Pair[A, B] {
	a := z.a.next()?
	b := z.b.next()?
	return Pair[A, B]{a, b}
}

fn test_generic_iterator_fields_accept_concrete_ranges() {
	mut r1 := Range{
		from: 5
		to:   10
	}
	_ := Iterator[int](r1)

	mut r2 := Range{
		from: 10
		to:   5
	}
	_ := Iterator[int](r2)

	_ := Zip[int, int]{}
}
