pub struct Vec[T] {
mut:
	data &T
	cap  int
	len  int
}

pub struct Iter[T] {
mut:
	v   &Vec[T]
	pos int
}

// with_cap allocates a zeroed backing buffer for cap values of T.
pub fn with_cap[T](cap int) Vec[T] {
	new_data := unsafe { &T(malloc(cap * int(sizeof(T)))) }
	unsafe { vmemset(new_data, 0, cap * int(sizeof(T))) }

	return Vec[T]{
		data: new_data
		cap:  cap
		len:  0
	}
}

pub fn (ar &Vec[T]) iter() Iter[T] {
	return Iter[T]{
		v: unsafe { ar }
	}
}

pub fn (mut iter Iter[T]) next() ?&T {
	if iter.pos >= iter.v.len {
		return none
	}
	res := unsafe { &iter.v.data[iter.pos] }
	iter.pos++
	return res
}

pub fn (mut ar Vec[T]) push(elm T) {
	unsafe {
		ar.data[ar.len - 1] = elm
	}
}

struct Product {
	price f64
}

fn test_generic_with_pointer_index() {
	vec1 := with_cap[Product](5)
	println(vec1)
	assert vec1.len == 0
	assert vec1.cap == 5

	vec2 := with_cap[int](5)
	println(vec2)
	assert vec2.len == 0
	assert vec2.cap == 5
}

struct Number[T] {
	value T
}

fn f[T](numbers &Number[T], idx int) T {
	return unsafe { numbers[idx].value }
}

fn test_indexing_a_pointer_to_generic_instances() {
	numbers := [10]Number[int]{init: Number[int]{
		value: index * 10
	}}
	assert f(&numbers[0], 3) == 30
	assert f(&numbers[0], 9) == 90
}

fn assert_generic_pointer_value[T](t T) {
	println(t)
	dump(t)
	assert *t == 'lalala'
}

fn test_generic_pointer_indirect() {
	la := 'lalala'
	assert_generic_pointer_value(&la)
}

fn foo[T](v &T) string {
	return typeof(v).name
}

fn test_generic_reference_indirection_level() {
	i := i8(0)
	ip := &i
	ipp := &ip
	assert foo(ip) == '&i8'
	assert foo(ipp) == '&&i8'
}
