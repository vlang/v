module main

struct Decoder {}

pub fn decode[T](val string) !T {
	mut decoder := Decoder{}
	mut result := T{}
	decoder.decode_value(mut result)!
	return result
}

fn (mut decoder Decoder) decode_value[T](mut val T) ! {
	$if T.unaliased_typ is $array {
		decoder.decode_array(mut val)!
		return
	} $else $if T is $option {
		val = none
	}
}

fn (mut decoder Decoder) decode_array[T](mut val []T) ! {
	$if T is $option {
		val << none
		val << 1
	} $else {
		val << 1
	}

	mut array_element := T{}
	decoder.decode_value(mut array_element)!
	val << array_element
}

fn test_decode_generic_option_array() {
	assert decode[[]int]('')! == [1, 0]
	x := decode[[]?int]('')!
	assert x[0] == ?int(none)
	assert x[1] == ?int(1)
	assert x[2] == none
}

fn test_unwrap_empty_mut_array() {
	mut arr := []int{}
	mut bbb := unwrap(mut arr)
	bbb << 1
	assert bbb.len == 1
	assert bbb == [1]
}

fn unwrap[T](mut t ?&T) T {
	return t or { panic('unexpected `none`') }
}

fn test_unwrap_nonempty_mut_array() {
	mut arr := [1, 2]
	mut bbb := unwrap(mut arr)
	bbb << 3
	dump(bbb)
	assert bbb == [1, 2, 3]
	assert arr == [1, 2]
}

@[heap]
struct FLQueue[T] {
mut:
	inner [8]?T
}

fn (mut f FLQueue[T]) put[T](element T) {
	for index, item in f.inner {
		if item == none {
			f.inner[index] = element
			return
		}
	}
	panic('put: No free slot')
}

fn (mut f FLQueue[T]) get[T]() ?T {
	for item in f.inner {
		if item != none {
			return item
		}
	}
	return none
}

@[heap]
struct Thread {
	stack [1024]u8
}

fn test_generic_queue_with_optional_elements() {
	mut q := FLQueue[Thread]{}
	t := Thread{}
	q.put(t)
	p := q.get()
	println(p)
}
