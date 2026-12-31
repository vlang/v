struct Slice {
	pointer &u8 = unsafe { nil }
	len     int
}

pub fn decode_slice[T]() !T {
	return T{}
}

@[manualfree]
pub fn decode[T]() ! {
	dump(decode_slice[T]()!)
}

fn test_main() {
	decode[Slice]()!
	decode[[3]int]()!
}

@[heap]
struct DumpHeapGenericLink {
	name string
	next &DumpHeapGenericLink = unsafe { nil }
}

type DumpHeapGenericNode = string | map[string]DumpHeapGenericNode

fn dump_heap_generic_decode_struct[T](mut t T, values map[string]DumpHeapGenericNode) {
	$for f in T.fields {
		val := values[f.name] or { return }
		$if f is string {
			if val is string {
				t.$(f.name) = val
			}
		} $else $if f is $pointer {
			if f.is_struct && val is map[string]DumpHeapGenericNode {
				mut elem := dump_heap_generic_deref_element(&t.$(f.name))
				dump_heap_generic_decode_struct(mut elem, val)
				t.$(f.name) = &elem
			}
		}
	}
}

fn dump_heap_generic_deref_element[T](a &T) T {
	return T{}
}

fn test_dump_does_not_corrupt_heap_generic_linked_list() {
	n3 := {
		'name': DumpHeapGenericNode('3')
	}
	n2 := {
		'name': DumpHeapGenericNode('2')
		'next': n3
	}
	n1 := {
		'name': DumpHeapGenericNode('1')
		'next': n2
	}
	mut link := DumpHeapGenericLink{}
	dump_heap_generic_decode_struct[DumpHeapGenericLink](mut link, n1)
	dump(link)
	assert link.name == '1'
	assert link.next.name == '2'
	assert link.next.next.name == '3'
	assert link.next.next.next == unsafe { nil }
}

union Convertor[T] {
	value T
	bytes [8]u8
}

fn test_conversion_works() {
	a := Convertor[i64]{
		value: 21474837714
	}
	$if little_endian {
		assert unsafe { a.bytes } == [u8(210), 4, 0, 0, 5, 0, 0, 0]!
	}
}

fn test_dumping_of_a_generic_union_value() {
	dump(Convertor[u8]{
		bytes: [u8(210), 4, 0, 0, 5, 0, 0, 0]!
	})
	dump(Convertor[i16]{
		bytes: [u8(210), 4, 0, 0, 5, 0, 0, 0]!
	})
	dump(Convertor[int]{
		bytes: [u8(210), 4, 0, 0, 5, 0, 0, 0]!
	})
	dump(Convertor[i64]{
		bytes: [u8(210), 4, 0, 0, 5, 0, 0, 0]!
	})
}

fn dump_arg_type_name[T](_ T) string {
	return T.name
}

fn dump_arg_type_name_of_mut_param(mut n []int) string {
	return dump_arg_type_name(dump(n))
}

// A `mut` variable is stored behind a pointer; `dump` of it has the type of its value.
fn test_dump_of_a_mut_variable_as_generic_argument() {
	mut n := 1
	mut list := [1, 2]
	mut p := &Slice{}
	f := fn [mut n, mut list, mut p] () {
		n++
		assert dump_arg_type_name(dump(n)) == 'int'
		assert dump_arg_type_name(dump(dump(n))) == 'int'
		assert dump_arg_type_name([dump(n)]) == '[]int'
		assert dump_arg_type_name({
			'n': dump(n)
		}) == 'map[string]int'
		assert dump(dump(n)) == 2
		assert dump_arg_type_name(dump(list)) == '[]int'
		assert dump_arg_type_name(dump(p)) == '&Slice'
	}
	f()
	assert dump_arg_type_name_of_mut_param(mut list) == '[]int'
	for mut x in list {
		x++
		assert dump_arg_type_name(dump(x)) == 'int'
		assert dump_arg_type_name(dump(dump(x))) == 'int'
	}
	assert list == [2, 3]
}

fn len_of_reference(s &Slice) int {
	return s.len
}

// `dump` of a `for mut` variable is still accepted where a reference is expected.
fn test_dump_of_a_mut_variable_as_reference() {
	mut slices := [Slice{
		len: 2
	}]
	for mut s in slices {
		mut references := []&Slice{}
		references << dump(s)
		assert references[0].len == 2
		assert len_of_reference(dump(s)) == 2
	}
}
