module main

fn decode_primitive[T]() !T {
	$if T is int {
		return T(1)
	} $else $if T is u8 {
		return T(10)
	} $else $if T is u16 {
		return T(100)
	}
	return error('decode_primitive: not found')
}

fn decode_array[T](_ []T) ![]T {
	mut arr := []T{}
	arr << decode_primitive[T]()!
	return arr
}

fn decode[T]() !T {
	$if T is $array {
		a := decode_array(T{})!
		return a
	}
	return error('decode: not found')
}

fn test_generic_decode_array_result() {
	assert decode[[]int]()! == [1]
	assert decode[[]u8]()! == [u8(10)]
	assert decode[[]u16]()! == [u16(100)]
}

struct Decoder {}

// decode_array_fields walks a struct with generic array fields.
pub fn decode_array_fields[T](val string) !T {
	mut decoder := Decoder{}
	mut result := T{}
	decoder.decode_value(mut result)!
	return result
}

fn (mut decoder Decoder) decode_value[T](mut val T) ! {
	$if T.unaliased_typ is $array {
		decoder.decode_array(mut val)!
		return
	} $else $if T.unaliased_typ is $struct {
		$for field in T.fields {
			decoder.decode_value(mut val.$(field.name))!
		}
	}
}

fn (mut decoder Decoder) decode_array[T](mut val []T) ! {}

struct Foo {
	int  []int
	oint []?int
}

fn test_generic_decode_struct_array_fields() {
	decode_array_fields[Foo]('')!
}

struct Test {
}

fn (mut t Test) decode_array[X](x []X) []X {
	println('second: x.typename = ${typeof(x).name}')
	return x
}

fn (mut t Test) decode[T]() T {
	return t.decode_array(T{})
}

fn test_generic_method_decode_array_return() {
	mut x := Test{}
	x.decode[[]u8]()
	x.decode[[]int]()
}

fn example1[T](data []T) [][]T {
	return [data]
}

fn example2[T](data [][]T) [][][]T {
	return [data]
}

fn example3[T](data [][][]T) [][][][]T {
	return [data]
}

fn test_generic_return_multi_array() {
	d1 := [1, 2, 3]
	d2 := example1(d1)
	assert d2 == [[1, 2, 3]]

	d11 := [[1, 2, 3]]
	d22 := example2(d11)
	assert d22 == [[[1, 2, 3]]]

	d111 := [[[1, 2, 3]]]
	d222 := example3(d111)
	assert d222 == [[[[1, 2, 3]]]]
}
