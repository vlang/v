import math.bits

struct Tester {
	b bool
	i int
}

enum Color {
	red
	green
	blue
}

fn test_array_equality() {
	strs := ['a', 'b', 'c']
	assert strs == ['a', 'b', 'c']
	assert strs != ['a', 'c', 'b']
	assert strs != ['b', 'c', 'a']
	assert strs != ['b', 'a', 'c']
	assert strs != ['c', 'b', 'a']
	assert strs != ['c', 'a', 'b']
	bools := [true, true, false]
	assert bools == [true, true, false]
	assert bools != [true, false, false]
	assert bools != [false, true, true]
	assert bools != [false, false, true]
	assert bools != [false, false, false]
	assert bools != [false, true, false]
	ints := [1, 2, 3]
	assert ints == [1, 2, 3]
	assert ints != [1, 3, 2]
	assert ints != [2, 3, 1]
	assert ints != [2, 1, 3]
	assert ints != [3, 2, 1]
	assert ints != [3, 1, 2]
	a := Tester{true, 100}
	b := Tester{false, 200}
	testers := [a, b]
	assert testers == [a, b]
	assert testers != [a, a]
	assert testers != [b, b]
	assert testers != [b, a]
	colors := [Color.red, Color.green, Color.blue]
	assert colors == [Color.red, Color.green, Color.blue]
	assert colors != [Color.red, Color.blue, Color.green]
	assert colors != [Color.green, Color.blue, Color.red]
	assert colors != [Color.green, Color.red, Color.blue]
	assert colors != [Color.blue, Color.green, Color.red]
	assert colors != [Color.blue, Color.red, Color.green]
}

fn test_nested_array_equality() {
	a1 := [[1]]
	assert a1 == [[1]]
	assert a1 != [[2]]
	a2 := [[[[1]]]]
	assert a2 == [[[[1]]]]
	assert a2 != [[[[2]]]]
	a3 := [[[1, 2, 3]]]
	assert a3 == [[[1, 2, 3]]]
	assert a3 != [[[1, 0, 3]]]
	a4 := [[1.1], [2.2]]
	assert a4 == [[1.1], [2.2]]
	assert a4 != [[2.1], [3.2]]
	a5 := [[[[1, 2], [2, 3], [3, 4]]]]
	assert a5 == [[[[1, 2], [2, 3], [3, 4]]]]
	assert a5 != [[[[2, 2], [2, 4], [3, 4]]]]
	a6 := [[['aa', 'bb'], ['cc', 'dd']]]
	assert a6 == [[['aa', 'bb'], ['cc', 'dd']]]
	assert a6 != [[['a', 'b'], ['cc', 'dd']]]
	a7 := [[[true], [false]]]
	assert a7 == [[[true], [false]]]
	assert a7 != [[[false], [true]]]
	a8 := [[[[`a`, `b`], [`c`, `d`]]]]
	assert a8 == [[[[`a`, `b`], [`c`, `d`]]]]
	assert a8 != [[[[`c`, `a`], [`e`, `d`]]]]
	a9 := [[[u16(22), 11]]]
	assert a9 == [[[u16(22), 11]]]
	assert a9 != [[[u16(20), 10]]]
}

type Literal = string

type Literals = []Literal

fn (l1 Literal) concat(l2 Literal) Literals {
	return Literals([l1, l2])
}

fn test_array_of_alias_equality() {
	mut literals := Literals([]Literal{})
	literals = Literal('hello').concat(Literal('World'))
	println(literals)
	assert literals == Literals([Literal('hello'), Literal('World')])
}

fn test_float_array_equality_uses_element_values() {
	negative_f32 := [bits.f32_from_bits(0x80000000), f32(1)]
	positive_f32 := [f32(0), f32(1)]
	assert negative_f32 == positive_f32

	negative_f64 := [bits.f64_from_bits(0x8000000000000000), 1.0]
	positive_f64 := [0.0, 1.0]
	assert negative_f64 == positive_f64
	assert negative_f64.equals(positive_f64)
	assert negative_f64 != [0.0, 2.0]
	assert negative_f64 != [0.0]
	assert [negative_f64] == [positive_f64]

	nan := bits.f64_from_bits(0x7ff8000000000001)
	unordered := [nan]
	assert unordered != unordered.clone()
}

struct EqualityBox[T] {
	values []T
}

fn (box &EqualityBox[T]) to_array() []T {
	return box.values.clone()
}

fn test_float_array_equality_slices_of_generic_method_results() {
	box := EqualityBox[f64]{ values: [bits.f64_from_bits(0x8000000000000000), 1.0, 2.0] }
	other := EqualityBox[f64]{ values: [0.0, 1.0, 2.0] }
	assert box.to_array()[0..2] == [0.0, 1.0]
	assert [1.0, 2.0] == box.to_array()[1..3]
	assert box.to_array()[0..2] == other.to_array()[0..2]
}

fn same_bytes(mut a []u8, mut b []u8) bool {
	return a == b
}

fn different_bytes(mut a []u8, mut b []u8) bool {
	return a != b
}

fn same_ints_against_value(a []int, mut b []int) bool {
	return a == b
}

fn same_strings(mut a []string, mut b []string) bool {
	return a == b
}

fn same_nested(mut a [][]int, mut b [][]int) bool {
	return a == b
}

fn test_mut_array_parameter_equality_compares_elements() {
	mut empty1 := []u8{}
	mut empty2 := []u8{}
	assert same_bytes(mut empty1, mut empty2)
	assert !different_bytes(mut empty1, mut empty2)

	mut bytes1 := [u8(1), 2, 3]
	mut bytes2 := [u8(1), 2, 3]
	mut bytes3 := [u8(1), 2, 4]
	assert same_bytes(mut bytes1, mut bytes2)
	assert !same_bytes(mut bytes1, mut bytes3)
	assert different_bytes(mut bytes1, mut bytes3)

	mut ints := [1, 2, 3]
	assert same_ints_against_value([1, 2, 3], mut ints)
	assert !same_ints_against_value([1, 2], mut ints)

	mut words1 := ['a', 'b']
	mut words2 := ['a', 'b']
	mut words3 := ['a', 'c']
	assert same_strings(mut words1, mut words2)
	assert !same_strings(mut words1, mut words3)

	mut nested1 := [[1, 2], [3]]
	mut nested2 := [[1, 2], [3]]
	mut nested3 := [[1, 2], [4]]
	assert same_nested(mut nested1, mut nested2)
	assert !same_nested(mut nested1, mut nested3)
}

fn test_array_address_operands_still_compare_addresses() {
	mut a := [1]
	mut b := [1]
	assert &a != &b
	assert &a == &a
}

// Preserve the operand parentheses that exercise C generation.
// vfmt off
fn same_parenthesized_arrays(mut a []int, mut b []int) bool {
	return (a) == (b) && !((a) != (b))
}

fn same_parenthesized_pointers(a &[]int, b &[]int) bool {
	return (a) == (b)
}
// vfmt on

fn test_parentheses_preserve_array_parameter_equality() {
	mut a := [1]
	mut b := [1]
	assert same_parenthesized_arrays(mut a, mut b)
	assert !same_parenthesized_pointers(&a, &b)
	assert same_parenthesized_pointers(&a, &a)
	b[0] = 2
	assert !same_parenthesized_arrays(mut a, mut b)
}
