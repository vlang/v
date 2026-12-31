struct Point {
	x int
	y int
}

fn next(mut calls []string) string {
	calls << 'next'
	return 'call ${calls.len}'
}

fn check_answer(x int) {
	assert x == 42
}

fn test_call_operand() {
	mut calls := []string{}
	assert next(mut calls) == 'call 2', 'calls: ${calls}'
}

fn test_struct_operands() {
	assert Point{1, 2} == Point{1, 3}
}

fn test_string_order() {
	assert 'abc' > 'xyz'
}

fn test_array_operands() {
	values := [3]
	assert values == [1, 2]
}

fn test_message_without_values() {
	ok := false
	assert ok, 'ok is false'
}

fn test_assert_in_helper() {
	check_answer(1)
}

struct Box {
mut:
	n int
	s string
}

fn bump(mut b Box) int {
	b.n++
	return b.n
}

fn grow(mut b Box) string {
	b.s += 'b'
	return b.s
}

fn test_int_operands() {
	mut b := Box{}
	assert b.n == bump(mut b)
}

fn test_string_operands() {
	mut b := Box{
		s: 'a'
	}
	assert b.s == grow(mut b)
}

fn test_f32() {
	p := f32(1.2)
	assert p + 1 == 1.3
}

fn start(mut calls []int) int {
	calls[0]++
	return 1
}

fn test_slice_equal() {
	mut calls := [0]
	value := 'This is an example string'
	assert value[start(mut calls)..4] == 'abcdef', 'calls: ${calls[0]}'
}

fn test_slice_equal_reversed() {
	value := 'This is an example string'
	assert 'abcdef' == (value[1..4])
}

fn test_slice_unequal() {
	value := 'This is an example string'
	assert value[1..4] != 'his'
}

fn test_slice_unequal_reversed() {
	value := 'This is an example string'
	assert 'his' != value[1..4]
}
