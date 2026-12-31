// An array initialiser with `len:` is lowered to a loop that fills the elements, and the
// `index` of an `init:` expression is the counter of that loop. A function may have a local
// named `index` of its own: the lowering declares nothing by that name, so the statements
// after the initialiser read the local with its own type.

fn stores_after_a_default_fill(n int) []u64 {
	mut index := []u64{len: n}
	values := []string{len: n}
	for i in 0 .. n {
		if i < values.len {
			index[i] = u64(i + 1) << 40
		}
	}
	return index
}

fn stores_after_an_init_expression(n int) []u64 {
	mut index := []u64{len: n}
	values := []string{len: n, init: 'x'}
	for i in 0 .. n {
		if i < values.len {
			index[i] = u64(i + 1) << 40
		}
	}
	return index
}

// The last element is stored first: a store of the width of an `int` into an element of one
// byte would clear the three elements after it.
fn bytes_after_an_init_expression(n int) []u8 {
	mut index := []u8{len: n}
	values := []int{len: n, init: 5}
	for i := n - 1; i >= 0; i-- {
		if i < values.len {
			index[i] = u8(i + 1)
		}
	}
	return index
}

fn text_after_a_default_fill() string {
	index := 'a local named index'
	values := []string{len: 2}
	return '${index} ${values.len}'
}

fn stores_inside_a_block(n int) []u64 {
	mut index := []u64{len: n}
	if index.len == n {
		values := []string{len: n}
		index[0] = u64(values.len) << 40
	}
	index[1] = u64(3) << 40
	return index
}

fn test_a_local_named_index_keeps_its_type_after_an_array_initialiser() {
	wide := [u64(1) << 40, u64(2) << 40, u64(3) << 40]
	assert stores_after_a_default_fill(3) == wide
	assert stores_after_an_init_expression(3) == wide
	assert bytes_after_an_init_expression(4) == [u8(1), 2, 3, 4]
	assert text_after_a_default_fill() == 'a local named index 2'
	assert stores_inside_a_block(2) == [u64(2) << 40, u64(3) << 40]
}

fn test_a_local_named_index_in_a_function_literal_keeps_its_type() {
	f := fn () []u64 {
		mut index := []u64{len: 2}
		values := []int{len: 2, init: index + 5}
		index[0] = u64(values[1]) << 40
		return index
	}
	assert f() == [u64(6) << 40, 0]
}

struct Seen {
mut:
	values []int
}

// A `defer(fn)` in a block runs at the end of the function and reads the function's own
// `index`: an initialiser between the two must not store its counter there.
fn deferred_read_after_an_init_expression(mut seen Seen) int {
	index := 42
	if index > 0 {
		defer(fn) {
			seen.values << index
		}
	}
	values := []int{len: 3, init: 7}
	return values.len
}

fn deferred_read_after_a_default_fill(mut seen Seen) int {
	index := 42
	if index > 0 {
		defer(fn) {
			seen.values << index
		}
	}
	values := []string{len: 3}
	return values.len
}

fn test_a_deferred_read_of_a_local_named_index_sees_the_local() {
	mut seen := Seen{}
	assert deferred_read_after_an_init_expression(mut seen) == 3
	assert deferred_read_after_a_default_fill(mut seen) == 3
	assert seen.values == [42, 42]
}

fn test_index_in_an_init_expression_is_the_number_of_the_element() {
	assert []int{len: 4, init: index * 2} == [0, 2, 4, 6]
	assert []string{len: 3, init: 'item ${index}'} == ['item 0', 'item 1', 'item 2']
	assert [][]int{len: 3, init: []int{len: 2, init: index}} == [[0, 1], [0, 1], [0, 1]]
	assert [][]int{len: 3, init: []int{len: index + 1, init: index}} == [[0], [0, 1], [0, 1, 2]]
	assert []int{len: 3, init: if index % 2 == 0 { index } else { -index }} == [0, -1, 2]
	assert []int{len: 3, init: [10, 20, 30][index]} == [10, 20, 30]
}

// A parameter or a local named `index` of a function literal in an `init:` expression is the
// literal's own variable, not the number of the element.
fn test_a_function_literal_in_an_init_expression_has_its_own_index() {
	assert []int{len: 2, init: fn () int {
		index := u8(3)
		return int(sizeof(index)) + int(index)
	}()} == [4, 4]
	assert []int{len: 2, init: fn (index int) int {
		return index * 10
	}(5)} == [50, 50]
	assert []int{len: 2, init: fn (index u8) int {
		return int(sizeof(index))
	}(5)} == [1, 1]
	fixed := [2]int{init: fn (index u8) int {
		return int(sizeof(index)) + index
	}(5)}
	assert fixed[0] == 6
	assert fixed[1] == 6
}

@[heap]
struct HeapCell {
	v u8
}

// `sizeof(index)` names the variable without an identifier node. In an `init:` expression it
// is the size of the counter, an `int`, whatever local of that name the function has.
fn test_sizeof_index_in_an_init_expression_is_the_size_of_an_int() {
	an_int := int(sizeof(int))
	assert []int{len: 2, init: int(sizeof(index))} == [an_int, an_int]
	fixed := [3]int{init: int(sizeof(index))}
	assert fixed[0] == an_int
	assert fixed[2] == an_int
}

fn test_sizeof_index_beside_a_local_named_index() {
	index := HeapCell{
		v: 7
	}
	assert []int{len: 2, init: int(sizeof(index))} == [int(sizeof(int)), int(sizeof(int))]
	assert index.v == 7
}

fn test_sizeof_index_in_a_fixed_array_beside_a_local_named_index() {
	index := 'a string'
	fixed := [3]int{init: int(sizeof(index))}
	assert fixed[0] == int(sizeof(int))
	assert fixed[2] == int(sizeof(int))
	assert index == 'a string'
}

fn test_array_sizes_from_mutable_loop_variable() {
	mut sizes := [2]
	for mut n in sizes {
		n++
		values := []int{len: n, cap: n}
		assert values.len == 3
		assert values.cap >= 3
	}
}
