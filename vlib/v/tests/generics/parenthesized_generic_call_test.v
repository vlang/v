import v.tests.generics.paren_callee_tables

struct ParenGenericHolder[T] {
	value T
}

fn (h ParenGenericHolder[T]) names[U](_ U) string {
	return '${T.name},${U.name}'
}

fn (h ParenGenericHolder[T]) echo[U](u U) U {
	return u
}

fn paren_generic_kind[T]() string {
	return T.name
}

fn paren_generic_id[T](value T) T {
	return value
}

struct ParenGenericPlain {
	value int
}

fn (p ParenGenericPlain) echo(u int) int {
	return u
}

fn paren_generic_plain_add(a int, b int) int {
	return a + b
}

fn test_parenthesized_generic_method_call() {
	h := ParenGenericHolder[bool]{true}
	assert (h.names[int])(1) == 'bool,int'
	assert (h.echo[string])('x') == 'x'
	bound := h.names[int]
	assert bound(2) == 'bool,int'
}

fn test_parenthesized_generic_function_call() {
	assert (paren_generic_kind[int])() == 'int'
	assert (paren_generic_kind[string])() == 'string'
	assert (paren_generic_id[int])(3) == 3
}

fn test_parenthesized_non_generic_calls_still_work() {
	p := ParenGenericPlain{1}
	assert (p.echo)(4) == 4
	assert paren_generic_plain_add(2, 3) == 5
}

const paren_index_second = 1
const paren_index_table = [paren_index_inc, paren_index_dec]
const paren_index_fixed_table = [paren_index_inc, paren_index_dec]!

struct ParenIndexSelection {
	index int
	fns   []fn (int) int
	fixed [2]fn (int) int = [paren_index_inc, paren_index_dec]!
}

enum ParenIndexKey {
	inc
	dec
}

fn paren_index_inc(x int) int {
	return x + 1
}

fn paren_index_dec(x int) int {
	return x - 1
}

fn paren_generic_pair[A, B](a A, b B) string {
	return '${A.name}:${a},${B.name}:${b}'
}

fn paren_generic_nested[T](value T) string {
	return (paren_generic_id[T])(value).str() + (paren_generic_kind[[]T{}])() +
		(paren_generic_pair[T, int])(value, 1)
}

fn paren_generic_result[T](value T, fail bool) !T {
	if fail {
		return error('failed')
	}
	return value
}

fn paren_generic_option[T](value T, fail bool) ?T {
	if fail {
		return none
	}
	return value
}

fn paren_generic_propagate_result(fail bool) !int {
	return (paren_generic_result[int])(3, fail)! + 1
}

fn paren_generic_propagate_option(fail bool) ?int {
	return (paren_generic_option[int])(3, fail)? + 1
}

fn paren_index_push(mut values []int, value int) int {
	values << value
	return value
}

fn paren_deferred_calls(mut values []int) {
	defer {
		(paren_generic_id[int])(paren_index_push(mut values, (paren_index_table[paren_index_second])(5)))
	}
	defer {
		values << (paren_generic_id[int])(7)
	}
	values << 1
}

fn test_parenthesized_generic_type_arguments() {
	assert (paren_generic_pair[int, string])(1, 'x') == 'int:1,string:x'
	assert (paren_generic_kind[ParenGenericPlain])() == 'ParenGenericPlain'
	assert (paren_generic_kind[ParenGenericHolder[int]])() == 'ParenGenericHolder[int]'
	assert (paren_generic_kind[[]int{}])() == '[]int'
	assert (paren_generic_kind[[3]int{}])() == '[3]int'
	assert (paren_generic_kind[map[string]int{}])() == 'map[string]int'
	assert (paren_generic_kind[&ParenGenericPlain])() == '&ParenGenericPlain'
	assert (paren_generic_kind[fn(int) int])() == paren_generic_kind[fn (int) int]()
	assert paren_generic_nested[u8](2) == '2[]u8u8:2,int:1'
	assert (paren_generic_nested[string])('a') == 'a[]stringstring:a,int:1'
}

fn test_parenthesized_imported_generic_call() {
	assert (paren_callee_tables.kind[int])() == 'int'
	assert (paren_callee_tables.kind[paren_callee_tables.Box[int]])() == paren_callee_tables.kind[paren_callee_tables.Box[int]]()
	assert (paren_callee_tables.pair[int, string])(1, 'x') == 'int:1,string:x'
}

fn test_parenthesized_generic_call_result_handling() {
	assert (paren_generic_result[int])(3, false)! == 3
	assert (paren_generic_result[int])(3, true) or { 9 } == 9
	assert (paren_generic_option[int])(3, true) or { 9 } == 9
	assert paren_generic_propagate_result(false)! == 4
	assert paren_generic_propagate_result(true) or { 9 } == 9
	assert paren_generic_propagate_option(false)? == 4
	assert paren_generic_propagate_option(true) or { 9 } == 9
}

fn test_parenthesized_callees_in_spawn_and_defer() {
	generic_thread := spawn (paren_generic_id[int])(41)
	generic_value := generic_thread.wait()
	assert generic_value == 41
	table_thread := spawn (paren_index_table[paren_index_second])(41)
	table_value := table_thread.wait()
	assert table_value == 40
	imported_thread := spawn (paren_callee_tables.ops[1])(41)
	imported_value := imported_thread.wait()
	assert imported_value == 40
	mut values := []int{}
	paren_deferred_calls(mut values)
	assert values == [1, 7, 4]
}

fn test_parenthesized_imported_const_table_index() {
	i := 0
	selection := ParenIndexSelection{
		index: 1
	}
	assert (paren_callee_tables.ops[1])(5) == 4
	assert (paren_callee_tables.ops[i])(5) == 6
	assert (paren_callee_tables.ops[paren_callee_tables.second])(5) == 4
	assert (paren_callee_tables.ops[paren_index_second])(5) == 4
	assert (paren_callee_tables.ops[selection.index])(5) == 4
	assert paren_callee_tables.call_global_op(5) == 4
}

fn test_parenthesized_const_table_index() {
	i := 0
	selection := ParenIndexSelection{
		index: 1
	}
	assert (paren_index_table[1])(5) == 4
	assert (paren_index_table[i])(5) == 6
	assert (paren_index_table[paren_index_second])(5) == 4
	assert (paren_index_table[selection.index])(5) == 4
	assert (paren_index_fixed_table[1])(5) == 4
	assert (paren_index_fixed_table[paren_index_second])(5) == 4
	assert (paren_index_fixed_table[selection.index])(5) == 4
}

fn test_parenthesized_local_and_field_index() {
	fns := [paren_index_inc, paren_index_dec]
	fixed := [paren_index_inc, paren_index_dec]!
	selection := ParenIndexSelection{
		index: 1
		fns:   fns
	}
	assert (fns[0])(5) == 6
	assert (fns[paren_index_second])(5) == 4
	assert (fixed[paren_index_second])(5) == 4
	assert (selection.fns[selection.index])(5) == 4
	assert (selection.fns[paren_index_second])(5) == 4
	assert (selection.fixed[paren_index_second])(5) == 4
}

fn test_parenthesized_map_index() {
	by_name := {
		'inc': paren_index_inc
	}
	by_key := {
		ParenIndexKey.inc: paren_index_inc
		ParenIndexKey.dec: paren_index_dec
	}
	assert (by_name['inc'])(5) == 6
	assert (by_name['inc'] or { paren_index_dec })(5) == 6
	assert (by_name['none'] or { paren_index_dec })(5) == 4
	assert (by_key[ParenIndexKey.dec])(5) == 4
	assert (by_key[.dec])(5) == 4
}

fn test_parenthesized_translated_constant_index() {
	assert (paren_callee_tables.ops[paren_callee_tables.LAST_OP])(5) == 4
	assert (paren_index_table[paren_callee_tables.LAST_OP])(5) == 4
	assert (paren_index_table[paren_callee_tables.LastOp])(5) == 4
	assert paren_callee_tables.call_last_ops(5) == [4, 4]
}

// usize names a deprecated type but is not reserved.
const usize = 1

fn test_parenthesized_index_with_values_that_resemble_types() {
	x := 1
	by_type := {
		typeof(x).typ: paren_index_dec
	}
	by_fixed := {
		[0, 0]!: paren_index_dec
	}
	assert (by_type[typeof(x).typ])(5) == 4
	assert (paren_index_by_type[typeof(x).typ])(5) == 4
	assert (by_fixed[[2]int{}])(5) == 4
	assert (by_fixed[[2]int{init: 0}])(5) == 4
	assert (paren_callee_tables.by_fixed_array[[2]int{init: index + 1}])(5) == 4
	assert (paren_index_table[usize])(5) == 4
}

const paren_index_by_type = {
	typeof[int]().typ: paren_index_dec
}
