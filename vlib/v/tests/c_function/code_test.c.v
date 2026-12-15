module main

import some_module as sm

#include "@VMODROOT/code.c"
#include "@VMODROOT/array.c"
#include "@VMODROOT/nested_callback.c"
#include "@VMODROOT/struct_return_field.h"

@[keep_args_alive]
fn C.foo(arg [1]int)

fn test_c_fixed_array_argument() {
	C.foo([1]!)
}

enum Flag_bits {
	aaa = 0
	bbb = 1
	ccc = 2
}

pub type Array_t = C.array_t

@[typedef]
struct C.array_t {
pub mut:
	array_ptr  &&char
	array_len  int
	string_len int
}

pub type Struct_array = C.struct_array

@[typedef]
struct C.struct_array {
pub mut:
	arr [4]Array_t
	enu [2]Flag_bits
}

fn C.get_string_array() &&char

@[inline]
pub fn get_string_array() &&char {
	return C.get_string_array()
}

fn C.get_struct_array() Struct_array

@[inline]
pub fn get_struct_array() Struct_array {
	return C.get_struct_array()
}

fn C.array_string_free(&Array_t)

@[keep_args_alive]
fn C.set_struct_array(&Struct_array)

@[inline]
pub fn set_struct_array(param &Struct_array) {
	C.set_struct_array(param)
}

fn test_c_struct_array_pointer_argument() {
	struct_array := get_struct_array()

	set_struct_array(&Struct_array{})
	set_struct_array(&struct_array)

	C.array_string_free(&struct_array.arr[0])
}

// A C callback whose own parameter is a multi-parameter callback, see issue #28935.
fn C.v_nested_call_outer(outer fn (int, fn (int, int) int, voidptr) int, inner fn (int, int) int) int

fn nested_add(a int, b int) int {
	return a + b
}

fn nested_mul(a int, b int) int {
	return a * b
}

fn nested_outer(x int, cb fn (int, int) int, p voidptr) int {
	extra := if p == unsafe { nil } { 0 } else { 1000 }
	return cb(x, 10) + extra
}

fn test_c_callback_with_nested_callback_param() {
	assert C.v_nested_call_outer(nested_outer, nested_add) == 13
	assert C.v_nested_call_outer(nested_outer, nested_mul) == 30
}

@[typedef]
struct C.VCallPoint {
	row    u32
	column u32
}

fn C.v_call_point(x int) C.VCallPoint
fn C.v_call_point_from_point(p C.VCallPoint) C.VCallPoint
fn C.VCallPointFactory(x int) C.VCallPoint
fn C.v_call_point_pointer(x int) &C.VCallPoint

fn test_c_call_returned_struct_field() {
	assert C.v_call_point(5).row == 5
	assert int(C.v_call_point(5).row) + 1 == 6
	assert C.v_call_point(5).column == 2
	assert C.VCallPointFactory(8).row == 8
	assert C.v_call_point_pointer(9).row == 9
	points := [C.v_call_point(3), C.v_call_point(7)]
	mut total := u32(0)
	for point in points {
		total += C.v_call_point_from_point(point).row
	}
	assert total == 10
}

@[markused]
type PFN_set_enum_array_submodule = fn (voidptr, [2]sm.Flag_bits2)

fn test_fn_type_with_submodule_enum_fixed_array_second_param() {
	assert true
}
