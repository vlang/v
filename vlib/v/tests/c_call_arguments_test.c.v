#include <stdlib.h>
#include <string.h>
#include "@DIR/c_immutable_out_param_test.h"
#include "@DIR/c_implicit_reference_branch_arg_test.h"

fn C.abs(x int) int

struct CFunctionValueHolder {
	cb fn (int) int = unsafe { nil }
}

fn c_function_value_apply(cb fn (int) int, value int) int {
	return cb(value)
}

fn test_c_function_values_keep_their_signature() {
	direct := C.abs
	assert direct(-3) == 3
	assert c_function_value_apply(C.abs, -4) == 4
	holder := CFunctionValueHolder{
		cb: C.abs
	}
	assert holder.cb(-5) == 5
}

fn test_receiver_named_like_its_c_function_value() {
	abs := CFunctionValueHolder{
		cb: C.abs
	}
	assert abs.cb(-6) == 6
	assert c_function_value_apply(abs.cb, -7) == 7
}

fn C.memset(dest voidptr, value int, count uint) voidptr

fn expression_byte_count(value uint) uint {
	return value
}

struct SizeReceiver {}

fn (receiver SizeReceiver) byte_count(value uint) uint {
	return value
}

fn test_sizeof_expression_in_function_arguments() {
	mut values := [20, 22]!
	pointer := unsafe { &values }
	assert expression_byte_count(sizeof(*pointer)) == sizeof([2]int)
	assert SizeReceiver{}.byte_count(sizeof(*pointer)) == sizeof([2]int)
	C.memset(unsafe { &values[0] }, 0, sizeof(*pointer))
	assert values == [0, 0]!
	assert expression_byte_count(sizeof(int)) == sizeof(int)
}

fn C.immutable_out_param_write_one(&int) int
fn C.immutable_out_param_write_i32(&i32) int

fn immutable_c_out_param_compared() bool {
	value := 0
	C.immutable_out_param_write_one(&value)
	return value != 0
}

fn immutable_c_out_param_in_condition() bool {
	value := 0
	if C.immutable_out_param_write_one(&value) != 0 {
		return false
	}
	return value == 1
}

fn immutable_c_out_param_alias() bool {
	value := 0
	pointer := &value
	C.immutable_out_param_write_one(pointer)
	return value > 0
}

fn test_c_out_param_writes_invalidate_immutable_scalar_folding() {
	assert immutable_c_out_param_compared()
	assert immutable_c_out_param_in_condition()
	assert immutable_c_out_param_alias()
	mut value := 0
	C.immutable_out_param_write_one(&value)
	assert value == 1
	narrow := i32(0)
	C.immutable_out_param_write_i32(&narrow)
	assert narrow == 1
}

@[typedef]
struct C.OrderedBuffer {}

fn C.ordered_buffer_set(&C.OrderedBuffer, i32)
fn C.ordered_buffer_get(&C.OrderedBuffer) i32

struct OrderedBufferHolder {
	buffer C.OrderedBuffer
}

fn test_c_array_typedef_reference_before_branch_argument() {
	holder := OrderedBufferHolder{}
	condition := true
	C.ordered_buffer_set(holder.buffer, if condition { i32(42) } else { i32(1) })
	assert C.ordered_buffer_get(holder.buffer) == 42
}

fn test_c_array_typedef_reference_keeps_original_pointer_target() {
	mut first := OrderedBufferHolder{}
	mut second := OrderedBufferHolder{}
	mut selected := &first
	condition := true
	C.ordered_buffer_set(selected.buffer, if condition {
		selected = &second
		i32(43)
	} else {
		i32(1)
	})
	assert C.ordered_buffer_get(first.buffer) == 43
	assert C.ordered_buffer_get(second.buffer) == 0
	assert selected == &second
}

fn test_c_array_typedef_reference_keeps_original_index() {
	holders := [OrderedBufferHolder{}, OrderedBufferHolder{}]
	mut index := 0
	C.ordered_buffer_set(holders[index].buffer, match index {
		0 {
			index = 1
			i32(44)
		}
		else {
			i32(1)
		}
	})
	assert C.ordered_buffer_get(holders[0].buffer) == 44
	assert C.ordered_buffer_get(holders[1].buffer) == 0
	assert index == 1
}
