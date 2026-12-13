#include "@DIR/c_immutable_out_param_test.h"
#include "@DIR/c_implicit_reference_branch_arg_test.h"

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
