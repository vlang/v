#include "@DIR/c_undeclared_identifier_test.h"
#include "@DIR/c_inferred_global_assignment_test.h"
// An included C source defines `draw_glyph_run` and `scaled_glyph_count` with other
// signatures. The V functions below must keep their own C symbols (`main__name`, as
// in V 0.5.2), instead of conflicting with the C definitions in the same unit.
#include "@VEXEROOT/vlib/v/tests/c_source_fn_named_like_main_fn_test.c"
#include <errno.h>
#include <stdlib.h>
#include <string.h>
#include "@DIR/c_immutable_out_param_test.h"
#include "@DIR/c_implicit_reference_branch_arg_test.h"

// V declares none of the C variables that this file reads: each takes the type
// that the context of its first use expects, and is passed as it is written.

struct C.v_undeclared_point {
mut:
	x int
	y int
}

struct Holder {
	text  &char = unsafe { nil }
	count int
}

fn text_of(p &char) string {
	return unsafe { cstring_to_vstring(p) }
}

fn untyped_text_of(p voidptr) string {
	return unsafe { cstring_to_vstring(&char(p)) }
}

fn twice(n int) int {
	return n * 2
}

fn half(x f64) f64 {
	return x / 2
}

fn move_right(mut p C.v_undeclared_point) {
	p.x++
}

fn sum_of(p &C.v_undeclared_point) int {
	return p.x + p.y
}

fn header_text() &char {
	return C.v_undeclared_text
}

// No checked body reads the C variables of this one.
fn generic_texts[T](x T) []string {
	return [text_of(C.v_undeclared_generic_text), untyped_text_of(C.v_undeclared_generic_name),
		'${x}']
}

fn test_pointer_variable_is_passed_to_a_v_function_as_it_is() {
	assert unsafe { cstring_to_vstring(C.v_undeclared_text) } == 'hello from the header'
	assert text_of(C.v_undeclared_text) == 'hello from the header'
	assert untyped_text_of(C.v_undeclared_text) == 'hello from the header'
	// `Mmm dd yyyy hh:mm:ss`
	assert text_of(C.v_undeclared_build).len == 20
	assert text_of(C.v_undeclared_chars) == 'array text'
}

fn test_identifier_keeps_the_type_of_its_first_use() {
	assert twice(C.v_undeclared_count) == 84
	count := C.v_undeclared_count
	assert count == 42
	assert C.v_undeclared_count + 1 == 43
	assert half(C.v_undeclared_ratio) == 0.75
}

@[unsafe]
fn test_identifier_in_other_typed_contexts() {
	holder := Holder{
		text:  C.v_undeclared_text
		count: C.v_undeclared_count
	}
	assert text_of(holder.text) == 'hello from the header'
	assert holder.count == 42
	assert text_of(header_text()) == 'hello from the header'
	mut text := &char(unsafe { nil })
	text = C.v_undeclared_chars
	assert text_of(text) == 'array text'
}

fn test_local_with_the_name_of_the_identifier_does_not_hide_it() {
	v_undeclared_text := 'local'
	assert text_of(C.v_undeclared_text) == 'hello from the header'
	assert v_undeclared_text == 'local'
}

fn test_mut_argument_takes_the_address_of_the_object() {
	move_right(mut C.v_undeclared_origin)
	assert C.v_undeclared_origin.x == 4
	assert sum_of(&C.v_undeclared_origin) == 8
}

fn test_identifier_in_a_generic_function() {
	assert generic_texts(1) == ['generic text', 'generic name', '1']
	assert generic_texts('a') == ['generic text', 'generic name', 'a']
}

// There is no V declaration for this lower-case C global. Every checker fork
// first reads it in a typed context, then uses its inferred type for assignments.
fn infer_global_from_return_type() f64 { return C.v_inferred_assignment_value }

fn expect_f64(value f64) f64 { return value }

fn set_inferred_global_first() {
	_ = expect_f64(C.v_inferred_assignment_value)
	C.v_inferred_assignment_value = f64(1.25)
}

fn set_inferred_global_second() {
	_ = expect_f64(C.v_inferred_assignment_value)
	C.v_inferred_assignment_value = f64(2.5)
}

fn set_inferred_global_third() {
	_ = expect_f64(C.v_inferred_assignment_value)
	C.v_inferred_assignment_value = f64(3.75)
}

fn set_inferred_global_again_after_other_bodies() {
	_ = expect_f64(C.v_inferred_assignment_value)
	C.v_inferred_assignment_value = f64(1.25)
}

fn read_inferred_global() f64 {
	_ = expect_f64(C.v_inferred_assignment_value)
	value := C.v_inferred_assignment_value
	return value
}

fn test_undeclared_c_global_assignments_across_function_bodies() {
	assert infer_global_from_return_type() == 0.0
	set_inferred_global_first()
	assert read_inferred_global() == 1.25
	set_inferred_global_second()
	assert read_inferred_global() == 2.5
	set_inferred_global_third()
	assert read_inferred_global() == 3.75
	set_inferred_global_again_after_other_bodies()
	assert read_inferred_global() == 1.25
}

fn C.c_source_glyph_total(a i32) i32

fn draw_glyph_run(text string, scale f32) bool {
	return text.len > 0 && scale > 0
}

fn scaled_glyph_count(text string) int {
	return text.len * 2
}

fn call_glyph_run(run fn (string, f32) bool, text string) bool {
	return run(text, 2.0)
}

fn test_main_fns_named_like_c_source_fns() {
	assert draw_glyph_run('abc', 1.5)
	assert !draw_glyph_run('', 1.5)
	assert call_glyph_run(draw_glyph_run, 'x')
	assert scaled_glyph_count('abcd') == 8
}

fn test_c_source_fns_keep_their_definitions() {
	assert C.c_source_glyph_total(1) == 123 + 7
	assert C.c_source_glyph_total(2) == 223 + 14
}

fn test_assigning_c_errno_to_same_named_local_var() {
	old_errno := C.errno
	defer {
		C.errno = old_errno
	}
	C.errno = C.ENOENT
	errno := C.errno
	assert errno == C.ENOENT
}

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
