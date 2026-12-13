#insert "@VMODROOT/anon.h"
#insert "@VMODROOT/cstruct_goto_label_hostile.h"
#insert "@VMODROOT/deep.h"
#include "@VMODROOT/cstruct.h"
#include "@VEXEROOT/vlib/v/tests/testdata/c_libc_fields.h"

@[typedef]
struct C.outer {
	inner struct {
		x int
	}
}

struct Outer {
	inner struct {
		val int
	}
}

fn test_main() {
	_ = Outer{}
	_ = C.outer{}
}

fn generic_labeled_loop_with_selected_goto[T]() int {
	mut reached := 0
	$if T is int {
		unsafe {
			goto outer
		}
	}
	reached = 7
	outer: for {
		reached++
		break outer
	}
	return reached
}

fn ordinary_labels_with_c_name_collisions_and_hostile_macro() int {
	mut reached := 0
	unsafe {
		goto class
	}
	class:
	reached++
	unsafe {
		goto __v_class
	}
	__v_class:
	reached += 2
	unsafe {
		goto macro_target
	}
	macro_target:
	reached += 4
	return reached
}

fn loop_head_labels_with_c_name_collisions() int {
	mut reached := 0
	mut class_visits := 0
	unsafe {
		goto class
	}
	class: for {
		class_visits++
		reached++
		if class_visits == 1 {
			continue class
		}
		break class
	}
	mut v_class_visits := 0
	unsafe {
		goto __v_class
	}
	__v_class: for {
		v_class_visits++
		reached += 2
		if v_class_visits == 1 {
			continue __v_class
		}
		break __v_class
	}
	mut long_visits := 0
	unsafe {
		goto long_label_aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaax
	}
	long_label_aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaax: for {
		long_visits++
		reached += 4
		if long_visits == 1 {
			continue long_label_aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaax
		}
		break long_label_aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaax
	}
	return reached
}

fn long_labels_and_source_generated_name_collision() int {
	mut reached := 0
	unsafe {
		goto long_label_aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaax
	}
	long_label_aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaax:
	reached++
	mut right_visits := 0
	long_label_aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaay:
	right_visits++
	reached += 2
	if right_visits == 1 {
		unsafe {
			goto long_label_aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaay
		}
	}
	unsafe {
		goto __v_user_goto_0
	}
	__v_user_goto_0:
	reached += 4
	return reached
}

fn labels_reset_in_first_function() int {
	unsafe {
		goto shared_label
	}
	shared_label:
	return 1
}

fn labels_reset_in_second_function() int {
	shared_label:
	if arguments().len == 0 {
		unsafe {
			goto shared_label
		}
	}
	return 2
}

fn labels_restore_across_nested_closures() int {
	mut reached := 0
	unsafe {
		goto outer_before
	}
	outer_before:
	reached++
	callback := fn () int {
		mut inner := 0
		unsafe {
			goto closure_before
		}
		closure_before:
		inner++
		nested := fn () int {
			mut value := 0
			unsafe {
				goto nested_label
			}
			nested_label:
			value += 1001
			return value
		}
		inner += nested()
		unsafe {
			goto closure_after
		}
		closure_after:
		inner += 101
		return inner
	}
	reached += callback()
	unsafe {
		goto outer_after
	}
	outer_after:
	reached += 10001
	return reached
}

fn test_labeled_loop_name_matching_c_typedef() {
	mut iterations := 0
	outer: for {
		iterations++
		for {
			if iterations == 1 {
				continue outer
			}
			break outer
		}
	}
	assert iterations == 2
	assert generic_labeled_loop_with_selected_goto[string]() == 8
	assert generic_labeled_loop_with_selected_goto[int]() == 1
	assert ordinary_labels_with_c_name_collisions_and_hostile_macro() == 7
	assert loop_head_labels_with_c_name_collisions() == 14
	assert long_labels_and_source_generated_name_collision() == 9
	assert labels_reset_in_first_function() == 1
	assert labels_reset_in_second_function() == 2
	assert labels_restore_across_nested_closures() == 11105
}

fn test_cstruct_anon_equality() {
	a := C.outer{}
	b := C.outer{}
	assert a == b
}

struct C.DeepStruct {
	A1 int
	S1 struct {
		A2 int
		S2 struct {
			A3 int
			S3 struct {
				A4 int
			}
		}
	}
}

fn test_cstruct_nested_anon() {
	x := C.DeepStruct{}
	y := C.DeepStruct{}
	dump(x)
	assert x == y
}

const the_string = 'the string'

@[typedef]
struct C.Foo {
	a int
}

struct C.Bar {
	a int
}

type Baz = C.Bar | C.Foo

fn test_cstruct() {
	a := Baz(C.Foo{
		a: 1000
	})
	dump(a)
	assert (a as C.Foo).a == 1000
}

@[typedef]
struct C.LibcFieldRecord {
pub mut:
	index   u64
	select  u64
	malloc  u64
	exit    u64
	byte    u64
	int_str u64
	v_index u64
}

@[typedef]
union C.LibcFieldUnion {
pub mut:
	index  u64
	select u64
}

type LibcFieldAlias = C.LibcFieldRecord

type LibcFieldPointer = &LibcFieldAlias

struct VCollisionFields {
mut:
	index   int
	select  int
	malloc  int
	exit    int
	byte    int
	int_str int
}

struct CFieldWrapper {
	C.LibcFieldRecord
}

fn read_c_field_pointer(value LibcFieldPointer) u64 {
	return value.index
}

fn test_c_field_initializer_and_alias_pointer_access() {
	mut value := LibcFieldAlias{
		index:   11
		select:  13
		malloc:  17
		exit:    19
		byte:    23
		int_str: 29
		v_index: 31
	}
	assert value.index == 11
	assert value.select == 13
	assert value.malloc == 17
	assert value.exit == 19
	assert value.byte == 23
	assert value.int_str == 29
	assert value.v_index == 31
	value.index += 1
	value.select = 37
	mut pointer := &value
	pointer.index = 41
	assert read_c_field_pointer(pointer) == 41
	assert pointer.select == 37
	assert sizeof(value.index) == sizeof(u64)
	assert sizeof(pointer.index) == sizeof(u64)
	heap := &C.LibcFieldRecord{ index: 43, select: 47 }
	assert heap.index == 43 && heap.select == 47
}

fn test_c_union_field_initializer_and_write() {
	mut value := C.LibcFieldUnion{ index: 53 }
	// Union fields share storage and require unsafe access.
	assert unsafe { value.index } == 53
	unsafe {
		value.select = 59
	}
	assert unsafe { value.index } == 59
}

fn test_promoted_c_member_spelling_and_v_member_mangling() {
	mut wrapper := CFieldWrapper{ index: 61 }
	assert wrapper.index == 61
	wrapper.index = 67
	assert wrapper.LibcFieldRecord.index == 67
	mut value := VCollisionFields{ index: 71, select: 73, malloc: 79, exit: 83, byte: 89, int_str: 97 }
	value.index++
	assert value.index == 72 && value.select == 73 && value.malloc == 79
	assert value.exit == 83 && value.byte == 89 && value.int_str == 97
}
