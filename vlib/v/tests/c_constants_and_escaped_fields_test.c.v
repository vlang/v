import v.tests.testdata.c_constants as _

#include <limits.h>
#include "@VMODROOT/vlib/v/tests/testdata/c_escaped_fields.h"
#include "@VMODROOT/vlib/v/tests/testdata/c_struct_tag_arg.h"

const C.CHAR_BIT u16

fn test_c_constant_types() {
	assert typeof(C.EOF).name == 'int'
	assert C.EOF < 0

	assert typeof(C.CHAR_BIT).name == 'u16'
	assert C.CHAR_BIT == 8

	assert typeof(C.UCHAR_MAX).name == 'u8'
	assert C.UCHAR_MAX == 255
}

@[typedef]
union C.EscapedFieldEvent {
pub mut:
	@type   u32
	padding [16]u8
}

@[typedef]
struct C.EscapedFieldRecord {
pub mut:
	@type   u32
	@module u32
	bytes   [4]u8
}

type EscapedRecordAlias = C.EscapedFieldRecord

struct EscapedFieldHolder {
mut:
	record C.EscapedFieldRecord
}

struct EscapedVFields {
mut:
	@type   int
	@struct int
}

struct EscapedCWrapper {
	C.EscapedFieldRecord
}

struct EscapedShadowWrapper {
	C.EscapedFieldRecord
mut:
	@type int
}

enum EscapedDefault {
	@none = -10
	other
}

struct EscapedDefaultHolder {
	state EscapedDefault
}

fn read_escaped_event_type(event &C.EscapedFieldEvent) u32 {
	return unsafe { event.@type }
}

fn test_escaped_c_union_field_read_and_write() {
	mut event := C.EscapedFieldEvent{}
	unsafe {
		event.@type = 7
	}
	assert read_escaped_event_type(&event) == 7
	initialized := C.EscapedFieldEvent{
		@type: 9
	}
	assert read_escaped_event_type(&initialized) == 9
}

fn test_escaped_c_struct_field_initializers_and_pointers() {
	mut record := C.EscapedFieldRecord{
		@type:   11
		@module: 13
	}
	record.@type += 1
	assert record.@type == 12
	assert record.@module == 13
	pointer := &record
	assert pointer.@type == 12
	assert sizeof(record.@type) == sizeof(u32)

	heap := &C.EscapedFieldRecord{
		@type:   17
		@module: 19
	}
	assert heap.@type == 17
	assert heap.@module == 19
}

fn test_escaped_c_struct_field_with_fixed_array_initializer() {
	bytes := [u8(1), 2, 3, 4]!
	record := C.EscapedFieldRecord{
		@type:   23
		@module: 29
		bytes:   bytes
	}
	assert record.@type == 23
	assert record.@module == 29
	assert record.bytes == bytes
}

fn test_escaped_c_fields_through_aliases_and_nested_values() {
	alias := EscapedRecordAlias{
		@type: 31
	}
	assert alias.@type == 31
	mut holder := EscapedFieldHolder{
		record: C.EscapedFieldRecord{
			@type: 37
		}
	}
	holder.record.@type = 41
	assert holder.record.@type == 41
}

fn test_escaped_v_fields_are_unchanged() {
	mut value := EscapedVFields{
		@type:   43
		@struct: 47
	}
	value.@type++
	assert value.@type == 44
	assert value.@struct == 47
}

fn test_promoted_escaped_c_field_reads_and_writes() {
	mut value := EscapedCWrapper{}
	value.@type = 53
	assert value.@type == 53
	value.@type += 1
	assert value.@type == 54
}

fn test_direct_escaped_v_field_shadows_promoted_c_field() {
	mut value := EscapedShadowWrapper{
		@type: 59
	}
	assert value.@type == 59
	value.@type = 61
	assert value.@type == 61
}

fn test_escaped_first_enum_member_is_used_for_default() {
	holder := EscapedDefaultHolder{}
	assert int(holder.state) == -10
}

struct C.c_tag_point {
	x i32
	y i32
}

fn C.c_tag_point_sum(point &C.c_tag_point) i32

// `&C.c_tag_point(voidptr(p))` passed to a C function casts to the struct tag.
fn test_voidptr_cast_to_c_struct_tag_argument() {
	mut storage := [2]i32{}
	storage[0] = 20
	storage[1] = 22
	assert C.c_tag_point_sum(&C.c_tag_point(voidptr(&storage))) == 42
}
