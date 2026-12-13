#include "@VMODROOT/vlib/v/tests/testdata/c_escaped_fields.h"

@[translated]
module main

#include <math.h>
#include <string.h>
#include "@VMODROOT/vlib/v/tests/testdata/translated_fixed_array_args.h"

@[typedef]
struct C.EscapedFieldPlain {
pub mut:
	type u32
}

struct EscapedPlainWrapper {
	C.EscapedFieldPlain
}

struct EscapedPlainShadowWrapper {
	C.EscapedFieldPlain
mut:
	@type int
}

fn test_promoted_plain_c_keyword_field() {
	mut wrapper := EscapedPlainWrapper{}
	wrapper.@type = 7
	assert wrapper.@type == 7
}

fn test_direct_escaped_field_shadows_plain_c_keyword_field() {
	mut wrapper := EscapedPlainShadowWrapper{
		@type: 59
	}
	assert wrapper.@type == 59
	wrapper.@type = 61
	assert wrapper.@type == 61
}

fn C.exp(f64) f64

// Translated files may assign to locals declared without `mut`, also when a
// function has the same name (C translated by c2v declares `exp := 0` in SQLite's
// decimal extension, next to `fn C.exp(f64) f64`).
fn digits(n int) int {
	exp := 0
	exp = n - 1
	return exp
}

fn test_a_local_shadows_a_c_function_of_the_same_name() {
	assert digits(5) == 4
	assert C.exp(0) == 1.0
}

fn C.memset(dest voidptr, value int, count uint) voidptr

fn sum(values &int) int { return unsafe { values[0] + values[1] } }

fn first_byte(values &u8) u8 { return unsafe { values[0] } }

fn first_byte_row(values &[2]u8) u8 { return unsafe { values[0] } }

fn test_translated_fixed_array_arguments() {
	mut values := [20, 22]!
	assert sum(values) == 42
	C.memset(values, 0, sizeof(values))
	assert values == [0, 0]!
	chars := [char(65), char(66)]!
	assert first_byte(chars) == 65
	assert first_byte([char(65), char(66)]!) == 65
	rows := [[char(65), char(66)]!, [char(67), char(68)]!]!
	assert first_byte_row(rows) == 65
}

fn test_translated_fixed_array_voidptr_assignment() {
	mut pointer := unsafe { voidptr(nil) }
	pointer = [20, 22]!
	assert unsafe { (&int(pointer))[0] } == 20
}

type TranslatedVoidPtr = voidptr

fn test_translated_fixed_array_typed_pointer_assignments() {
	mut typed := unsafe { &int(nil) }
	typed = [20, 22]!
	assert unsafe { typed[0] } == 20
	mut aliased := unsafe { TranslatedVoidPtr(nil) }
	aliased = [20, 22]!
	assert unsafe { (&int(aliased))[0] } == 20
	mut bytes := unsafe { &u8(nil) }
	bytes = [char(65), char(66)]!
	assert first_byte(bytes) == 65
	mut byte_row := unsafe { &[2]u8(nil) }
	byte_row = [[char(65), char(66)]!, [char(67), char(68)]!]!
	assert first_byte_row(byte_row) == 65
	chars := [char(67), char(68)]!
	bytes = chars
	assert first_byte(bytes) == 67
	char_rows := [[char(69), char(70)]!, [char(71), char(72)]!]!
	byte_row = char_rows
	assert first_byte_row(byte_row) == 69
	mut named_byte_row := unsafe { &[row_len]u8(nil) }
	named_byte_row = char_rows
	assert first_byte_row(named_byte_row) == 69
}

fn make_runtime_row(value int) [2]int {
	return [value, value + 1]!
}

fn test_translated_nested_literal_pointer_storage_survives_assignment() {
	mut row := unsafe { &[2]int(nil) }
	row = [make_runtime_row(20), make_runtime_row(30)]!
	assert sum_row(row) == 41
	assert row != [make_runtime_row(1), make_runtime_row(2)]!
	mut single_row := unsafe { &int(nil) }
	single_row = make_runtime_row(10)
	assert sum(single_row) == 21
}

fn test_translated_fixed_array_comparisons() {
	values := [char(3), char(5)]!
	pointer := unsafe { &values[0] }
	end := unsafe { &values[1] }
	assert pointer == values
	assert values == pointer
	assert end != values
	assert values != end
	assert pointer != [char(3), char(5)]!
	assert [char(3), char(5)]! != pointer
}

type DecayedCell = int

type Row = [2]int

type RowAlias = Row

const row_len = 2

fn sum_row(values &[2]int) int {
	return unsafe { values[0] + values[1] }
}

fn sum_alias_row(values &[2]DecayedCell) int {
	return unsafe { values[0] + values[1] }
}

fn sum_named_row(values &[row_len]int) int {
	return unsafe { values[0] + values[1] }
}

fn first_named_deep_row(values &[row_len][row_len]int) int {
	return unsafe { values[0][0] }
}

fn first_pointer_value(values &&int) int {
	return unsafe { *values[0] }
}

fn test_translated_array_decay_resolves_nested_aliases() {
	rows := [[DecayedCell(20), 22]!, [DecayedCell(3), 5]!]!
	assert sum_row(rows) == 42
	mut pointer := unsafe { &[2]int(nil) }
	pointer = rows
	assert sum_row(pointer) == 42
	assert pointer == rows
	assert rows == pointer
	assert pointer != [[20, 22]!, [3, 5]!]!
	assert [[20, 22]!, [3, 5]!]! != pointer
	copy := rows
	assert pointer != copy
	assert copy != pointer
	plain_rows := [[20, 22]!, [3, 5]!]!
	assert sum_alias_row(plain_rows) == 42
	assert sum_named_row(plain_rows) == 42
	mut alias_rows := [2]RowAlias{}
	alias_rows[0][0] = 20
	alias_rows[0][1] = 22
	alias_rows[1][0] = 3
	alias_rows[1][1] = 5
	assert sum_row(alias_rows) == 42
	assert sum_row([[20, 22]!, [3, 5]!]!) == 42
	assert sum_row([make_runtime_row(20), make_runtime_row(3)]!) == 41
	deep_rows := [[[20, 22]!, [3, 5]!]!, [[7, 11]!, [13, 17]!]!]!
	assert first_named_deep_row(deep_rows) == 20
	mut named_pointer := unsafe { &[row_len]int(nil) }
	named_pointer = plain_rows
	assert named_pointer == plain_rows
	cell := DecayedCell(42)
	pointers := [&cell]!
	assert first_pointer_value(pointers) == 42
}

fn test_translated_deep_fixed_array_literal_pointer_comparisons() {
	rows := [[[1, 2]!, [3, 4]!]!, [[5, 6]!, [7, 8]!]!]!
	pointer := unsafe { &rows[0] }
	assert pointer == rows
	assert rows == pointer
	assert pointer != [[[1, 2]!, [3, 4]!]!, [[5, 6]!, [7, 8]!]!]!
	assert [[[1, 2]!, [3, 4]!]!, [[5, 6]!, [7, 8]!]!]! != pointer
}

type ByteRows = [2][2]char

type ByteRowsAlias = ByteRows

type ByteRowsAliasChain = ByteRowsAlias

fn first_alias_byte_row(rows ByteRowsAliasChain) u8 {
	mut pointer := unsafe { &[2]u8(nil) }
	pointer = rows
	assert first_byte_row(pointer) == first_byte_row(rows)
	return first_byte_row(rows)
}

fn test_translated_array_decay_unwraps_outer_alias_chains() {
	rows := [[char(65), char(66)]!, [char(67), char(68)]!]!
	assert first_alias_byte_row(rows) == 65
}

type DecayedIntPtr = &int

type DecayedIntPtrAlias = DecayedIntPtr

type DecayedRowPtr = &[2]int

type DecayedRowPtrAlias = DecayedRowPtr

interface DecaySink {
	sum(values DecayedIntPtrAlias) int
	sum_row(values DecayedRowPtrAlias) int
}

struct FixedArrayDecaySink {}

fn (sink FixedArrayDecaySink) sum(values DecayedIntPtrAlias) int {
	return sum(&int(values))
}

fn (sink FixedArrayDecaySink) sum_row(values DecayedRowPtrAlias) int {
	return sum_row(&[2]int(values))
}

fn test_translated_interface_pointer_alias_arguments_decay_fixed_arrays() {
	sink := DecaySink(FixedArrayDecaySink{})
	values := [20, 22]!
	assert sink.sum(values) == 42
	assert sink.sum([20, 22]!) == 42
	assert sink.sum(make_runtime_row(20)) == 41
	rows := [[20, 22]!, [3, 5]!]!
	assert sink.sum_row(rows) == 42
	assert sink.sum_row([[20, 22]!, [3, 5]!]!) == 42
	assert sink.sum_row([make_runtime_row(20), make_runtime_row(3)]!) == 41
}

fn C.translated_first_byte(values &u8) u8
fn C.translated_first_char(values &char) char
fn C.translated_first_byte_row(values &[2]u8) u8

fn test_translated_c_calls_cast_byte_compatible_fixed_arrays() {
	chars := [char(65), char(66)]!
	assert C.translated_first_byte(chars) == 65
	assert C.translated_first_byte([char(67), char(68)]!) == 67
	bytes := [u8(69), 70]!
	assert C.translated_first_char(bytes) == char(69)
	assert C.translated_first_char([u8(71), 72]!) == char(71)
	rows := [[char(73), char(74)]!, [char(75), char(76)]!]!
	assert C.translated_first_byte_row(rows) == 73
	assert C.translated_first_byte_row([[char(77), char(78)]!, [char(79), char(80)]!]!) == 77
}

interface VoidDecaySink {
	sum(values voidptr) int
	sum_alias(values TranslatedVoidPtr) int
}

struct FixedArrayVoidDecaySink {}

fn (sink FixedArrayVoidDecaySink) sum(values voidptr) int {
	return sum(unsafe { &int(values) })
}

fn (sink FixedArrayVoidDecaySink) sum_alias(values TranslatedVoidPtr) int {
	return sum(unsafe { &int(values) })
}

fn test_translated_interface_void_pointer_uses_source_array_type() {
	sink := VoidDecaySink(FixedArrayVoidDecaySink{})
	assert sink.sum_alias([20, 22]!) == 42
	assert sink.sum_alias(make_runtime_row(20)) == 41
	values := [20, 22]!
	assert sink.sum(values) == 42
	assert sink.sum([20, 22]!) == 42
	assert sink.sum(make_runtime_row(20)) == 41
	rows := [[20, 22]!, [3, 5]!]!
	assert sink.sum(rows) == 42
	assert sink.sum([[20, 22]!, [3, 5]!]!) == 42
	assert sink.sum([make_runtime_row(20), make_runtime_row(3)]!) == 41
	assert sink.sum_alias(values) == 42
	assert sink.sum_alias(rows) == 42
	assert sink.sum_alias([[20, 22]!, [3, 5]!]!) == 42
	assert sink.sum_alias([make_runtime_row(20), make_runtime_row(3)]!) == 41
}

fn C.translated_sum_ints(values &int) int
fn C.translated_mutate_ints(values DecayedIntPtrAlias)
fn C.translated_increment_int(value &int)
fn C.translated_alias_ints(left &int, right &int) int
fn C.translated_distinct_ints(left &int, right &int) int
fn C.translated_sum_int_rows(rows DecayedRowPtrAlias) int
fn C.translated_mutate_int_rows(rows &[2]int)
fn C.translated_alias_int_rows(left &[2]int, right DecayedRowPtrAlias) int
fn C.translated_deep_int_rows(rows &[2][2]int) int
fn C.translated_overlapping_int_rows(rows &[2]int, first &int, last &int) int
fn C.translated_overlapping_int_rows_reversed(first &int, last &int, rows &[2]int) int
fn C.translated_partial_int_views(left &int, right &int) int
fn C.translated_partial_int_views_reversed(right &int, left &int) int

fn test_translated_c_int_pointer_arguments_convert_array_storage() {
	mut values := [20, 22]!
	assert C.translated_sum_ints(values) == 42
	assert C.translated_sum_ints([21, 22]!) == 43
	assert C.translated_sum_ints(make_runtime_row(22)) == 45
	C.translated_mutate_ints(values)
	assert values == [-7, 42]!
	mut rows := [[1, 2]!, [3, 4]!]!
	C.translated_mutate_ints(rows[1])
	assert rows == [[1, 2]!, [-7, 42]!]!
	mut scalar := 40
	C.translated_increment_int(&scalar)
	assert scalar == 41
	mut dynamic := [1, 2]
	C.translated_mutate_ints(dynamic.data)
	assert dynamic == [-7, 42]
}

struct CIntArrayHolder {
mut:
	values [2]int
}

fn test_translated_c_int_array_arguments_keep_shared_storage() {
	mut values := [1, 2]!
	assert C.translated_alias_ints(values, values) == 1
	assert values == [31, 47]!
	mut rows := [[1, 2]!, [3, 4]!]!
	index := 1
	assert C.translated_alias_ints(rows[index], rows[1]) == 1
	assert rows == [[1, 2]!, [31, 47]!]!
	mut holder := CIntArrayHolder{ values: [1, 2]! }
	pointer := &holder
	assert C.translated_alias_ints(holder.values, pointer.values) == 1
	assert holder.values == [31, 47]!
	assert C.translated_distinct_ints(rows[0], rows[1]) == 1
	assert rows == [[13, 2]!, [31, 17]!]!
}

fn make_c_int_rows() [2][2]int {
	return [[10, 20]!, [30, 40]!]!
}

fn test_translated_c_int_row_pointer_arguments_convert_all_dimensions() {
	mut rows := [[1, 2]!, [3, 4]!]!
	assert C.translated_sum_int_rows(rows) == 5
	assert C.translated_sum_int_rows([[10, 20]!, [30, 40]!]!) == 50
	assert C.translated_sum_int_rows(make_c_int_rows()) == 50
	C.translated_mutate_int_rows(rows)
	assert rows == [[1, -7]!, [42, 4]!]!
	assert C.translated_alias_int_rows(rows, rows) == 1
	assert rows == [[31, -7]!, [42, 47]!]!
	mut deep := [[[1, 2]!, [3, 4]!]!, [[5, 6]!, [7, 8]!]!]!
	assert C.translated_deep_int_rows(deep) == 9
	assert deep[1][1] == [-11, 8]!
}

fn test_translated_c_int_array_views_keep_overlapping_storage() {
	mut rows := [[1, 2]!, [3, 4]!, [5, 6]!]!
	assert C.translated_overlapping_int_rows(rows, rows[0], rows[2]) == 1
	assert rows == [[31, 2]!, [-7, 4]!, [5, 47]!]!
	rows = [[1, 2]!, [3, 4]!, [5, 6]!]!
	assert C.translated_overlapping_int_rows_reversed(rows[0], rows[2], rows) == 1
	assert rows == [[31, 2]!, [-7, 4]!, [5, 47]!]!
}

type CIntArrayWindow = [3]int

fn test_translated_c_int_array_views_keep_partial_overlap() {
	mut values := [1, 2, 3, 4, 5]!
	// Both windows stay within the live source array and overlap at values[2].
	left := unsafe { &CIntArrayWindow(voidptr(&values[0])) }
	right := unsafe { &CIntArrayWindow(voidptr(&values[2])) }
	assert C.translated_partial_int_views(*left, *right) == 1
	assert values == [1, 2, 31, 4, 47]!
	values = [1, 2, 3, 4, 5]!
	assert C.translated_partial_int_views_reversed(*right, *left) == 1
	assert values == [1, 2, 31, 4, 47]!
}

fn write_array_value(values &int, value int) {
	unsafe { *values = value }
}

struct ArrayPointerWriter {}

fn (_ ArrayPointerWriter) write(values &int, value int) {
	write_array_value(values, value)
}

fn read_array_value(values [2]int, ignored int) int {
	return values[0] + ignored
}

fn test_array_pointer_arguments_keep_the_original_storage() {
	flag := true
	mut values := [0, 0]!
	write_array_value(values, if flag { 42 } else { 1 })
	assert values[0] == 42
	writer := ArrayPointerWriter{}
	writer.write(values, if flag { 43 } else { 1 })
	assert values[0] == 43
	callback := write_array_value
	callback(values, if flag { 44 } else { 1 })
	assert values[0] == 44

	mut bytes := [4]u8{}
	C.memset(bytes, 23, if flag { uint(4) } else { uint(1) })
	assert bytes == [u8(23), 23, 23, 23]!
}

fn test_array_pointer_argument_keeps_its_original_index() {
	flag := true
	mut rows := [[0, 0]!, [0, 0]!]!
	mut index := 0
	write_array_value(rows[index], if flag {
		index = 1
		33
	} else {
		1
	})
	assert index == 1
	assert rows[0] == [33, 0]!
	assert rows[1] == [0, 0]!
}

fn test_array_value_argument_still_captures_its_original_value() {
	flag := true
	mut values := [7, 8]!
	result := read_array_value(values, if flag {
		values[0] = 99
		1
	} else {
		0
	})
	assert result == 8
	assert values[0] == 99
}

@[typedef]
struct C.va_list {}

fn C.va_start(voidptr, voidptr)
fn C.va_arg(voidptr, voidptr) voidptr
fn C.va_end(voidptr)

struct Counter {
mut:
	total u64
	calls u32
}

type Callback = fn (voidptr, int) int

fn plus_one(_ voidptr, x int) int {
	return x + 1
}

// C translated by c2v declares `fn C.va_arg(voidptr, voidptr) voidptr`; the value of
// `C.va_arg(T, ap)` still has the type `T`.
@[c2v_variadic]
fn update(op int, ...) {
	ap := C.va_list{}
	C.va_start(ap, op)
	counter := C.va_arg(&Counter, ap)
	counter.total += C.va_arg(u64, ap)
	counter.calls++
	mut out := unsafe { C.va_arg(&int, ap) }
	callback := C.va_arg(Callback, ap)
	unsafe {
		*out = callback(nil, op)
	}
	C.va_end(ap)
}

fn test_va_arg_has_the_type_of_its_type_argument() {
	mut counter := Counter{}
	mut out := 0
	update(41, voidptr(&counter), u64(5), voidptr(&out), voidptr(plus_one))
	update(1, voidptr(&counter), u64(7), voidptr(&out), voidptr(plus_one))
	assert counter.total == 12
	assert counter.calls == 2
	assert out == 2
}
