module types

import os
import v.parser
import v.pref

fn c_number_pointer_errors(name string, source string) []TypeError {
	path := os.join_path(os.vtmp_dir(), 'c_number_pointer_${name}_${os.getpid()}.c.v')
	os.write_file(path, source) or { panic(err) }
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	defer { a.free_parents() }
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	return tc.errors
}

fn test_c_calls_reject_incompatible_sized_numeric_pointers() {
	errors := c_number_pointer_errors('mismatch', 'const number = i32(42)
type Small = i32
fn C.read_wide(value &i64) i64
fn C.read_small(value &i32) i32
fn C.read_float(value &f32) f32
fn C.read_double(value &f64) f64
fn C.read_slot(value &&i64) i64
fn main() {
    wide := i64(42)
    small := i32(42)
    aliased := Small(42)
    single := f32(42)
    pointer := &small
    _ = C.read_wide(&number)
    _ = C.read_wide(&aliased)
    _ = C.read_small(&wide)
    _ = C.read_float(&number)
    _ = C.read_double(&single)
    _ = C.read_slot(&pointer)
}
')
	assert errors.len == 6, errors.str()
	for message in ['cannot use `&i32` as `&i64`', 'cannot use `&Small` as `&i64`',
		'cannot use `&i64` as `&i32`', 'cannot use `&i32` as `&f32`', 'cannot use `&f32` as `&f64`',
		'cannot use `&&i32` as `&&i64`'] {
		assert errors.any(it.msg.contains(message)), '${message}: ${errors}'
	}
}

fn test_c_calls_accept_matching_storage_and_legacy_abi_pointers() {
	errors := c_number_pointer_errors('compatible', 'const number = i32(42)
type Small = i32
fn C.read_small(value &i32) i32
fn C.read_unsigned(value &u32) u32
fn C.read_int(value &int) int
fn C.read_wide(value &i64) i64
fn C.read_size(value &uint) uint
fn C.read_data(value voidptr)
fn C.read_char(value &char)
fn main() {
    aliased := Small(42)
    word := 42
    raw := voidptr(&number)
    byte := u8(42)
    _ = C.read_small(&number)
    _ = C.read_small(&aliased)
    _ = C.read_unsigned(&number)
    _ = C.read_int(&number)
    _ = C.read_wide(&word)
    _ = C.read_size(&word)
    _ = C.read_wide(raw)
    C.read_data(&number)
    C.read_char(&byte)
}
')
	assert errors.len == 0, errors.str()
}

fn test_c_numeric_pointer_conversions_remain_explicitly_unsafe() {
	source := 'const number = i32(42)
fn C.read_wide(value &i64) i64
fn main() {
    unsafe { _ = C.read_wide(&number) }
    _ = C.read_wide(unsafe { &i64(&number) })
}
'
	errors := c_number_pointer_errors('unsafe', source)
	assert errors.len == 0, errors.str()
	translated_errors := c_number_pointer_errors('translated', '@[translated]\nmodule main\n' +
		source.replace('unsafe { _ = C.read_wide(&number) }', '_ = C.read_wide(&number)'))
	assert translated_errors.len == 0, translated_errors.str()
}
