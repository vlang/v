import os
import v.compiler_tests.testdir

fn fixed_array_write_project(name string, fixture_src string, main_src string) string {
	root := testdir.create('v_fixed_array_typedef_${name}') or { panic(err) }
	fixture_dir := os.join_path(root, 'fixture')
	os.mkdir_all(fixture_dir) or { panic(err) }
	os.write_file(os.join_path(fixture_dir, 'arrays.c.v'), fixture_src) or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), main_src) or { panic(err) }
	return root
}

fn test_fixed_array_typedefs_fold_extern_struct_const_lengths() {
	shape_root := fixed_array_write_project('shape', 'module fixture

const max_items = 8
const rows = 6
const cols = 16

pub struct C.Widget {
pub mut:
	images [max_items]int
}

pub struct Nested {
mut:
	cells [rows][cols]int
}

pub fn shape_score() int {
	mut w := C.Widget{}
	mut n := Nested{}
	w.images[0] = 3
	n.cells[1][2] = 5
	return w.images[0] + n.cells[1][2]
}
', 'module main

import fixture

fn main() {
	println(int_str(fixture.shape_score()))
}
')
	defer { os.rmdir_all(shape_root) or {} }
	shape_c_path := os.join_path(shape_root, 'out.c')
	shape_compile := os.exec([@VEXE, shape_root, '-b', 'c', '-o', shape_c_path])
	assert shape_compile.exit_code == 0, shape_compile.output
	shape_c := os.read_file(shape_c_path) or { panic(err) }
	assert !shape_c.contains('[max_items]'), shape_c
	assert !shape_c.contains('[rows]'), shape_c
	assert !shape_c.contains('[cols]'), shape_c
	assert shape_c.contains('typedef i64 Array_fixed_i64_8[8];'), shape_c
	assert shape_c.contains('typedef i64 Array_fixed_i64_16[16];'), shape_c
	assert shape_c.contains('typedef Array_fixed_i64_16 Array_fixed_Array_fixed_i64_16_6[6];'), shape_c
}

fn test_fixed_array_typedefs_and_callback_layouts() {
	root := testdir.create('v_fixed_array_typedef_runtime') or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	header := os.join_path(root, 'callbacks.h')
	os.write_file(header, '#include <stdint.h>
static int32_t foreign_invoke(int32_t (*cb)(int32_t*)) {
	int32_t modes[2] = {7, 19};
	return cb(modes);
}
static int32_t foreign_first(int32_t* modes) {
	return modes[0] + modes[1];
}
static int32_t foreign_nested(int32_t (*cb)(int32_t (*)(int32_t*))) {
	return cb(foreign_first);
}
') or { panic(err) }
	files := {
		'main.v':                             "module main

fn main() {
	match arguments()[1] {
		'module_authority' { case_module_authority() }
		'lengths_and_order' { case_lengths_and_order() }
		'enum_callback_typedefs' { case_enum_callback_typedefs() }
		'enum_callback_calls' { case_enum_callback_calls() }
		'import_alias_const' { case_import_alias_const() }
		else { panic('unknown fixture') }
	}
}
"
		'module_authority.v':                 'module main

import math
import fixture

fn case_module_authority() {
	println(int_str(fixture.score() + int(math.sqrt(4))))
}
'
		'fixture/module_authority.c.v':       'module fixture

pub struct Image {
pub mut:
	id int
}

pub struct TouchCore {
pub mut:
	x int
}

pub type TouchPoint = TouchCore

pub struct Holder {
pub mut:
	images  [12]Image
	touches [8]TouchPoint
}

pub fn score() int {
	mut h := Holder{}
	h.images[0].id = 4
	h.touches[0].x = 5
	return h.images[0].id + h.touches[0].x
}
'
		'lengths_and_order.v':                'module main

import fixture

struct Payload {
	value int
}

type IntPointerCallback = fn ([sizeof(&int)]u8) int
type StructPointerCallback = fn ([sizeof(&Payload)]u8) int

fn int_pointer_size(data [sizeof(&int)]u8) int {
	return data.len
}

fn struct_pointer_size(data [sizeof(&Payload)]u8) int {
	return data.len
}

fn check_pointer_callbacks() {
	int_callback := IntPointerCallback(int_pointer_size)
	struct_callback := StructPointerCallback(struct_pointer_size)
	int_data := [sizeof(&int)]u8{}
	struct_data := [sizeof(&Payload)]u8{}
	assert int_callback(int_data) == sizeof(&int)
	assert struct_callback(struct_data) == sizeof(&Payload)
}

fn case_lengths_and_order() {
	println(int_str(fixture.const_length_score()))
	println(fixture.call())
	check_pointer_callbacks()
	println(fixture.size_score())
}
'
		'fixture/lengths_and_order.c.v':      'module fixture

const max_items = 8
const rows = 6
const cols = 16

pub struct Widget {
mut:
	images [max_items]int
}

pub struct Nested {
mut:
	cells [rows][cols]int
}

pub fn const_length_score() int {
	mut w := Widget{}
	mut n := Nested{}
	w.images[0] = 3
	n.cells[1][2] = 5
	return w.images[0] + n.cells[1][2]
}

pub type Callback = fn ([sizeof(int)]u8) int

fn first_byte(data [sizeof(int)]u8) int {
	return int(data[0])
}

pub fn call() int {
	callback := Callback(first_byte)
	mut data := [sizeof(int)]u8{}
	data[0] = 7
	return callback(data)
}

pub type Bytes = [sizeof(ZSize)]u8

pub struct ZSize {
	value int
}

pub struct ZZHolder {
pub mut:
	data Bytes
}

pub fn size_score() int {
	mut holder := ZZHolder{}
	holder.data[0] = 9
	return int(holder.data[0]) + holder.data.len
}
'
		'enum_callback_typedefs.v':           'module main

import fixture

fn case_enum_callback_typedefs() {
	println(fixture.Mode.one)
	println(fixture.value_callback_size() > 0)
	println(fixture.pointer_callback_size() > 0)
	println(fixture.return_callback_size() > 0)
}
'
		// Distinct enum types require a separate array typedef for each callback.
		'fixture/enum_callback_typedefs.c.v': 'module fixture

pub enum Mode as u32 {
	one
	two
}

pub struct Extent {
	width u32
}

pub type ImportedCallback = fn (handle voidptr, extent &Extent, modes [2]Mode)

pub enum Combiner as i32 {
	keep = 0
	replace = 1
}

pub type ValueCallback = fn (command voidptr, ops [2]Combiner)

pub fn value_callback_size() int {
	return sizeof(ValueCallback)
}

pub enum PointerMode as u32 {
	one
	two
}

pub type PointerCallback = fn (modes &[2]PointerMode)

pub fn pointer_callback_size() int {
	return sizeof(PointerCallback)
}

pub enum ReturnMode as u32 {
	one
	two
}

pub type ReturnCallback = fn () [2]ReturnMode

pub fn return_callback_size() int {
	return sizeof(ReturnCallback)
}
'
		'enum_callback_calls.v':              'module main
import callback_payload
#insert "${header}"

type Callback = fn (modes [2]callback_payload.Mode) int
type NestedCallback = fn (inner Callback) int

fn first(modes [2]callback_payload.Mode) int {
	return int(modes[0]) + int(modes[1])
}
fn invoke(cb fn (modes [2]callback_payload.Mode) int) int {
	return cb([callback_payload.Mode.one, callback_payload.Mode.two]!)
}
fn forward(cb Callback) int {
	return invoke(cb) + 1
}
fn nested(cb fn (inner fn (modes [2]callback_payload.Mode) int) int) int {
	return cb(first)
}
fn first_pointer(modes &[2]callback_payload.Mode) int {
	return int(modes[0]) + int(modes[1])
}
fn invoke_pointer(cb fn (modes &[2]callback_payload.Mode) int) int {
	mut modes := [callback_payload.Mode.one, callback_payload.Mode.two]!
	return cb(&modes)
}
fn make_modes() [2]callback_payload.Mode {
	return [callback_payload.Mode.one, callback_payload.Mode.two]!
}
fn invoke_factory(cb fn () [2]callback_payload.Mode) int {
	modes := cb()
	return int(modes[0]) + int(modes[1])
}
fn C.foreign_invoke(cb fn (modes [2]callback_payload.Mode) i32) i32
fn C.foreign_nested(cb fn (inner fn (modes [2]callback_payload.Mode) i32) i32) i32
fn c_first(modes [2]callback_payload.Mode) i32 {
	return i32(modes[0]) + i32(modes[1])
}
fn c_forward(cb fn (modes [2]callback_payload.Mode) i32) i32 {
	return cb([callback_payload.Mode.one, callback_payload.Mode.two]!) + 1
}
fn check_callback_calls() {
	assert invoke(first) == 26
	assert invoke(Callback(first)) == 26
	assert nested(forward) == 27
	assert nested(NestedCallback(forward)) == 27
	assert invoke_pointer(first_pointer) == 26
	assert invoke_factory(make_modes) == 26
	assert C.foreign_invoke(c_first) == 26
	assert C.foreign_nested(c_forward) == 27
}

type OptionalMaker = fn () ?[2]callback_payload.Mode
type ResultMaker = fn () ![2]callback_payload.Mode

fn make_option() ?[2]callback_payload.Mode {
	return [callback_payload.Mode.one, callback_payload.Mode.two]!
}
fn none_option() ?[2]callback_payload.Mode {
	return none
}
fn make_result() ![2]callback_payload.Mode {
	return [callback_payload.Mode.one, callback_payload.Mode.two]!
}
fn error_result() ![2]callback_payload.Mode {
	return error(\'missing modes\')
}
fn invoke_option(cb fn () ?[2]callback_payload.Mode) int {
	modes := cb() or { return -1 }
	return int(modes[0]) + int(modes[1])
}
fn invoke_result(cb fn () ![2]callback_payload.Mode) int {
	modes := cb() or { return -1 }
	return int(modes[0]) + int(modes[1])
}
fn result_error_message(cb fn () ![2]callback_payload.Mode) string {
	cb() or { return err.msg() }
	return \'ok\'
}

fn case_enum_callback_calls() {
	check_callback_calls()
	assert invoke_option(make_option) == 26
	assert invoke_option(OptionalMaker(make_option)) == 26
	assert invoke_option(none_option) == -1
	assert invoke_option(OptionalMaker(none_option)) == -1
	assert invoke_result(make_result) == 26
	assert invoke_result(ResultMaker(make_result)) == 26
	assert invoke_result(error_result) == -1
	assert invoke_result(ResultMaker(error_result)) == -1
	assert result_error_message(error_result) == \'missing modes\'
	assert result_error_message(ResultMaker(error_result)) == \'missing modes\'
	assert result_error_message(make_result) == \'ok\'
}
'
		// This Mode has a different backing type from the one in fixture.
		'callback_payload/arrays.c.v':        'module callback_payload
pub enum Mode as i32 {
	one = 7
	two = 19
}
'
		'import_alias_const.v':               'module main

import fixture as fx
import fx as otherfx

fn name_size(name [fx /* imported const */ .max_name_size]char) int {
	return name.len
}

fn case_import_alias_const() {
	assert otherfx.max_name_size == 16
	println(name_size([fx.max_name_size /* trailing comment */]char{}))
}
'
		'fixture/import_alias_const.c.v':     'module fixture

pub const max_name_size = u32(256)
'
		'fx/fx.v':                            'module fx
pub const max_name_size = 16
'
	}
	for relative, source in files {
		path := os.join_path(root, relative)
		os.mkdir_all(os.dir(path)) or { panic(err) }
		os.write_file(path, source) or { panic(err) }
	}
	exe_suffix := $if windows { '.exe' } $else { '' }
	bin := os.join_path(root, 'out${exe_suffix}')
	compile := os.exec([@VEXE, root, '-b', 'c', '-o', bin])
	assert compile.exit_code == 0, compile.output
	generated := os.read_file(bin + '.c') or { panic(err) }
	assert generated.contains('Array_fixed_fixture__Image_12'), generated
	assert generated.contains('Array_fixed_fixture__TouchCore_8'), generated
	assert !generated.contains('math__Image'), generated
	assert !generated.contains('math__TouchPoint'), generated
	assert !generated.contains('Array_fixed_math__'), generated
	assert !generated.contains('[max_items]'), generated
	assert !generated.contains('[rows]'), generated
	assert !generated.contains('[cols]'), generated
	assert generated.contains('images[8]'), generated
	assert generated.contains('cells[6][16]'), generated
	size_pos := generated.index('struct fixture__ZSize {') or { -1 }
	typedef_pos := generated.index('typedef u8 Array_fixed_u8_sizeof_fixture__ZSize') or { -1 }
	holder_pos := generated.index('struct fixture__ZZHolder {') or { -1 }
	assert size_pos >= 0, generated
	assert typedef_pos > size_pos, generated
	assert holder_pos > typedef_pos, generated
	assert generated.contains('typedef fixture__Mode Array_fixed_fixture__Mode_2[2];'), generated
	assert generated.contains('Array_fixed_fixture__Combiner_2[2]'), generated
	assert generated.contains('(Array_fixed_fixture__PointerMode_2*)'), generated
	assert generated.contains('typedef _v_ret_Array_fixed_fixture__ReturnMode_2 (*_fn_ptr_'), generated
	assert !generated.contains('Array_fixed_int_2'), generated
	assert generated.contains('typedef struct __Vo_Array_fixed_callback_payload__Mode_2 (*_fn_ptr_'), generated
	assert generated.contains('typedef struct __Vr_Array_fixed_callback_payload__Mode_2 (*_fn_ptr_'), generated
	assert generated.contains('Array_fixed_char_256[256]'), generated
	assert !generated.contains('Array_fixed_char_fx__max_name_size'), generated
	for name, expected in {
		'module_authority':       '11'
		'lengths_and_order':      '8\n7\n17'
		'enum_callback_typedefs': 'one\ntrue\ntrue\ntrue'
		'enum_callback_calls':    ''
		'import_alias_const':     '256'
	} {
		run := os.exec([bin, name])
		assert run.exit_code == 0, '${name}: ${run.output}'
		assert run.output.trim_space() == expected, '${name}: ${run.output}'
	}

	// A second source file gives the alias another meaning. Each length is the one of the import
	// of its own file, and not of the real fx module.
	os.mkdir_all(os.join_path(root, 'second')) or { panic(err) }
	os.write_file(os.join_path(root, 'second', 'second.v'), 'module second
pub const max_name_size = 128
') or { panic(err) }
	os.write_file(os.join_path(root, 'second_import.v'), 'module main
import second as fx
struct SecondNames {
	name [fx.max_name_size]char
	half [fx.max_name_size / 2]char
}
fn second_name_size(name [fx.max_name_size]char) int {
	return name.len
}
fn second_sizes() string {
	names := SecondNames{}
	return "\${names.half.len} \${names.name.len} \${second_name_size([fx.max_name_size]char{})}"
}
') or { panic(err) }
	alias_path := os.join_path(root, 'import_alias_const.v')
	os.write_file(alias_path, files['import_alias_const.v'].replace('	println(name_size(', '	println(second_sizes())
	println(name_size(')) or { panic(err) }
	aliases_bin := os.join_path(root, 'aliases${exe_suffix}')
	aliases := os.exec([@VEXE, '-b', 'c', '-o', aliases_bin, root])
	assert aliases.exit_code == 0, aliases.output
	aliases_run := os.exec([aliases_bin, 'import_alias_const'])
	assert aliases_run.exit_code == 0, aliases_run.output
	assert aliases_run.output.trim_space().split_into_lines() == ['64 128 128', '256'], aliases_run.output
}

fn test_struct_field_const_length_used_from_another_module() {
	// fixture imports other, so other is the module the checker is in when the lengths are
	// folded: every part of `2 * (n + 1)` must still be read in fixture.
	root := fixed_array_write_project('foreign_field_len', 'module fixture

import other

pub const n = 4

pub struct Holder {
pub mut:
	x [n]u8
	y [2 * (n + 1)]u8
}

pub fn other_size() int {
	return other.size()
}
', 'module main

import user
import fixture

fn main() {
	mut c := user.Carrier{}
	c.fill(3)
	println(c.total())
	println(c.h.y.len)
	println(fixture.other_size())
}
')
	defer { os.rmdir_all(root) or {} }
	// Another module declares a const of the same bare name, so `n` does not name one const
	// program-wide; the field must keep the length of its own module's `n`.
	for name, src in {
		'other': 'module other
pub const n = 2
pub fn size() int {
	return n
}
'
		'user':  'module user
import fixture
pub struct Carrier {
pub mut:
	h fixture.Holder
}
pub fn (mut c Carrier) fill(v u8) {
	for k in 0 .. fixture.n {
		c.h.x[k] = v
	}
}
pub fn (c Carrier) total() int {
	mut t := 0
	for v in c.h.x {
		t += v
	}
	return t * 10 + c.h.x.len
}
'
	} {
		os.mkdir_all(os.join_path(root, name)) or { panic(err) }
		os.write_file(os.join_path(root, name, '${name}.v'), src) or { panic(err) }
	}
	bin := os.join_path(root, 'out')
	compile := os.exec([@VEXE, '-b', 'c', '-o', bin, root])
	assert compile.exit_code == 0, compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '124\n10\n2', run.output
}

fn test_const_callback_table_slot_addresses() ! {
	root := testdir.create('v_const_callback_table')!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'main.v')
	os.write_file(src, "module main

const vt = [hi, bye]!
const vtptr = &vt[0]
const second = &vt[1]
const dynamic_table = [make_callback()]!
const dynamic_slot = &dynamic_table[0]

fn make_callback() fn () {
	println('init')
	return hi
}

fn hi() { println('hi') }
fn bye() { println('bye') }

fn main() {
	vtptr[0]()
	second[0]()
	dynamic_slot[0]()
}
")!
	bin := os.join_path(root, 'probe')
	result := os.exec([@VEXE, '-nocache', '-b', 'c', '-keepc', '-o', bin, 'run', src])
	assert result.exit_code == 0, result.output
	assert result.output.trim_space().replace('\r', '') == 'init\nhi\nbye\nhi', result.output
	code := os.read_file(bin + '.c')!
	assert code.contains('const _fn_ptr_void_args_void main__vt[2] = {hi, bye};')
	assert code.contains('const _fn_ptr_void_args_void* const main__vtptr = &main__vt[0];')
	assert code.contains('main__second = &main__vt[1];')
	assert !code.contains('memmove(main__vt,')
}
