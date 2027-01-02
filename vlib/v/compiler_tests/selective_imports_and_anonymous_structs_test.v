import os
import v.cmdexec
import v.tempname

fn selective_import_write_file(root string, rel string, src string) {
	path := os.join_path(root, rel)
	os.mkdir_all(os.dir(path)) or { panic(err) }
	os.write_file(path, src) or { panic(err) }
}

const selective_import_dir = os.join_path(os.vtmp_dir(), 'v_selective_import_${tempname.unique_token()}')

fn selective_import_write_project_with_extra(root string, main_src string, extra_files map[string]string) {
	selective_import_write_file(root, 'v.mod', "Module { name: 'selective_import_test' }\n")
	selective_import_write_file(root, 'mymodules/main_functions.v', 'module mymodules

pub fn add_xy(x int, y int) int {
	return x + y
}

pub fn hidden_xy(x int, y int) int {
	return x * 100 + y
}
')
	selective_import_write_file(root, 'mymodules/submodule/sub_functions.v', 'module submodule

pub fn sub_xy(x int, y int) int {
	return x - y
}
')
	selective_import_write_file(root, 'main.v', main_src)
	for rel, src in extra_files {
		selective_import_write_file(root, rel, src)
	}
}

fn selective_import_compile(root string, bin string) os.Result {
	return cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', root, '-b', 'c', '-o', bin], '', {
		'V3CACHE': os.join_path(root, 'cache')
	})
}

struct SelectiveImportCase {
	name     string
	source   string
	expected string
}

// Compile each project once, but run only the selected group's cases.
fn selective_import_compile_batch(name string, group string, groups map[string][]SelectiveImportCase, extra_files map[string]string) string {
	root := os.join_path(selective_import_dir, name)
	bin := os.join_path(root, 'out')
	if !os.is_file(bin) {
		mut files := extra_files.clone()
		mut calls := []string{}
		for _, cases in groups {
			for case in cases {
				entry := 'case_${case.name}'
				files['${case.name}.v'] = case.source.replace_once('\nfn main() {', '\nfn ${entry}() {')
				calls << "\t\t'${case.name}' { ${entry}() }"
			}
		}
		selective_import_write_project_with_extra(root, "module main\n\nfn main() {\n\tmatch arguments()[1] {\n${calls.join('\n')}\n\t\telse { panic('unknown fixture') }\n\t}\n}\n", files)
		compile := selective_import_compile(root, bin)
		assert compile.exit_code == 0, '${name}: ${compile.output}'
	}
	cases := groups[group] or { panic('unknown selective import group: ${group}') }
	for case in cases {
		run := os.exec([bin, case.name])
		assert run.exit_code == 0, '${case.name}: ${run.output}'
		assert run.output.trim_space() == case.expected, '${case.name}: expected `${case.expected}` in\n${run.output}'
	}
	return os.read_file(bin + '.c') or { panic(err) }
}

fn selective_import_c_case(generated string, name string) string {
	header := '\nvoid case_${name}(void) {\n'
	start := generated.index(header) or { panic('missing C function for ${name}') }
	body := generated[start + header.len..]
	end := body.index('\n}\n') or { panic('missing end of C function for ${name}') }
	return body[..end]
}

fn selective_import_compile_bad(name string, main_src string, extra_files map[string]string) string {
	root := os.join_path(selective_import_dir, name)
	selective_import_write_project_with_extra(root, main_src, extra_files)
	defer { os.rmdir_all(root) or {} }
	bin := os.join_path(root, 'out')
	compile := selective_import_compile(root, bin)
	assert compile.exit_code != 0, '${name}: compile unexpectedly succeeded: ${compile.output}'
	assert !compile.output.contains('C compilation failed'), compile.output
	return compile.output
}

fn selective_import_type_collision_modules() map[string]string {
	return {
		'geometry/geometry.v': 'module geometry

pub struct Point {
pub:
	x int
}

pub struct Size {
pub:
	w int
}

pub type ItemId = int

pub enum Mode {
	on = 7
	off = 8
}

@[flag]
pub enum Perm {
	a
	b
}

pub struct Box[T] {
pub:
	value T
}
'
		'pixels/pixels.v':     'module pixels

pub struct Point {
pub:
	x int
}

pub struct Size {
pub:
	w int
}

pub type ItemId = int

pub enum Mode {
	on = 70
	off = 80
}

@[flag]
pub enum Perm {
	a
	c
	b
}

pub struct Box[T] {
pub:
	other T
}
'
	}
}

fn selective_import_call_cases() []SelectiveImportCase {
	return [
		SelectiveImportCase{'positive', 'module main

import mymodules { add_xy }
import mymodules.submodule { sub_xy }

fn main() {
	println(int_str(add_xy(2, 3)))
	println(int_str(sub_xy(10, 7)))
}
', '5\n3'},
		SelectiveImportCase{'module_alias_variadic_zero_args', 'module main

import logger as log

fn main() {
	println(int_str(log.sum()))
	println(int_str(log.sum(4, 5)))
}
', '0\n9'},
		SelectiveImportCase{'fn_value', 'module main

import mymodules { add_xy }

fn main() {
	f := add_xy
	println(int_str(f(2, 3)))
}
', '5'},
		SelectiveImportCase{'alias', 'module main

import mymodules as mm { add_xy }

fn main() {
	println(int_str(add_xy(4, 5)))
}
', '9'},
	]
}

fn test_selective_import_function_calls_and_values() {
	generated := selective_import_functions('function_calls_and_values')
	positive := selective_import_c_case(generated, 'positive')
	assert positive.contains('mymodules__add_xy(2, 3)'), positive
	assert positive.contains('submodule__sub_xy(10, 7)'), positive

	variadic := selective_import_c_case(generated, 'module_alias_variadic_zero_args')
	assert variadic.contains('logger__sum('), variadic
	assert !variadic.contains('logger__sum(log'), variadic

	fn_value := selective_import_c_case(generated, 'fn_value')
	assert fn_value.contains('mymodules__add_xy'), fn_value
	assert fn_value.contains('f(2, 3)'), fn_value
	// The type name of a function pointer ends with `i64` too.
	assert !fn_value.contains('\ti64 f = mymodules__add_xy'), fn_value

	alias_call := selective_import_c_case(generated, 'alias')
	assert alias_call.contains('mymodules__add_xy(4, 5)'), alias_call
	assert !generated.contains('mm__add_xy'), generated
}

fn selective_import_functions(group string) string {
	mut groups := map[string][]SelectiveImportCase{}
	groups['function_calls_and_values'] = selective_import_call_cases()
	groups['module_homonyms'] = [
		SelectiveImportCase{'json2_decode', 'module main

import json2

struct Config {
	value int
}

fn main() {
	cfg := json2.decode[Config]("{\\"value\\":2}", json2.DecoderOptions{}) or { Config{value: 8} }
	println(int_str(cfg.value))
}
', '0'},
		SelectiveImportCase{'const_ref_file_context', 'module main

import y.other as json

const outer = imported_value
const local_marker = json.Any{
	value: 1
}

fn main() {
	println(int_str(outer.value + local_marker.value))
}
', '42'},
		SelectiveImportCase{'json2_encode_specialized', 'module main

import json2

struct User {
	name string
}

fn main() {
	println(json2.encode(User{name: "x"}, json2.EncoderOptions{}))
}
', 'pure-v'},
		SelectiveImportCase{'fn_value_imported_homonym', 'module main

import a { choose }
import b

fn main() {
	f := choose
	println(int_str(f()))
}
', '11'},
		SelectiveImportCase{'module_homonym_signature', 'module main

import foo

fn value() int {
	return 7
}

fn main() {
	println(int_str(value()))
	println(foo.value())
}
', '7\nfoo'},
		SelectiveImportCase{'module_local_error_method_signature', 'module main

import foo

fn main() {
	err := foo.make_error()
	println(err.str())
}
', 'local'},
	]
	return selective_import_compile_batch('functions', group, groups, {
		'logger/logger.v': 'module logger

pub fn sum(values ...int) int {
	mut total := 0
	for value in values {
		total += value
	}
	return total
}
'
		'json2/decode.v':  'module json2

pub struct DecoderOptions {}

pub fn decode[T](val string, params DecoderOptions) !T {
	_ = val
	_ = params
	return T{}
}
'
		'b.v':             'module main

import json2 as json

const imported_value = json.Any{
	value: 41
}
'
		'json2/json2.v':   'module json2

pub struct Any {
pub:
	value int
}
'
		'y/other/other.v': 'module other

pub struct Any {
pub:
	value int
}
'
		'json2/encode.v':  'module json2

pub struct EncoderOptions {}

pub fn encode[T](value T, options EncoderOptions) string {
	_ = value
	_ = options
	return "pure-v"
}
'
		'a/a.v':           'module a

pub fn choose() int {
	return 11
}
'
		'b/b.v':           'module b

pub fn choose() int {
	return 99
}
'
		'foo/foo.v':       'module foo

pub fn value() string {
	return "foo"
}
'
		'foo/error.v':     'module foo

pub struct Error {
	message string
}

pub fn make_error() Error {
	return Error{
		message: "local"
	}
}

pub fn (err Error) msg() string {
	return err.message
}

pub fn (err Error) str() string {
	return err.msg()
}
'
	})
}

fn test_selective_import_module_homonyms() {
	generated := selective_import_functions('module_homonyms')

	assert generated.contains('json2__decode'), generated

	assert generated.contains('json2__Any'), generated
	assert generated.contains('other__Any'), generated

	assert generated.contains('json2__encode'), generated

	assert generated.contains('a__choose'), generated
	assert !generated.contains('b__choose'), generated

	assert generated.contains('i64 value(void);'), generated
	assert generated.contains('string foo__value(void);'), generated
	assert generated.contains('string foo__value(void) {'), generated
	assert !generated.contains('i64 foo__value(void);'), generated

	assert generated.contains('string foo__Error__msg(foo__Error err)'), generated
	assert generated.contains('return foo__Error__msg(err);'), generated
	assert !generated.contains('string foo__Error__msg(Error err)'), generated
}

fn selective_import_types(group string) string {
	mut groups := map[string][]SelectiveImportCase{}
	groups['generic_file_scope'] = [
		SelectiveImportCase{'generic_clone_selective_import', 'module main

import worker

fn main() {
	println(int_str(worker.use_add[int](0, 2, 3)))
}
', '5'},
		SelectiveImportCase{'explicit_generic_selective_import', 'module main

import util { id }
import other

fn main() {
	println(int_str(id[int](1)))
}
', '1'},
		SelectiveImportCase{'generic_clone_selective_import_fn_value', 'module main

import worker

fn main() {
	println(int_str(worker.use_add_cb[int](0, 2, 3)))
}
', '5'},
		SelectiveImportCase{'generic_clone_selective_import_type_signature', 'module main

import worker

fn main() {
	p := worker.make_point[int](7)
	println(int_str(worker.take_point[int](p, 2) + p.x))
}
', '10'},
		SelectiveImportCase{'generic_struct_field_selective_import', 'module main

import box { Box }
import other

fn main() {
	b := Box[int]{value: 7}
	o := other.Thing{v: 8}
	println(int_str(b.value + o.v))
}
', '15'},
		SelectiveImportCase{'generic_struct_method_signature_selective_import', 'module main

import method_box { Box }
import other

fn main() {
	b := Box[int]{value: 7}
	_ := other.Thing{v: 1}
	println(int_str(b.combine(b.thing)))
}
', '7'},
	]
	groups['type_collisions_and_enum_from'] = selective_import_collision_cases()
	mut extra := {
		'worker/worker.v':   'module worker

import mymodules { add_xy }
import other

pub fn use_add[T](marker T, x int, y int) int {
	_ = marker
	return add_xy(x, y)
}
'
		'other/other.v':     'module other

pub fn add_xy(x int, y int) int {
	return x * 100 + y
}
'
		'util/util.v':       'module util

pub fn id[T](x T) T {
	return x
}
'
		'other/identity.v':  'module other

pub fn id[T](x T) T {
	return x
}
'
		'worker/callback.v': 'module worker

import mymodules { add_xy }
import other

fn takes(cb fn (int, int) int, x int, y int) int {
	return cb(x, y)
}

pub fn use_add_cb[T](marker T, x int, y int) int {
	_ = marker
	return takes(add_xy, x, y)
}
'
		'worker/point.v':    'module worker

import geometry { Point }
import pixels

pub fn make_point[T](x T) Point {
	_ = x
	return Point{
		x: 3
	}
}

pub fn take_point[T](p Point, x T) int {
	_ = x
	return p.x + 4
}
'
		'types/types.v':     'module types

pub struct Thing {
pub:
	v int
}
'
		'other/thing.v':     'module other

pub struct Thing {
pub:
	v int
}
'
		'box/box.v':         'module box

import types { Thing }

pub struct Box[T] {
pub:
	thing Thing
	value T
}
'
		'method_box/box.v':  'module method_box

import types { Thing }

pub struct Box[T] {
pub:
	thing Thing
	value T
}

pub fn (b Box[T]) combine(thing Thing) int {
	return b.value + thing.v
}
'
		'colors/colors.v':   'module colors

pub enum Color {
	red
	blue
}

pub type Hue = Color
'
	}
	for path, source in selective_import_type_collision_modules() {
		extra[path] = source
	}
	return selective_import_compile_batch('types', group, groups, extra)
}

fn test_selective_import_generic_file_scope() {
	generated := selective_import_types('generic_file_scope')

	assert generated.contains('mymodules__add_xy(x, y)'), generated
	assert !generated.contains('other__add_xy(x, y)'), generated

	assert generated.contains('util__id_T_v_int(1)'), generated
	assert !generated.contains('other__id_T_v_int(1)'), generated

	assert generated.contains('worker__takes(mymodules__add_xy, x, y)'), generated
	assert !generated.contains('worker__takes(add_xy, x, y)'), generated
	assert !generated.contains('worker__takes(other__add_xy, x, y)'), generated

	assert generated.contains('geometry__Point worker__make_point_T_v_int(i64 x)'), generated
	assert generated.contains('i64 worker__take_point_T_v_int(geometry__Point p, i64 x)'), generated
	assert !generated.contains('\nPoint worker__make_point_T_v_int(i64 x)'), generated
	assert !generated.contains('\npixels__Point worker__make_point_T_v_int(i64 x)'), generated
	assert !generated.contains('\ni64 worker__take_point_T_v_int(Point p, i64 x)'), generated
	assert !generated.contains('\ni64 worker__take_point_T_v_int(pixels__Point p, i64 x)'), generated

	assert generated.contains('struct box__Box_int'), generated
	assert generated.contains('types__Thing thing;'), generated
	assert !generated.contains('box__Thing thing;'), generated
	assert !generated.contains('other__Thing thing;'), generated

	assert generated.contains('i64 method_box__Box_int__combine(method_box__Box_int b, types__Thing thing)'), generated
	assert !generated.contains('i64 method_box__Box_int__combine(method_box__Box_int b, method_box__Thing thing)'), generated
	assert !generated.contains('i64 method_box__Box_int__combine(method_box__Box_int b, other__Thing thing)'), generated
}

fn test_selective_import_rejections() {
	mut files := selective_import_type_collision_modules()
	files['a/a.v'] = 'module a

pub fn hit() int {
	return 1
}
'
	files['b/b.v'] = 'module b

pub fn hit() int {
	return 2
}
'
	files['hidden_symbol.v'] = 'module main

import mymodules { add_xy }

fn case_hidden_symbol() {
	println(int_str(hidden_xy(2, 3)))
}
'
	files['file_local.v'] = 'module main

import mymodules { add_xy }

fn case_file_local() {
	println(int_str(add_xy(1, 2)))
}
'
	files['file_local_other.v'] = 'module main

fn from_other_file() int {
	return add_xy(3, 4)
}
'
	files['ambiguous_symbol.v'] = 'module main

import a { hit }
import b { hit }

fn case_ambiguous_symbol() {
	println(int_str(hit()))
}
'
	files['ambiguous_unused.v'] = 'module main

import a { hit }
import b { hit }

fn case_ambiguous_unused() {
	println("ok")
}
'
	files['ambiguous_local_homonym/duplicate_with_local.v'] = 'module ambiguous_local_homonym

import a { hit }
import b { hit }

fn hit() int {
	return 3
}

pub fn run() {
	println(int_str(hit()))
}
'
	files['ambiguous_fn_value.v'] = 'module main

import a { hit }
import b { hit }

fn case_ambiguous_fn_value() {
	f := hit
	println(int_str(f()))
}
'
	// A local function cannot silently take priority over a selectively imported homonym.
	files['local_homonym/redefined_function.v'] = 'module local_homonym

import mymodules { add_xy }

fn add_xy(x int, y int) int {
	return x * y
}

pub fn run() {
	println(int_str(add_xy(2, 3)))
}
'
	files['ambiguous_type.v'] = 'module main

import geometry { Point }
import pixels { Point }

fn case_ambiguous_type() {
	p := Point{x: 1}
	println(int_str(p.x))
}
'
	files['ambiguous_enum_selector.v'] = 'module main

import geometry { Mode }
import pixels { Mode }

fn case_ambiguous_enum_selector() {
	mode := Mode.on
	println(int_str(int(mode)))
}
'
	files['enum_selector_authority.v'] = 'module main

import geometry { Mode }
import pixels

fn takes_pixel(mode pixels.Mode) {}

fn case_enum_selector_authority() {
	takes_pixel(Mode.on)
}
'
	files['unselected_type.v'] = 'module main

import geometry { Point }
import pixels

fn use_size(s Size) int {
	return s.w
}

fn case_unselected_type() {
	println("ok")
}
'
	output := selective_import_compile_bad('rejections', 'module main

import ambiguous_local_homonym
import local_homonym

fn main() {
	case_hidden_symbol()
	case_file_local()
	case_ambiguous_symbol()
	case_ambiguous_unused()
	ambiguous_local_homonym.run()
	case_ambiguous_fn_value()
	local_homonym.run()
	case_ambiguous_type()
	case_ambiguous_enum_selector()
	case_enum_selector_authority()
	case_unselected_type()
}
', files)
	assert output.contains('hidden_symbol.v:6:18: error: unknown function: hidden_xy'), output
	assert output.contains('file_local_other.v:4:9: error: unknown function: add_xy'), output
	assert output.contains('ambiguous_symbol.v:4:12: error: ambiguous selective import `hit`'), output
	assert output.contains('ambiguous_symbol.v:7:18: error: ambiguous selective import `hit`'), output
	assert output.contains('ambiguous_unused.v:4:12: error: ambiguous selective import `hit`'), output
	assert output.contains('duplicate_with_local.v:4:12: error: ambiguous selective import `hit`'), output
	assert output.contains('ambiguous_fn_value.v:4:12: error: ambiguous selective import `hit`'), output
	assert output.contains('redefined_function.v:5:4: error: cannot redefine imported function `add_xy`'), output
	assert output.contains('ambiguous_type.v:4:17: error: ambiguous selective import `Point`'), output
	assert output.contains('ambiguous_enum_selector.v:4:17: error: ambiguous selective import `Mode`'), output
	assert output.contains('unselected_type.v:6:15: error: unknown type `Size`'), output
	assert !output.contains('unknown identifier `hit`'), output
	// The compiler prefixes the selected type with the generated project directory name.
	assert output.split_into_lines().any(it.contains('enum_selector_authority.v:9:14: error:')
		&& it.contains('.geometry.Mode` as `pixels.Mode` in argument 1 to `takes_pixel`')), output
}

fn selective_import_collision_cases() []SelectiveImportCase {
	return [
		SelectiveImportCase{'struct_collision', 'module main

import geometry { Point }
import pixels

fn main() {
	p := Point{x: 7}
	println(int_str(p.x))
}
', '7'},
		SelectiveImportCase{'generic_struct_collision', 'module main

import geometry { Box }
import pixels

fn main() {
	b := Box[int]{value: 7}
	p := pixels.Box[int]{other: 8}
	println(int_str(b.value + p.other))
}
', '15'},
		SelectiveImportCase{'alias_collision', 'module main

import geometry { ItemId }
import pixels

fn value(id ItemId) int {
	return int(id)
}

fn main() {
	println(int_str(value(ItemId(9))))
}
', '9'},
		SelectiveImportCase{'enum_collision', 'module main

import geometry { Mode }
import pixels

fn is_on(mode Mode) bool {
	return mode == .on
}

fn main() {
	if is_on(.on) {
		println("on")
	}
}
', 'on'},
		SelectiveImportCase{'enum_from', 'module main

import geometry { Mode }
import pixels

fn main() {
	mode := Mode.from(8) or { panic(err) }
	println(mode)
	string_mode := Mode.from("on") or { panic(err) }
	println(string_mode)
}
', 'off\non'},
		SelectiveImportCase{'qualified_enum_from', 'module main

import colors

fn main() {
	numeric := colors.Color.from(1) or { panic(err) }
	println(numeric)
	text := colors.Color.from("red") or { panic(err) }
	println(text)
}
', 'blue\nred'},
		SelectiveImportCase{'enum_alias_from_string', 'module main

import colors { Hue }

fn main() {
	value := Hue.from("blue") or { panic(err) }
	println(value)
}
', 'blue'},
		SelectiveImportCase{'flag_enum_collision', 'module main

import geometry { Perm }
import pixels

fn main() {
	m := Perm.a | .b
	println(int_str(int(m)))
}
', '3'},
	]
}

fn test_selective_import_type_collisions_and_enum_from() {
	generated := selective_import_types('type_collisions_and_enum_from')
	point := selective_import_c_case(generated, 'struct_collision')
	assert point.contains('geometry__Point p ='), point
	assert !point.contains('pixels__Point p ='), point

	boxes := selective_import_c_case(generated, 'generic_struct_collision')
	assert generated.contains('struct geometry__Box_int'), generated
	assert generated.contains('struct pixels__Box_int'), generated
	assert boxes.contains('geometry__Box_int b ='), boxes
	assert boxes.contains('pixels__Box_int p ='), boxes

	assert generated.contains('return mode == geometry__Mode__on;'), generated
	assert !generated.contains('return mode == pixels__Mode__on;'), generated
	enum_case := selective_import_c_case(generated, 'enum_collision')
	assert enum_case.contains('is_on(geometry__Mode__on)'), enum_case
	assert !enum_case.contains('is_on(pixels__Mode__on)'), enum_case

	assert !generated.contains('unknown__from'), generated

	flags := selective_import_c_case(generated, 'flag_enum_collision')
	// The flags are both represented as C ints, but .b is 2 in geometry and 4 in pixels.
	assert flags.contains(' m = 1 | 2;'), flags
	assert !flags.contains(' m = 1 | 4;'), flags
	assert !flags.contains('Perm.a'), flags
}

// An anonymous struct carries no `pub` of its own and cannot be named from
// anywhere: it is reachable only through the field that declares it, so that
// field's declaration already decided who may see it. The checker used to look it
// up among the private declarations of the module that happens to hold it, and
// reject initializing it from another module:
//
//	error: struct `cli.AnonStruct__..._command_x2e_v_2` was declared as private to
//	module `cli`, so it can not be used inside module `main`
//
// The same field is now `flag.Command.defaults`, used by `v quest`.
const vexe = @VEXE

// naming_generated_types_is_rejected builds `mod_source` once to read back the names
// the compiler made up for its anonymous fields, then tries to name each of them from
// another module. Both steps share one directory because the generated names encode
// the module's source path, so a name read from one temporary tree does not exist in
// another. Reading them is also the point: knowing the name is exactly what an attempt
// to name such a type needs.
fn naming_generated_types_is_rejected(mod_source string, reader_source string) (int, []string) {
	dir := os.join_path(os.vtmp_dir(), 'v_anon_generated_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(os.join_path(dir, 'holder')) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	os.write_file(os.join_path(dir, 'holder', 'holder.v'), mod_source) or { panic(err) }
	src := os.join_path(dir, 'm.v')
	os.write_file(src, reader_source) or { panic(err) }
	c_out := os.join_path(dir, 'm.c')
	gen := os.exec([vexe, '-o', '${c_out}', '${src}'])
	if gen.exit_code != 0 {
		return 0, ['generating C for the reader failed: ${gen.output}']
	}
	text := os.read_file(c_out) or { return 0, ['the generated C could not be read'] }
	mut names := []string{}
	mut pos := 0
	for {
		at := text.index_after('holder__AnonStruct_', pos) or { break }
		start := at + 'holder__'.len
		pos = start
		for pos < text.len && (text[pos].is_alnum() || text[pos] == `_`) {
			pos++
		}
		candidate := 'holder.' + text[start..pos]
		if candidate !in names {
			names << candidate
		}
	}
	if names.len == 0 {
		return 0, []string{}
	}
	// Try every generated name in one build. Each must have its own privacy error.
	mut lines := ['module main', '', 'import holder', '', 'fn main() {']
	for i, generated in names {
		lines << '\ts${i} := ${generated}{}'
		lines << '\tprintln(s${i})'
	}
	lines << '}'
	os.write_file(src, lines.join('\n') + '\n') or { panic(err) }
	res := os.exec([vexe, '-nocolor', '-o', os.join_path(dir, 'm.exe'), src])
	mut accepted := []string{}
	for generated in names {
		if res.exit_code != 1 || !res.output.contains('`${generated}` was declared as private to module `holder`') {
			accepted << '${generated}: ${res.output}'
		}
	}
	return names.len, accepted
}

const holder_module = 'module holder

// Hidden has no `pub`, so only `holder` may name it.
struct Hidden {
pub mut:
	x int
}

// AnonStruct_Secret is named the way the compiler names the aggregates it
// synthesizes, but it is an ordinary private declaration and stays one.
struct AnonStruct_Secret {
pub mut:
	x int
}

pub struct Visible {
pub mut:
	x   int
	cfg struct {
	pub mut:
		on bool
	}
}
'

const anonymous_struct_dir = os.join_path(os.vtmp_dir(), 'v_anon_struct_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(selective_import_dir) or {}
	os.rmdir_all(anonymous_struct_dir) or {}
}

// Compile the valid cross-module literals on first use and run each in its own process.
fn check_anonymous_struct_case(name string, expected string) {
	bin := os.join_path(anonymous_struct_dir, 'm.exe')
	if !os.is_file(bin) {
		selective_import_write_file(anonymous_struct_dir, 'holder/holder.v', holder_module + '
pub fn consume(s struct {
	x int
}) int {
	return s.x
}

pub fn consume_multiple(n int, s struct {
	x, y int
}, label string) int {
	return n + s.x + s.y + label.len
}
')
		selective_import_write_file(anonymous_struct_dir, 'm.v', 'module main

import holder

fn main() {
	match arguments()[1] {
		"field" {
			v := holder.Visible{
				x:   1
				cfg: struct {
					on: true
				}
			}
			println(v.cfg.on)
		}
		"parameter" {
			println(holder.consume(struct {
				x: 42
			}))
		}
		"multiple" {
			println(holder.consume_multiple(1, struct {
				x: 2
				y: 3
			}, "ok"))
		}
		else { panic("unknown anonymous struct case") }
	}
}
')
		build := os.exec([vexe, '-o', bin, os.join_path(anonymous_struct_dir, 'm.v')])
		assert build.exit_code == 0, build.output
		assert !build.output.contains('declared as private'), build.output
	}
	run := os.exec([bin, name])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == expected, run.output
}

fn test_anonymous_struct_field_of_a_public_struct_is_initializable() {
	check_anonymous_struct_case('field', 'true')
}

// Compile on first use and keep the diagnostics alongside this suite's fixtures.
fn anonymous_struct_rejections() string {
	dir := os.join_path(anonymous_struct_dir, 'rejections')
	log := os.join_path(dir, 'errors.txt')
	if output := os.read_file(log) {
		return output
	}
	selective_import_write_file(dir, 'holder/holder.v', holder_module + '
pub fn consume(s AnonStruct_Secret) int {
	return s.x
}

pub struct Settings {
pub:
	cfg struct {
		secret int
	pub:
		on bool
	}
}
')
	selective_import_write_file(dir, 'hidden.v', 'module main

import holder

fn case_hidden() {
	h := holder.Hidden{
		x: 1
	}
	println(h.x)
}
')
	selective_import_write_file(dir, 'named_like_anon.v', 'module main

import holder

fn case_named_like_anon() {
	s := holder.AnonStruct_Secret{
		x: 1
	}
	println(s.x)
}
')
	selective_import_write_file(dir, 'adopt_private.v', 'module main

import holder

fn case_adopt_private() {
	println(holder.consume(struct {
		x: 42
	}))
}
')
	selective_import_write_file(dir, 'private_anon_field.v', 'module main

import holder

fn case_private_anon_field() {
	v := holder.Settings{
		cfg: struct {
			secret: 42
			on: true
		}
	}
	println(v.cfg.on)
}
')
	selective_import_write_file(dir, 'main.v', 'module main

fn main() {
	case_hidden()
	case_named_like_anon()
	case_adopt_private()
	case_private_anon_field()
}
')
	res := os.exec([vexe, '-nocolor', '-o', os.join_path(dir, 'm.exe'), dir])
	assert res.exit_code == 1, res.output
	os.write_file(log, res.output) or { panic(err) }
	return res.output
}

// Both the direct use and the literal passed to consume mention holder.AnonStruct_Secret.
fn assert_anonymous_struct_rejected(location string, message string) {
	output := anonymous_struct_rejections()
	errors := output.split_into_lines().filter(it.contains('${location}: error: '))
	assert errors.any(it.contains(message)), '${location}: expected ${message} in\n${output}'
}

// The exemption is for anonymous structs only: a named struct without `pub` stays
// private to the module that declares it.
fn test_a_named_private_struct_is_still_rejected() {
	assert_anonymous_struct_rejected('hidden.v:6:7', 'declared as private to module `holder`')
}

// The exemption belongs to declarations the compiler synthesized, not to a name
// that looks like one. Nothing stops a module from declaring `AnonStruct_Secret`
// itself, and such a declaration is as private as it was written.
fn test_a_private_struct_named_like_a_synthesized_one_is_still_rejected() {
	assert_anonymous_struct_rejected('named_like_anon.v:6:7', 'declared as private to module `holder`')
}

// The exemption belongs to the literal, not to the declaration. Publishing the
// synthesized declarations instead would let another module name one of them
// outright - the generated names are deterministic, valid identifiers - and so reach
// an anonymous type that only a private field exposes.
fn test_naming_a_generated_anonymous_type_outright_is_rejected() {
	private_anon_holder := 'module holder

// The anonymous type of `secret` is reachable only through a private field.
struct Hidden {
pub mut:
	secret struct {
	pub mut:
		token string
	}
}

pub struct Visible {
pub mut:
	cfg struct {
	pub mut:
		on bool
	}
}

pub fn make() Visible {
	return Visible{}
}
'
	reader := 'module main

import holder

fn main() {
	v := holder.make()
	println(v.cfg.on)
}
'
	found, accepted := naming_generated_types_is_rejected(private_anon_holder, reader)
	// Otherwise the case this test is about would not arise.
	assert found > 0, 'no generated anonymous type names were found in the output'
	assert accepted.len == 0, 'generated anonymous types were nameable from another module: ${accepted}'
}

// Adopting the expected type for a bare `struct { ... }` literal is the other way into
// a private declaration. The adoption used to accept any expected type whose name
// started with `AnonStruct_`, so a public function taking a private one could be
// called with a literal from another module - reaching a type the caller could not
// have named - and the privacy check was then skipped because the literal's own
// generated name is a contextual one.
fn test_a_literal_cannot_stand_in_for_a_private_type_named_like_a_synthesized_one() {
	assert_anonymous_struct_rejected('adopt_private.v:6:25', 'holder.AnonStruct_Secret')
}

// The genuine case still has to work: a parameter whose type really is an anonymous
// struct the parser synthesized takes a literal from another module.
fn test_a_literal_still_fills_a_genuinely_anonymous_parameter() {
	check_anonymous_struct_case('parameter', '42')
}

fn test_anonymous_parameter_fields_are_available_among_other_parameters() {
	check_anonymous_struct_case('multiple', '8')
}

fn test_a_literal_still_cannot_set_a_private_anonymous_struct_field() {
	assert_anonymous_struct_rejected('private_anon_field.v:8:4', 'cannot access private field `secret` of an anonymous struct')
}
