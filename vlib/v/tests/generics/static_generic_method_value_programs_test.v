import os

// A static method value with type arguments, `Row.kind[int]`, has to make its program
// a generic one by itself. These are whole programs in which it is the only generic
// use: another one in the same program, such as a generic call, hides the error.

const sub_module = "module sub

pub struct Row {}

pub fn Row.kind[A]() string {
	return 'sub ' + A.name
}

pub fn inside() string {
	f := Row.kind[int]
	return f()
}
"

// exec_program writes `files`, sources by their path in the program, and runs them.
fn exec_program(name string, files map[string]string) os.Result {
	root := os.join_path(os.vtmp_dir(), 'static_generic_method_value_${os.getpid()}_${name}')
	for path, source in files {
		file := os.join_path(root, path)
		os.mkdir_all(os.dir(file)) or { panic(err) }
		os.write_file(file, source) or { panic(err) }
	}
	defer {
		os.rmdir_all(root) or {}
	}
	return os.exec([@VEXE, 'run', root])
}

// run_program returns the output of the program of `files`.
fn run_program(name string, files map[string]string) string {
	res := exec_program(name, files)
	assert res.exit_code == 0, '${name}: ${res.output}'
	return res.output.trim_space().replace('\r\n', '\n')
}

fn test_static_value_is_the_only_generic_use() {
	assert run_program('local', {
		'main.v': '
struct Row {}

fn Row.kind[A]() string {
	return A.name
}

fn main() {
	f := Row.kind[int]
	println(f())
}
'
	}) == 'int'
}

fn test_static_value_of_an_imported_type() {
	assert run_program('module', {
		'main.v':    '
import sub

fn main() {
	f := sub.Row.kind[int]
	println(f())
}
'
		'sub/sub.v': sub_module
	}) == 'sub int'
}

fn test_static_value_of_a_selectively_imported_type() {
	assert run_program('selective', {
		'main.v':    '
import sub { Row }

fn main() {
	f := Row.kind[int]
	println(f())
}
'
		'sub/sub.v': sub_module
	}) == 'sub int'
}

fn test_static_value_of_an_import_alias() {
	assert run_program('alias', {
		'main.v':    '
import sub as s

fn main() {
	f := s.Row.kind[int]
	println(f())
}
'
		'sub/sub.v': sub_module
	}) == 'sub int'
}

fn test_static_value_of_an_import_alias_next_to_a_type_of_main_with_the_same_name() {
	assert run_program('alias_and_main', {
		'main.v':    '
import sub as s

struct Row {}

fn main() {
	_ := Row{}
	f := s.Row.kind[u8]
	println(f())
}
'
		'sub/sub.v': sub_module
	}) == 'sub u8'
}

fn test_static_value_of_an_import_alias_next_to_a_module_type_with_the_same_name() {
	assert run_program('alias_and_module', {
		'main.v':    '
import sub as s
import oth

fn main() {
	_ := oth.Row{}
	f := s.Row.kind[u8]
	println(f())
}
'
		'oth/oth.v': sub_module.replace('sub', 'oth')
		'sub/sub.v': sub_module
	}) == 'sub u8'
}

fn test_static_values_inside_two_modules_with_types_of_the_same_name() {
	assert run_program('inside_both', {
		'main.v':    '
import sub
import oth

fn main() {
	println(sub.inside())
	println(oth.inside())
}
'
		'oth/oth.v': sub_module.replace('sub', 'oth')
		'sub/sub.v': sub_module
	}) == 'sub int\noth int'
}

fn test_static_value_inside_one_of_two_modules_with_types_of_the_same_name() {
	assert run_program('inside_one', {
		'main.v':    '
import sub
import oth

fn main() {
	_ := oth.Row{}
	println(sub.inside())
}
'
		'oth/oth.v': sub_module.replace('sub', 'oth')
		'sub/sub.v': sub_module
	}) == 'sub int'
}

fn test_static_value_inside_a_module_is_not_the_one_of_main() {
	assert run_program('inside_and_main', {
		'main.v':    "
import sub

struct Row {}

pub fn Row.kind[A]() string {
	return 'main ' + A.name
}

fn main() {
	f := Row.kind[int]
	println(f())
	println(sub.inside())
}
"
		'sub/sub.v': sub_module
	}) == 'main int\nsub int'
}

fn test_static_calls_inside_a_module_are_not_those_of_main() {
	assert run_program('calls_inside_and_main', {
		'main.v':    "
import sub

struct Row {}

fn Row.kind[A]() string {
	return 'main ' + A.name
}

fn Row.plain() string {
	return 'main'
}

fn main() {
	println(Row.kind[int]() + Row.plain())
	println(sub.calls())
	println(sub.generic_inside[u8]())
}
"
		'sub/sub.v': sub_module + "
pub fn Row.plain() string {
	return 'sub'
}

pub fn calls() string {
	return Row.kind[int]() + Row.plain()
}

pub fn generic_inside[T]() string {
	f := Row.kind[T]
	return f() + Row.kind[T]()
}
"
	}) == 'main intmain\nsub intsub\nsub u8sub u8'
}

fn test_static_values_of_different_selective_imports_by_file() {
	assert run_program('selective_by_file', {
		'main.v':    '
module main

import sub { Row }

fn main() {
	f := Row.kind[int]
	println(f())
	println(other())
}
'
		'other.v':   '
module main

import oth { Row }

fn other() string {
	f := Row.kind[int]
	return f()
}
'
		'oth/oth.v': sub_module.replace('sub', 'oth')
		'sub/sub.v': sub_module
	}) == 'sub int\noth int'
}

fn test_static_values_of_every_kind_of_type_and_in_initializers() {
	assert run_program('kinds', {
		'main.v':    '
import kinds as k

struct Al {}

struct Conf {
	f fn () string = k.Al.kind[u16]
}

const col = k.Col.kind[u64]

fn main() {
	_ := Al{}
	println(Conf{}.f())
	println(col())
	box := k.Box.kind[int]
	println(box())
	shape := k.Shape.kind[int]
	println(shape())
	sum := k.Sum.kind[int]
	println(sum())
}
'
		'kinds/k.v': "module kinds

pub struct Row {}

pub fn Row.kind[A]() string {
	return 'row ' + A.name
}

pub type Al = Row

pub enum Col {
	a
}

pub fn Col.kind[A]() string {
	return 'col ' + A.name
}

pub struct Box[T] {
	v T
}

pub fn Box.kind[A]() string {
	return 'box ' + A.name
}

pub interface Shape {
	m()
}

pub fn Shape.kind[A]() string {
	return 'shape ' + A.name
}

pub type Sum = int | string

pub fn Sum.kind[A]() string {
	return 'sum ' + A.name
}
"
	}) == 'row u16\ncol u64\nbox int\nshape int\nsum int'
}

const main_row_module = "
struct Row {}

fn Row.kind[A]() string {
	return 'main ' + A.name
}

fn Row.plain() string {
	return 'main'
}
"

const oth_module = "module oth

pub struct Row {}

pub fn Row.kind[A]() string {
	return 'oth ' + A.name
}

pub fn Row.plain() string {
	return 'oth'
}
"

fn test_static_methods_of_a_type_that_a_module_imports_by_name_are_not_those_of_main() {
	assert run_program('import_in_module_and_main', {
		'main.v':    '
import sub
' + main_row_module + '
fn main() {
	_ := Row{}
	println(sub.value())
}
'
		'oth/oth.v': oth_module
		'sub/sub.v': 'module sub

import oth { Row }

pub fn value() string {
	f := Row.kind[int]
	return f()
}
'
	}) == 'oth int'
	assert run_program('uses_in_module_and_main', {
		'main.v':    '
import sub
' + main_row_module + '
fn main() {
	println(Row.kind[int]() + Row.plain())
	println(sub.values())
	println(sub.calls())
}
'
		'oth/oth.v': oth_module
		'sub/sub.v': "module sub

import oth { Row }

const in_const = Row.kind[u8]

struct Conf {
	f fn () string = Row.kind[u16]
}

fn call(f fn () string) string {
	return f()
}

pub fn values() string {
	f := Row.plain
	return [in_const(), Conf{}.f(), call(Row.kind[u32]), f()].join(', ')
}

pub fn calls() string {
	return Row.kind[int]() + ', ' + Row.plain()
}
"
	}) == 'main intmain\noth u8, oth u16, oth u32, oth\noth int, oth'
}

fn test_static_methods_of_a_type_that_a_file_of_main_imports_by_name() {
	assert run_program('import_in_file_of_main', {
		'main.v':    'module main
' + main_row_module + '
fn main() {
	f := Row.kind[int]
	println(f())
	println(other())
}
'
		'other.v':   "module main

import oth { Row }

fn other() string {
	f := Row.kind[int]
	g := Row.plain
	return [f(), g(), Row.kind[u8](), Row.plain()].join(', ')
}
"
		'oth/oth.v': oth_module
	}) == 'main int\noth int, oth, oth u8, oth'
}

fn test_static_method_that_the_type_of_a_module_lacks_is_not_the_one_of_main() {
	files := {
		'main.v':    '
import sub
' + main_row_module + '
fn main() {
	_ := Row{}
	println(sub.value())
}
'
		'sub/sub.v': 'module sub

pub struct Row {}

pub fn value() string {
	f := Row.kind[int]
	return f()
}
'
	}
	res := exec_program('missing_in_module', files)
	assert res.exit_code != 0, res.output
	assert res.output.contains('sub.v:6:'), res.output
}
