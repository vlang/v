import os
import v.compiler_tests.module_cache_fixture { begin_module_cache_tests, changed_module_cache_objects, compile_module_cache_project, create_module_cache_shipped_project, create_module_cache_vroot, end_module_cache_tests, module_cache_artifact, module_cache_compiler, module_cache_object_hash, module_cache_object_hashes, module_cache_v_string_text, run_module_cache_binary, write_module_cache_file }

fn testsuite_begin() {
	begin_module_cache_tests()
}

fn testsuite_end() {
	end_module_cache_tests()
}

fn test_cached_generic_body_preserves_vmod_pseudo_variables() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_generic_vmod_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'v.mod', "Module { name: 'cache_vmod_body' }\n")
	write_module_cache_file(root, 'origin/origin.v', 'module origin

pub fn module_location[T]() []string {
	_ = sizeof(T)
	return [@VMODROOT, @VMOD_FILE]
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import origin

fn main() {
	location := origin.module_location[int]()
	println(location[0])
	println(location[1].contains("cache_vmod_body"))
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	first_run := run_module_cache_binary(first_output)
	assert first_run == '${os.real_path(root)}\ntrue', first_run
	header_path := module_cache_artifact(cache_dir, 'origin_', '.vh')
	assert header_path.len > 0
	header := os.read_file(header_path) or { panic(err) }
	assert header.contains(module_cache_v_string_text(os.real_path(root))), header
	assert header.contains('cache_vmod_body'), header
	assert !header.contains('@VMODROOT'), header
	assert !header.contains('@VMOD_FILE'), header

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == first_run
}

fn test_cached_generic_body_preserves_vmodroot_source_dir_fallback() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_generic_vmod_fallback_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source_dir := os.join_path(root, 'origin')
	write_module_cache_file(root, 'origin/origin.v', 'module origin

pub fn module_root[T]() string {
	_ = sizeof(T)
	return @VMODROOT
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import origin

fn main() {
	println(origin.module_root[int]())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	first_run := run_module_cache_binary(first_output)
	assert first_run == os.real_path(source_dir), first_run
	header_path := module_cache_artifact(cache_dir, 'origin_', '.vh')
	assert header_path.len > 0
	header := os.read_file(header_path) or { panic(err) }
	assert header.contains(module_cache_v_string_text(os.real_path(source_dir))), header
	assert !header.contains('@VMODROOT'), header

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == first_run
}

fn test_comptime_body_resolves_opaque_relative_insert() {
	$if windows {
		return
	}
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_comptime_insert_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	header_path := os.join_path(root, 'wrapper/api.h')
	write_module_cache_file(root, 'wrapper/api.h', 'static inline int cached_comptime_value(void) {
	return 42;
}
')
	write_module_cache_file(root, 'wrapper/wrapper.v', 'module wrapper

$if !windows {
	#insert "@DIR/api.h"
	fn C.cached_comptime_value() int
}

pub fn value() int {
	$if !windows {
		return C.cached_comptime_value()
	} $else {
		return 0
	}
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import wrapper

fn main() {
	println(wrapper.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	assert module_cache_artifact(cache_dir, 'wrapper_', '.vh') == ''

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_cached_header_preserves_immutable_reference_receiver() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_reference_receiver_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'refbox/refbox.v', 'module refbox

pub struct Item {
pub:
	value int
}

pub fn (item &Item) read() int {
	return item.value
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import refbox

fn main() {
	item := refbox.Item{
		value: 37
	}
	println(item.read())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '37'
	header_path := module_cache_artifact(cache_dir, 'refbox_', '.vh')
	assert header_path.len > 0
	header := os.read_file(header_path) or { panic(err) }
	assert header.contains('fn (item &Item) read() int'), header
	assert !header.contains('fn (mut item Item) read() int'), header

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '37'
}

fn test_cached_header_preserves_immutable_interface_parameter() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_interface_reference_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'contract/contract.v', 'module contract

pub interface Sink {
	put(value &int) int
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import contract

struct Writer {}

fn (writer Writer) put(value &int) int {
	_ = writer
	_ = value
	return 43
}

fn apply(sink contract.Sink, value &int) int {
	return sink.put(value)
}

fn main() {
	value := 1
	println(apply(Writer{}, &value))
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '43'
	header_path := module_cache_artifact(cache_dir, 'contract_', '.vh')
	assert header_path.len > 0
	header := os.read_file(header_path) or { panic(err) }
	assert header.contains('put(arg0 &int) int'), header
	assert !header.contains('put(mut arg0 int) int'), header
	first_hashes := module_cache_object_hashes(cache_dir)

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '43'
	assert changed_module_cache_objects(first_hashes, module_cache_object_hashes(cache_dir)).len == 0
}

fn test_cached_header_preserves_mutable_interface_method_and_parameter() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_interface_mut_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'contract/contract.v', 'module contract

pub interface Writer {
mut:
	write(mut bytes []u8) !int
	write_byte(mut byte &u8) !int
}

pub fn fill(mut writer Writer, mut bytes []u8) !int {
	writer.write(mut bytes)!
	mut byte := unsafe { &bytes[0] }
	return writer.write_byte(mut byte)!
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import contract

struct Device {}

fn (mut device Device) write(mut bytes []u8) !int {
	_ = device
	bytes[0] = 7
	return 1
}

fn (mut device Device) write_byte(mut byte &u8) !int {
	_ = device
	_ = byte
	return 1
}

fn main() {
	mut writer := contract.Writer(Device{})
	mut bytes := [u8(0)]
	contract.fill(mut writer, mut bytes) or { panic(err) }
	println(bytes[0])
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '7'
	header_path := module_cache_artifact(cache_dir, 'contract_', '.vh')
	assert header_path.len > 0
	header := os.read_file(header_path) or { panic(err) }
	assert header.contains('mut:\n\twrite(mut arg0 []u8) !int'), header
	assert header.contains('\twrite_byte(mut arg0 &u8) !int'), header

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '7'
}

fn test_cold_module_cache_preserves_parallel_interface_indexes() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_parallel_interfaces_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'contract/contract.v', 'module contract

pub interface JsonEncoder {
	to_json() string
}

pub interface Alpha {
	a() int
}

pub interface Beta {
	b() int
}

pub interface Gamma {
	c() int
}

pub interface Delta {
	d() int
}

pub interface Epsilon {
	e() int
}

pub interface Zeta {
	f() int
}

pub interface Eta {
	g() int
}

pub struct Null {}

pub fn (null Null) to_json() string {
	_ = null
	return "null"
}

pub fn (null Null) a() int { return 1 }
pub fn (null Null) b() int { return 2 }
pub fn (null Null) c() int { return 3 }
pub fn (null Null) d() int { return 4 }
pub fn (null Null) e() int { return 5 }
pub fn (null Null) f() int { return 6 }
pub fn (null Null) g() int { return 7 }
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import contract

fn total(a contract.Alpha, b contract.Beta, c contract.Gamma, d contract.Delta, e contract.Epsilon, f contract.Zeta, g contract.Eta) int {
	return a.a() + b.b() + c.c() + d.d() + e.e() + f.f() + g.g()
}

fn encode(value contract.JsonEncoder) string {
	return value.to_json()
}

fn main() {
	value := contract.Null{}
	println(encode(value))
	println(total(value, value, value, value, value, value, value))
}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'app')
	compile_module_cache_project(v3_bin, cache_dir, main_file, output)
	assert run_module_cache_binary(output) == 'null\n28'
}

fn test_cold_module_cache_preserves_parallel_monomorph_specs() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_parallel_monomorph_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import x.json2

struct Result {
	success bool
	values  []string
}

fn main() {
	result := json2.decode[Result](r\'{"success":true,"values":["A","B"]}\')!
	println(result.success)
	println(result.values.join(","))
}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'app')
	compile_module_cache_project(v3_bin, cache_dir, main_file, output)
	assert run_module_cache_binary(output) == 'true\nA,B'
}

fn test_cached_interface_implementer_with_embedded_body_has_forward_declaration() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_interface_embedded_body_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'contract/contract.v', 'module contract

pub interface Writer {
mut:
	write(value int) int
}
')
	write_module_cache_file(root, 'writer/writer.v', 'module writer

import contract

pub struct NumberWriter {}

fn identity[T](value T) T {
	return value
}

pub fn (mut sink NumberWriter) write(value int) int {
	_ = sink
	return identity[int](value)
}

pub fn make() contract.Writer {
	return &NumberWriter{}
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import writer

fn main() {
	mut output := writer.make()
	println(output.write(44))
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '44'
	header_path := module_cache_artifact(cache_dir, 'writer_', '.vh')
	assert header_path.len > 0
	header := os.read_file(header_path) or { panic(err) }
	assert header.contains('fn (mut sink NumberWriter) write(value int) int {'), header

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '44'
}

fn test_cached_const_preserves_positional_struct_initializers() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_positional_struct_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'records/records.v', 'module records

pub struct Pair {
pub:
	left  int
	right int
}

const pairs = [Pair{41, 42}]!

pub fn first() int {
	return pairs[0].left
}

pub fn second() int {
	return pairs[0].right
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import records

fn main() {
	println(records.first())
	println(records.second())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '41\n42'
	header_path := module_cache_artifact(cache_dir, 'records_', '.vh')
	assert header_path.len > 0
	header := os.read_file(header_path) or { panic(err) }
	assert header.contains('pairs [1]records.Pair'), header
	assert !header.contains('pairs ='), header
	assert !header.contains('Pair{:'), header

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '41\n42'
}

fn test_cached_const_preserves_escaped_char_literals() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_escaped_chars_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'escaped/escaped.v', 'module escaped

pub const chars = [`\\\\`, `\\n`, `\\t`, `*`]

pub fn backslash() rune {
	return chars[0]
}

pub fn newline() rune {
	return chars[1]
}

pub fn tab() rune {
	return chars[2]
}

pub fn star() rune {
	return chars[3]
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import escaped

fn main() {
	println(int(escaped.backslash()))
	println(int(escaped.newline()))
	println(int(escaped.tab()))
	println(int(escaped.star()))
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '92\n10\n9\n42'
	first_hashes := module_cache_object_hashes(cache_dir)

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '92\n10\n9\n42'
	assert changed_module_cache_objects(first_hashes, module_cache_object_hashes(cache_dir)).len == 0
}

fn test_cached_dynamic_const_array_keeps_object_abi() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_dynamic_const_array_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'validators/validators.v', 'module validators

type Validator = fn (u8) bool

struct Entry {
	value     u8
	validator Validator
}

fn is_a(value u8) bool {
	return value == `a`
}

fn is_b(value u8) bool {
	return value == `b`
}

const entries = [Entry{`a`, is_a}, Entry{`b`, is_b}]

pub fn validate(index int, value u8) bool {
	return entries[index].validator(value)
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import validators

fn main() {
	assert validators.validate(0, `a`)
	assert validators.validate(1, `b`)
	assert !validators.validate(0, `b`)
	println("ok")
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == 'ok'
	header_path := module_cache_artifact(cache_dir, 'validators_', '.vh')
	assert header_path.len > 0
	header := os.read_file(header_path) or { panic(err) }
	assert header.contains('entries []validators.Entry'), header
	assert !header.contains('entries ='), header

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == 'ok'
}

fn test_cached_string_array_const_keeps_inferred_element_type_across_programs() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_string_const_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'words/words.v', "module words

pub const values = ['alpha', 'beta']

pub struct Word {
pub:
	next Level2
}

pub struct Level2 {
pub:
	next Level3
}

pub struct Level3 {
pub:
	next Leaf
}

pub struct Leaf {
pub:
	text string
}

pub fn describe() string {
	return '\${Word{Level2{Level3{Leaf{values[0]}}}}}'
}
")
	first_main := os.join_path(root, 'first_main.v')
	write_module_cache_file(root, 'first_main.v', 'module main

import words

fn main() {
	println(words.values[0])
	println(words.describe())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, first_main, first_output)
	first_result := run_module_cache_binary(first_output)
	assert first_result.starts_with('alpha\n'), first_result
	assert first_result.contains('alpha'), first_result
	header_path := module_cache_artifact(cache_dir, 'words_', '.vh')
	assert header_path.len > 0
	header := os.read_file(header_path) or { panic(err) }
	assert header.contains('pub const values []string'), header
	assert !header.contains('values ='), header

	second_main := os.join_path(root, 'second_main.v')
	write_module_cache_file(root, 'second_main.v', 'module main

import words

fn main() {
	println(words.values[1])
	println(words.describe())
}
')
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, second_main, second_output)
	second_result := run_module_cache_binary(second_output)
	assert second_result.starts_with('beta\n'), second_result
	assert second_result.contains('alpha'), second_result
}

fn test_cached_module_keeps_generic_specializations() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_generic_specialization_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'headers/headers.v', 'module headers

import arrays

pub fn unique(values []string) []string {
	return arrays.uniq(values)
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import headers

fn main() {
	values := headers.unique(["a", "a", "b"])
	assert values == ["a", "b"]
	println("ok")
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == 'ok'
	// Exercise the generic-program cache independently of the exact Cgen plan.
	// A large program can legitimately miss that plan on its first header-only
	// build, while cached module objects already require the cold specializations.
	for path in os.walk_ext(cache_dir, '.stamp') {
		if os.file_name(path).starts_with('program_') && path.ends_with('.c.stamp') {
			os.rm(path) or { panic(err) }
		}
	}

	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', 'V3_CACHE_DISABLE_INCREMENTAL=1',
			'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE=1', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	$if macos {
		// The generic-program development cache is currently enabled only on macOS.
		assert second.output.contains('monomorphize (dependency cache)'), second.output
	} $else {
		assert !second.output.contains('monomorphize (dependency cache)'), second.output
	}
	assert run_module_cache_binary(second_output) == 'ok'
}

fn test_cached_zero_arg_static_generic_call_materializes_body() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_cached_zero_arg_static_generic_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'factory/factory.v', 'module factory

pub struct Box[T] {
pub:
	values []T
}

pub fn Box.new[T]() Box[T] {
	return Box[T]{}
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import factory

struct Item {}

fn main() {
	box := factory.Box.new[Item]()
	println(box.values.len)
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '0'

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '0'
}

fn test_cached_module_preserves_static_declaration_marker_distinction() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_cached_static_marker_distinction_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'factory/factory.v', 'module factory

pub struct Factory {}

pub fn Factory.make() string {
	return "static"
}

pub fn cache__static__reset() string {
	return "ordinary"
}

pub struct Cache__static__State {}

pub fn Cache__static__State.reset__static__now() string {
	return "reversible"
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import factory

fn main() {
	println(factory.Factory.make())
	println(factory.cache__static__reset())
	println(factory.Cache__static__State.reset__static__now())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == 'static\nordinary\nreversible'

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == 'static\nordinary\nreversible'
}

fn test_cached_static_method_keeps_matching_first_parameter() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_cached_static_matching_param_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'factory/factory.v', 'module factory

pub struct Widget {
pub:
	value int
}

pub fn Widget.clone(value Widget) Widget {
	return Widget{
		value: value.value + 1
	}
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import factory

fn main() {
	widget := factory.Widget{
		value: 41
	}
	println(factory.Widget.clone(widget).value)
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_cached_module_shared_global_lock_uses_qualified_storage() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_shared_global_lock_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'guarded/guarded.v', '@[has_globals]
module guarded

__global guarded_items shared []int

pub fn append(value int) {
	lock guarded_items {
		guarded_items << value
	}
}

pub fn count() int {
	return rlock guarded_items {
		guarded_items.len
	}
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', '@[has_globals]
module main

import guarded

__global guarded_items shared []int

fn local_summary() string {
	shared local_items := [41]
	mut summary := ""
	lock local_items {
		local_items << 42
		alias := local_items
		summary = int_str(alias.len) + ":" + int_str(alias[0]) + ":" + int_str(alias[1])
	}
	return summary
}

fn main() {
	guarded.append(42)
	println(guarded.count())
	println(local_summary())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '1\n2:41:42'

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '1\n2:41:42'
}

fn test_cached_header_preserves_noreturn_attribute() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_noreturn_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'terminator/terminator.v', 'module terminator

@[markused; params]
pub struct ExitConfig {
pub:
	code int
}

@[noreturn]
pub fn die() {
	exit(0)
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import terminator

fn value() int {
	terminator.die()
}

fn main() {}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	header_path := module_cache_artifact(cache_dir, 'terminator_', '.vh')
	assert header_path.len > 0
	header := os.read_file(header_path) or { panic(err) }
	assert header.contains('@[noreturn]\npub fn die()'), header
	assert header.contains('@[markused; params]\npub struct ExitConfig {'), header
	assert !header.contains('@[markused; params]\n@[params]\npub struct ExitConfig {'), header
	first_hashes := module_cache_object_hashes(cache_dir)

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert changed_module_cache_objects(first_hashes, module_cache_object_hashes(cache_dir)).len == 0
}

fn test_module_cache_rebuilds_modules_when_builtin_layout_changes() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_builtin_layout_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	create_module_cache_vroot(root)
	write_module_cache_file(root, 'vlib/builtin/cache_probe.v', 'module builtin

pub struct CacheProbe {
pub:
	value int
}
')
	write_module_cache_file(root, 'wrapper/wrapper.v', 'module wrapper

pub fn cached_size() int {
	return int(sizeof(CacheProbe))
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import wrapper

fn main() {
	println("\${wrapper.cached_size()}:\${int(sizeof(CacheProbe))}")
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	first_sizes := run_module_cache_binary(first_output).split(':')
	assert first_sizes.len == 2
	assert first_sizes[0] == first_sizes[1]
	wrapper_stamp := module_cache_artifact(cache_dir, 'wrapper_', '.o.stamp')
	assert wrapper_stamp.len > 0
	stamp := os.read_file(wrapper_stamp) or { panic(err) }
	assert stamp.contains('dependency=') && stamp.contains('builtin_'), stamp

	write_module_cache_file(root, 'vlib/builtin/cache_probe.v', 'module builtin

pub struct CacheProbe {
pub:
	value int
	extra i64
}
')
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	second_sizes := run_module_cache_binary(second_output).split(':')
	assert second_sizes.len == 2
	assert second_sizes[0] == second_sizes[1]
	assert second_sizes[0] != first_sizes[0]
}

fn test_module_cache_reuses_headers_and_rebuilds_only_changed_module() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_project_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}

	write_module_cache_file(root, 'foo/foo.v', 'module foo

pub struct Item {
pub:
	value i64
}

pub const answer = 21

pub fn value() int {
	return answer
}

pub fn unused_but_cached() int {
	return 900
}
')
	write_module_cache_file(root, 'bar/bar.v', 'module bar

import foo

pub fn doubled() int {
	return foo.value() * 2
}

pub fn item_size() int {
	return int(sizeof(foo.Item))
}
')
	write_module_cache_file(root, 'genericmod/genericmod.v', 'module genericmod

pub fn identity[T](value T) T {
	return value
}

pub fn internal_value() int {
	return identity[int](23)
}
')
	write_module_cache_file(root, 'sumcache/sumcache.v', 'module sumcache

pub type Value = int | string

pub fn equal_ints() bool {
	a := Value(1)
	b := Value(1)
	return a == b
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import bar
import genericmod
import sumcache

fn main() {
	println(bar.doubled())
	println(bar.item_size())
	println(genericmod.identity[int](17))
	println(genericmod.internal_value())
	println(sumcache.equal_ints())
}
')

	cache_dir := os.join_path(root, 'cache')
	first_bin := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_bin)
	assert run_module_cache_binary(first_bin) == '42\n8\n17\n23\ntrue'

	first_hashes := module_cache_object_hashes(cache_dir)
	assert first_hashes.keys().any(it.starts_with('foo_'))
	assert first_hashes.keys().any(it.starts_with('bar_'))
	assert first_hashes.keys().any(it.starts_with('genericmod_'))
	assert first_hashes.keys().any(it.starts_with('sumcache_'))
	core_objects := first_hashes.keys().filter(it.starts_with('builtin_')
		|| it.starts_with('strconv_') || it.starts_with('strings_') || it.starts_with('hash_')
		|| it.starts_with('bits_'))
	assert core_objects.len == 1, core_objects.str()
	assert core_objects[0].starts_with('builtin_'), core_objects.str()

	foo_header_path := module_cache_artifact(cache_dir, 'foo_', '.vh')
	assert foo_header_path.len > 0
	foo_header := os.read_file(foo_header_path) or { panic(err) }
	assert foo_header.contains('struct Item')
	assert foo_header.contains('pub const answer = 21')
	assert foo_header.contains('fn value() int')
	assert !foo_header.contains('return answer')
	assert module_cache_artifact(cache_dir, 'hash_', '.vh').len > 0

	write_module_cache_file(root, 'foo/foo.v', 'module foo

pub struct Item {
pub:
	value i64
}

pub const answer = 21

pub fn value() int {
	return 22
}

pub fn unused_but_cached() int {
	return 900
}
')
	second_bin := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_bin)
	assert run_module_cache_binary(second_bin) == '44\n8\n17\n23\ntrue'
	second_hashes := module_cache_object_hashes(cache_dir)
	changed_after_foo := changed_module_cache_objects(first_hashes, second_hashes)
	assert changed_after_foo.len == 1, changed_after_foo.str()
	assert changed_after_foo[0].starts_with('foo_'), changed_after_foo.str()

	write_module_cache_file(root, 'foo/foo.v', 'module foo

pub struct Item {
pub:
	value i64
	extra i64
}

pub const answer = 21

pub fn value() int {
	return 22
}

pub fn unused_but_cached() int {
	return 900
}
')
	layout_bin := os.join_path(root, 'layout')
	compile_module_cache_project(v3_bin, cache_dir, main_file, layout_bin)
	assert run_module_cache_binary(layout_bin) == '44\n16\n17\n23\ntrue'
	layout_hashes := module_cache_object_hashes(cache_dir)
	changed_after_layout := changed_module_cache_objects(second_hashes, layout_hashes)
	assert changed_after_layout.len == 2, changed_after_layout.str()
	assert changed_after_layout[0].starts_with('bar_'), changed_after_layout.str()
	assert changed_after_layout[1].starts_with('foo_'), changed_after_layout.str()

	bar_stamp_path := module_cache_artifact(cache_dir, 'bar_', '.body.stamp')
	assert bar_stamp_path.len > 0
	bar_stamp_before := module_cache_object_hash(bar_stamp_path)
	current_foo_header := os.read_file(foo_header_path) or { panic(err) }
	os.write_file(foo_header_path, current_foo_header + '\n// dependency signature probe\n') or {
		panic(err)
	}
	signature_bin := os.join_path(root, 'signature')
	compile_module_cache_project(v3_bin, cache_dir, main_file, signature_bin)
	assert run_module_cache_binary(signature_bin) == '44\n16\n17\n23\ntrue'
	assert module_cache_object_hash(bar_stamp_path) != bar_stamp_before
	signature_hashes := module_cache_object_hashes(cache_dir)
	// Publishing a new dependency variant preserves the earlier object.
	changed_after_signature := changed_module_cache_objects(layout_hashes, signature_hashes)
	assert changed_after_signature.len == 1, changed_after_signature.str()
	assert changed_after_signature[0].starts_with('bar_'), changed_after_signature.str()
	assert changed_after_signature[0] !in layout_hashes, changed_after_signature.str()

	alternate_main_file := os.join_path(root, 'alternate_main.v')
	write_module_cache_file(root, 'alternate_main.v', 'module main

import foo
import hash

fn main() {
	println(foo.unused_but_cached())
	println(hash.wymum(2, 3))
	println(["a", "b"].join("-"))
}
')
	alternate_bin := os.join_path(root, 'alternate')
	compile_module_cache_project(v3_bin, cache_dir, alternate_main_file, alternate_bin)
	assert run_module_cache_binary(alternate_bin) == '900\n6\na-b'
	alternate_hashes := module_cache_object_hashes(cache_dir)
	assert changed_module_cache_objects(signature_hashes, alternate_hashes).len == 0

	write_module_cache_file(root, 'main.v', "module main

import foo
import genericmod

fn main() {
\tprintln(foo.unused_but_cached())
\tprintln(genericmod.identity[string]('new'))
}
")
	third_bin := os.join_path(root, 'third')
	compile_module_cache_project(v3_bin, cache_dir, main_file, third_bin)
	assert run_module_cache_binary(third_bin) == '900\nnew'
	third_hashes := module_cache_object_hashes(cache_dir)
	assert changed_module_cache_objects(alternate_hashes, third_hashes).len == 0
}

fn test_cached_bundle_imports_do_not_leak_into_user_scope() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_import_scope_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

fn main() {
	_ := strings.new_builder(16)
}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'out')
	result :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', output, main_file])
	assert result.exit_code != 0, result.output
	assert result.output.contains('strings'), result.output
}

fn test_interface_type_id_hash_collision_is_resolved() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_interface_type_id_collision_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

interface CollisionValue {
	value() int
}

struct TZjXQlDs6 {}
struct T2nAMbYQH {}

fn (v TZjXQlDs6) value() int {
	_ = v
	return 1
}

fn (v T2nAMbYQH) value() int {
	_ = v
	return 2
}

fn interface_value(value CollisionValue) int {
	return value.value()
}

fn main() {
	println(interface_value(TZjXQlDs6{}))
	println(interface_value(T2nAMbYQH{}))
	first := CollisionValue(TZjXQlDs6{})
	second := CollisionValue(T2nAMbYQH{})
	println(first is TZjXQlDs6)
	println(first is T2nAMbYQH)
	println(second is TZjXQlDs6)
	println(second is T2nAMbYQH)
}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'out')
	compile_module_cache_project(v3_bin, cache_dir, main_file, output)
	assert run_module_cache_binary(output) == '1\n2\ntrue\nfalse\nfalse\ntrue'
	cached_output := os.join_path(root, 'cached_out')
	cached :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', cached_output, main_file])
	assert cached.exit_code == 0, cached.output
	assert cached.output.contains('monomorphize (cached)'), cached.output
	assert cached.output.contains('cgen (cached)'), cached.output
	assert run_module_cache_binary(cached_output) == '1\n2\ntrue\nfalse\nfalse\ntrue'
}

fn test_generic_program_cache_rehydrates_body_string_literals() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_generic_body_strings_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', "module main

fn identity[T](value T) T {
\treturn value
}

fn main() {
\tprintln(identity('seed'))
\tprintln('initial')
}
")
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == 'seed\ninitial'

	write_module_cache_file(root, 'main.v', "module main

fn identity[T](value T) T {
\treturn value
}

fn main() {
\tprintln(identity('stable'))
\tprintln('before')
}
")
	baseline_output := os.join_path(root, 'baseline')
	compile_module_cache_project(v3_bin, cache_dir, main_file, baseline_output)
	assert run_module_cache_binary(baseline_output) == 'stable\nbefore'

	write_module_cache_file(root, 'main.v', "module main

fn identity[T](value T) T {
\treturn value
}

fn main() {
\tprintln(identity('stable'))
\tprintln('before')
}

// A source-only edit must retain both cached literal definitions.
")
	comment_output := os.join_path(root, 'comment')
	comment :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', comment_output, main_file])
	assert comment.exit_code == 0, comment.output
	assert comment.output.contains('cgen (cached)'), comment.output
	assert run_module_cache_binary(comment_output) == 'stable\nbefore'

	write_module_cache_file(root, 'main.v', "module main

fn identity[T](value T) T {
\treturn value
}

fn main() {
\tprintln(identity('stable'))
\tprintln('after')
}
")
	changed_output := os.join_path(root, 'changed')
	changed :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', changed_output, main_file])
	assert changed.exit_code == 0, changed.output
	assert run_module_cache_binary(changed_output) == 'stable\nafter'
}

fn test_generic_program_cache_invalidates_function_metadata() {
	$if !macos {
		return
	}
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_generic_function_metadata_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', "module main

fn identity[T](value T) T {
	return value
}

@[export: 'v3_cache_export_before']
fn exported_value() int {
	return identity(42)
}

fn main() {
	println(exported_value())
}
")
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	first_symbols := os.exec(['nm', '-gU', first_output])
	assert first_symbols.exit_code == 0, first_symbols.output
	assert first_symbols.output.contains('_v3_cache_export_before'), first_symbols.output
	warm_output := os.join_path(root, 'warm')
	warm :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', warm_output, main_file])
	assert warm.exit_code == 0, warm.output
	assert warm.output.contains('monomorphize (cached)'), warm.output
	assert run_module_cache_binary(warm_output) == '42'

	write_module_cache_file(root, 'main.v', "module main

fn identity[T](value T) T {
	return value
}

@[export: 'v3_cache_export_after']
fn exported_value() int {
	return identity(42)
}

fn main() {
	println(exported_value())
}
")
	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert !second.output.contains('monomorphize (cached)'), second.output
	assert !second.output.contains('monomorphize (dependency cache)'), second.output
	assert run_module_cache_binary(second_output) == '42'
	second_symbols := os.exec(['nm', '-gU', second_output])
	assert second_symbols.exit_code == 0, second_symbols.output
	assert second_symbols.output.contains('_v3_cache_export_after'), second_symbols.output
	assert !second_symbols.output.contains('_v3_cache_export_before'), second_symbols.output
}
