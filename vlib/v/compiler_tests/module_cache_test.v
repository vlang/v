import os
import v.compiler_tests.module_cache_fixture { begin_module_cache_tests, compile_module_cache_project, create_module_cache_shipped_project, create_module_cache_vroot, end_module_cache_tests, module_cache_artifact, module_cache_compiler, module_cache_object_hash, module_cache_object_hashes, run_cached_module_cache_project, run_module_cache_binary, write_module_cache_file }

fn testsuite_begin() {
	begin_module_cache_tests()
}

fn testsuite_end() {
	end_module_cache_tests()
}

// These projects add modules next to the standard library modules.
fn create_isolated_module_cache_shipped_project(name string) string {
	vroot := os.join_path(os.temp_dir(), name)
	os.rmdir_all(vroot) or {}
	create_module_cache_vroot(vroot)
	project := os.join_path(vroot, 'vlib', 'cachefixture')
	os.mkdir_all(project) or { panic(err) }
	return project
}

fn test_program_module_owns_synthetic_helpers_and_native_sources() {
	v_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v_program_module_inputs_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'native.c', 'int native_value(void) {
	return 7;
}
')
	test_file := os.join_path(root, 'sample_test.v')
	write_module_cache_file(root, 'sample_test.v', 'module sample

#include "@DIR/native.c"

fn C.native_value() int

type Key = int | string

fn keys_equal(left Key, right Key) bool {
	return left == right
}

fn test_program_support() {
	assert C.native_value() == 7
	assert keys_equal(Key("ok"), Key("ok"))
}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'sample_test')
	compile_module_cache_project(v_bin, cache_dir, test_file, output)
	assert run_module_cache_binary(output) == ''
}

fn test_inferred_anonymous_struct_stays_in_its_source_module() {
	v_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v_cached_anonymous_struct_owner_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'cachedanon/cachedanon.v', "module cachedanon

fn produce() string {
	return 'owned'
}

pub fn result() string {
	value := struct { item: produce() }
	return value.item
}
")
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import cachedanon

fn main() {
	println(cachedanon.result())
}
')
	cache_dir := os.join_path(root, 'cache')
	assert run_cached_module_cache_project(v_bin, cache_dir, main_file) == 'owned'
	assert run_cached_module_cache_project(v_bin, cache_dir, main_file) == 'owned'
}

fn test_print_v_files_includes_warm_cached_module_sources() {
	v_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v_print_cached_v_files_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	wrapper_file := os.join_path(root, 'wrapper/wrapper.v')
	write_module_cache_file(root, 'wrapper/wrapper.v', 'module wrapper

pub fn value() int {
	return 42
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
	output := os.join_path(root, 'first')
	compile_module_cache_project(v_bin, cache_dir, main_file, output)
	assert os.walk_ext(cache_dir, '.vh').any(os.file_name(it).starts_with('wrapper_'))

	printed :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-silent', '-no-memory-limit', '-print-v-files', main_file])
	assert printed.exit_code == 0, printed.output
	printed_files := printed.output.split_into_lines().filter(it.len > 0).map(os.real_path(it))
	assert os.real_path(main_file) in printed_files
	assert os.real_path(wrapper_file) in printed_files
}

fn test_whole_program_cache_replays_checker_notices() {
	v_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v_cached_checker_notices_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

fn unused_helper() {}

fn main() {}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'app')
	command := 'V3CACHE=${os.quoted_path(cache_dir)} ${os.quoted_path(v_bin)} -no-memory-limit -o ${os.quoted_path(output)} ${os.quoted_path(main_file)}'
	first := os.exec(['env', 'V3CACHE=' + '${cache_dir}', v_bin, '-cc', 'cc', '-show-timings',
		'-enable-globals', '-no-memory-limit', '-o', output, main_file])
	assert first.exit_code == 0, first.output
	assert first.output.count('unused function: `unused_helper`') == 1, first.output
	assert first.output.contains(':3:4: notice: unused function: `unused_helper`'), first.output
	assert !first.output.contains('check (cached)'), first.output

	second := os.exec(['env', 'V3CACHE=' + '${cache_dir}', v_bin, '-cc', 'cc', '-show-timings',
		'-enable-globals', '-no-memory-limit', '-o', output, main_file])
	assert second.exit_code == 0, second.output
	assert second.output.contains('check (cached)'), second.output
	assert second.output.count('unused function: `unused_helper`') == 1, second.output
	assert second.output.contains(':3:4: notice: unused function: `unused_helper`'), second.output
}

fn test_cached_sync_module_uses_preamble_pthread_declarations() {
	v_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_sync_pthread_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import sync

fn main() {
	mut m := sync.new_mutex()
	m.lock()
	m.unlock()
	m.destroy()
	println("V3_CACHE_SYNC_OK")
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	first :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', 'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE=1', v_bin,
			'-cc', 'cc', '-show-timings', '-enable-globals', '-o', first_output, main_file])
	assert first.exit_code == 0, first.output
	assert !first.output.contains('check (cached)'), first.output
	assert run_module_cache_binary(first_output) == 'V3_CACHE_SYNC_OK'

	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', 'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE=1', v_bin,
			'-cc', 'cc', '-show-timings', '-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert second.output.contains('check (cached)'), second.output
	assert second.output.contains('C module plan (cached)'), second.output
	assert second.output.contains('cgen (cached)'), second.output
	assert run_module_cache_binary(second_output) == 'V3_CACHE_SYNC_OK'
}

fn test_module_with_the_word_spec_in_a_comment_is_cached() {
	v_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v_cached_specification_word_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'described/described.v', 'module described

// half is described in the spec
fn half() int {
	return 21
}

pub fn value() int {
	return half() * 2
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import described

fn main() {
	println(described.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	mut miss_reasons := []string{}
	for name in ['first', 'second'] {
		output := os.join_path(root, name)
		build := os.exec(['env', 'V3CACHE=' + '${cache_dir}', 'V3_CACHE_TRACE=1', v_bin, '-cc',
			'cc', '-enable-globals', '-o', output, main_file])
		assert build.exit_code == 0, build.output
		assert run_module_cache_binary(output) == '42'
		miss_reasons << build.output.find_between('module cache miss: module=described reason=',
			'\n').trim_space()
	}
	assert miss_reasons == ['header is missing', '']
}

fn test_warm_cached_module_preserves_runtime_const_dependency_order() {
	v_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v_cached_runtime_const_order_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'ordered/a_consumer.v', 'module ordered

const value = make_value()

fn make_value() int {
	return dependency + 1
}

pub fn result() int {
	return value
}
')
	write_module_cache_file(root, 'ordered/z_dependency.v', 'module ordered

const dependency = make_dependency()

fn make_dependency() int {
	return 41
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import ordered

fn main() {
	println(ordered.result())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_warm_cached_empty_interface_str_without_boxes_compiles() {
	// With builtin cached, this test program boxes nothing into an interface, and
	// every struct of the cached headers implements the empty interface, C structs
	// such as `C.GC_stack_base` too. Their auto-str branches did not compile.
	v_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v_cached_empty_interface_str_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	test_file := os.join_path(root, 'holder_test.v')
	write_module_cache_file(root, 'holder_test.v', "interface Anything {}

struct Holder {
	value Anything
}

fn test_unset_interface_field_is_nil() {
	assert '\${Holder{}.value}' == 'nil'
}
")
	cache_dir := os.join_path(root, 'cache')
	for name in ['cold', 'warm'] {
		output := os.join_path(root, name)
		compile_module_cache_project(v_bin, cache_dir, test_file, output)
		run_module_cache_binary(output)
	}
}

fn test_warm_cached_module_keeps_the_str_of_a_value_that_it_boxes() {
	// FlagSet.duration puts a DurationValue in an interface. With flag cached, its body
	// is not in the program, whose dispatcher of Value.str had no case for that type.
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_cached_module_boxed_str_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	test_file := os.join_path(root, 'duration_test.v')
	write_module_cache_file(root, 'duration_test.v', "import flag
import time

fn test_duration_flag() {
	mut fs := flag.new_flag_set('demo', .continue_on_error)
	d := fs.duration('d', time.second, 'timeout')
	fs.parse(['-d', '1m2s'])!
	assert d.value == 62 * time.second
}
")
	cache_dir := os.join_path(root, 'cache')
	for name in ['cold', 'warm'] {
		output := os.join_path(root, name)
		compile_module_cache_project(v3_bin, cache_dir, test_file, output)
		run_module_cache_binary(output)
	}
}

fn test_cached_program_preserves_selective_import_call_target() {
	v_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v_cached_selective_import_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'calc/calc.v', 'module calc

pub fn log(value int) int {
	return value + 1
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import calc { log }

fn main() {
	println(log(41))
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_cached_generic_operator_through_alias_retains_body() {
	v_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v_cached_generic_alias_op_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'numdef/numdef.v', 'module numdef

pub struct Number[T] {
pub:
	value T
}

pub fn (a Number[T]) + (b Number[T]) Number[T] {
	return Number[T]{
		value: a.value + b.value
	}
}

pub type IntNumber = Number[int]

pub fn make(v int) IntNumber {
	return IntNumber(Number[int]{
		value: v
	})
}
')
	// `calc` performs the generic `+` operator through the imported alias
	// `numdef.IntNumber`. The operand resolves to the alias name (no `[`), so the
	// cache must unwrap it to keep this body; a declaration-only header cannot
	// recreate the `Number[int]` operator specialization on a warm build.
	write_module_cache_file(root, 'calc/calc.v', 'module calc

import numdef

pub fn total(a numdef.IntNumber, b numdef.IntNumber) int {
	c := a + b
	return c.value
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import numdef
import calc

fn main() {
	println(calc.total(numdef.make(20), numdef.make(22)))
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'

	calc_headers := os.walk_ext(cache_dir, '.vh').filter(os.file_name(it).starts_with('calc_'))
	assert calc_headers.len > 0, 'no calc module header was cached'
	mut retained_body := false
	for header_path in calc_headers {
		if (os.read_file(header_path) or { '' }).contains('a + b') {
			retained_body = true
		}
	}
	assert retained_body, 'calc header dropped the aliased generic operator body: ${calc_headers.str()}'

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_cached_header_preserves_mutable_pointer_parameters() {
	v_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v_cached_mut_pointer_param_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'wrapper/wrapper.v', 'module wrapper

pub fn write_byte(mut bytes &u8, value u8) {
	bytes[0] = value
}

pub fn terminate(mut bytes &u8) {
	write_byte(mut bytes, `Z`)
	bytes[1] = 0
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import wrapper

fn main() {
	mut storage := [2]u8{}
	mut bytes := unsafe { &storage[0] }
	wrapper.terminate(mut bytes)
	assert storage[0] == `Z`
	assert storage[1] == 0
	println("ok")
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == 'ok'
	header_path := module_cache_artifact(cache_dir, 'wrapper_', '.vh')
	assert header_path.len > 0
	header := os.read_file(header_path) or { panic(err) }
	assert header.contains('pub fn write_byte(mut bytes &u8, value u8)'), header
	assert header.contains('pub fn terminate(mut bytes &u8)'), header

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == 'ok'
}

// check_warm_cached_interface_dispatch builds a program whose only dispatch
// through `Sink` happens inside the cached `sinks` module, after an earlier
// program warmed that module's object without ever reaching the dispatch.
fn check_warm_cached_interface_dispatch(name string, sink_type string, sink_decl string) {
	v_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v_cached_iface_dispatch_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	old_vmodules := os.getenv_opt('VMODULES')
	os.setenv('VMODULES', os.join_path(root, 'vmods'), true)
	defer {
		if value := old_vmodules {
			os.setenv('VMODULES', value, true)
		} else {
			os.unsetenv('VMODULES')
		}
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'vmods/sinks/sinks.v', 'module sinks

${sink_decl}

pub struct Holder {
pub mut:
	s ${sink_type}
}

struct Worker {
mut:
	s ${sink_type}
}

fn (mut w Worker) go_put() string {
	return w.s.put(41)
}

pub fn (mut h Holder) drive() string {
	mut w := Worker{
		s: h.s
	}
	return w.go_put()
}
')
	program := 'module main

import sinks

struct MySink {}

fn (mut m MySink) put(x int) string {
	return "got \${x + 1}"
}

fn new_holder() &sinks.Holder {
	return &sinks.Holder{
		s: MySink{}
	}
}
'
	write_module_cache_file(root, 'p1/main.v', program + '
fn main() {
	h := new_holder()
	println(voidptr(h) != unsafe { nil })
}
')
	write_module_cache_file(root, 'p2/main.v', program + '
fn main() {
	mut h := new_holder()
	println(h.drive())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v_bin, cache_dir, os.join_path(root, 'p1', 'main.v'),
		first_output)
	assert run_module_cache_binary(first_output) == 'true'
	// `sinks` is now header-only, so `MySink.put` has no caller in the warm AST.
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v_bin, cache_dir, os.join_path(root, 'p2', 'main.v'),
		second_output)
	assert run_module_cache_binary(second_output) == 'got 42'
}

fn test_warm_cached_interface_dispatch_keeps_program_implementers() {
	check_warm_cached_interface_dispatch('plain', 'Sink', 'pub interface Sink {
mut:
	put(x int) string
}')
}

fn test_warm_cached_generic_interface_dispatch_keeps_program_implementers() {
	check_warm_cached_interface_dispatch('generic', 'Sink[int]', 'pub interface Sink[T] {
mut:
	put(x T) string
}')
}

// module_cache_metric_paths reads the file list of a `-v` metric line. The report
// shortens paths below HOME to `~`, which CI's temporary directories are.
fn module_cache_metric_paths(line string) []string {
	home := os.home_dir()
	mut paths := []string{}
	for item in line.all_after(':').trim_space().split(' ') {
		if item.len == 0 {
			continue
		}
		paths << if item == '~' {
			home
		} else if item.starts_with('~/') || item.starts_with('~\\') {
			home + item[1..]
		} else {
			item
		}
	}
	return paths
}

fn test_module_cache_reuses_and_invalidates_whole_program_cgen_plan() {
	v_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_cgen_plan_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'cached/cached.v', 'module cached

pub fn value() int {
	return 40
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import cached

fn identity[T](value T) T {
	return value
}

fn main() {
	println(identity(cached.value() + 2))
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	first :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', first_output, main_file])
	assert first.exit_code == 0, first.output
	assert !first.output.contains('check (cached)'), first.output
	assert !first.output.contains('cgen (cached)'), first.output
	assert !first.output.contains('monomorphize (cached)'), first.output
	assert run_module_cache_binary(first_output) == '42'

	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v_bin, '-showcc', '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert second.output.contains('check (cached)'), second.output
	assert second.output.contains('markused (cached)'), second.output
	assert second.output.contains('transform (cached)'), second.output
	assert second.output.contains('annotate types (cached)'), second.output
	assert second.output.contains('C module plan (cached)'), second.output
	assert second.output.contains('cgen (cached)'), second.output
	assert second.output.contains('monomorphize (cached)'), second.output
	assert second.output.contains('> cc '), second.output
	assert !second.output.contains('tcc.exe'), second.output
	assert run_module_cache_binary(second_output) == '42'

	write_module_cache_file(root, 'main.v', 'module main

import cached

fn identity[T](value T) T {
	return value
}

fn main() {
	println(identity(cached.value() + 3))
}
')
	changed_output := os.join_path(root, 'changed')
	changed :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', changed_output, main_file])
	assert changed.exit_code == 0, changed.output
	assert !changed.output.contains('check (cached)'), changed.output
	assert !changed.output.contains('cgen (cached)'), changed.output
	assert !changed.output.contains('monomorphize (cached)'), changed.output
	assert run_module_cache_binary(changed_output) == '43'

	write_module_cache_file(root, 'cached/cached.v', 'module cached

pub fn value() int {
	return 41
}
')
	changed_module_output := os.join_path(root, 'changed_module')
	changed_module :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', changed_module_output, main_file])
	assert changed_module.exit_code == 0, changed_module.output
	assert !changed_module.output.contains('check (cached)'), changed_module.output
	assert !changed_module.output.contains('cgen (cached)'), changed_module.output
	assert !changed_module.output.contains('monomorphize (cached)'), changed_module.output
	assert run_module_cache_binary(changed_module_output) == '44'
}

fn test_native_callback_definition_disables_module_cache_split() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v_cached_native_callback_definition_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'wrapper/wrapper.v', 'module wrapper

#insert "@DIR/api.h"

pub fn value() int {
	return 42
}
')
	write_module_cache_file(root, 'wrapper/api.h', 'int cached_apply(int (*cb)(int), int value) {
	return cb(value);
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
	compile_module_cache_project(v_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
	// Function-pointer syntax does not make an ungated external definition safe to
	// localize. Keep the module monolithic instead of changing its C linkage.
	assert module_cache_artifact(cache_dir, 'wrapper_', '.o').len == 0
}

fn test_cached_capturing_callbacks_keep_their_own_adapters() {
	$if !linux && !macos {
		return
	}
	v_bin := module_cache_compiler()
	root := create_isolated_module_cache_shipped_project('v_cached_callback_adapters_${os.getpid()}')
	defer { os.rmdir_all(os.dir(os.dir(root))) or {} }
	// libc supplies the C caller, so there are no custom native inputs that
	// could disable module caching before the callback adapters are generated.
	// The sibling module is shipped in this vroot, so warm builds read its header.
	write_module_cache_file(os.dir(root), 'callbackprobe/probe.c.v', 'module callbackprobe

fn C.bsearch(key voidptr, base voidptr, count uint, size uint, compare fn (voidptr, voidptr) int) voidptr

pub fn result(offset int) int {
	key := 42
	values := [45]!
	found := C.bsearch(&key, &values[0], 1, sizeof(int), fn [offset] (left voidptr, right voidptr) int {
		return unsafe { *(&int(left)) - *(&int(right)) } + offset
	})
	assert found != unsafe { nil }
	return unsafe { *(&int(found)) }
}
')
	cache_dir := os.join_path(root, 'cache')
	mut first_object := ''
	mut first_hash := u64(0)
	for phase in ['cold', 'warm', 'repeat', 'edited'] {
		// Changing the entry module's literals changes the generated callback
		// names while the imported module's cached object remains reusable.
		extra := if phase == 'cold' {
			'identity := fn (value int) int { return value }\nassert identity(3) == 3\n'
		} else {
			''
		}
		base := if phase == 'edited' { 4 } else { 3 }
		name := if phase == 'cold' { 'cold.c.v' } else { 'warm.c.v' }
		source := os.join_path(root, name)
		write_module_cache_file(root, name, 'import callbackprobe

fn main() {
	${extra}
	base := ${base}
	key := 4
	values := [${base + 4}]!
	found := C.bsearch(&key, &values[0], 1, sizeof(int), fn [base] (left voidptr, right voidptr) int {
		return unsafe { *(&int(left)) - *(&int(right)) } + base
	})
	assert found != unsafe { nil }
	assert unsafe { *(&int(found)) } == ${base + 4}
	assert callbackprobe.result(3) == 45
	println("ok")
}
')
		output := os.join_path(root, phase)
		compiled := os.exec(['env', 'V3CACHE=${cache_dir}', 'VFLAGS=', 'VOSARGS=', 'CFLAGS=', 'LDFLAGS=',
			'V3_INTERNAL_CACHE_FORCE_SOURCE=', 'V3_CACHE_FORCE_SOURCE=',
			'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE=1', v_bin, '-no-retry-compilation', '-cc', 'cc',
			'-gc', 'none', '-show-timings', '-o', output, source])
		assert compiled.exit_code == 0, '${phase}: ${compiled.output}'
		object := module_cache_artifact(cache_dir, 'callbackprobe_', '.o')
		assert object.len > 0, '${phase}: no cached callback module'
		if phase == 'cold' {
			first_object = object
			first_hash = module_cache_object_hash(object)
		} else {
			header := module_cache_artifact(cache_dir, 'callbackprobe_', '.vh')
			assert header.len > 0 && compiled.output.contains(os.file_name(header)), compiled.output
			assert !compiled.output.contains('Caching module callbackprobe...'), compiled.output
			assert object == first_object
			assert module_cache_object_hash(object) == first_hash
		}
		// Both the program-owned and cached-module-owned captured callbacks run.
		assert run_module_cache_binary(output) == 'ok'
	}
}

// An input reached through a symlink names the VROOT differently from cgen, which
// works from real source paths. Paths written to cached headers then stopped
// matching the shipped ABI helpers, so a warm build selected another libc preamble
// and rebuilt every module from source.
fn test_warm_build_through_symlinked_vroot_reuses_cached_modules() {
	$if !linux && !macos {
		return
	}
	v_bin := module_cache_compiler()
	project := create_isolated_module_cache_shipped_project('v_symlinked_vroot_${os.getpid()}')
	vroot := os.dir(os.dir(project))
	link := vroot + '_link'
	os.rm(link) or {}
	os.symlink(vroot, link) or { panic(err) }
	defer {
		os.rm(link) or {}
		os.rmdir_all(vroot) or {}
	}
	write_module_cache_file(os.dir(project), 'symlinkprobe/probe.v', 'module symlinkprobe

pub fn value() int {
	return 7
}
')
	cache_dir := os.join_path(project, 'cache')
	mut first_object := ''
	for phase in ['cold', 'warm'] {
		// A different program needs the module objects again. Rebuilding an
		// identical one would reuse the whole program and never look them up.
		source := os.join_path(link, 'vlib', 'cachefixture', '${phase}.v')
		write_module_cache_file(os.dir(source), os.file_name(source), 'import symlinkprobe

fn main() {
	println(symlinkprobe.value() + ${if phase == 'cold' { 0 } else { 1 }})
}
')
		output := os.join_path(project, phase)
		compiled := os.exec(['env', 'V3CACHE=${cache_dir}', 'VFLAGS=', 'VOSARGS=', 'CFLAGS=', 'LDFLAGS=',
			'V3_INTERNAL_CACHE_FORCE_SOURCE=', 'V3_CACHE_FORCE_SOURCE=',
			'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE=1', v_bin, '-no-retry-compilation', '-cc', 'cc',
			'-gc', 'none', '-show-timings', '-o', output, source])
		assert compiled.exit_code == 0, '${phase}: ${compiled.output}'
		object := module_cache_artifact(cache_dir, 'symlinkprobe_', '.o')
		assert object.len > 0, '${phase}: no cached module object'
		if phase == 'cold' {
			first_object = object
		} else {
			// A missed object restarts the build from source. That build can find
			// the object again by its C, so only the restart reveals the miss.
			assert compiled.output.count('=== V compiler benchmark ===') == 1, compiled.output
			assert !compiled.output.contains('Caching module '), compiled.output
			assert object == first_object
		}
		assert run_module_cache_binary(output) == if phase == 'cold' { '7' } else { '8' }
	}
}

fn test_opaque_headers_preserve_include_search_names_without_cache() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_include_search_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'wrapper/include/cached_value.h', '#define CACHED_VALUE 42\n')
	write_module_cache_file(root, 'wrapper/wrapper.v', 'module wrapper

#flag -I @DIR/include
#include "cached_value.h"

pub fn value() int {
	return C.CACHED_VALUE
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
	compile_module_cache_project(v_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	// The native compiler resolves the original include through -I. V cannot
	// infer ownership from that header, so no cached V interface is published.
	assert module_cache_artifact(cache_dir, 'wrapper_', '.vh') == ''

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_cached_unused_callback_declaration_emits_fn_pointer_typedef() {
	v_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_unused_callback_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'wrapper/wrapper.v', 'module wrapper

pub fn apply(cb fn (int) int, value int) int {
	return cb(value)
}

pub fn value() int {
	return 42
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
	compile_module_cache_project(v_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_program_wrappers_do_not_contaminate_shared_module_objects() {
	v_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_program_wrappers_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	first_main := os.join_path(root, 'first_main.v')
	write_module_cache_file(root, 'first_main.v', 'module main

struct Worker {}

fn (w Worker) value() int {
	return 42
}

fn main() {
	w := Worker{}
	callback := w.value
	println(callback())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v_bin, cache_dir, first_main, first_output)
	assert run_module_cache_binary(first_output) == '42'
	first_builtin_objects :=
		module_cache_object_hashes(cache_dir).keys().filter(it.starts_with('builtin_'))
	assert first_builtin_objects.len > 0

	second_main := os.join_path(root, 'second_main.v')
	write_module_cache_file(root, 'second_main.v', 'module main

fn main() {
	println(42)
}
')
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v_bin, cache_dir, second_main, second_output)
	assert run_module_cache_binary(second_output) == '42'
	// The object of `builtin` was compiled without the method-value wrapper of the
	// first program, which calls a function of that program, so the second program
	// links the same object instead of building one of its own.
	second_builtin_objects :=
		module_cache_object_hashes(cache_dir).keys().filter(it.starts_with('builtin_'))
	assert second_builtin_objects.sorted() == first_builtin_objects.sorted()
	builtin_sources := os.walk_ext(cache_dir, '.c').filter(os.file_name(it).starts_with('builtin_'))
	assert builtin_sources.len > 0
	for builtin_source in builtin_sources {
		// The prototype of `Worker.value` and the context type of the wrapper may
		// remain: a declaration emits nothing. The wrapper itself must be gone.
		source := os.read_file(builtin_source) or { panic(err) }
		assert !source.contains('_mvwrap_'), builtin_source
	}
}

fn test_stateful_native_module_bypasses_module_cache() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_stateful_native_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'native/native.v', 'module native

#include "@DIR/native.c"

fn C.native_value() int

pub fn value() int {
	identity := fn (value int) int {
		return value
	}
	return identity(C.native_value())
}
')
	write_module_cache_file(root, 'native/native.c', 'static int native_state = 40;

int native_value(void) {
	return ++native_state;
}
')
	write_module_cache_file(root, 'cached/cached.v', 'module cached

pub fn value() int {
	return 1
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import cached
import native

fn main() {
	println(cached.value() + native.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	assert module_cache_artifact(cache_dir, 'cached_', '.o').len == 0
	assert module_cache_artifact(cache_dir, 'native_', '.o').len == 0
	native_header := module_cache_artifact(cache_dir, 'native_', '.vh')
	assert native_header.len == 0

	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert run_module_cache_binary(second_output) == '42'
	assert module_cache_artifact(cache_dir, 'cached_', '.o').len == 0
	assert module_cache_artifact(cache_dir, 'native_', '.o').len == 0
	// Check the cache's parse accounting with a separate eligible program.
	write_module_cache_file(root, 'main.v', 'module main

fn main() {
	values := [1, 2]
	println(values.len)
}
')
	metrics_output := os.join_path(root, 'metrics')
	compile_module_cache_project(v_bin, cache_dir, main_file, metrics_output)
	metrics := os.exec(['env', 'V3CACHE=' + '${cache_dir}', v_bin, '-v', '-cc', 'cc', '-show-timings',
		'-enable-globals', '-o', metrics_output, main_file])
	assert metrics.exit_code == 0, metrics.output
	assert run_module_cache_binary(metrics_output) == '2'
	assert metrics.output.split_into_lines().any(it.trim_space().starts_with('parse .vh')), metrics.output
	assert metrics.output.split_into_lines().any(it.trim_space().starts_with('parse .v')), metrics.output
	vh_lines := metrics.output.split_into_lines().filter(it.contains('parsed .vh files'))
	assert vh_lines.len == 1, metrics.output
	fields := vh_lines[0].fields()
	assert fields.len >= 4 && fields[3].int() > 0, metrics.output
	vh_file_lines :=
		metrics.output.split_into_lines().filter(it.trim_space().starts_with('.vh files:'))
	assert vh_file_lines.len == 1, metrics.output
	vh_files := module_cache_metric_paths(vh_file_lines[0])
	assert vh_files.len == fields[3].int(), metrics.output
	assert vh_files.all(it.ends_with('.vh')), metrics.output
	mut expected_vh_lines := 0
	for path in vh_files {
		vh_source := os.read_file(path) or { panic(err) }
		expected_vh_lines += vh_source.count('\n') + if vh_source.ends_with('\n') { 0 } else { 1 }
	}
	parsed_vh_line_metrics :=
		metrics.output.split_into_lines().filter(it.contains('parsed .vh lines'))
	assert parsed_vh_line_metrics.len == 1, metrics.output
	vh_line_fields := parsed_vh_line_metrics[0].fields()
	assert vh_line_fields.len >= 5 && vh_line_fields[3].int() == expected_vh_lines, metrics.output
	v_lines := metrics.output.split_into_lines().filter(it.contains('parsed .v files'))
	assert v_lines.len == 1, metrics.output
	v_fields := v_lines[0].fields()
	assert v_fields.len >= 4 && v_fields[3].int() > 0, metrics.output
	v_file_lines :=
		metrics.output.split_into_lines().filter(it.trim_space().starts_with('.v files:'))
	assert v_file_lines.len == 1, metrics.output
	v_files := module_cache_metric_paths(v_file_lines[0])
	assert v_files.len == v_fields[3].int(), metrics.output
	assert v_files == [main_file], metrics.output
	mut expected_v_lines := 0
	for path in v_files {
		v_source := os.read_file(path) or { panic(err) }
		expected_v_lines += v_source.count('\n') + if v_source.ends_with('\n') { 0 } else { 1 }
	}
	parsed_v_line_metrics := metrics.output.split_into_lines().filter(it.contains('parsed .v lines'))
	assert parsed_v_line_metrics.len == 1, metrics.output
	line_fields := parsed_v_line_metrics[0].fields()
	assert line_fields.len >= 5 && line_fields[3].int() == expected_v_lines, metrics.output
}

fn test_static_storage_header_disables_module_cache_split() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_static_header_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'state.h', '#ifndef V3_STATIC_HEADER_STATE_H
#define V3_STATIC_HEADER_STATE_H

static int v_static_header_state = 40;

static __attribute__((noinline)) int v_static_header_next(void) {
	return ++v_static_header_state;
}

#endif
')
	write_module_cache_file(root, 'native/native.v', 'module native

#include "@DIR/../state.h"

fn C.v_static_header_next() int

pub fn next() int {
	return C.v_static_header_next()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import native

fn C.v_static_header_next() int

fn main() {
	println(native.next() + C.v_static_header_next())
}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'program')
	compile_module_cache_project(v_bin, cache_dir, main_file, output)
	assert run_module_cache_binary(output) == '83'
	assert module_cache_artifact(cache_dir, 'native_', '.o').len == 0
}

fn test_private_static_storage_header_bypasses_module_cache() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_private_static_header_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'native/state.h', '#ifndef V3_PRIVATE_STATIC_HEADER_STATE_H
#define V3_PRIVATE_STATIC_HEADER_STATE_H

static int v_private_static_header_state = 40;

static __attribute__((noinline)) int v_private_static_header_next(void) {
	return ++v_private_static_header_state;
}

#endif
')
	write_module_cache_file(root, 'native/native.v', 'module native

#include "@DIR/state.h"

fn C.v_private_static_header_next() int

pub fn next() int {
	return C.v_private_static_header_next()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import native

fn main() {
	println(native.next() + native.next())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '83'
	assert module_cache_artifact(cache_dir, 'native_', '.o').len == 0
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '83'
}

fn test_static_storage_variable_used_by_sibling_disables_module_cache_split() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_shared_static_variable_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/state.h', 'static int v_sibling_static_state; // retained storage

static int v_unrelated_static_function(void) {
	return 1;
}
')
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#insert "@DIR/state.h"

pub fn marker() {}
')
	write_module_cache_file(root, 'sibling/sibling.v', 'module sibling

import owner

__global C.v_sibling_static_state int

pub fn value() int {
	owner.marker()
	return C.v_sibling_static_state
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import sibling

fn main() {
	println(sibling.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'program')
	compile_module_cache_project(v_bin, cache_dir, main_file, output)
	assert run_module_cache_binary(output) == '0'
	assert module_cache_artifact(cache_dir, 'owner_', '.o').len == 0
}

fn test_incomplete_static_variable_scan_disables_module_cache_split() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_incomplete_static_variable_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/state.h', 'static int v_recognized_static_state;
static int __attribute__((unused)) v_unclassified_static_state;
')
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#insert "@DIR/state.h"

pub fn marker() {}
')
	write_module_cache_file(root, 'sibling/sibling.v', 'module sibling

import owner

__global C.v_unclassified_static_state int

pub fn value() int {
	owner.marker()
	return C.v_unclassified_static_state
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import sibling

fn main() {
	println(sibling.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'program')
	compile_module_cache_project(v_bin, cache_dir, main_file, output)
	assert run_module_cache_binary(output) == '0'
	assert module_cache_artifact(cache_dir, 'owner_', '.o').len == 0
}

fn test_objective_c_native_source_bypasses_cache_and_tracks_header_changes() {
	$if !macos {
		return
	}
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_objective_c_macros_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	value_header := os.join_path(root, 'owner/value.h')
	write_module_cache_file(root, 'owner/value.h', '#define V3_OBJC_CACHE_VALUE 41\n')
	write_module_cache_file(root, 'owner/implementation.m', '#ifdef __OBJC__
#include "value.h"
#endif

int v_objc_cache_value(void) {
	return V3_OBJC_CACHE_VALUE;
}
')
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#include "@DIR/implementation.m"

fn C.v_objc_cache_value() int

pub fn value() int {
	return C.v_objc_cache_value()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import owner

fn main() {
	println(owner.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '41'
	assert module_cache_artifact(cache_dir, 'owner_', '.o').len == 0

	os.write_file(value_header, '#define V3_OBJC_CACHE_VALUE 42\n')!
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_macro_declared_static_helper_used_by_sibling_disables_module_cache_split() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_macro_static_helper_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/native.h', '#define V3_LOCAL_FN(name) static int name(void)
V3_LOCAL_FN(v_macro_helper) {
	return 42;
}
')
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#insert "@DIR/native.h"

pub fn marker() {}
')
	write_module_cache_file(root, 'sibling/sibling.v', 'module sibling

import owner

fn C.v_macro_helper() int

pub fn value() int {
	owner.marker()
	return C /* selector comment */ . v_macro_helper()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import sibling

fn main() {
	println(sibling.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'program')
	compile_module_cache_project(v_bin, cache_dir, main_file, output)
	assert run_module_cache_binary(output) == '42'
	assert module_cache_artifact(cache_dir, 'owner_', '.o').len == 0
}

fn test_macro_declared_static_variable_used_by_sibling_disables_module_cache_split() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_macro_static_variable_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/native.h', '#define V3_LOCAL_STATE(name) static int name = 41;
V3_LOCAL_STATE(v_macro_state)
')
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#insert "@DIR/native.h"

pub fn marker() {}
')
	write_module_cache_file(root, 'sibling/native.h', 'static int v_read_macro_state(void) {
	return v_macro_state + 1;
}
')
	write_module_cache_file(root, 'sibling/sibling.v', 'module sibling

import owner

#insert "@DIR/native.h"

fn C.v_read_macro_state() int

pub fn value() int {
	owner.marker()
	return C.v_read_macro_state()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import sibling

fn main() {
	println(sibling.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'program')
	compile_module_cache_project(v_bin, cache_dir, main_file, output)
	assert run_module_cache_binary(output) == '42'
	assert module_cache_artifact(cache_dir, 'owner_', '.o').len == 0
}

fn test_nonconventional_native_implementation_macro_bypasses_module_cache() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_external_implementation_macro_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/native.h', 'typedef struct { int value; } V3LibType;
#ifdef LIB_IMPL
int v_lib_value(void) { return 42; }
#endif
')
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#define LIB_IMPL
#insert "@DIR/native.h"

fn C.v_lib_value() int

pub fn value() int {
	return C.v_lib_value()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import owner

fn main() {
	println(owner.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'program')
	compile_module_cache_project(v_bin, cache_dir, main_file, output)
	assert run_module_cache_binary(output) == '42'
	assert module_cache_artifact(cache_dir, 'owner_', '.o').len == 0
}

fn test_conventional_native_implementation_macro_bypasses_module_cache() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_conventional_impl_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/native.h', '#ifdef SOKOL_TEST_IMPL
int v_conventional_impl_value(void) { return 42; }
#endif
')
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#define SOKOL_TEST_IMPL
#insert "@DIR/native.h"

fn C.v_conventional_impl_value() int

pub fn value() int {
	return C.v_conventional_impl_value()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import owner

fn main() {
	println(owner.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	assert module_cache_artifact(cache_dir, 'owner_', '.o').len == 0

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_unconditional_native_definition_disables_module_cache_split() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_unconditional_native_definition_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/native.h', 'typedef struct { int value; } V3LibType;
int v_unconditional_value(void) { return 42; }
')
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#insert "@DIR/native.h"

fn C.v_unconditional_value() int

pub fn value() int {
	return C.v_unconditional_value()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import owner

fn main() {
	println(owner.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	// The warm rebuild links the cached objects. If the header were split, its
	// public replay in the program unit and the full include in the owner object
	// would both define v_unconditional_value, failing the link with a duplicate
	// symbol. Failing closed keeps the build monolithic and correct.
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
	// The header defines an external symbol with no implementation switch to gate
	// it, so the cache falls back to a monolithic build instead of splitting it.
	assert module_cache_artifact(cache_dir, 'owner_', '.o').len == 0
}

fn test_transitive_unconditional_native_definition_disables_module_cache_split() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_transitive_unconditional_native_definition_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/implementation.h', 'int v_transitive_external_value(void) {
	return 42;
}
')
	write_module_cache_file(root, 'owner/api.h', '#include "implementation.h"
static inline int v_transitive_api_value(void) {
	return v_transitive_external_value();
}
')
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#insert "@DIR/api.h"

fn C.v_transitive_api_value() int

pub fn value() int {
	return C.v_transitive_api_value()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import owner

fn main() {
	println(owner.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
	assert module_cache_artifact(cache_dir, 'owner_', '.o').len == 0
}

fn test_flag_defined_native_implementation_disables_module_cache_split() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_flag_defined_native_implementation_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/native.h', 'typedef struct { int value; } LibType;
#ifdef LIB_IMPL
int lib_value(void) { return 42; }
#endif
')
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#flag -DLIB_IMPL
#insert "@DIR/native.h"

fn C.lib_value() int

pub fn value() int {
	return C.lib_value()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import owner

fn main() {
	println(owner.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	// LIB_IMPL is supplied on the command line, so the implementation is active but
	// no context define gates it and the name is not a conventional switch. The
	// public replay cannot disable it, so splitting would define lib_value in both
	// the owner object and the program unit's replay. The warm rebuild links the
	// cached objects, so a duplicate would only surface there.
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
	assert module_cache_artifact(cache_dir, 'owner_', '.o').len == 0
}

fn test_static_helper_exposed_by_owner_macro_disables_module_cache_split() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_owner_macro_static_helper_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/native.h', 'static int v_owner_macro_helper(void) {
	return 42;
}

#define v_call_owner_macro_helper() v_owner_macro_helper()
')
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#insert "@DIR/native.h"

pub fn marker() {}
')
	write_module_cache_file(root, 'sibling/sibling.v', 'module sibling

import owner

fn C.v_call_owner_macro_helper() int

pub fn value() int {
	owner.marker()
	return C.v_call_owner_macro_helper()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import sibling

fn main() {
	println(sibling.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'program')
	compile_module_cache_project(v_bin, cache_dir, main_file, output)
	assert run_module_cache_binary(output) == '42'
	assert module_cache_artifact(cache_dir, 'owner_', '.o').len == 0
	assert module_cache_artifact(cache_dir, 'sibling_', '.o').len == 0
}

fn test_static_helper_used_by_sibling_native_input_disables_module_cache_split() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_sibling_native_static_helper_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/native.h', 'static int v_owner_local_helper(void) {
	return 42;
}
')
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#insert "@DIR/native.h"

pub fn marker() {}
')
	write_module_cache_file(root, 'sibling/native.c', 'int v_sibling_native_value(void) {
	return v_owner_local_helper();
}
')
	write_module_cache_file(root, 'sibling/sibling.v', 'module sibling

import owner

#insert "@DIR/native.c"

fn C.v_sibling_native_value() int

pub fn value() int {
	owner.marker()
	return C.v_sibling_native_value()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import sibling

fn main() {
	println(sibling.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'program')
	compile_module_cache_project(v_bin, cache_dir, main_file, output)
	assert run_module_cache_binary(output) == '42'
	assert module_cache_artifact(cache_dir, 'owner_', '.o').len == 0
	assert module_cache_artifact(cache_dir, 'sibling_', '.o').len == 0
}

fn test_static_helper_in_c_root_used_by_sibling_disables_module_cache_split() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_c_root_static_helper_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'owner/native.c', 'static int v_c_root_local_helper(void) {
	return 42;
}
')
	write_module_cache_file(root, 'owner/owner.v', 'module owner

#include "@DIR/native.c"

pub fn marker() {}
')
	write_module_cache_file(root, 'sibling/sibling.v', 'module sibling

import owner

fn C.v_c_root_local_helper() int

pub fn value() int {
	owner.marker()
	return C.v_c_root_local_helper()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import sibling

fn main() {
	println(sibling.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'program')
	compile_module_cache_project(v_bin, cache_dir, main_file, output)
	assert run_module_cache_binary(output) == '42'
	assert module_cache_artifact(cache_dir, 'owner_', '.o').len == 0
	assert module_cache_artifact(cache_dir, 'sibling_', '.o').len == 0
}

fn test_mixed_native_root_and_static_header_disables_module_cache_split() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_mixed_static_header_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'state.h', '#ifndef V3_MIXED_STATIC_HEADER_STATE_H
#define V3_MIXED_STATIC_HEADER_STATE_H

static int v_mixed_static_header_state = 40;

static int v_mixed_static_header_next(void) {
	return ++v_mixed_static_header_state;
}

#endif
')
	write_module_cache_file(root, 'native/root.c', 'int v_mixed_native_root_value(void) {
	return 0;
}
')
	write_module_cache_file(root, 'native/native.v', 'module native

#include "@DIR/root.c"
#include "@DIR/../state.h"

fn C.v_mixed_native_root_value() int
fn C.v_mixed_static_header_next() int

pub fn next() int {
	return C.v_mixed_native_root_value() + C.v_mixed_static_header_next()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import native

fn C.v_mixed_static_header_next() int

fn main() {
	println(native.next() + C.v_mixed_static_header_next())
}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'program')
	compile_module_cache_project(v_bin, cache_dir, main_file, output)
	assert run_module_cache_binary(output) == '83'
	assert module_cache_artifact(cache_dir, 'native_', '.o').len == 0
}

fn test_shared_static_storage_header_disables_module_cache_split() {
	v_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_shared_static_header_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'state.h', '#ifndef V3_SHARED_STATIC_HEADER_STATE_H
#define V3_SHARED_STATIC_HEADER_STATE_H

static int v_shared_static_header_state = 40;

static int v_shared_static_header_next(void) {
	return ++v_shared_static_header_state;
}

#endif
')
	for module_name in ['leftmod', 'rightmod'] {
		write_module_cache_file(root, '${module_name}/${module_name}.v', 'module ${module_name}

#include "@DIR/../state.h"

fn C.v_shared_static_header_next() int

pub fn next() int {
	return C.v_shared_static_header_next()
}
')
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import leftmod
import rightmod

fn main() {
	println(leftmod.next() + rightmod.next())
}
')
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'program')
	compile_module_cache_project(v_bin, cache_dir, main_file, output)
	assert run_module_cache_binary(output) == '83'
	assert module_cache_artifact(cache_dir, 'leftmod_', '.o').len == 0
	assert module_cache_artifact(cache_dir, 'rightmod_', '.o').len == 0
}
