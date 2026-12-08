import os
import time

// A build that reads its modules from their cached interfaces leaves the functions
// that the program cannot name out of its stages. Native headers remain inputs
// of the C compiler. These tests check declaration pruning and native macro
// behavior without a preprocessed-header cache.

struct SavedEnv {
	name    string
	value   string
	present bool
}

fn save_env(name string) SavedEnv {
	value := os.getenv_opt(name) or {
		return SavedEnv{
			name: name
		}
	}
	return SavedEnv{
		name:    name
		value:   value
		present: true
	}
}

fn (s SavedEnv) restore() {
	if s.present {
		os.setenv(s.name, s.value, true)
	} else {
		os.unsetenv(s.name)
	}
}

const pinned_names = ['VTMP', 'V3CACHE', 'VFLAGS', 'V3_CACHE_FORCE_SOURCE', 'V3_CACHE_TRACE', 'VMODULES',
	'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE', 'V3_CACHE_ALL_DECLARATIONS']

// pin_module_cache points the module cache at `dir`, whatever the runner exports,
// makes the compiler say what it leaves out, and makes every build a build: none
// restores the executable of the one before.
fn pin_module_cache(dir string) []SavedEnv {
	saved := pinned_names.map(save_env(it))
	for name in pinned_names {
		os.unsetenv(name)
	}
	os.setenv('VTMP', dir, true)
	os.setenv('V3CACHE', dir, true)
	os.setenv('V3_CACHE_TRACE', '1', true)
	os.setenv('V3_CACHE_DISABLE_PROGRAM_EXECUTABLE', '1', true)
	// TinyCC's backtrace tables contain the random C build directory. Keep these
	// builds free of that debug metadata so byte comparisons measure the program.
	// These fixtures can also use the MemorySanitizer shard's no-GC mode.
	vflags := if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
		$if linux {
			// These isolated cache builds can reuse Ubuntu's libc choice and omit the signal handler.
			'-d no_backtrace -gc none -d glibc -d no_segfault_handler'
		} $else {
			'-d no_backtrace -gc none'
		}
	} else {
		'-d no_backtrace'
	}
	os.setenv('VFLAGS', vflags, true)
	return saved
}

// suite_dir holds the projects of the tests and one module cache for each kind of
// build. It is fixed before a test points VTMP at a cache.
const suite_dir = os.join_path(os.vtmp_dir(), 'v_cached_declarations_${os.getpid()}')
const default_cache_mode_file = os.join_path(suite_dir, 'usecache_with_tcc')

fn testsuite_begin() {
	os.rmdir_all(suite_dir) or {}
	os.mkdir_all(suite_dir) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(suite_dir) or {}
}

fn new_project(name string) string {
	root := os.join_path(suite_dir, name)
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	return root
}

fn cache_dir(flags []string) string {
	return os.join_path(suite_dir, 'cache${flags.join('')}')
}

fn build(root string, flags []string, main_file string, name string) string {
	mut args := [@VEXE]
	args << flags
	args << ['-show-timings', '-o', os.join_path(root, name), main_file]
	res := os.exec(args)
	assert res.exit_code == 0, res.output
	return res.output
}

// run_built runs a built program and returns what it wrote to standard output.
fn run_built(root string, name string) string {
	res := os.exec(['/bin/sh', '-c', 'exec "$0" 2>/dev/null', os.join_path(root, name)])
	assert res.exit_code == 0, res.output
	return res.output.trim_space()
}

// left_out returns how many functions a build says it left out, or -1 for a build
// that keeps every declaration.
fn left_out(output string) int {
	for line in output.split_into_lines() {
		if line.contains('V3 cached declarations: left out ') {
			return line.all_after('left out ').all_before(' ').int()
		}
	}
	return -1
}

fn started_again(output string) bool {
	return output.contains('V3 cached declarations: starting again')
}

fn record_default_cache_mode(output string) bool {
	uses_tcc := output.contains('  tcc ') && output.contains('C module plan')
	os.write_file(default_cache_mode_file, uses_tcc.str()) or { panic(err) }
	return uses_tcc
}

// default_cache_builds_with_tcc probes the cache mode when a test runs on its own.
fn default_cache_builds_with_tcc() bool {
	if answer := os.read_file(default_cache_mode_file) {
		return answer == 'true'
	}
	root := new_project('probe')
	probe := os.join_path(root, 'probe.v')
	os.write_file(probe, 'fn main() {}\n') or { panic(err) }
	saved := pin_module_cache(cache_dir([]string{}))
	defer {
		for env in saved { env.restore() }
	}
	return record_default_cache_mode(build(root, []string{}, probe, 'probe'))
}

// cache_modes returns the flags of the builds that use the module cache on this host.
fn cache_modes(try_default bool) [][]string {
	mut modes := [][]string{}
	if _ := os.find_abs_path_of_executable('cc') {
		mut flags := ['-cc', 'cc']
		$if linux && glibc ? {
			if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
				flags << ['-gc', 'none', '-glibc']
			}
		}
		modes << flags
	}
	if try_default || default_cache_builds_with_tcc() {
		modes << []string{}
	}
	return modes
}

const program = 'import strconv
import time

struct Point {
	x int
	y int
}

fn (p Point) sum() int {
	return p.x + p.y
}

fn main() {
	n := strconv.atoi("41") or { 0 }
	mut names := map[string]int{}
	names["a"] = n + 1
	values := [3, 1, 2].map(it * 2)
	started := time.now()
	assert time.since(started) >= 0
	println("\${names} \${values} \${Point{3, 4}.sum()} \${f64(n) / 2:.1f}")
}
'

const program_output = "{'a': 42} [6, 2, 4] 7 20.5"

fn test_a_build_without_the_functions_it_cannot_name_makes_the_same_program() {
	$if windows {
		return
	}
	root := new_project('same_program')
	// The first fixture already builds with the default compiler to fill its cache.
	for flags in cache_modes(true) {
		saved := pin_module_cache(cache_dir(flags))
		defer {
			for env in saved {
				env.restore()
			}
		}
		main_file := os.join_path(root, 'main.v')
		os.write_file(main_file, program)!
		cold := build(root, flags, main_file, 'cold')
		if flags.len == 0 && !record_default_cache_mode(cold) {
			continue
		}
		// A build that compiles its modules has all of them in front of it.
		assert left_out(cold) == -1, cold
		assert run_built(root, 'cold') == program_output
		mut built_reference := false
		for i in 0 .. 2 {
			os.write_file(main_file, program + '\nfn added_${i}() int {\n\treturn ${i}\n}\n')!
			warm := build(root, flags, main_file, 'warm')
			assert !warm.contains('Caching module '), warm
			assert !started_again(warm), warm
			assert run_built(root, 'warm') == program_output
			if left_out(warm) == -1 {
				// The plans that the system compiler keeps of a development build
				// on macOS are made with every declaration.
				continue
			}
			assert left_out(warm) > 100, warm
			// Both edits add unused functions, so one full build provides the
			// reference for both warm binaries.
			if !built_reference {
				os.setenv('V3_CACHE_ALL_DECLARATIONS', '1', true)
				all := build(root, flags, main_file, 'all')
				os.unsetenv('V3_CACHE_ALL_DECLARATIONS')
				assert left_out(all) == -1, all
				assert run_built(root, 'all') == program_output
				built_reference = true
			}
			if flags == []string{} {
				// TinyCC makes one executable of one program unit.
				assert os.read_bytes(os.join_path(root, 'warm'))! == os.read_bytes(os.join_path(root,
					'all'))!
			}
		}
		assert_cached_declaration_diagnostics(root, flags, main_file)!
	}
}

fn assert_cached_declaration_diagnostics(root string, flags []string, main_file string) ! {
	// `atoi_` is no function of `strconv`. What the compiler says about it
	// depends on the functions that it knows, and the program names none
	// of those that are close to it.
	os.write_file(main_file, 'import strconv\n\nfn main() {\n\tprintln(strconv.atoi_("41") or { 0 })\n}\n')!
	mut args := [@VEXE]
	args << flags
	args << ['-o', os.join_path(root, 'failed'), main_file]
	pruned := os.exec(args)
	assert pruned.exit_code != 0, pruned.output
	assert left_out(pruned.output) == -1 || started_again(pruned.output), pruned.output
	os.setenv('V3_CACHE_ALL_DECLARATIONS', '1', true)
	all := os.exec(args)
	os.unsetenv('V3_CACHE_ALL_DECLARATIONS')
	assert all.exit_code != 0, all.output
	assert !started_again(all.output), all.output
	// The build that left functions out printed nothing of its own.
	assert pruned.output.split_into_lines().filter(!it.contains('V3 ')) == all.output.split_into_lines().filter(!it.contains('V3 '))
}

fn test_a_function_that_only_generated_c_names_is_found_and_kept_from_then_on() {
	$if windows {
		return
	}
	root := new_project('named_by_c')
	for flags in cache_modes(false) {
		saved := pin_module_cache(cache_dir(flags))
		defer {
			for env in saved {
				env.restore()
			}
		}
		modules := os.join_path(root, 'modules${flags.join('')}')
		os.setenv('VMODULES', modules, true)
		os.mkdir_all(os.join_path(modules, 'leftout'))!
		os.write_file(os.join_path(modules, 'leftout', 'leftout.v'), 'module leftout

pub fn used() i32 {
	return 1
}

pub fn only_named_in_c() i32 {
	return 41
}

pub fn never_named() i32 {
	return 0
}
')!
		// The program calls a function of the module by its C name: nothing in it
		// spells the name of the declaration.
		main_file := os.join_path(root, 'main.v')
		source := 'import leftout

fn C.leftout__only_named_in_c() i32

fn main() {
	unused := 5
	println(leftout.used() + C.leftout__only_named_in_c())
}
'
		os.write_file(main_file, source)!
		build(root, flags, main_file, 'cold')
		assert run_built(root, 'cold') == '42'

		os.write_file(main_file, source + '\nfn added_0() {}\n')!
		first := build(root, flags, main_file, 'first')
		assert run_built(root, 'first') == '42'
		if left_out(first) == -1 {
			continue
		}
		// The first build finds the call in its C, and starts again with every
		// declaration. What it said about the program is said once.
		assert started_again(first), first
		assert first.contains('only_named_in_c'), first
		assert first.count('unused variable: `unused`') == 1, first
		kept_files := os.walk_ext(cache_dir(flags), '').filter(os.file_name(it) == 'kept_cached_functions')
		assert kept_files.any((os.read_file(it) or { '' }).split_into_lines().contains('only_named_in_c')), kept_files.str()

		// The next build keeps the declaration, and is made once.
		os.write_file(main_file, source + '\nfn added_1() {}\n')!
		second := build(root, flags, main_file, 'second')
		assert left_out(second) > 0, second
		assert !started_again(second), second
		assert second.count('unused variable: `unused`') == 1, second
		assert run_built(root, 'second') == '42'
	}
}

fn test_tcc_keeps_native_headers_and_macro_expansion() {
	$if windows {
		return
	}
	if !default_cache_builds_with_tcc() {
		return
	}
	flags := []string{}
	root := new_project('prelude')
	saved := pin_module_cache(cache_dir(flags))
	defer {
		for env in saved {
			env.restore()
		}
	}
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
			// These TinyCC probes exercise header and macro changes.
			mut vflags := os.getenv('VFLAGS') + ' -gc none -d no_segfault_handler'
			$if glibc ? {
				vflags += ' -d glibc'
			}
			os.setenv('VFLAGS', vflags, true)
		}
	}
	first := os.join_path(root, 'first')
	later := os.join_path(root, 'later')
	nested_dir := os.join_path(first, 'nested')
	os.mkdir_all(nested_dir)!
	os.mkdir_all(later)!
	header := os.join_path(first, 'v_cached_headers_contract.h')
	os.write_file(header, 'static inline int review_cached_headers_value(void) { return 37; }\n')!
	os.write_file(os.join_path(later, 'v_prelude_choice_test.h'), 'static inline int review_choice(void) { return 1; }\n')!
	os.write_file(os.join_path(nested_dir, 'v_prelude_outer_test.h'), '#include "v_prelude_inner_test.h"\n')!
	os.write_file(os.join_path(later, 'v_prelude_inner_test.h'), 'static inline int review_nested_choice(void) { return 1; }\n')!
	macro_header := os.join_path(first, 'v_prelude_macro_test.h')
	variadic_header := os.join_path(first, 'v_prelude_lossy_test.h')
	write_tcc_macro_headers(macro_header, variadic_header)!
	saved_cpath := cpath_headers([first, later])
	defer {
		restore_cpath(saved_cpath)
	}
	header_program := '#include <v_cached_headers_contract.h>
#include <v_prelude_choice_test.h>
#include <nested/v_prelude_outer_test.h>
' + program.replace('struct Point {', 'fn C.review_cached_headers_value() int
fn C.review_choice() int
fn C.review_nested_choice() int

struct Point {').replace('fn main() {', 'fn main() {
	assert C.review_cached_headers_value() == 37
	println(C.review_choice())
	println(C.review_nested_choice())')
	combined_program := '#include <v_prelude_macro_test.h>
#include <v_prelude_lossy_test.h>
' + header_program.replace_once('struct Point {', 'fn C.review_value() int
fn C.review_next(n int) int
fn C.REVIEW_SUM(a int, b int, c int) int
fn C.REVIEW_NAMED(a int, b int, c int) int
fn C.REVIEW_LINE() int

struct Point {').replace_once('println(C.review_nested_choice())', 'println(C.review_nested_choice())
	println(C.review_value())
	println(C.REVIEW_SUM(1, 2, 3) + C.REVIEW_NAMED(10, 20, 30))
	println(C.review_value() + C.review_next(10))
	println(C.REVIEW_LINE())')
	// The generated C line number may vary between toolchains.
	expected_prefix := '1\n1\n2\n66\n13\n'
	expected_suffix := '\n' + program_output
	main_file := os.join_path(root, 'main.v')
	os.write_file(main_file, combined_program)!
	build(root, flags, main_file, 'cold')
	cold_output := run_built(root, 'cold')
	assert cold_output.starts_with(expected_prefix) && cold_output.ends_with(expected_suffix), cold_output
	mut reference := []u8{}
	for i in 0 .. 2 {
		os.write_file(main_file, combined_program + '\nfn added_${i}() int {\n\treturn ${i}\n}\n')!
		// The object of the unit is the one that its headers give.
		warm := build(root, flags, main_file, 'warm')
		assert !warm.contains('V3 TinyCC prelude'), warm
		warm_output := run_built(root, 'warm')
		assert warm_output.starts_with(expected_prefix) && warm_output.ends_with(expected_suffix), warm_output
		// Only the unused function changes across these warm builds.
		binary_path := os.join_path(root, 'warm')
		if i == 0 {
			reference = os.read_bytes(binary_path)!
		} else {
			assert os.read_bytes(binary_path)! == reference
		}
	}
	assert os.walk_ext(cache_dir(flags), '.i').len == 0
	// An edited header is compiled directly without any V-owned header form.
	os.write_file(header, 'static inline int review_cached_headers_value(void) { return 38; }\n')!
	edited_program := header_program.replace('== 37', '== 38')
	os.write_file(main_file, edited_program)!
	again := build(root, flags, main_file, 'again')
	assert !again.contains('V3 TinyCC prelude'), again
	assert run_built(root, 'again') == '1\n1\n' + program_output

	// The environment is what it was, and so is every header that was read.
	os.write_file(os.join_path(first, 'v_prelude_choice_test.h'), 'static inline int review_choice(void) { return 2; }\n')!
	os.write_file(main_file, edited_program + '\nfn added_1() {}\n')!
	shadowed := build(root, flags, main_file, 'shadowed')
	assert !shadowed.contains('V3 TinyCC prelude'), shadowed
	assert run_built(root, 'shadowed') == '2\n1\n' + program_output

	// TinyCC looks beside the including header first for a quoted include.
	os.write_file(os.join_path(nested_dir, 'v_prelude_inner_test.h'), 'static inline int review_nested_choice(void) { return 2; }\n')!
	os.write_file(main_file, edited_program + '\nfn added_2() {}\n')!
	nested_shadowed := build(root, flags, main_file, 'nested_shadowed')
	assert !nested_shadowed.contains('V3 TinyCC prelude'), nested_shadowed
	assert run_built(root, 'nested_shadowed') == '2\n2\n' + program_output
	assert_tcc_native_header_macro_changes(root, flags, main_file, macro_header, variadic_header)!
}

// cpath_headers makes TinyCC and the system compiler search `dirs` for headers, and
// returns what CPATH was.
fn cpath_headers(dirs []string) ?string {
	saved := os.getenv_opt('CPATH')
	os.setenv('CPATH', dirs.join(os.path_delimiter), true)
	return saved
}

fn restore_cpath(saved ?string) {
	if value := saved {
		os.setenv('CPATH', value, true)
	} else {
		os.unsetenv('CPATH')
	}
}

fn write_tcc_macro_headers(macro_header string, variadic_header string) ! {
	// A macro that names itself in what it expands to is expanded once: the C that
	// it left is not to be read with the macro defined.
	os.write_file(macro_header, 'static int review_next(int n) { return n; }
#define review_next(n) review_next((n) + 1)
static inline int review_value(void) { return review_next(1); }
')!
	// Variadic macros and source line macros remain entirely under TinyCC.
	os.write_file(variadic_header, 'static inline int review_sum3(int a, int b, int c) { return a + b + c; }
#define REVIEW_SUM(first, ...) review_sum3(first, __VA_ARGS__)
#define REVIEW_NAMED(first, rest...) review_sum3(first, rest)
#define REVIEW_LINE() __LINE__
')!
}

fn assert_tcc_native_header_macro_changes(root string, flags []string, main_file string, macro_header string, variadic_header string) ! {
	// A header can replace a compiler macro with a function. Its source is
	// compiled directly, preserving the undefinition.
	os.write_file(macro_header, '#undef __STDC_HOSTED__
static inline int __STDC_HOSTED__(void) { return 7; }
static inline int review_value(void) { return __STDC_HOSTED__(); }
')!
	source := '#include <v_prelude_macro_test.h>\n\nfn C.review_value() int\n\nfn main() {\n\tprintln(C.review_value())\n}\n'
	os.write_file(main_file, source)!
	unusable := build(root, flags, main_file, 'unusable')
	assert !unusable.contains('V3 TinyCC prelude'), unusable
	assert run_built(root, 'unusable') == '7'
	os.write_file(main_file, source + '\nfn added_later() {}\n')!
	recorded := build(root, flags, main_file, 'recorded')
	assert !recorded.contains('V3 TinyCC prelude'), recorded
	assert !recorded.contains('V3 TinyCC prelude: a header'), recorded
	assert run_built(root, 'recorded') == '7'

	check_tcc_conditional_header_macros(root, flags, main_file, variadic_header)!
}

fn check_tcc_conditional_header_macros(root string, flags []string, main_file string, header string) ! {
	// TinyCC defines some macros when it compiles and not when it preprocesses: a
	// header that asks about one is read as the compiler reads it.
	os.write_file(header, '#ifdef __builtin_offsetof
static inline int review_value(void) { return 1; }
#else
static inline int review_value(void) { return 2; }
#endif
')!
	value_source := '#include <v_prelude_lossy_test.h>\n\nfn C.review_value() int\n\nfn main() {\n\tprintln(C.review_value())\n}\n'
	os.write_file(main_file, value_source)!
	asked := build(root, flags, main_file, 'asked')
	assert !asked.contains('V3 TinyCC prelude'), asked
	direct_value := run_built(root, 'asked')
	assert direct_value in ['1', '2']

	// Check both an indirect condition and a variadic macro redefined with fixed arity.
	os.write_file(header, '#define REVIEW_HAS_OFFSETOF defined(__builtin_offsetof)
#if REVIEW_HAS_OFFSETOF
static inline int review_value(void) { return 1; }
#else
static inline int review_value(void) { return 2; }
#endif
#define REVIEW_NAMED(rest...) review_count(rest)
#undef REVIEW_NAMED
#define REVIEW_NAMED(rest) (rest)
')!
	indirect_source := value_source.replace('fn main() {',
		'fn C.REVIEW_NAMED(a int) int\n\nfn main() {\n\tprintln(C.REVIEW_NAMED(5))')
	os.write_file(main_file, indirect_source + '\nfn added_indirect() {}\n')!
	indirect := build(root, flags, main_file, 'indirect')
	assert !indirect.contains('V3 TinyCC prelude'), indirect
	assert run_built(root, 'indirect') == '5\n${direct_value}'
}

fn test_functions_that_a_program_lists_at_run_time_are_all_there() {
	// module_cache_reflection_test.v checks function listing on Linux and macOS.
	$if windows || linux || macos {
		return
	}
	// A project in a directory named `reflection` does not compile with `v.reflection`.
	root := new_project('listed_functions')
	for flags in cache_modes(false) {
		saved := pin_module_cache(cache_dir(flags))
		defer {
			for env in saved {
				env.restore()
			}
		}
		modules := os.join_path(root, 'modules${flags.join('')}')
		os.setenv('VMODULES', modules, true)
		os.mkdir_all(os.join_path(modules, 'listed'))!
		os.cp(os.join_path(@VEXEROOT, 'vlib/v/tests/testdata/cached_reflection/listed.vv'),
			os.join_path(modules, 'listed', 'listed.v'))!
		source := 'import listed
import v.reflection

fn main() {
	assert listed.marker() == 1
	found := reflection.get_funcs().filter(it.name == "only_listed" && it.mod_name == "listed")
	println(found.len)
}
'
		main_file := os.join_path(root, 'main.v')
		os.write_file(main_file, source)!
		build(root, flags, main_file, 'cold')
		assert run_built(root, 'cold') == '1'
		for i in 0 .. 2 {
			os.write_file(main_file, source + '\nfn added_${i}() {}\n')!
			warm := build(root, flags, main_file, 'warm')
			// Nothing is left out of a program that can ask for all of it.
			assert left_out(warm) <= 0, warm
			assert run_built(root, 'warm') == '1'
		}
	}
}

fn test_a_host_of_shared_libraries_keeps_the_lookup_of_their_interfaces() {
	if os.user_os() != 'linux' {
		return
	}
	root := new_project('plugin_host')
	// The host and plugin are separate V runtimes in one process, so they use
	// no GC while exercising the interface ABI.
	plain_flags := ['-gc', 'none', '-d', 'no_backtrace']
	mut direct_flags := plain_flags.clone()
	$if glibc ? {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			direct_flags << ['-d', 'glibc']
		}
	}
	plugin_file := os.join_path(root, 'plugin.v')
	os.write_file(plugin_file, 'module main

pub interface Plugin {
	print_msg()
}

pub struct MyPlugin {}

pub fn (p MyPlugin) print_msg() {
	println("Hello, World!")
}

@[export: "create_plugin"]
pub fn create_plugin() Plugin {
	return MyPlugin{}
}
')!
	build(root, [...direct_flags, '-shared'], plugin_file, 'plugin')
	library := os.join_path(root, 'plugin.so')
	assert os.is_file(library)
	source := 'module main

import dl.loader

pub interface Plugin {
	print_msg()
}

type CreatePlugin = fn () Plugin

const lib_path = "${library}"

fn main() {
	mut dl_loader := loader.get_or_create_dynamic_lib_loader(
		key:   lib_path
		paths: [lib_path]
	) or { panic(err) }
	defer {
		dl_loader.unregister()
	}
	create_plugin_sym := dl_loader.get_sym("create_plugin") or { panic(err) }
	create_plugin := CreatePlugin(create_plugin_sym)
	plugin := create_plugin()
	plugin.print_msg()
}
'
	ordinary_file := os.join_path(root, 'ordinary_host.v')
	os.write_file(ordinary_file, source)!
	ordinary_log := os.join_path(root, 'ordinary.log')
	// Start the ordinary build before pinning the cache environment for the
	// other host. It has its own source, executable, and log.
	mut ordinary := os.new_process('/bin/sh')
	ordinary.set_args(['-c', 'exec "$@" > "$0" 2>&1', ordinary_log, @VEXE, ...direct_flags, 'run',
		ordinary_file])
	ordinary.set_stdin_path('/dev/null')
	ordinary.run()
	defer {
		ordinary.wait()
		ordinary.close()
	}

	if _ := os.find_abs_path_of_executable('cc') {
		check_cached_plugin_host(root, source, ['-cc', 'cc', ...plain_flags])!
	}
	ordinary.wait()
	output := os.read_file(ordinary_log)!
	assert ordinary.code == 0, output
	assert output.contains('Hello, World!'), output
}

fn check_cached_plugin_host(root string, source string, flags []string) ! {
	host_file := os.join_path(root, 'host.v')
	os.write_file(host_file, source)!
	saved := pin_module_cache(cache_dir(flags))
	defer {
		for env in saved {
			env.restore()
		}
	}
	build(root, flags, host_file, 'host')
	assert run_built(root, 'host') == 'Hello, World!'
	// The program names no function that finds the methods of a type of the
	// library: the generator does, where the function is declared.
	os.write_file(host_file, source + '\nfn added_0() {}\n')!
	warm := build(root, flags, host_file, 'host')
	assert left_out(warm) > 0, warm
	assert !started_again(warm), warm
	assert run_built(root, 'host') == 'Hello, World!'
}
