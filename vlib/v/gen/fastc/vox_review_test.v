module fastc

import os
import time
import v.cmdexec

// fastc_vox_review_modules gives each plain probe its own module.
fn fastc_vox_review_modules(sources map[string]string) map[string]string {
	mut files := map[string]string{}
	mut imports := []string{cap: sources.len}
	mut calls := []string{cap: sources.len}
	for case_name, source in sources {
		assert source.starts_with('module main\n') && source.contains('\nfn main() {'), case_name
		files['${case_name}/${case_name}.v'] = 'module ${case_name}\n' + source.all_after('module main\n').replace_once('\nfn main() {', '\npub fn exercise() {')
		imports << 'import ${case_name}'
		calls << '\t${case_name}.exercise()'
	}
	// Keep the optional bounds case in main so that entries()! still propagates there.
	files['main.c.v'] = 'module main\n${imports.join('\n')}\n\nfn C.getenv(&char) &char\n\n' +
		fastc_vox_optional_bounds_source.replace_once('fn main() {', 'fn main() {
	selected := unsafe { C.getenv(c"FASTC_VOX_NATIVE_CASE") }
	if selected == unsafe { nil } { panic("missing Vox review probe") }
	probe := unsafe { cstring_to_vstring(selected) }
	if probe != "plain" {
		check_native_review_case(probe)
		return
	}
${calls.join('\n')}')
	return files
}

fn write_fastc_vox_review_files(root string, files map[string]string) {
	for path, source in files {
		os.mkdir_all(os.dir(os.join_path(root, path))) or { panic(err) }
		os.write_file(os.join_path(root, path), source) or { panic(err) }
	}
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'vox_review' }") or { panic(err) }
}

fn run_fastc_vox_review_modes(root string, probe string) {
	for mode in ['tinyc', 'clang', 'clang-prod'] {
		if mode != 'tinyc' && os.find_abs_path_of_executable('clang') == none {
			continue
		}
		program := os.join_path(root, 'program_${mode}')
		if !os.is_executable(program) {
			mut args := ['-b', 'fastc', '-d', 'fastc_real_builtin', '-nocache', '-showcc']
			if mode != 'tinyc' {
				args << ['-cc', 'clang']
			}
			if mode == 'clang-prod' {
				args << '-prod'
			}
			args << ['-o', program, root]
			build := cmdexec.run_in_merged_with_env(@VEXE, args, '', {
				'VFLAGS':  ''
				'VOSARGS': ''
			})
			assert build.exit_code == 0, '${root} ${mode}: ${build.output}'
			if mode != 'tinyc' {
				assert build.output.contains('-lm'), build.output
			}
		}
		run := cmdexec.run_in_merged_with_env(program, [], '', {
			'FASTC_VOX_NATIVE_CASE': probe
		})
		assert run.exit_code == 0, '${root} ${probe} ${mode}: ${run.output}'
	}
}

fn fastc_vox_review_plain_files() map[string]string {
	return fastc_vox_review_modules({
		'indexed_matches':    r'module main
struct Left { value int }
struct Right { value int }
type Value = Left | Right
struct Holder { value Value }
fn read(value &Value) int {
	return match value {
		Left { value.value }
		Right { value.value }
	}
}
fn main() {
	values := [Value(Left{11}), Value(Right{22})]
	match values[0] {
		Left { assert values[0].value == 11; assert values[1].value == 22 }
		Right { assert false }
	}
	selected := match values[0] {
		Left { values[1].value }
		Right { 0 }
	}
	assert selected == 22
	if values[0] is Left {
		assert values[0].value == 11
		assert values[1].value == 22
	}
	mapping := {"left": Value(Left{11}), "right": Value(Right{22})}
	match mapping["left"] {
		Left { assert mapping["right"].value == 22 }
		Right { assert false }
	}
	holder := Holder{value: Left{11}}
	if holder.value is Left { assert read(holder.value) == 11 }
}
'
		'changed_indices':    r'module main
struct Left { value int only_left int }
struct Right { value int }
type Value = Left | Right
struct Selector { mut: index int other int }
struct Container { values []Value mut: other int }
fn main() {
	values := [Value(Left{11, 77}), Value(Right{22})]
	mut container := Container{values: values}
	match container.values[0] {
		Left {
			container.other = 9
			assert container.values[0].only_left == 77
		}
		Right { assert false }
	}
	mut selector := Selector{}
	match values[selector.index] {
		Left {
			selector.other = 9
			assert values[selector.index].only_left == 77
			selector.index = 1
			assert values[selector.index].value == 22
		}
		Right { assert false }
	}
	mut index := 0
	match values[index] {
		Left {
			assert values[index].only_left == 77
			index = if values[index].only_left == 77 { 1 } else { 0 }
			assert values[index].value == 22
		}
		Right { assert false }
	}
	index = 0
	match values[index] {
		Left { index++; assert values[index].value == 22 }
		Right { assert false }
	}
	index = 0
	selected := match values[index] {
		Left { index += 1; values[index].value }
		Right { 0 }
	}
	assert selected == 22
	index = 0
	match values[index] {
		Left {
			if values[index] is Left { index = 1 }
			assert values[index].value == 22
		}
		Right { assert false }
	}
	index = 0
	mut other := 0
	match values[index] {
		Left { index, other = 1, 9; assert values[index].value == 22 }
		Right { assert false }
	}
	assert other == 9
	index = 0
	match values[index] {
		Left { index, selector.other = 1, 3; assert values[index].value == 22 }
		Right { assert false }
	}
	index = 0
	match values[index] {
		Left { selector.other, index = 4, 1; assert values[index].value == 22 }
		Right { assert false }
	}
	selector.index = 0
	match values[selector.index] {
		Left {
			other, selector.other = 4, 5
			assert values[selector.index].only_left == 77
			other, selector.index = 4, 1
			assert values[selector.index].value == 22
		}
		Right { assert false }
	}
	selector.index = 0
	match values[selector.index] {
		Left { selector.index, other = 1, 5; assert values[selector.index].value == 22 }
		Right { assert false }
	}
	mapping := {"left": Value(Left{11, 77}), "right": Value(Right{22})}
	mut key := "left"
	match mapping[key] {
		Left { key = "right"; assert mapping[key].value == 22 }
		Right { assert false }
	}
	key = "left"
	selected_map := match mapping[key] {
		Left { key = "right"; mapping[key].value }
		Right { 0 }
	}
	assert selected_map == 22
}
'
		'boolean_map_keys':   r'module main
fn matches(cache &map[string]bool, programs &map[string]bool, name string) bool {
	return cache["C." + name] || cache[name] || programs["C." + name] || programs[name]
}
fn main() {
	cache := {"C.left": true, "plain": true}
	programs := {"C.right": true, "ordinary": true}
	assert matches(&cache, &programs, "left")
	assert matches(&cache, &programs, "right")
	assert matches(&cache, &programs, "plain")
	assert matches(&cache, &programs, "ordinary")
	assert !matches(&cache, &programs, "absent")
}
'
		'clang_arithmetic':   r'module main
@[noinline]
fn increases(value i32) bool { return value + 1 > value }
@[noinline]
fn power(base f64, exponent f64) f64 { return base ** exponent }
fn main() {
	assert !increases(i32(2147483647))
	assert increases(42)
	assert power(2.0, 3.0) == 8.0
}
'
		'comptime_callbacks': r'module main
struct Fields { x int long_field_name int }
fn main() {
	$for field in Fields.fields {
		name := field.name
		callback := fn () string { return field.name }
		assert callback() == name
		other := fn () string { return field.name + "!" }
		assert other() == name + "!"
	}
}
'
	})
}

const fastc_vox_optional_bounds_source = r'type Recursive = []Recursive | int
fn entries() ![]Recursive { return [Recursive(42)] }
fn missing_index(mut calls []int) int { calls << 1; return 5 }
fn main() {
	values := [?int(42), ?int(none)]
	if value := values[0] { assert value == 42 } else { assert false }
	for index in [-1, 1, 2, 5] {
		if value := values[index] { assert false, "${value}" }
		assert values[index] or { 73 } == 73
	}
	assert values[0] or { 0 } == 42
	empty := []?int{}
	if value := empty[0] { assert false, "${value}" }
	mut calls := []int{}
	if value := values[missing_index(mut calls)] { assert false, "${value}" }
	assert calls == [1]
	mut items := []Recursive{}
	items << entries()!
	assert items.len == 1
	match items[0] {
		int { assert items[0] == 42 }
		[]Recursive { assert false }
	}
}
'

const fastc_vox_review_root = os.join_path(os.vtmp_dir(),
	'fastc_vox_review_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_vox_review_root) or {}
}

fn prepare_fastc_vox_review_project(root string) {
	if os.is_file(os.join_path(root, 'v.mod')) {
		return
	}
	mut files := fastc_vox_review_plain_files()
	native := {
		'native_dispatch.v':        r'module main
fn check_native_review_case(probe string) {
	match probe {
		"native_macros" {
			check_cross_file_macros()
			check_native_macros()
		}
		"following_header" { check_following_header() }
		"header_macro_default" { check_header_macro_default() }
		"native_all" {
			check_following_header()
			check_header_macro_default()
			check_cross_file_macros()
			check_native_macros()
		}
		else { panic("unknown Vox native probe") }
	}
}
'
		'a.c.v':                    r'module main
#define NATIVE_ANSWER 7
#include "@VMODROOT/a.m"
#undef NATIVE_ANSWER
fn C.answer_a() i32
'
		'b.c.v':                    r'module main
#define NATIVE_ANSWER 9
#include "@VMODROOT/b.m"
#undef NATIVE_ANSWER
fn C.answer_b() i32
'
		'a.m':                      'static int answer_a(void) { return NATIVE_ANSWER; }\n'
		'b.m':                      'static int answer_b(void) { return NATIVE_ANSWER; }\n'
		'cross_file_macros.v':      'module main\nfn check_cross_file_macros() { assert C.answer_a() == 7; assert C.answer_b() == 9 }\n'
		'following_header.c.v':     r'module main
#include "@VMODROOT/following.m"
#include "@VMODROOT/following_types.h"
struct FollowingNativeBox { value C.FollowingNativeNumber }
fn C.following_answer() i32
fn check_following_header() { assert sizeof(FollowingNativeBox) > 0; assert C.following_answer() == 7 }
'
		'following.m':              'static int following_answer(void) { return 7; }\n'
		'following_types.h':        'typedef struct FollowingNativeNumber { int value; } FollowingNativeNumber;\n'
		'header_macro_default.c.v': r'module main
#include "@VMODROOT/default_answer.h"
#include "@VMODROOT/default_answer.m"
#undef DEFAULT_NATIVE_ANSWER
fn C.default_answer() i32
fn check_header_macro_default() { assert C.default_answer() == 7 }
'
		'default_answer.h':         '#define DEFAULT_NATIVE_ANSWER 7\n'
		'default_answer.m':         'static int default_answer(void) { return DEFAULT_NATIVE_ANSWER; }\n'
		'native_macros.c.v':        r'module main
#define NATIVE_ANSWER 7
#define NATIVE_FUNCTION native_seven
#include "@VMODROOT/native_macros.m"
#undef NATIVE_ANSWER
#undef NATIVE_FUNCTION
#define NATIVE_ANSWER 9
#define NATIVE_FUNCTION native_nine
#include "@VMODROOT/native_macros.m"
#undef NATIVE_ANSWER
#undef NATIVE_FUNCTION
fn C.native_seven(value string) int
fn C.native_nine(value string) int
fn check_native_macros() {
	assert C.native_seven("abc") == 10
	assert C.native_nine("abcd") == 13
	assert native_box_value() == 7
}
'
		'native_macros.m':          'static int NATIVE_FUNCTION(string value) { return NATIVE_ANSWER + value.len; }\n'
		'types.h':                  'typedef int NativeNumber;\n'
		'types.c.v':                r'module main
#include "@VMODROOT/types.h"
struct NativeBox { value C.NativeNumber }
fn native_box_value() int {
	box := NativeBox{value: 7}
	return int(box.value)
}
'
	}
	for name, source in native {
		files[name] = source
	}
	write_fastc_vox_review_files(root, files)
}

fn test_fastc_vox_review_plain_v_cases() {
	$if macos || linux {
		root := fastc_vox_review_root
		prepare_fastc_vox_review_project(root)
		run_fastc_vox_review_modes(root, 'plain')
	}
}

fn run_fastc_vox_native_review_case(probe string) {
	$if macos || linux {
		root := fastc_vox_review_root
		prepare_fastc_vox_review_project(root)
		if os.getenv('VTEST_ONLY_FN') != '' {
			run_fastc_vox_review_modes(root, probe)
			return
		}
		completed := os.join_path(root, 'native.ok')
		if !os.is_file(completed) {
			run_fastc_vox_review_modes(root, 'native_all')
			os.write_file(completed, '') or { panic(err) }
		}
	}
}

fn test_fastc_vox_review_headers_after_native_includes_define_field_types() {
	run_fastc_vox_native_review_case('following_header')
}

fn test_fastc_vox_review_header_macro_defaults_survive_relocation() {
	run_fastc_vox_native_review_case('header_macro_default')
}

fn test_fastc_vox_review_native_includes_keep_macro_context() {
	run_fastc_vox_native_review_case('native_macros')
}
