module eval

import os

fn runtime_inference_matches_native(source string, expected string) {
	dir := os.join_path(os.vtmp_dir(), 'eval_runtime_inference_${os.getpid()}_${source.len}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'inference.v')
	os.write_file(path, source) or { panic(err) }
	compiled := os.exec([@VEXE, '-no-parallel', '-cc', @CCOMPILER, '-gc', 'none', 'run', path])
	assert compiled.exit_code == 0, compiled.output
	assert compiled.output == expected
	mut e := create()
	e.run_text(source) or { panic(err.msg() + '\n' + e.stdout()) }
	assert e.stdout() == compiled.output
}

fn test_eval_if_preserves_first_primitive_branch_type() {
	runtime_inference_matches_native(r'
fn describe(flag bool) {
	byte_first := if flag { u8(97) } else { 98 }
	literal_first := if flag { 97 } else { u8(98) }
	mixed_width := if flag { u8(97) } else { u16(98) }
	assert sizeof(byte_first) == sizeof(u8)
	assert sizeof(literal_first) == sizeof(int)
	assert sizeof(mixed_width) == sizeof(u8)
	println("${typeof(byte_first).name}:${byte_first}")
	println("${typeof(literal_first).name}:${literal_first}")
	println("${typeof(mixed_width).name}:${mixed_width}")
}
fn main() {
	describe(true)
	describe(false)
}
', 'u8:97\nint:97\nu8:97\nu8:98\nint:98\nu8:98\n')
}

fn test_eval_if_narrows_before_enclosing_expression() {
	runtime_inference_matches_native(r'
fn describe(flag bool) {
	println((if flag { u8(1) } else { 256 }) == 0)
	println(int(if flag { u8(1) } else { 256 }))
	println((if flag { u8(255) } else { 256 }) + 1)
}
fn main() {
	describe(true)
	describe(false)
}
', 'false\n1\n0\ntrue\n0\n1\n')
}

fn test_eval_match_promotes_numeric_variable_branches() {
	runtime_inference_matches_native(r'
fn describe(flag bool) {
	byte := u8(97)
	wide := u16(1000)
	widened := match flag { true { byte } else { wide } }
	reversed := match flag { true { wide } else { byte } }
	literal := match flag { true { byte } else { 98 } }
	literal_first := match flag { true { 97 } else { byte } }
	assert sizeof(widened) == sizeof(u16)
	assert sizeof(reversed) == sizeof(u16)
	assert sizeof(literal) == sizeof(int)
	assert sizeof(literal_first) == sizeof(int)
	println("${typeof(widened).name}:${widened}")
	println("${typeof(reversed).name}:${reversed}")
	println("${typeof(literal).name}:${literal}")
	println("${typeof(literal_first).name}:${literal_first}")
}
fn main() {
	describe(true)
	describe(false)
}
', 'u16:97\nu16:1000\nint:97\nint:97\nu16:1000\nu16:97\nint:98\nint:97\n')
}

fn test_eval_match_promotes_primitive_sum_smartcast_branches() {
	runtime_inference_matches_native(r'
type Small = u8 | u16
fn describe(value Small) {
	result := match value {
		u8 {
			assert typeof(value).name == "u8"
			value
		}
		u16 {
			assert typeof(value).name == "u16"
			value
		}
	}
	assert sizeof(result) == sizeof(u16)
	println("${typeof(result).name}:${result}")
}
fn main() {
	describe(Small(u8(255)))
	describe(Small(u16(1000)))
}
', 'u16:255\nu16:1000\n')
}

fn test_eval_branch_types_include_local_tails_and_ignore_returns() {
	runtime_inference_matches_native(r'
fn local_tails(flag bool) {
	block_value := unsafe { local := u8(97); local }
	if_value := if flag { local := u8(98); local } else { u8(99) }
	match_value := match flag { true { local := u8(100); local } else { u8(101) } }
	println("${typeof(block_value).name}:${block_value}")
	println("${typeof(if_value).name}:${if_value}")
	println("${typeof(match_value).name}:${match_value}")
}
fn first_return(flag bool) {
	value := if flag { return } else { u8(102) }
	println("${typeof(value).name}:${value}")
}
fn second_return(flag bool) {
	value := if flag { u8(103) } else { return }
	println("${typeof(value).name}:${value}")
}
fn match_return(flag bool) {
	value := match flag { true { return } else { u8(104) } }
	println("${typeof(value).name}:${value}")
}
fn main() {
	local_tails(true)
	local_tails(false)
	first_return(true)
	first_return(false)
	second_return(true)
	second_return(false)
	match_return(true)
	match_return(false)
}
', 'u8:97\nu8:98\nu8:100\nu8:97\nu8:99\nu8:101\nu8:102\nu8:103\nu8:104\n')
}

fn test_eval_type_queries_do_not_execute_branch_conditions_or_local_initializers() {
	runtime_inference_matches_native(r'
struct Calls {
mut:
	conditions int
	values int
}
fn condition(mut calls Calls) bool {
	calls.conditions++
	return true
}
fn byte_value(mut calls Calls) u8 {
	calls.values++
	return u8(97)
}
fn main() {
	mut calls := Calls{}
	println(typeof(if condition(mut calls) { byte_value(mut calls) } else { u8(0) }).name)
	println(typeof(match condition(mut calls) { true { byte_value(mut calls) } else { u8(0) } }).name)
	println(typeof(unsafe { local := byte_value(mut calls); local }).name)
	assert calls.conditions == 0
	assert calls.values == 0
	first := if condition(mut calls) { local := byte_value(mut calls); local } else { u8(0) }
	assert first == u8(97)
	assert calls.conditions == 1
	assert calls.values == 1
	second := match condition(mut calls) { true { local := byte_value(mut calls); local } else { u8(0) } }
	assert second == u8(97)
	assert calls.conditions == 2
	assert calls.values == 2
	third := unsafe { local := byte_value(mut calls); local }
	assert third == u8(97)
	assert calls.conditions == 2
	assert calls.values == 3
	println("${calls.conditions}:${calls.values}")
}
', 'u8\nu8\nu8\n2:3\n')
}

fn test_eval_guard_type_queries_do_not_call_optional_function_or_map_key() {
	runtime_inference_matches_native(r'
struct Calls {
mut:
	count int
}
fn optional_byte(mut calls Calls, present bool) ?u8 {
	calls.count++
	if present { return u8(9) }
	return none
}
fn key(mut calls Calls) string {
	calls.count++
	return "x"
}
fn main() {
	mut calls := Calls{}
	values := {"x": u8(11)}
	println(typeof(if item := optional_byte(mut calls, true) { item } else { u8(0) }).name)
	println(typeof(if item := values[key(mut calls)] { item } else { u8(0) }).name)
	assert calls.count == 0
	present := if item := optional_byte(mut calls, true) { item } else { u8(0) }
	absent := if item := optional_byte(mut calls, false) { item } else { u8(7) }
	stored := if item := values[key(mut calls)] { item } else { u8(0) }
	missing := if item := values["missing"] { item } else { u8(13) }
	assert calls.count == 3
	println("${typeof(present).name}:${present}")
	println("${typeof(absent).name}:${absent}")
	println("${typeof(stored).name}:${stored}")
	println("${typeof(missing).name}:${missing}")
	println(calls.count)
}
', 'u8\nu8\nu8:9\nu8:7\nu8:11\nu8:13\n3\n')
}

fn test_eval_nested_conditional_tails_keep_values_and_evaluate_once() {
	runtime_inference_matches_native(r'
struct Calls {
mut:
	conditions int
	values int
}
fn condition(mut calls Calls, value bool) bool {
	calls.conditions++
	return value
}
fn counted(mut calls Calls, value u32) u32 {
	calls.values++
	return value
}
fn describe(outer bool, inner bool) {
	mut calls := Calls{}
	if_if := if condition(mut calls, outer) {
		if condition(mut calls, inner) { counted(mut calls, 11) } else { counted(mut calls, 12) }
	} else { counted(mut calls, 13) }
	if_match := if condition(mut calls, outer) {
		match condition(mut calls, inner) { true { counted(mut calls, 21) } else { counted(mut calls, 22) } }
	} else { counted(mut calls, 23) }
	match_if := match condition(mut calls, outer) {
		true { if condition(mut calls, inner) { counted(mut calls, 31) } else { counted(mut calls, 32) } }
		else { counted(mut calls, 33) }
	}
	match_match := match condition(mut calls, outer) {
		true { match condition(mut calls, inner) { true { counted(mut calls, 41) } else { counted(mut calls, 42) } } }
		else { counted(mut calls, 43) }
	}
	assert typeof(if_if).name == "u32"
	assert typeof(if_match).name == "u32"
	assert typeof(match_if).name == "u32"
	assert typeof(match_match).name == "u32"
	assert calls.conditions == if outer { 8 } else { 4 }
	assert calls.values == 4
	println("${if_if}:${if_match}:${match_if}:${match_match}:${calls.conditions}:${calls.values}")
}
fn main() {
	describe(true, true)
	describe(true, false)
	describe(false, true)
}
', '11:21:31:41:8:4\n12:22:32:42:8:4\n13:23:33:43:4:4\n')
}

fn test_eval_nested_conditional_tails_keep_expected_enum_types() {
	runtime_inference_matches_native(r'
enum Mode as u8 { off on waiting }
fn choose_if(flag bool, inner bool) Mode {
	return if flag {
		if inner { .off } else { .on }
	} else {
		match inner { true { .waiting } else { .off } }
	}
}
fn choose_match(flag bool, inner bool) Mode {
	return match flag {
		true { match inner { true { .off } else { .on } } }
		else { if inner { .waiting } else { .off } }
	}
}
fn main() {
	assert choose_if(true, false) == .on
	assert choose_if(false, true) == .waiting
	assert choose_match(true, false) == .on
	assert choose_match(false, true) == .waiting
	println(choose_if(true, false))
	println(choose_if(false, true))
	println(choose_match(true, false))
	println(choose_match(false, true))
}
', 'on\nwaiting\non\nwaiting\n')
}

fn test_eval_nested_conditional_tails_propagate_returns_and_defers() {
	runtime_inference_matches_native(r'
fn return_if(flag bool, mut events []int) u32 {
	defer { events << 9 }
	value := if events.len == 0 {
		defer { events << 8 }
		if flag { return u32(7) } else { u32(3) }
	} else { u32(0) }
	events << 1
	return value
}
fn return_match(flag bool, mut events []int) u32 {
	defer { events << 6 }
	value := match events.len {
		0 {
			defer { events << 5 }
			match flag { true { return u32(11) } else { u32(4) } }
		}
		else { u32(0) }
	}
	events << 2
	return value
}
fn local_labels(flag bool) int {
	result := unsafe {
		if flag {
			mut count := 0
			again:
			count++
			if count < 2 { goto again }
			assert count == 2
		}
		42
	}
	return result
}
fn main() {
	mut events := []int{}
	assert return_if(true, mut events) == 7
	assert events == [8, 9]
	events.clear()
	assert return_if(false, mut events) == 3
	assert events == [8, 1, 9]
	events.clear()
	assert return_match(true, mut events) == 11
	assert events == [5, 6]
	events.clear()
	assert return_match(false, mut events) == 4
	assert events == [5, 2, 6]
	assert local_labels(true) == 42
	println("nested returns and defers passed")
}
', 'nested returns and defers passed\n')
}

fn test_eval_compiler_source_type_syntax_matches_checked_native_execution() {
	dir := os.join_path(os.vtmp_dir(), 'eval_source_type_syntax_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'syntax.v')
	os.write_file(path, r'
import v.flat
fn main() {
	for text in ["int", "[]int", "map[string]int", "(int, string)"] {
		id := flat.source_type_id(text)
		syntax := flat.source_type_syntax(id)
		assert syntax == flat.source_type_syntax(id)
		assert flat.source_type_name(syntax.trimmed()) == text
		println("${text}:${int(syntax.kind())}:${flat.source_type_name(syntax.base())}:${syntax.args().len}")
	}
}
') or { panic(err) }
	compiled := os.exec([@VEXE, '-no-parallel', '-no-prealloc', '-cc', @CCOMPILER, '-gc', 'none',
		'run', path])
	assert compiled.exit_code == 0, compiled.output
	assert compiled.output == 'int:1::0\n[]int:3:int:0\nmap[string]int:7:int:1\n(int, string):9::2\n'
	interpreted := os.exec([@VEXE, '-no-parallel', '-no-prealloc', '-gc', 'none', '-b', 'eval',
		'run', path])
	assert interpreted.exit_code == 0, interpreted.output
	assert interpreted.output == compiled.output
}
