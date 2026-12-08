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
