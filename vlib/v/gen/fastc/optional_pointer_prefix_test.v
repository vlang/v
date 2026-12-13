module fastc

import os
import time
import v.cmdexec
import v.pref

const fastc_flow_probe_root = os.join_path(os.vtmp_dir(),
	'fastc_flow_probe_${os.getpid()}_${time.now().unix_nano()}')

const fastc_flow_probe_marker = '__fastc_flow_probe__:'

fn fastc_flow_local_cases(explicit_clang bool) []string {
	if explicit_clang {
		return ['call_type_test', 'unsafe_or_scope', 'capture_comment_closers',
			'translated_constant_division', 'escaped_identifier']
	}
	return ['optional_sum_fallback', 'trailing_call_comma', 'selected_branch']
}

fn testsuite_end() {
	os.rmdir_all(fastc_flow_probe_root) or {}
}

fn fastc_flow_probe_program(explicit_clang bool) !string {
	mode := if explicit_clang { 'clang' } else { 'default' }
	root := os.join_path(fastc_flow_probe_root, mode)
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	cases := if explicit_clang {
		{
			'call_type_test':         fastc_flow_call_type_test_source
			'spawn_parameter_escape': fastc_flow_spawn_parameter_escape_source
			'unsafe_or_scope':        fastc_flow_unsafe_or_scope_source
		}
	} else {
		{
			'optional_sum_fallback': fastc_flow_optional_sum_fallback_source
			'trailing_call_comma':   fastc_flow_trailing_call_comma_source
		}
	}
	if explicit_clang {
		spawn_dir := os.join_path(root, 'probe_spawn_parameter_escape')
		os.mkdir_all(spawn_dir)!
		os.write_file(os.join_path(spawn_dir, 'gate.h'), fastc_flow_spawn_parameter_escape_header)!
	} else {
		models := os.join_path(root, 'models')
		os.mkdir_all(models)!
		os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "optional_pointer_prefix" }')!
		os.write_file(os.join_path(models, 'models.v'), fastc_flow_optional_pointer_prefix_models)!
	}
	mut imports := []string{cap: cases.len}
	mut branches := []string{}
	mut calls := map[string]string{}
	for name, fixture in cases {
		probe := 'probe_${name}'
		probe_dir := os.join_path(root, probe)
		os.mkdir_all(probe_dir)!
		assert fixture.starts_with('module main\n') && fixture.contains('\nfn main() {'), name
		source := fixture.replace_once('module main\n', 'module ${probe}\n').replace_once('\nfn main() {',
			'\npub fn exercise() {')
		os.write_file(os.join_path(probe_dir, 'probe.v'), source)!
		imports << 'import ${probe}'
		calls[name] = '${probe}.exercise()'
	}
	mut escaped_declarations := ''
	if explicit_clang {
		for name, fixture in {
			'translated_constant_division': $embed_file('testdata/oracle_translated_division.vv').to_string()
			'capture_comment_closers':      $embed_file('testdata/capture_comment_closers.vv').to_string()
		} {
			os.write_file(os.join_path(root, '${name}.v'),
				fixture.replace_once('fn main()', 'fn check_${name}()'))!
			calls[name] = 'check_${name}()'
		}
		// Keep the @FN assertion in the real entry function.
		escaped := $embed_file('testdata/escaped_identifier.vv').to_string()
		escaped_declarations = escaped.all_after('module main
').all_before('
fn main() {')
		body := escaped.all_after('
fn main() {
').all_before_last('
}')
		calls['escaped_identifier'] = body
	} else {
		selected := $embed_file('testdata/oracle_selected_branch.vv').to_string()
		os.write_file(os.join_path(root, 'selected_branch.v'),
			selected.replace_once('fn main()', 'fn check_selected_branch()'))!
		calls['selected_branch'] = 'check_selected_branch()'
	}
	if explicit_clang {
		// The thread gate starts fresh for this probe.
		branches << 'if name == "spawn_parameter_escape" {
			probe_spawn_parameter_escape.exercise()
			return
		}'
	}
	for name in fastc_flow_local_cases(explicit_clang) {
		call := calls[name] or { panic('missing FastC flow probe ${name}') }
		branches << 'if name == "${name}" || all_local {
			if all_local { println("${fastc_flow_probe_marker}${name}") }
			${call}
			if !all_local { return }
		}'
	}
	branches << 'if all_local { println("${fastc_flow_probe_marker}end"); return }'
	// These probes exercise control flow in the actual entry function.
	entry_name := if explicit_clang {
		'assert_fallback_boundary'
	} else {
		'optional_pointer_prefix'
	}
	entry_source := if explicit_clang {
		fastc_flow_assert_fallback_boundary_source
	} else {
		fastc_flow_optional_pointer_prefix_source
	}
	main_start := '\nfn main() {\n'
	source := 'module main
${imports.join('\n')}
${escaped_declarations}
${entry_source.all_after('module main\n').all_before(main_start)}

fn C.getenv(&char) &char

fn main() {
    selected := unsafe { C.getenv(c"FASTC_FLOW_PROBE") }
    if selected == unsafe { nil } { panic("missing FastC control-flow probe") }
    name := unsafe { cstring_to_vstring(selected) }
    all_local := name == "local_cases"
    ${branches.join('\n    ')}
    if name != "${entry_name}" { panic("unknown FastC control-flow probe") }
' + entry_source.all_after(main_start)
	os.write_file(os.join_path(root, 'main.v'), source)!
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.backend = 'fastc'
	if explicit_clang {
		prefs.ccompiler = 'clang'
	}
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
	c_source := generate_files([root], prefs)!
	support := if explicit_clang { fastc_flow_spawn_parameter_escape_c } else { '' }
	c_path := os.join_path(root, 'main.c')
	os.write_file(c_path, c_source + support)!
	build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-o', program, c_path])
	assert build.exit_code == 0, build.output
	return program
}

fn run_fastc_flow_probe(name string, explicit_clang bool, args []string) os.Result {
	program := fastc_flow_probe_program(explicit_clang) or { panic(err) }
	probes := fastc_flow_local_cases(explicit_clang)
	index := probes.index(name)
	if index < 0 || args.len > 0 || os.getenv('VTEST_ONLY_FN') != '' {
		return cmdexec.run_in_merged_with_env(program, args, '', {
			'FASTC_FLOW_PROBE': name
		})
	}
	output_path := program + '.out'
	if !os.is_file(output_path) {
		run := cmdexec.run_in_merged_with_env(program, [], '', {
			'FASTC_FLOW_PROBE': 'local_cases'
		})
		if run.exit_code != 0 {
			return run
		}
		assert run.output.starts_with('${fastc_flow_probe_marker}${probes[0]}\n'), run.output
		assert run.output.ends_with('${fastc_flow_probe_marker}end\n'), run.output
		os.write_file(output_path, run.output) or { panic(err) }
	}
	output := os.read_file(output_path) or { panic(err) }
	marker := '${fastc_flow_probe_marker}${name}\n'
	begin := output.index(marker) or { panic('missing output for ${name}: ${output}') }
	start := begin + marker.len
	next := probes[index + 1] or { 'end' }
	end := output.index_after('${fastc_flow_probe_marker}${next}\n', start) or {
		panic('missing end of output for ${name}: ${output}')
	}
	return os.Result{
		output: output[start..end]
	}
}

const fastc_flow_optional_pointer_prefix_source = r'module main
import models
fn read() !int { return 20 }
fn maybe() ?int { return 10 }
fn next() ?int { return maybe()? + 1 }
fn text(ok bool) ?string { if !ok { return none }; return "value" }
fn result_text(ok bool) !string { if !ok { return error("missing") }; return "result" }
fn optional_concat(ok bool) ?string { return "map[" + text(ok)? + "]" + text(true)? }
fn result_concat(ok bool) !string { return "map[" + result_text(ok)! + "]" + result_text(true)! }
fn arithmetic() ?int { return maybe()? + maybe()? * 2 }
fn identity(value string) string { return value }
fn concat_argument() ?string { return identity("[" + text(true)?) }
fn main() {
	mut pointer := ?&models.Record(none)
	if _ := pointer { assert false }
	pointer = &models.Record{ value: read()! + 1 }
	if record := pointer { assert record.value == 21 } else { assert false }
	mut local := ?&int(none)
	if _ := local { assert false }
	assert read()! & 7 == 4
	assert (next() or { 0 }) == 11
	assert (optional_concat(true) or { "bad" }) == "map[value]value"
	assert (optional_concat(false) or { "none" }) == "none"
	assert (result_concat(true) or { "bad" }) == "map[result]result"
	assert (result_concat(false) or { "error" }) == "error"
	assert (arithmetic() or { 0 }) == 30
	assert (concat_argument() or { "bad" }) == "[value"
	println("optional pointer prefixes work")
}
'

const fastc_flow_optional_pointer_prefix_models = 'module models\npub struct Record { pub: value int }\n'

fn test_fastc_optional_pointer_casts_and_propagated_binary_operands() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_flow_probe('optional_pointer_prefix', false, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'optional pointer prefixes work', run.output
}

const fastc_flow_optional_sum_fallback_source = r'module main
struct Record { name string }
type Value = Record | int
fn lookup(values map[int]Value, index int) ?Value {
	return values[index] or { none }
}
fn forward(values map[int]Value, index int) ?Value {
	return lookup(values, index) or { none }
}
fn main() {
	values := {1: Value(Record{"present"}), 2: Value(42)}
	for key in [0, 1, 2] {
		if value := forward(values, key) {
			match value {
				Record { assert key == 1; assert value.name == "present" }
				int { assert key == 2; assert value == 42 }
			}
		} else { assert key == 0 }
	}
	if _ := lookup(map[int]Value{}, 7) { assert false }
	println("optional sum fallbacks work")
}
'

fn test_fastc_optional_sum_fallback_preserves_none_and_present_payloads() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_flow_probe('optional_sum_fallback', false, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'optional sum fallbacks work', run.output
}

const fastc_flow_trailing_call_comma_source = r'module main
fn bounds(left int, right int) (int, int) { return left, right }
fn add(left int, right int) int { return left + right }
fn main() {
	left, right := bounds(
		if true { 17 } else { 0 },
		if false { 0 } else { 25 },
	)
	assert left == 17
	assert right == 25
	assert add(left, right,) == 42
	println("trailing call commas work")
}
'

fn test_fastc_trailing_call_commas_preserve_tuple_and_conditional_arguments() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_flow_probe('trailing_call_comma', false, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'trailing call commas work', run.output
}

const fastc_flow_assert_fallback_boundary_source = $embed_file('testdata/oracle_assert_fallback.vv').to_string()

fn test_fastc_assertions_leave_following_unary_fallback_values_separate() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_flow_probe('assert_fallback_boundary', true, [])
	assert run.exit_code == 0, run.output
	assert run.output == 'assert fallback boundaries work\n', run.output
}

const fastc_flow_call_type_test_source = r'module main
struct Leaf { value int }
struct Branch { code int }
type Tree = Leaf | Branch
struct Holder { value Tree }
fn choose(mut calls int, leafy bool) Tree {
	calls++
	if leafy { return Leaf{ value: 42 } }
	return Branch{ code: 7 }
}
fn identity(value Tree) Tree { return value }
fn main() {
	mut calls := 0
	assert choose(mut calls, true) is Leaf
	assert calls == 1
	assert choose(mut calls, false) !is Leaf
	assert calls == 2
	assert choose(mut calls, true) is Leaf && choose(mut calls, false) !is Leaf
	assert calls == 4
	assert choose(mut calls, false) is Leaf || choose(mut calls, true) is Leaf
	assert calls == 6
	assert !(choose(mut calls, false) is Leaf)
	assert calls == 7
	assert true || choose(mut calls, false) is Leaf
	assert !(false && choose(mut calls, true) is Leaf)
	assert calls == 7
	kind := if identity(Leaf{ value: 42 }) is Leaf { "leaf" } else { "branch" }
	assert kind == "leaf"
	holder := Holder{ value: Leaf{ value: 42 } }
	assert holder.value is Leaf
	assert identity(holder.value) is Leaf
	assert (identity(Leaf{}) is Leaf) != (identity(Branch{}) is Leaf)
}
'

fn test_fastc_call_type_tests_preserve_tags_and_short_circuiting() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_flow_probe('call_type_test', true, [])
	assert run.exit_code == 0, run.output
}

const fastc_flow_spawn_parameter_escape_source = r'module main
#include "@DIR/gate.h"
struct State {
mut:
	value i64
	values []i64
}
fn C.clobber_stack()
fn C.set_state_value(state voidptr, value i64)
fn C.wait_gate()
fn C.release_gate()
fn C.reset_gate()
fn read_after(state &State) i64 {
	C.wait_gate()
	return state.value + state.values[0]
}
fn (state &State) read_method() i64 {
	C.wait_gate()
	return state.value + state.values[0]
}
fn start(state State) thread i64 {
	return spawn read_after(&state)
}
fn make_worker(value i64) thread i64 {
	state := State{value: value, values: [i64(1)]}
	return start(state)
}
fn start_method(state State) thread i64 {
	return spawn state.read_method()
}
fn start_shared(state State) []thread i64 {
	mut workers := []thread i64{}
	workers << spawn read_after(&state)
	workers << spawn read_after(&state)
	C.set_state_value(voidptr(&state), 99)
	return workers
}
fn start_borrowed(state &State) thread i64 {
	return spawn read_after(state)
}
fn main() {
	first := make_worker(42)
	second := make_worker(99)
	C.clobber_stack()
	C.release_gate()
	assert first.wait() == 43
	assert second.wait() == 100
	C.reset_gate()
	original := State{value: 42, values: [i64(1)]}
	shared := start_shared(original)
	C.clobber_stack()
	C.release_gate()
	assert shared.wait() == [i64(100), 100]
	assert original.value == 42
	C.reset_gate()
	mut borrowed := State{value: 5, values: [i64(1)]}
	worker := start_borrowed(&borrowed)
	borrowed.value = 7
	C.release_gate()
	assert worker.wait() == 8
	C.reset_gate()
	method := start_method(State{value: 70, values: [i64(2)]})
	C.clobber_stack()
	C.release_gate()
	assert method.wait() == 72
}
'

const fastc_flow_spawn_parameter_escape_header = '#include <stdint.h>
void clobber_stack(void);
void set_state_value(void *state, int64_t value);
void wait_gate(void);
void release_gate(void);
void reset_gate(void);
'

const fastc_flow_spawn_parameter_escape_c = r'
static pthread_mutex_t gate_mutex = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t gate_cond = PTHREAD_COND_INITIALIZER;
static bool gate_ready;
void wait_gate(void) {
	pthread_mutex_lock(&gate_mutex);
	while (!gate_ready) pthread_cond_wait(&gate_cond, &gate_mutex);
	pthread_mutex_unlock(&gate_mutex);
}
void release_gate(void) {
	pthread_mutex_lock(&gate_mutex);
	gate_ready = true;
	pthread_cond_broadcast(&gate_cond);
	pthread_mutex_unlock(&gate_mutex);
}
void reset_gate(void) {
	pthread_mutex_lock(&gate_mutex);
	gate_ready = false;
	pthread_mutex_unlock(&gate_mutex);
}
void clobber_stack(void) {
	volatile u64 storage[8192];
	for (int i = 0; i < 8192; i++) storage[i] = 0x1111222233334444;
}
void set_state_value(void *state, int64_t value) { *(int64_t *)state = value; }
'

fn test_fastc_spawned_parameter_addresses_keep_one_live_storage_cell() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_flow_probe('spawn_parameter_escape', true, [])
	assert run.exit_code == 0, run.output
}

const fastc_flow_unsafe_or_scope_source = r'module main
import os
struct Node {
mut:
	value int
	children map[string]&Node
}
fn ensure_child(parent &Node, name string) &Node {
	if name in parent.children {
		return unsafe { parent.children[name] or { panic("missing child ${name}") } }
	}
	mut new_node := &Node{ value: 40 }
	new_node.value += 2
	return new_node
}
fn child_or_return(parent &Node, name string) &Node {
	if name.len > 0 {
		return unsafe { parent.children[name] or { return &Node{ value: -1 } } }
	}
	mut new_node := &Node{ value: 90 }
	new_node.value += 9
	return new_node
}
fn child_or_panic(parent &Node, name string) &Node {
	return unsafe { unsafe { parent.children[name] or { panic("missing child ${name}") } } }
}
fn child_or_value(parent &Node, name string) &Node {
	return unsafe { parent.children[name] or { &Node{ value: -2 } } }
}
fn main() {
	child := &Node{ value: 7 }
	parent := &Node{ children: { "present": child } }
	if os.args.len > 1 {
		child_or_panic(parent, "absent")
		return
	}
	assert ensure_child(parent, "present") == child
	created := ensure_child(parent, "absent")
	assert created.value == 42
	assert child_or_return(parent, "present") == child
	missing := child_or_return(parent, "absent")
	assert missing.value == -1
	later := child_or_return(parent, "")
	assert later.value == 99
	assert child_or_panic(parent, "present") == child
	assert child_or_value(parent, "present") == child
	fallback := child_or_value(parent, "absent")
	assert fallback.value == -2
	println("unsafe fallback scopes work")
}
'

fn test_fastc_unsafe_map_or_return_keeps_enclosing_block_scopes() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_flow_probe('unsafe_or_scope', true, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'unsafe fallback scopes work', run.output
	failed := run_fastc_flow_probe('unsafe_or_scope', true, ['missing'])
	assert failed.exit_code != 0, failed.output
	assert failed.output.contains('missing child absent'), failed.output
}

fn test_fastc_escaped_keyword_fields_and_locals_preserve_pseudo_values() {
	$if macos || linux {
		run := run_fastc_flow_probe('escaped_identifier', true, [])
		assert run.exit_code == 0, run.output
		mut prefs := pref.new_preferences()
		prefs.vroot = @VEXEROOT
		prefs.building_v = true
		prefs.backend = 'fastc'
		prefs.ccompiler = 'clang'
		prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
		mut unsupported := ''
		_ := generate('module main\nfn main() { println(@UNKNOWN) }', 'unknown_pseudo.v', prefs) or {
			unsupported = err.msg()
			''
		}
		assert unsupported.contains('compile-time pseudo value `@UNKNOWN`'), unsupported
	}
}

fn test_fastc_selected_comptime_branch_skips_later_type_resolution() {
	$if macos || linux {
		run := run_fastc_flow_probe('selected_branch', false, [])
		assert run.exit_code == 0, run.output
		assert run.output == 'selected branch\n'
		mut prefs := pref.new_preferences()
		prefs.vroot = @VEXEROOT
		prefs.building_v = true
		prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
		mut message := ''
		_ := generate('module main\nfn main() { $if i32 is string {} $else $if i32 is MissingType {} }', 'active_type.v', prefs) or {
			message = err.msg()
			''
		}
		assert message.contains('undeclared type `MissingType`'), message
	}
}

fn test_fastc_capture_comment_closing_idioms_compile_and_run() {
	$if macos || linux {
		run := run_fastc_flow_probe('capture_comment_closers', true, [])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'capture comment closures work', run.output
	}
}

fn test_fastc_translated_positive_constant_division_matches_ordinary_c() {
	$if macos || linux {
		run := run_fastc_flow_probe('translated_constant_division', true, [])
		assert run.exit_code == 0, run.output
		assert run.output == 'translated constant division works\n', run.output
	}
}
