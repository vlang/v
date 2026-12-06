import os
import time
import v.cmdexec

const backend_value_lifetime_root = os.join_path(os.vtmp_dir(),
	'backend_value_lifetime_${os.getpid()}_${time.now().unix_nano()}')

const no_gc_probe_groups = {
	'no_gc_pointer_batch':  ['pointer_array', 'pointer_interface', 'pointer_interface_body',
		'pointer_sum', 'voidptr_alias', 'fixed_array_struct_copy']
	'no_gc_call_batch':     ['call_rewrite', 'generic_constant', 'mixed_callback_parameters',
		'generic_implicit', 'generic_explicit', 'generic_deferred']
	'no_gc_c_oracle_batch': ['oracle_interface_receiver', 'oracle_assert_fallback',
		'oracle_translated_division', 'oracle_generic_interface_fields', 'oracle_smartcast_pointer']
}

// These cached FastC probes use only local state. The environment probe runs separately.
const cached_fastc_probes = ['or_conditional_return_struct', 'parallel_option_fields',
	'promoted_pointer_method', 'float_interpolation', 'fn_value_argument', 'generator_constructs',
	'signed_interpolation', 'mut_interface_argument', 'string_literal_names',
	'composite_integer_callbacks', 'integer_argument_contexts']

const default_gc_output_probes = ['or_block_wrapper_value', 'seed_defaults', 'embedded_channel_property',
	'fn_array_field_assignment', 'project_module_shadow', 'heap_values']
const no_prealloc_output_probes = ['array_call_result', 'nested_collection', 'array_literal_names',
	'pointer_sizeof', 'embed_method', 'range_membership', 'index_mutation']
// The reference probes write to distinct globals.
const c_globals_output_probes = ['oracle_transparent_generic', 'oracle_indexed_callback',
	'oracle_compound_dimensions']

const value_lifetime_output_batch = 'output_probes'
const value_lifetime_probe_marker = '__value_lifetime_probe__:'

enum BackendValueLifetimeBuild {
	default_gc
	no_gc
	no_gc_globals
	cached
	no_prealloc
}

fn testsuite_end() {
	os.rmdir_all(backend_value_lifetime_root) or {}
}

fn write_backend_value_lifetime_sources(root string, mode BackendValueLifetimeBuild, backend string) ! {
	main_file := os.join_path(root, 'main.v')
	if os.is_file(main_file) {
		return
	}
	os.mkdir_all(root)!
	if mode == .no_prealloc {
		os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'embed_method' }")!
		os.write_file(os.join_path(root, 'payload.txt'), 'start')!
	} else if mode != .cached {
		os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'backend_value_lifetime' }")!
	}
	mut checks := []string{}
	cases := match mode {
		.default_gc {
			$if macos || linux {
				checks << write_default_backend_storage_probes(root, backend)!
			}
			os.mkdir_all(os.join_path(root, 'values'))!
			os.write_file(os.join_path(root, 'values', 'values.v'), backend_value_lifetime_values)!
			os.write_file(os.join_path(root, 'external.v'), backend_value_lifetime_external)!
			os.write_file(os.join_path(root, 'forward.v'), backend_value_lifetime_forward)!
			{
				'parallel_declaration':      backend_value_parallel_declaration
				'callback_signature_key':    backend_value_lifetime_callback_signature_key
				'fn_array_field_assignment': backend_value_lifetime_fn_array_field_assignment
				'if_guard_option_branch':    backend_value_lifetime_if_guard_option_branch
				'option_control_flow':       backend_value_lifetime_option_control_flow
				'or_block_wrapper_value':    backend_value_lifetime_or_block_wrapper_value
				'sum_conversion_reference':  backend_value_lifetime_sum_conversion_reference
				'seed_defaults':             backend_value_lifetime_seed_defaults
				'embedded_channel_property': backend_value_lifetime_embedded_channel_property
				'interface_method_index':    backend_value_lifetime_interface_method_index
			}
		}
		.no_gc {
			$if macos || linux {
				if backend == 'c' {
					checks << write_c_oracle_probes(root)!
				}
			}
			write_backend_import_fixtures(root, backend)!
			os.mkdir_all(os.join_path(root, 'util'))!
			os.write_file(os.join_path(root, 'util', 'util.v'), $embed_file('testdata/nil_context_util.vv').to_string())!
			checks << ['interleaved', 'selected']
			write_fastc_process_comparisons(root, backend)!
			checks << ['nil_context_modules', 'remaining_modules']
			os.write_file(os.join_path(root, 'pointer_value.v'), backend_value_lifetime_pointer_value)!
			os.write_file(os.join_path(root, 'generic_inference.v'), backend_value_lifetime_generic_inference)!
			os.write_file(os.join_path(root, 'review_regressions.c.v'), backend_value_lifetime_review_regressions)!
			checks << ['pointer_array', 'pointer_interface', 'pointer_interface_body',
				'generic_implicit', 'generic_explicit', 'generic_deferred', 'pointer_sum',
				'voidptr_alias', 'numeric_alias_sum', 'fixed_array_struct_copy', 'conditional_constant',
				'tab_channel']
			{
				'nil_callback':              backend_value_nil_callback
				'call_rewrite':              backend_value_lifetime_call_rewrite
				'generic_constant':          backend_value_lifetime_generic_constant
				'mixed_callback_parameters': backend_value_lifetime_mixed_callback_parameters
			}
		}
		.no_gc_globals {
			checks << write_c_globals_oracle_probes(root)!
			map[string]string{}
		}
		.cached {
			{
				'or_conditional_return_struct':  backend_value_lifetime_or_conditional_return_struct
				'parallel_option_fields':        backend_value_lifetime_parallel_option_fields
				'promoted_pointer_method':       backend_value_lifetime_promoted_pointer_method
				'typed_pointer_nil_comparisons': backend_value_lifetime_typed_pointer_nil_comparisons
			}
		}
		.no_prealloc {
			{
				'array_call_result':   $embed_file('testdata/array_call_result.vv').to_string().replace_once('fn main()', 'fn check_array_call_result()')
				'nested_collection':   $embed_file('testdata/nested_collection_expression.vv').to_string().replace_once('fn main()', 'fn check_nested_collection()')
				'array_literal_names': backend_runtime_array_literal_names
				'pointer_sizeof':      backend_runtime_pointer_sizeof
				'embed_method':        backend_runtime_embed_method
				'range_membership':    $embed_file('testdata/nested_range_membership.vv').to_string().replace_once('fn main()', 'fn check_range_membership()')
				'index_mutation':      $embed_file('testdata/nested_index_mutation.vv').to_string().replace_once('fn main()', 'fn check_index_mutation()')
			}
		}
	}
	if backend == 'fastc' {
		if mode == .cached {
			checks << write_fastc_integer_context_probes(root)!
		}
		$if macos || linux {
			if mode == .cached {
				checks << write_fastc_cached_runtime_probes(root)!
			} else if mode == .default_gc {
				checks << write_fastc_dependency_probes(root)!
			}
		}
	}
	mut dispatch := 'module main
fn C.getenv(&char) &char
fn main() {
	selected := unsafe { C.getenv(c"BACKEND_VALUE_LIFETIME_CASE") }
	if selected == unsafe { nil } { panic("missing value lifetime case") }
	match unsafe { cstring_to_vstring(selected) } {
'
	for name, source in cases {
		os.write_file(os.join_path(root, '${name}.v'), source)!
		checks << name
	}
	for name in checks {
		dispatch += '\t\t"${name}" { check_${name}() }\n'
	}
	if mode == .default_gc {
		dispatch += '\t\t"value_lifetime_batch" {
			check_callback_signature_key()
			check_if_guard_option_branch()
			check_option_control_flow()
			check_sum_conversion_reference()
			check_interface_method_index()
			check_parallel_declaration()
		}\n'
	} else if mode == .no_gc {
		has_c_oracles := $if macos || linux { backend == 'c' } $else { false }
		for batch, probes in no_gc_probe_groups {
			if batch == 'no_gc_c_oracle_batch' && !has_c_oracles {
				continue
			}
			dispatch += backend_value_lifetime_marked_batch(batch, probes)
		}
	}
	output_probes := backend_value_lifetime_output_probes(backend, mode)
	if output_probes.len > 0 {
		dispatch += backend_value_lifetime_marked_batch(value_lifetime_output_batch, output_probes)
	}
	dispatch += '\t\telse { panic("unknown value lifetime case") }\n\t}\n}\n'
	os.write_file(main_file, dispatch)!
}

fn backend_value_lifetime_output_probes(backend string, mode BackendValueLifetimeBuild) []string {
	$if macos || linux {
		if mode == .default_gc {
			return if backend == 'fastc' {
				[...default_gc_output_probes, 'constant_dependency', 'native_input']
			} else {
				default_gc_output_probes
			}
		}
		if backend == 'c' && mode == .no_gc_globals {
			return c_globals_output_probes
		}
		if backend == 'fastc' {
			return match mode {
				.cached { cached_fastc_probes }
				.no_prealloc { no_prealloc_output_probes }
				else { []string{} }
			}
		}
	}
	return []
}

fn backend_value_lifetime_marked_batch(batch string, probes []string) string {
	mut branch := '\t\t"${batch}" {\n'
	for name in probes {
		branch += '\t\t\tprintln("${value_lifetime_probe_marker}${name}")\n\t\t\tcheck_${name}()\n'
	}
	return branch + '\t\t\tprintln("${value_lifetime_probe_marker}end")\n\t\t}\n'
}

fn backend_value_lifetime_program(backend string, mode BackendValueLifetimeBuild) !string {
	profile_root := os.join_path(backend_value_lifetime_root, mode.str())
	// Keep backend-specific sources separate.
	root := os.join_path(profile_root, backend)
	suffix := $if windows { '.exe' } $else { '' }
	program := os.join_path(root, 'program_${backend}${suffix}')
	if os.is_executable(program) {
		return program
	}
	write_backend_value_lifetime_sources(root, mode, backend)!
	mut args := ['-b', backend]
	if mode != .cached {
		args << '-nocache'
	}
	if mode in [.no_gc, .no_gc_globals, .no_prealloc] {
		args << ['-gc', 'none']
	}
	if mode == .no_prealloc {
		args << '-no-prealloc'
	}
	if mode == .no_gc_globals {
		args << '-enable-globals'
	}
	args << ['-o', program, root]
	build := cmdexec.run_in_merged_with_env(@VEXE, args, '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, '${backend}: ${build.output}'
	return program
}

fn run_backend_value_lifetime_case(backend string, name string, mode BackendValueLifetimeBuild) !os.Result {
	if os.getenv('VTEST_ONLY_FN') == '' {
		probes := backend_value_lifetime_output_probes(backend, mode)
		index := probes.index(name)
		if index >= 0 {
			output := backend_value_lifetime_batch_output(backend, value_lifetime_output_batch, mode)!
			return os.Result{
				output: backend_value_lifetime_probe_output(output, probes, index)!
			}
		}
	}
	return run_backend_value_lifetime_probe(backend, name, mode)
}

fn run_backend_value_lifetime_probe(backend string, name string, mode BackendValueLifetimeBuild) !os.Result {
	program := backend_value_lifetime_program(backend, mode)!
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'BACKEND_VALUE_LIFETIME_CASE': name
	})
	assert run.exit_code == 0, '${backend}: ${run.output}'
	return run
}

// These probes only use local state. Run them once per backend and reuse the
// successful output for each of the test functions that checks the batch.
fn run_backend_value_lifetime_batch(backend string, name string) !string {
	if os.getenv('VTEST_ONLY_FN') != '' {
		return run_backend_value_lifetime_case(backend, name, .default_gc)!.output
	}
	return backend_value_lifetime_batch_output(backend, 'value_lifetime_batch', .default_gc)
}

fn backend_value_lifetime_batch_output(backend string, batch string, mode BackendValueLifetimeBuild) !string {
	result_file := os.join_path(backend_value_lifetime_root, '${mode}_${batch}_${backend}.out')
	if os.is_file(result_file) {
		return os.read_file(result_file)
	}
	result := run_backend_value_lifetime_probe(backend, batch, mode)!
	os.write_file(result_file, result.output)!
	return result.output
}

const backend_value_lifetime_callback_signature_key = r'module main
struct Value { items []int }
fn increment(value int) int { return value + 1 }
fn first() {
    callback := increment
    assert callback(2) == 3
}
fn source() ?Value { return Value{items: [4, 2]} }
fn second() int {
    maybe := source()
    value := maybe or { return 0 }
    callback := fn [value] () int {
        mut total := 0
        for item in value.items { total += item }
        return total
    }
    return callback()
}
fn third() int {
    for callback in [increment] { assert callback(6) == 7 }
    maybe := source()
    value := maybe or { return 0 }
    callback := fn [value] () int { return value.items[1] }
    return callback()
}
fn check_callback_signature_key() {
    first()
    assert second() == 6
    assert third() == 2
}
'

fn test_callback_aliases_do_not_retype_option_values_in_other_functions() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run_backend_value_lifetime_batch(backend, 'callback_signature_key')!
		}
	}
}

const backend_value_lifetime_fn_array_field_assignment = "module main
struct Document {
mut:
	cleanup []fn ()
}
fn check_fn_array_field_assignment() {
	mut d := Document{}
	d.cleanup << fn () {
		println('cleanup')
	}
	pending := d.cleanup
	d.cleanup = []fn (){}
	for callback in pending {
		callback()
	}
	mut local := []fn (){}
	local = []fn (){}
	println('\${d.cleanup.len} \${local.len}')
}
"

// `d.callbacks = []fn () {}` assigns an empty array of a function type; the `fn`
// after `[]` is the element type, not a function literal.
fn test_empty_function_array_assignment_to_field() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run := run_backend_value_lifetime_case(backend, 'fn_array_field_assignment', .default_gc)!
			assert run.output.trim_space() == 'cleanup\n0 0', '${backend}: ${run.output}'
		}
	}
}

const backend_value_lifetime_if_guard_option_branch = "module main
struct Host {
mut:
	flushes int
}
fn (mut h Host) flush(mut messages []string) ?string {
	messages << 'flushed'
	h.flushes++
	return 'next.html'
}
fn navigate(parser_host ?&Host) string {
	mut messages := []string{}
	navigation := if mut host := parser_host { host.flush(mut messages) } else { none }
	if destination := navigation {
		return '\${destination} \${messages.len}'
	}
	return 'none'
}
fn check_if_guard_option_branch() {
	mut host := &Host{}
	println(navigate(host))
	println(navigate(none))
}
"

// `x := if h := opt { h.call() } else { none }` keeps the payload type of the option
// branch, which is resolved while the guard local is in scope.
fn test_if_guard_expression_keeps_option_branch_payload() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			output := run_backend_value_lifetime_batch(backend, 'if_guard_option_branch')!
			assert output.trim_space() == 'next.html 1\nnone', '${backend}: ${output}'
		}
	}
}

const backend_value_lifetime_option_control_flow = r'module main
struct GuardValue { number int }
fn maybe(present bool) ?&GuardValue {
    if !present { return none }
    return &GuardValue{number: 42}
}
fn check_option_control_flow() {
    mut total := 0
    for present in [false, true] {
        optional := maybe(present)
        if optional == none { continue }
        value := optional or { continue }
        wrapped := [(optional or { panic("unreachable fallback") })]
        assert wrapped[0] == value
        total += value.number
    }
    assert total == 42
}
'

fn test_explicit_unwrap_after_terminal_none_guard_retains_option_storage() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run_backend_value_lifetime_batch(backend, 'option_control_flow')!
		}
	}
}

const backend_value_lifetime_or_block_wrapper_value = r'module main

const wrapper_bytes = $if true {
	[
		u8(1), 2,
		3
	]!
} $else {
	[u8(0), 0, 0]!
}

fn missing() !int {
	return error("missing")
}

fn missing_void() ! {
	return error("missing void")
}

struct Counter {
mut:
	n int
}

fn touch(mut counter Counter) int {
	counter.n++
	return counter.n
}

fn void_call_handlers() {
	mut counter := Counter{}
	missing_void() or {
		assert err.msg() == "missing void"
		unsafe { touch(mut counter) }
	}
	assert counter.n == 1
	missing_void() or {
		$if true { touch(mut counter) }
	}
	assert counter.n == 2
	missing_void() or { touch(mut counter) }
	assert counter.n == 3
}

fn void_handlers() int {
	mut total := 0
	missing_void() or {
		$if false { total += 100 }
	}
	missing_void() or {
		$if true {
			assert err.msg() == "missing void"
			total += 1
		}
	}
	missing_void() or {
		unsafe {
			$if false { total += 100 }
		}
	}
	missing_void() or {
		$if true {
			unsafe {
				if total == 1 { total += 2 } else { total += 100 }
			}
		}
	}
	missing_void() or {
		if total == 3 { total += 4 } else { total += 100 }
	}
	missing_void() or {
		match total { 7 { total += 8 } else { total += 100 } }
	}
	return total
}

fn final_comptime(b bool) int {
	return missing() or {
		$if true {
			if b { 1 } else { 2 }
		} $else {
			3
		}
	}
}

fn final_comptime_else(b bool) int {
	return missing() or {
		$if false {
			3
		} $else {
			match b { true { 4 } else { 5 } }
		}
	}
}

fn final_comptime_chain(b bool) int {
	return missing() or {
		$if false {
			3
		} $else $if true {
			if b { 6 } else { 7 }
		} $else {
			8
		}
	}
}

fn final_unsafe(b bool) int {
	return missing() or {
		start := 8
		unsafe { if b { start } else { start + 1 } }
	}
}

fn comptime_loop(b bool) int {
	return missing() or {
		$if true {
			mut total := 0
			for i in 0 .. 3 {
				step := i + 1
				if i == 1 { total += step * 10 } else { total += step }
			}
			if b { total } else { total + 100 }
		} $else {
			0
		}
	}
}

fn unsafe_loop(b bool) int {
	return missing() or {
		start := 1
		unsafe {
			mut total := start
			for i in 0 .. 3 {
				step := i + 1
				match i { 1 { total += step * 10 } else { total += step } }
			}
			match b { true { total } else { total + 100 } }
		}
	}
}

fn nested_wrappers(b bool) int {
	return missing() or {
		start := 1
		unsafe {
			mut total := start
			$if true {
				for i in 0 .. 3 {
					step := i + 1
					if i < 2 { total += step } else { total += 10 }
				}
				if b { total } else { total + 100 }
			} $else {
				0
			}
		}
	}
}

fn nonfinal_wrappers() int {
	return missing() or {
		mut total := 0
		$if true {
			if total == 0 { total += 1 } else { total += 100 }
		}
		unsafe {
			match total { 1 { total += 2 } else { total += 100 } }
		}
		total
	}
}

struct OrBlockBox { number int }

fn missing_box() !OrBlockBox {
	return error("missing box")
}

fn comptime_return() !OrBlockBox {
	box := missing_box() or {
		$if true {
			return err
		} $else {
			OrBlockBox{number: 1}
		}
	}
	return box
}

fn unsafe_return() !OrBlockBox {
	box := missing_box() or {
		assert err.msg() == "missing box"
		unsafe { return err }
	}
	return box
}

fn nested_return() !OrBlockBox {
	box := missing_box() or {
		assert err.msg() == "missing box"
		unsafe {
			$if true {
				return err
			} $else {
				OrBlockBox{number: 1}
			}
		}
	}
	return box
}

fn check_or_block_wrapper_value() {
	assert wrapper_bytes == [u8(1), 2, 3]!
	assert void_handlers() == 15
	void_call_handlers()
	assert final_comptime(true) == 1
	assert final_comptime(false) == 2
	assert final_comptime_else(true) == 4
	assert final_comptime_else(false) == 5
	assert final_comptime_chain(true) == 6
	assert final_comptime_chain(false) == 7
	assert final_unsafe(true) == 8
	assert final_unsafe(false) == 9
	assert comptime_loop(true) == 24
	assert comptime_loop(false) == 124
	assert unsafe_loop(true) == 25
	assert unsafe_loop(false) == 125
	assert nested_wrappers(true) == 14
	assert nested_wrappers(false) == 114
	assert nonfinal_wrappers() == 3
	if _ := comptime_return() { panic("expected error") } else {
		assert err.msg() == "missing box"
	}
	if _ := unsafe_return() { panic("expected error") } else {
		assert err.msg() == "missing box"
	}
	if _ := nested_return() { panic("expected error") } else {
		assert err.msg() == "missing box"
	}
	println("or block wrapper values work")
}
'

fn test_fastc_final_or_block_wrappers_preserve_values_and_nested_statements() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run := run_backend_value_lifetime_case(backend, 'or_block_wrapper_value', .default_gc)!
			assert run.output.trim_space() == 'or block wrapper values work', '${backend}: ${run.output}'
		}
	}
}

const backend_value_lifetime_values = r'module values
pub struct Number { pub: value int }
pub enum Flag { no yes }
pub type Value = Number | Flag | string
pub fn boxed(value Value) &Value {
    return match value {
        Number { &Value(value) }
        Flag { &Value(value) }
        string { &Value(value) }
    }
}
'

const backend_value_lifetime_sum_conversion_reference = r'module main
import values
fn copied(value values.Value) &values.Value { return &values.Value(value) }
fn direct() &values.Value { return &values.Value(values.Number{value: 42}) }
fn check_sum_conversion_reference() {
    number := values.boxed(values.Number{value: 21})
    flag := values.boxed(values.Flag.yes)
    text := values.boxed("saved")
    copied_value := copied(values.Number{value: 7})
    original := direct()
    for i in 0 .. 100 {
        overwritten := values.boxed(values.Number{value: i})
        assert ((*overwritten) as values.Number).value == i
    }
    assert ((*number) as values.Number).value == 21
    assert ((*flag) as values.Flag) == .yes
    assert ((*text) as string) == "saved"
    assert ((*copied_value) as values.Number).value == 7
    assert ((*original) as values.Number).value == 42
}
'

fn test_references_to_sum_conversions_keep_the_carrier_and_variant_alive() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run_backend_value_lifetime_batch(backend, 'sum_conversion_reference')!
		}
	}
}

const backend_value_lifetime_external = 'module main

const external = 2
'

const backend_value_lifetime_forward = 'module main

const uses_other = external + 1
const copied = later
const later = make_f64()

fn make_f64() f64 {
	return 3.5
}
'

const backend_value_lifetime_seed_defaults = "module main

struct Config {
	scale int = external
}

fn check_seed_defaults() {
	config := Config{}
	println('\${copied} \${later} \${uses_other} \${config.scale}')
}
"

// A struct default that reads a constant makes the constants phase seed their types in
// order first. A file that reads another file's constant and also reads one of its own
// constants before declaring it (`copied` above `later`) must keep the declared type of
// that constant, as the in-order parse of the file gives it.
fn test_seeded_constant_file_keeps_types_of_its_forward_references() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run := run_backend_value_lifetime_case(backend, 'seed_defaults', .default_gc)!
			assert run.output.trim_space() == '3.5 3.5 3 2', '${backend}: ${run.output}'
		}
	}
}

const backend_value_lifetime_embedded_channel_property = "module main
struct Result {
	n int
}
struct Navigation {
mut:
	results chan Result
}
struct App {
	Navigation
mut:
	frames int
}
fn check_embedded_channel_property() {
	mut app := &App{
		Navigation: Navigation{
			results: chan Result{cap: 4}
		}
	}
	app.results <- Result{3}
	if app.results.len == 0 {
		println('empty')
		return
	}
	queued := app.results.len
	capacity := app.results.cap
	direct := app.Navigation.results.len
	println('\${queued} \${capacity} \${direct}')
}
"

// `app.results.len` reads a channel promoted from an embedded struct through its
// embedded path.
fn test_promoted_channel_properties() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run := run_backend_value_lifetime_case(backend, 'embedded_channel_property', .default_gc)!
			assert run.output.trim_space() == '1 4 1', '${backend}: ${run.output}'
		}
	}
}

const backend_value_lifetime_interface_method_index = r'module main
interface Reader { read() int }
struct Present {}
fn (p Present) read() int { return 42 }
struct Missing {}
fn query[T](value T) int {
    _ = value
    mut score := 0
    $if T is Reader { score += 1 }
    $if T is Reader { score += 2 }
    return score
}
fn check_interface_method_index() {
    assert query(Present{}) == 3
    assert query(Missing{}) == 0
    assert query(42) == 0
    assert query(&Present{}) == 3
    assert query("text") == 0
}
'

fn test_indexed_interface_queries_keep_positive_and_negative_types_separate() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run_backend_value_lifetime_batch(backend, 'interface_method_index')!
		}
	}
}

const backend_value_lifetime_call_rewrite = r'module main
struct Mapper {
	get fn (int) int
}
fn (m Mapper) id(x int) int {
	return x + 1
}
fn check_call_rewrite() {
	m := Mapper{get: fn (x int) int { return x * 2 }}
	println("m.get(2) ${m.get(2)}")
	println("m.get(m.id(2)) ${m.get(m.id(2))}")
}
'

fn test_fastc_callback_call_rewriting_preserves_matching_string_text() {
	check_no_gc_value_case('call_rewrite', 'm.get(2) 4\nm.get(m.id(2)) 6')!
}

const backend_value_lifetime_generic_constant = 'module main
fn transform[T](value T) T { return value }
fn hold(transform fn (int) int) {}
const answer = transform(7)
fn check_generic_constant() { println(answer) }
'

fn test_fastc_generic_in_top_level_constant_does_not_inherit_parameter_shadowing() {
	check_no_gc_value_case('generic_constant', '7')!
}

const backend_value_lifetime_mixed_callback_parameters = 'module main

fn add_float(left f32, right f32) f32 { return left + right }
fn add_int(left int, right int) int { return left + right }
fn unnamed_first(cb fn (f32, right f32) f32) f32 { return cb(3.0, 4.0) }
fn named_first(cb fn (left f32, f32) f32) f32 { return cb(3.0, 4.0) }

struct Ops {
	op fn (int, right int) int = unsafe { nil }
	reverse fn (left int, int) int = unsafe { nil }
}

fn check_mixed_callback_parameters() {
	println(int(unnamed_first(add_float) * 10))
	println(int(named_first(add_float) * 10))
	ops := Ops{op: add_int, reverse: add_int}
	left_result := ops.op(3, 4)
	right_result := ops.reverse(3, 4)
	println(left_result)
	println(right_result)
}
'

fn test_fastc_function_pointer_prototypes_allow_mixed_parameter_names() {
	check_no_gc_value_case('mixed_callback_parameters', '70\n70\n7\n7')!
}

const backend_value_lifetime_or_conditional_return_struct = r'module main
struct Box { number f64 }
fn make_box(fail bool) !Box {
    if fail { return error("requested") }
    return Box{number: 9.5}
}
fn forward(fail bool, replace bool) !Box {
    box := make_box(fail) or {
        if replace { return error("replacement") } else { return err }
    }
    return box
}
fn fallback(fail bool, propagate bool) !Box {
    box := make_box(fail) or {
        if propagate { return err } else { Box{number: 4.25} }
    }
    return box
}
fn check_or_conditional_return_struct() {
    success := forward(false, true) or { panic(err) }
    assert success.number == 9.5
    if _ := forward(true, true) { panic("expected replacement") } else {
        assert err.msg() == "replacement"
    }
    if _ := forward(true, false) { panic("expected propagation") } else {
        assert err.msg() == "requested"
    }
    alternate := fallback(true, false) or { panic(err) }
    assert alternate.number == 4.25
    if _ := fallback(true, true) { panic("expected fallback propagation") } else {
        assert err.msg() == "requested"
    }
    println("conditional struct returns work")
}
'

fn test_conditional_returns_in_struct_result_or_blocks_match_c() {
	for backend in ['c', 'fastc'] {
		run := run_backend_value_lifetime_case(backend, 'or_conditional_return_struct', .cached)!
		assert run.output.trim_space() == 'conditional struct returns work', '${backend}: ${run.output}'
	}
}

const backend_value_lifetime_parallel_option_fields = r'module main
struct Insets {
    left ?f64
    right ?f64
}
fn adjust(insets Insets) Insets {
    mut left, mut right := insets.left, insets.right
    if value := right { right = value - 2.5 }
    if value := left { left = value + 1.25 }
    return Insets{left: left, right: right}
}
fn check_parallel_option_fields() {
    both := adjust(Insets{left: 1.5, right: 7.75})
    assert (both.left or { -1 }) == 2.75
    assert (both.right or { -1 }) == 5.25
    one := adjust(Insets{left: 8.5})
    assert (one.left or { -1 }) == 9.75
    if _ := one.right { panic("unexpected right") }
    empty := adjust(Insets{})
    if _ := empty.left { panic("unexpected left") }
    mut maybe, count := both.left, 42
    if value := maybe { maybe = value + 0.5 }
    assert (maybe or { -1 }) == 3.25
    assert count == 42
    println("parallel option fields work")
}
'

fn test_parallel_option_fields_keep_payloads_for_guards_and_fallbacks() {
	for backend in ['c', 'fastc'] {
		run := run_backend_value_lifetime_case(backend, 'parallel_option_fields', .cached)!
		assert run.output.trim_space() == 'parallel option fields work', '${backend}: ${run.output}'
	}
}

const backend_value_lifetime_promoted_pointer_method = r'module main
struct Record {
    value u64
}
fn (record &Record) value() u64 { return record.value }
struct State {
    record &Record
}
type StateRef = &State
struct App {
    StateRef
}
fn score(app &App) u64 {
    mut result := u64(1)
    result += app.record.value() * 31 + app.record.value() * 17
    return result
}
fn check_promoted_pointer_method() {
    record := Record{value: 7}
    state := State{record: &record}
    app := App{StateRef: &state}
    assert score(&app) == 337
    assert app.record.value() + app.record.value() == 14
    assert 3 * app.record.value() == 21
    println("promoted pointer methods work")
}
'

fn test_promoted_pointer_methods_in_compound_expressions_match_c() {
	for backend in ['c', 'fastc'] {
		run := run_backend_value_lifetime_case(backend, 'promoted_pointer_method', .cached)!
		assert run.output.trim_space() == 'promoted pointer methods work', '${backend}: ${run.output}'
	}
}

const backend_value_lifetime_pointer_value = 'module main

interface INode {
	tag() int
}

struct PointerValueNode {
	n int
}

fn (n PointerValueNode) tag() int {
	return n.n
}

struct ArrayNode {
mut:
	n int
}

fn use(n &ArrayNode) int {
	return n.n
}

fn first_node(mut nodes [2]&ArrayNode) int {
	return nodes[0].n
}

fn check_pointer_array() {
	mut p := &ArrayNode{n: 7}
	q := &ArrayNode{n: 9}
	mut a := [p, q]!
	p.n = 11
	println(use(a[0]))
	println(a[1].n)
	println(first_node(mut a))
}

fn check_pointer_interface() {
	p := &PointerValueNode{n: 7}
	x := INode(p)
	if x is &PointerValueNode && x == p {
		println("identity")
	}
}

fn check_pointer_interface_body() {
	p := &PointerValueNode{n: 7}
	q := &PointerValueNode{n: 9}
	x := INode(p)
	z := INode(q)
	if x is &PointerValueNode && true { assert x == p; println(x.n) }
	if x is &PointerValueNode && z is &PointerValueNode { assert x == p; assert z == q; println(z.n) }
	y := if x is &PointerValueNode && true { x } else { p }
	assert y == p
	println(y.n)
	w := if x is &PointerValueNode && z is &PointerValueNode { z } else { q }
	assert w == q
	println(w.n)
}
'

fn no_gc_value_case_output(backend string, name string) !string {
	if os.getenv('VTEST_ONLY_FN') == '' {
		for batch, probes in no_gc_probe_groups {
			index := probes.index(name)
			if index >= 0 {
				output := backend_value_lifetime_batch_output(backend, batch, .no_gc)!
				return backend_value_lifetime_probe_output(output, probes, index)
			}
		}
	}
	return run_backend_value_lifetime_case(backend, name, .no_gc)!.output
}

fn backend_value_lifetime_probe_output(output string, probes []string, index int) !string {
	assert output.starts_with('${value_lifetime_probe_marker}${probes[0]}\n'), output
	assert output.ends_with('${value_lifetime_probe_marker}end\n'), output
	name := probes[index]
	begin_marker := '${value_lifetime_probe_marker}${name}\n'
	begin := output.index(begin_marker) or {
		return error('missing output for ${name}: ${output}')
	}
	next := probes[index + 1] or { 'end' }
	start := begin + begin_marker.len
	end := output.index_after('${value_lifetime_probe_marker}${next}\n', start) or {
		return error('missing end of output for ${name}: ${output}')
	}
	return output[start..end]
}

fn check_no_gc_value_case(name string, expected string) ! {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			output := no_gc_value_case_output(backend, name)!
			assert output.trim_space() == expected, '${backend}, ${name}: ${output}'
		}
	}
}

fn test_fastc_local_fixed_arrays_preserve_pointer_elements() {
	check_no_gc_value_case('pointer_array', '11\n9\n11')!
}

fn test_fastc_narrowed_interface_reference_compares_pointer_identity() {
	check_no_gc_value_case('pointer_interface', 'identity')!
}

fn test_fastc_narrowed_interface_references_preserve_whole_branch_values() {
	check_no_gc_value_case('pointer_interface_body', '7\n9\n7\n9')!
}

const backend_value_lifetime_review_regressions = 'module main

type Value = int | voidptr
fn read(value Value) int { if value is int { return value }; return -1 }
fn check_pointer_sum() {
	pointer := voidptr(unsafe { nil })
	mut value := Value(pointer)
	if value !is voidptr { return }
	println(isnil(value))
	println(uint(value))
	mut alternate := Value(pointer)
	if alternate !is voidptr {
		assert false
	} else {
		println(uint(alternate))
		alternate = Value(13)
	}
	println(read(alternate))
	value = Value(12)
	println(read(value))
	number := 7
	address := voidptr(&number)
	mut nonnil := Value(address)
	if nonnil !is voidptr { return }
	assert uint(nonnil) == uint(address)
	println("identity")
	mut scalar := Value(9)
	if scalar !is int { return }
	println(scalar + 1)
	println(1 + scalar)
	println((scalar + 1) * 2)
	println(scalar & 3)
	println(scalar << 1)
}

type Raw = voidptr
fn check_voidptr_alias() {
	value := 7
	mut pointer := Raw(voidptr(&value))
	pointer = nil
	println(isnil(pointer))
	println(isnil(if true { pointer } else { pointer }))
}

type Count = int
type NumericValue = Count | voidptr
fn check_numeric_alias_sum() {
	mut scalar := NumericValue(Count(9))
	if scalar !is Count { return }
	println(scalar + 1)
	println(1 + scalar)
	println((scalar + 1) * 2)
}

const names = ["alpha", "beta"]!
struct Record {
	names [2]string
	fallback []int
}
struct Counter { mut: calls int }
fn make_names(mut counter Counter) [2]string { counter.calls++; return ["gamma", "delta"]! }
fn copy_record(record &Record) Record { return Record{names: record.names} }
fn check_fixed_array_struct_copy() {
	original := Record{names: ["field", "array"]!}
	copied := copy_record(&original)
	parenthesized := Record{names: (original.names)}
	constant := Record{names: names}
	mut counter := Counter{}
	returned := Record{names: make_names(mut counter)}
	assert copied.fallback.len == 0
	assert counter.calls == 1
	println(copied.names[0])
	println(parenthesized.names[1])
	println(constant.names[0])
	println(returned.names[0])
	println(counter.calls)
}

fn initial() int { return 3 }
const a = $if windows { b } $else { initial() }
const b = a + 1
fn check_conditional_constant() { println(b) }

fn check_tab_channel() {\n\tc := chan\tint{cap: 1}\n\tc <- 7\n\tvalue := <-c\n\tprintln(value)\n}
'

fn test_fastc_negated_mutable_sum_pointer_variant_preserves_nil() {
	check_no_gc_value_case('pointer_sum', 'true\n0\n0\n13\n12\nidentity\n10\n10\n20\n1\n18')!
}

fn test_fastc_voidptr_alias_local_can_be_reset_to_nil() {
	check_no_gc_value_case('voidptr_alias', 'true\ntrue')!
}

fn test_fastc_negated_mutable_sum_numeric_alias_reads_value() {
	check_no_gc_value_case('numeric_alias_sum', '10\n10\n20')!
}

fn test_fastc_fixed_array_struct_copies_match_c() {
	check_no_gc_value_case('fixed_array_struct_copy', 'field\narray\nalpha\ngamma\n1')!
}

fn test_fastc_constant_dependencies_ignore_inactive_comptime_branches() {
	check_no_gc_value_case('conditional_constant', '4')!
}

fn test_fastc_channel_runtime_import_accepts_tabs_after_chan() {
	check_no_gc_value_case('tab_channel', '7')!
}

const backend_value_lifetime_generic_inference = 'module main
fn first[T, H](value T, hint H) T { return value }
fn first_explicit[T, H](value T, hint H) T { return value }
fn first_deferred[A, B](value A, hint B) A { return value }
fn outer[T](value T) T { return first_deferred(value, 2) }
fn check_generic_implicit() { println(first(1 + 0.5, 2)) }
fn check_generic_explicit() { println(first_explicit[f64, int](1 + 0.5, 2)) }
fn check_generic_deferred() { println(outer(7)) }
'

fn test_fastc_compound_generic_arguments_preserve_float_arithmetic() {
	check_no_gc_value_case('generic_implicit', '1.5')!
	check_no_gc_value_case('generic_explicit', '1.5')!
}

fn test_fastc_generic_body_calls_are_deferred_until_specialization() {
	check_no_gc_value_case('generic_deferred', '7')!
}

const backend_value_parallel_declaration = r'module main
fn pair() (int, int) { return 3, 4 }
fn parallel_missing() ?(int, int) { return none }
fn check_parallel_declaration() {
    mut left, top, right := 1, 2, 3
    left, top, right = top, right, left
    assert left == 2 && top == 3 && right == 1
    mut a, b := pair()
    a, b = b, a
    assert a == 4 && b == 3
    mut x, y := parallel_missing() or { 5, 6 }
    x, y = y, x
    assert x == 6 && y == 5
    first, mut second := 7, 8
    second = first
    assert second == 7
}
'

fn test_leading_mut_applies_to_every_parallel_declaration_target() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run_backend_value_lifetime_batch(backend, 'parallel_declaration')!
		}
	}
}

const fastc_interleaved_app_source = r'module main
import positions
fn check_interleaved() { assert positions.location().value == 42; println("interleaved imports work") }
'

const fastc_selected_app_source = r'module main
import alpha { label, make_value, describe }
fn check_selected() {
	assert from_alpha() == "alpha"
	assert from_beta() == "beta"
	value := make_value(17)
	assert describe(value) == "number=17"
	callback := label
	assert callback() == "alpha"
	assert "${label()}" == "alpha"
}
'

fn write_backend_import_fixtures(root string, backend string) ! {
	os.mkdir_all(os.join_path(root, 'alpha'))!
	os.mkdir_all(os.join_path(root, 'beta'))!
	os.write_file(os.join_path(root, 'alpha', 'alpha.v'), $embed_file('testdata/selected_alpha.vv').to_string())!
	os.write_file(os.join_path(root, 'beta', 'beta.v'), r'module beta
pub fn label() string { return "beta" }
')!
	os.write_file(os.join_path(root, 'a.v'), r'module main
import alpha { label }
fn from_alpha() string { return label() }
')!
	os.write_file(os.join_path(root, 'b.v'), r'module main
import beta { label }
fn from_beta() string { return label() }
')!
	os.mkdir_all(os.join_path(root, 'positions'))!
	os.mkdir_all(os.join_path(root, 'coordinates'))!
	os.write_file(os.join_path(root, 'coordinates', 'coordinates.v'), r'module coordinates
pub struct Position { pub: value int }
')!
	// The C checker diagnoses interleaved imports in user fixtures; keep its
	// oracle equivalent while exercising compiler-source order in FastC.
	declarations := if backend == 'fastc' {
		'const marker = 42\nimport coordinates\n'
	} else {
		'import coordinates\nconst marker = 42\n'
	}
	os.write_file(os.join_path(root, 'positions', 'positions.v'), 'module positions\n' +
		declarations + 'pub fn location() coordinates.Position { return coordinates.Position{value: marker} }\n')!
	os.write_file(os.join_path(root, 'selected.v'), fastc_selected_app_source)!
	os.write_file(os.join_path(root, 'interleaved.v'), fastc_interleaved_app_source)!
}

fn test_fastc_import_after_constant_resolves_qualified_return_type() {
	$if !macos && !linux {
		return
	}
	for backend in ['c', 'fastc'] {
		run := run_backend_value_lifetime_case(backend, 'interleaved', .no_gc)!
		assert run.exit_code == 0, '${backend}: ${run.output}'
		assert run.output.trim_space() == 'interleaved imports work', '${backend}: ${run.output}'
	}
}

fn test_fastc_selected_functions_keep_each_files_import_context() {
	$if !macos && !linux {
		return
	}
	for backend in ['c', 'fastc'] {
		run := run_backend_value_lifetime_case(backend, 'selected', .no_gc)!
		assert run.exit_code == 0, '${backend}: ${run.output}'
	}
}

const backend_value_nil_callback = $embed_file('testdata/nil_context_main.vv').to_string() + '
fn accept_callback(callback fn ()) bool { return isnil(callback) }
fn check_nil_callback() { println(accept_callback(nil)) }
'

fn test_fastc_callback_nil_arguments_match_the_c_backend() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run := run_backend_value_lifetime_case(backend, 'nil_callback', .no_gc)!
			assert run.output.trim_space() == 'true', '${backend}: ${run.output}'
		}
	}
}

fn write_fastc_cached_runtime_probes(root string) ![]string {
	os.write_file(os.join_path(root, 'float_interpolation.v'), fastc_cached_runtime_float_interpolation)!
	os.write_file(os.join_path(root, 'fn_value_argument.v'), fastc_cached_runtime_fn_value_argument)!
	os.write_file(os.join_path(root, 'generator_constructs.v'), fastc_cached_runtime_generator_constructs)!
	os.write_file(os.join_path(root, 'native.h'), fastc_cached_runtime_native_header)!
	os.write_file(os.join_path(root, 'signed_interpolation.c.v'), fastc_cached_runtime_signed_interpolation)!
	os.write_file(os.join_path(root, 'mut_interface_argument.v'), fastc_cached_runtime_mut_interface_argument)!
	os.write_file(os.join_path(root, 'string_literal_names.v'), fastc_cached_runtime_string_literal_names)!
	return ['float_interpolation', 'fn_value_argument', 'generator_constructs', 'signed_interpolation',
		'mut_interface_argument', 'string_literal_names']
}

const fastc_cached_runtime_float_interpolation = "module main

fn check_float_interpolation() {
	x := 3.14159
	y := -2.5
	z := 1234567.891
	w := 0.000012345
	println('[\${x:.2}] [\${x:8.2}] [\${x:-8.2}] [\${x:.2f}] [\${y:.3}] [\${y:.1f}]')
	println('[\${z:.3}] [\${w:.4}] [\${x:.0}] [\${f32(1.5):.1}] [\${100.0:.2}]')
}
"

// `${x:.2}`, `${x:8.2}`, `${x:-8.2}` and `${x:.2f}` format a float as the C backend does:
// the precision rounds, `f` keeps trailing zeros, and the plain form trims them.
fn test_fastc_float_interpolation_formats_match_the_c_backend() {
	$if macos || linux {
		run := run_backend_value_lifetime_case('fastc', 'float_interpolation', .cached)!
		assert run.output.trim_space() == '[3.14] [    3.14] [3.14    ] [3.14] [-2.5] [-2.5]\n[1.23e+06] [0] [3] [1.5] [100]'
	}
}

const fastc_cached_runtime_fn_value_argument = 'module main

type Hook = fn (x int)

struct Runner {
mut:
	hook Hook = unsafe { nil }
}

fn on_tick(x int) {}

fn edit(name string, change fn (string) string) string {
	return change(name)
}

fn check_fn_value_argument() {
	mut r := Runner{}
	before := isnil(r.hook)
	r.hook = on_tick
	println(before.str() + " " + isnil(r.hook).str())
	println(edit("ok", fn (s string) string {
		return s + "!"
	}))
}
'

fn test_fastc_function_values_are_passed_as_pointers() {
	$if macos || linux {
		run := run_backend_value_lifetime_case('fastc', 'fn_value_argument', .cached)!
		assert run.output.trim_space() == 'true false\nok!'
	}
}

const fastc_cached_runtime_generator_constructs = "module main

type Gf = [4]i64

type Val = i64 | string

type Ptr = int | voidptr

struct Named {
	name string
}

struct Slots {
	items [2]&Named
}

fn find(xs []&Named, name string) ?&Named {
	for x in xs {
		if x.name == name {
			return x
		}
	}
	return none
}

struct Opt {
	name string
	v    ?int
}

fn fill(mut out [4]u8) {
	for i in 0 .. 4 {
		out[i] = u8(i * 2)
	}
	out[3] += out[1]
}

fn check_generator_constructs() {
	s := 'abcdef'
	println('0x' + s[0..2])
	g := Gf([4]i64{})
	mut h := g
	h[1] = 7
	println(h[1] + g[0])
	mut b := [4]u8{}
	fill(mut b)
	println(b[3])
	o := Opt{
		name: 'x'
	}
	println(o.v == none)
	vals := [Val(i64(3)), Val('q'), Val('z')]
	names := ['q', 'r']
	mut hits := 0
	for e in vals {
		if e is string && e !in names {
			hits += 10
		}
		if e is string && e in names {
			hits += 1
		}
		if e is i64 && e != 4 {
			hits += 100
		}
	}
	println(hits)
	m := {
		'k': ['a', 'b']
	}
	println(m['k'].len)
	first := &Named{'a'}
	second := &Named{'b'}
	slots := Slots{
		items: [first, second]!
	}
	picked := [slots.items[0], slots.items[1]]
	println(picked[1].name)
	p := voidptr(first)
	ptrs := [p]
	ptr_vals := [Ptr(1), Ptr(p), Ptr(voidptr(second))]
	mut ptr_hits := 0
	for v in ptr_vals {
		if v is voidptr && v == p {
			ptr_hits += 1
		}
		if v is voidptr && v in ptrs {
			ptr_hits += 10
		}
		if v is voidptr && v !in ptrs {
			ptr_hits += 100
		}
	}
	println(ptr_hits)
	found := find([first, second], 'b')
	if found != none {
		if found == second && found.name == 'b' {
			println('found')
		}
	}
}
"

fn test_fastc_code_generator_constructs_match_the_c_backend() {
	$if macos || linux {
		run := run_backend_value_lifetime_case('fastc', 'generator_constructs', .cached)!
		assert run.output.trim_space().split_into_lines() == ['0xab', '7', '8', 'true', '111',
			'2', 'b', '111', 'found']
	}
}

const fastc_cached_runtime_native_header = r'#include <stddef.h>
#include <stdint.h>
static ptrdiff_t wide_positive(void) {
#if PTRDIFF_MAX > INT32_MAX
 return (ptrdiff_t)INT64_C(4294967297);
#else
 return (ptrdiff_t)1234567;
#endif
}
static ptrdiff_t wide_negative(void) { return -wide_positive(); }
'

const fastc_cached_runtime_signed_interpolation = r'module main
#insert "native.h"
fn C.wide_positive() C.ptrdiff_t
fn C.wide_negative() C.ptrdiff_t
fn check_signed_interpolation() {
 positive := C.wide_positive()
 negative := C.wide_negative()
 positive_text := if sizeof(voidptr) > 4 { "4294967297" } else { "1234567" }
 negative_text := "-" + positive_text
 signed_positive_text := "+" + positive_text
 assert "${positive}" == positive_text
 assert "${negative}" == negative_text
 assert "${positive:+}" == signed_positive_text
 assert "${negative:+}" == negative_text
 canonical_positive := int(positive)
 canonical_negative := int(negative)
 canonical_unsigned := uint(positive)
 assert "${canonical_positive}" == positive_text
 assert "${canonical_negative}" == negative_text
 assert "${canonical_unsigned}" == positive_text
 assert "${canonical_positive:+}" == signed_positive_text
 assert "${canonical_negative:+}" == negative_text
 assert "${canonical_unsigned:+}" == signed_positive_text
}
'

fn test_fastc_signed_interpolation_preserves_native_and_canonical_integer_widths() {
	$if macos || linux {
		run_backend_value_lifetime_case('fastc', 'signed_interpolation', .cached)!
	}
}

const fastc_cached_runtime_mut_interface_argument = 'module main

interface Sink {
mut:
	send(x int)
}

struct Fake {
mut:
	n int
}

fn (mut f Fake) send(x int) {
	f.n += x
}

struct Holder {
mut:
	fake Fake
}

struct Link {
mut:
	passes int
}

fn (mut l Link) service(mut t Sink, x int) {
	t.send(x)
	l.passes++
}

fn drive(mut t Sink) {
	t.send(5)
}

fn check_mut_interface_argument() {
	mut l := Link{}
	mut b := Fake{}
	l.service(mut b, 3)
	drive(mut b)
	mut h := Holder{}
	drive(mut h.fake)
	println(b.n.str() + " " + h.fake.n.str() + " " + l.passes.str())
}
'

fn test_fastc_mut_argument_to_a_mut_interface_parameter_is_the_value_itself() {
	$if macos || linux {
		run := run_backend_value_lifetime_case('fastc', 'mut_interface_argument', .cached)!
		assert run.output.trim_space() == '8 5 1'
	}
}

const fastc_cached_runtime_string_literal_names = 'module main

const app = \'TAIL\'

struct Tagged {
	label string = \'<\${app}>\'
}

fn label(s string) string {
	return s
}

fn check_string_literal_names() {
	println(label(\'x = "app"\' + app))
	println("y = \'app\'" + app)
	println(\'z = app\' + app)
	tagged := Tagged{}
	println(tagged.label)
}
'

// A constant is renamed to its C spelling wherever its name appears in the rendered C, but
// never inside a string literal: `'x = "app"' + app` keeps the literal's `app`. A field
// default that names it only inside `${...}` still renders it as the string it is.
fn test_fastc_constant_names_are_not_rewritten_inside_string_literals() {
	$if macos || linux {
		run := run_backend_value_lifetime_case('fastc', 'string_literal_names', .cached)!
		assert run.output.trim_space() == 'x = "app"TAIL\ny = \'app\'TAIL\nz = appTAIL\n<TAIL>'
	}
}

const backend_runtime_array_literal_names = r'module main

fn parameter_values(__vf_array_literal string, __vf_array_1_literal string) []string {
	return [__vf_array_literal, __vf_array_1_literal]
}

fn packed_values(values ...string) []string {
	return values
}

fn check_array_literal_names() {
	__vf_array_literal := "local"
	__vf_array_1_literal := "fallback"
	values := [__vf_array_literal, __vf_array_1_literal]
	assert values[0] == "local"
	assert values[1] == "fallback"
	parameters := parameter_values("parameter", "parameter fallback")
	assert parameters[0] == "parameter"
	assert parameters[1] == "parameter fallback"
	nested := [[__vf_array_literal], [__vf_array_1_literal]]
	assert nested[0][0] == "local"
	assert nested[1][0] == "fallback"
	packed := packed_values(__vf_array_literal, __vf_array_1_literal)
	assert packed[0] == "local"
	assert packed[1] == "fallback"
	filtered := [__vf_array_literal, __vf_array_1_literal].filter(it == __vf_array_literal)
	assert filtered.len == 1
	assert filtered[0] == "local"
	combined := "${__vf_array_literal} ${__vf_array_1_literal}"
	assert combined == "local fallback"
	println("preserved values")
}
'

fn test_selfhost_array_literal_temporaries_preserve_user_values() {
	run := run_backend_value_lifetime_case('fastc', 'array_literal_names', .no_prealloc)!
	assert run.output.trim_space() == 'preserved values', run.output
}

const backend_runtime_pointer_sizeof = 'module main
struct CachedName { value int }
fn multiplied_size(size int) int { return size }
fn check_pointer_sizeof() {
	assert multiplied_size(int(3) * int(sizeof(&CachedName))) == int(3 * sizeof(voidptr))
	assert sizeof(&CachedName) == sizeof(voidptr)
	size := 1 + sizeof(&CachedName)
	assert size == 1 + sizeof(voidptr)
	println("pointer sizes")
}
'

fn test_fastc_nested_pointer_type_sizeof_executes() {
	run := run_backend_value_lifetime_case('fastc', 'pointer_sizeof', .no_prealloc)!
	assert run.output == 'pointer sizes\n'
}

const backend_runtime_embed_method = 'module main
fn wrap(value string) string { return value }
fn check_embed_method() {
	println(wrap(\$embed_file("@VMODROOT/payload.txt").to_string().replace("start", "finish")))
}
'

fn test_fastc_nested_embed_file_method_chain_executes() {
	run := run_backend_value_lifetime_case('fastc', 'embed_method', .no_prealloc)!
	assert run.output == 'finish\n'
}

fn test_fastc_range_membership_lowers_inside_nested_boolean_expressions() {
	run := run_backend_value_lifetime_case('fastc', 'range_membership', .no_prealloc)!
	assert run.output == 'range membership\n'
}

fn test_fastc_nested_index_mutations_preserve_storage_and_evaluate_indices_once() {
	run := run_backend_value_lifetime_case('fastc', 'index_mutation', .no_prealloc)!
	assert run.output == 'indexed mutation\n'
}

struct FastcNilCase {
	name   string
	source string
	c_file bool
}

fn fastc_nil_runtime_cases() []FastcNilCase {
	return [
		FastcNilCase{'alias_field', r'module main
type Handle = voidptr
struct Holder { mut: h Handle }
fn main() { mut s := Holder{}; s.h = nil; assert isnil(s.h); println("ok") }
', false},
		FastcNilCase{'array', r'module main
fn main() { values := [voidptr(0), nil]; assert values.len == 2; assert isnil(values[1]); println("ok") }
', false},
		FastcNilCase{'c_typed', r'module main
struct Node { value int }
fn take(n &Node) bool { return isnil(n) }
fn main() { assert take(nil); println("ok") }
', true},
		FastcNilCase{'comparison', r'module main
fn main() { p := voidptr(0); assert p == nil; assert !(p != nil); println("ok") }
', false},
		FastcNilCase{'comparison_chain', r'module main
fn main() { p := voidptr(0); ready := true; assert p == nil && ready; assert p != nil || ready; println("ok") }
', false},
		FastcNilCase{'array_return', r'module main
fn pointers() []voidptr { return [voidptr(0), nil] }
fn main() { values := pointers(); assert values.len == 2; assert isnil(values[1]); println("ok") }
', false},
		FastcNilCase{'array_field', r'module main
struct Holder { values []voidptr }
fn main() { h := Holder{values: [voidptr(0), nil]}; assert isnil(h.values[1]); println("ok") }
', false},
		FastcNilCase{'static_method', r'module main
struct Tool {}
fn Tool.accept(p voidptr) bool { return isnil(p) }
fn main() { assert Tool.accept(nil); println("ok") }
', false},
		FastcNilCase{'left_comparison', r'module main
fn main() { p := voidptr(0); ready := true; assert nil == p; assert nil != voidptr(1); assert nil == p && ready; println("ok") }
', false},
		FastcNilCase{'left_struct_comparison', r'module main
struct Holder { p voidptr }
fn main() {
 assert nil == Holder{}.p
 assert nil == Holder{p: voidptr(0)}.p
 if nil == Holder{}.p { println("ok") } else { panic("unexpected pointer") }
}
', false},
		FastcNilCase{'left_nested_struct_comparison', r'module main
struct Holder { p voidptr }
struct Wrapper { item Holder }
struct Counter { mut: calls int }
fn touched(mut counter Counter) bool { counter.calls++; return true }
fn main() {
 ready := true
 assert nil == Wrapper{item: Holder{p: voidptr(0)}}.item.p && ready
 mut counter := Counter{}
 assert (nil != Wrapper{item: Holder{p: voidptr(0)}}.item.p && touched(mut counter)) || ready
 assert counter.calls == 0
 println("ok")
}
', false},
		FastcNilCase{'left_alias_struct_comparison', r'module main
type Handle = voidptr
struct Holder { p Handle }
fn main() { ready := true; assert nil == Holder{p: Handle(0)}.p && ready; println("ok") }
', false},
		FastcNilCase{'c_call', r'module main
#include <stdlib.h>
fn C.free(p voidptr)
fn main() { C.free(nil); println("ok") }
', true},
		FastcNilCase{'option_return', r'module main
fn empty() ?voidptr { return nil }
fn main() { p := empty() or { panic("unexpected none") }; assert isnil(p); println("ok") }
', false},
		FastcNilCase{'result_return', r'module main
fn empty() !voidptr { return nil }
fn main() { p := empty() or { panic(err) }; assert isnil(p); println("ok") }
', false},
		FastcNilCase{'multi_return', r'module main
fn pair() (voidptr, bool) { return nil, true }
fn main() { p, ok := pair(); assert isnil(p); assert ok; println("ok") }
', false},
		FastcNilCase{'default', r'module main
struct Holder { p voidptr = nil }
fn main() { holder := Holder{}; assert isnil(holder.p); println("ok") }
', false},
		FastcNilCase{'generic_collision', r'module main
import other
fn consume(p voidptr) bool { return isnil(p) }
fn main() { assert other.marker == 1; assert consume(nil); println("ok") }
', false},
		FastcNilCase{'local', r'module main
fn main() { mut vp := voidptr(0); vp = nil; assert isnil(vp); println("ok") }
', false},
		FastcNilCase{'method', r'module main
struct Item {}
fn (s Item) is_null(p voidptr) bool { return isnil(p) }
fn main() { assert Item{}.is_null(nil); println("ok") }
', false},
		FastcNilCase{'parenthesized', r'module main
fn is_null(p voidptr) bool { return isnil(p) }
fn main() { assert is_null((nil)); println("ok") }
', false},
		FastcNilCase{'return', r'module main
fn empty_pointer() voidptr { return nil }
fn main() { assert isnil(empty_pointer()); println("ok") }
', false},
		FastcNilCase{'variadic', r'module main
fn count(values ...voidptr) int { return values.len }
fn main() { assert count(nil, nil) == 2; println("ok") }
', false},
	]
}

struct FastcRemainingCase {
	name      string
	source    string
	expected  string
	bootstrap bool
}

fn fastc_remaining_runtime_cases() []FastcRemainingCase {
	return [
		FastcRemainingCase{'voidptr_variant', r'module main
type Val = int | voidptr
fn main() {
 x := 5
 p := voidptr(&x)
 z := unsafe { nil }
 for v in [Val(1), Val(p), Val(z)] {
  if v is voidptr {
   println(if v == p { "p" } else if isnil(v) { "nil" } else { "other" })
  } else { println("int") }
 }
}
', 'int\np\nnil', false},
		FastcRemainingCase{'fixed_pointer_literal', r'module main
struct Named { mut: name string }
fn main() {
 mut x := &Named{"a"}
 y := &Named{"b"}
 arr := [x, y]!
 x.name = "changed"
 println(arr[0].name)
 assert arr[0] == x
 assert arr[1] == y
}
', 'changed', false},
		FastcRemainingCase{'bootstrap_defaults', r'module main
struct Cfg {
 n int = 7
 s int = 3
}
fn main() {
 c := Cfg{}
 println(c.n + c.s)
}
', '10', true},
		FastcRemainingCase{'empty_fixed_pointer_array', r'module main
struct Named { name string }
fn main() {
 mut a := [4]&Named{}
 assert a.len == 4
 for p in a { assert isnil(p) }
 a[0] = &Named{"first"}
 println(a[0].name)
}
', 'first', false},
		FastcRemainingCase{'function_literal_array', r'module main
fn main() {
 fs := [fn (x int) int { return x + 1 }, fn (x int) int { return x * 2 }]
 assert fs[0](41) == 42
 assert fs[1](21) == 42
 strings := [fn (x string) string { return x + "!" }]
 assert strings[0]("ok") == "ok!"
 println("functions work")
}
', 'functions work', false},
		FastcRemainingCase{'fixed_function_array', r'module main
fn main() {
 fs := [fn (x int) int { return x + 1 }]!
 assert fs[0](41) == 42
 println("fixed functions work")
}
', 'fixed functions work', false},
		FastcRemainingCase{'function_alias_signature', r'module main
type MyInt = int
fn main() {
 fs := [fn (x MyInt) MyInt { return x + 1 }]
 assert fs[0](MyInt(41)) == MyInt(42)
 println("alias works")
}
', 'alias works', false},
		FastcRemainingCase{'function_array_signature', r'module main
fn main() {
 fs := [fn (x []int) []int { return x }]
 assert fs[0]([1, 2]) == [1, 2]
 println("array works")
}
', 'array works', false},
		FastcRemainingCase{'function_fixed_array_signature', r'module main
fn main() {
 fs := [fn (x [2]int) [2]int { return x }]
 result := fs[0]([1, 2]!)
 assert result[0] == 1
 assert result[1] == 2
 println("fixed array works")
}
', 'fixed array works', false},
		FastcRemainingCase{'fixed_array_membership', r'module main
fn main() {
 assert [3, 4]! in [[1, 2]!, [3, 4]!]
 assert [5, 6]! !in [[1, 2]!, [3, 4]!]
 rows := [[1, 2]!, [3, 4]!]
 value := [3, 4]!
 assert value in rows
 println("membership works")
}
', 'membership works', false},
	]
}

fn write_fastc_process_comparisons(root string, backend string) ! {
	mut nil_modules := []string{}
	for case in fastc_nil_runtime_cases() {
		if case.name == 'generic_collision' || (case.c_file && backend == 'fastc') {
			continue
		}
		name := 'nil_case_${case.name}'
		suffix := if case.c_file { '.c.v' } else { '.v' }
		write_fastc_process_comparison_module(root, name, suffix, case.source)!
		nil_modules << name
	}
	write_fastc_process_comparison_entry(root, 'nil_context_modules', nil_modules)!

	mut remaining_modules := []string{}
	for case in fastc_remaining_runtime_cases() {
		if backend == 'fastc' && case.bootstrap {
			continue
		}
		name := 'remaining_case_${case.name}'
		write_fastc_process_comparison_module(root, name, '.v', case.source)!
		remaining_modules << name
	}
	write_fastc_process_comparison_entry(root, 'remaining_modules', remaining_modules)!
}

fn write_fastc_process_comparison_module(root string, name string, suffix string, source string) ! {
	assert source.starts_with('module main\n') && source.contains('\nfn main() {'), name
	folder := os.join_path(root, name)
	os.mkdir_all(folder)!
	body := source.replace_once('\nfn main() {', '\npub fn exercise() {').all_after('module main\n')
	module_source := 'module ${name}\n' + body
	os.write_file(os.join_path(folder, name + suffix), module_source)!
}

fn write_fastc_process_comparison_entry(root string, name string, modules []string) ! {
	imports := modules.map('import ${it}').join('\n')
	calls := modules.map('\t${it}.exercise()').join('\n')
	os.write_file(os.join_path(root, '${name}.v'), 'module main\n${imports}\n\nfn check_${name}() {\n${calls}\n}\n')!
}

fn run_fastc_standalone_process_probe(backend string, root string, source string) !string {
	program := os.join_path(root, 'program_${backend}')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', backend, '-nocache', '-gc', 'none', '-o',
		program, source], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, '${backend}: ${build.output}'
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, '${backend}: ${run.output}'
	return run.output
}

fn test_fastc_nil_uses_concrete_expected_types() ! {
	$if macos || linux {
		root := os.join_path(os.vtmp_dir(), 'fastc_nil_standalone_${os.getpid()}')
		fastc_c_root := os.join_path(root, 'fastc_c')
		os.mkdir_all(fastc_c_root)!
		defer { os.rmdir_all(root) or {} }
		mut fastc_c_calls := []string{}
		cases := fastc_nil_runtime_cases()
		for case in cases {
			if case.name == 'generic_collision' {
				collision_root := os.join_path(root, 'collision')
				os.mkdir_all(os.join_path(collision_root, 'other'))!
				os.write_file(os.join_path(collision_root, 'main.v'), case.source)!
				os.write_file(os.join_path(collision_root, 'v.mod'), "Module { name: 'nil_collision' }")!
				os.write_file(os.join_path(collision_root, 'other', 'other.v'), 'module other\npub const marker = 1\npub fn consume[T](value T) T { return value }\n')!
				for backend in ['c', 'fastc'] {
					output := run_fastc_standalone_process_probe(backend, collision_root, collision_root)!
					assert output.split_into_lines() == ['ok'], output
				}
			}
			if case.c_file {
				entry := 'exercise_${case.name}'
				os.write_file(os.join_path(fastc_c_root, '${case.name}.c.v'),
					case.source.replace_once('\nfn main() {', '\nfn ${entry}() {'))!
				fastc_c_calls << '\t${entry}()'
			}
		}
		os.write_file(os.join_path(fastc_c_root, 'main.c.v'),
			'module main\n\nfn main() {\n${fastc_c_calls.join('\n')}\n}\n')!
		output := run_fastc_standalone_process_probe('fastc', fastc_c_root, fastc_c_root)!
		assert output.split_into_lines() == []string{len: fastc_c_calls.len, init: 'ok'}, output
		for backend in ['c', 'fastc'] {
			selected := cases.filter(it.name != 'generic_collision' && (backend == 'c' || !it.c_file))
			run := run_backend_value_lifetime_case(backend, 'nil_context_modules', .no_gc)!
			assert run.output.split_into_lines() == []string{len: selected.len, init: 'ok'}, run.output
		}
	}
}

fn test_fastc_remaining_pointer_array_and_default_regressions() ! {
	$if macos || linux {
		cases := fastc_remaining_runtime_cases()
		for case in cases.filter(it.bootstrap) {
			root := os.join_path(os.vtmp_dir(), 'fastc_remaining_${case.name}_${os.getpid()}')
			os.mkdir_all(root)!
			defer { os.rmdir_all(root) or {} }
			source := os.join_path(root, 'main.v')
			os.write_file(source, case.source)!
			output := run_fastc_standalone_process_probe('fastc', root, source)!
			assert output.trim_space() == case.expected, output
		}
		for backend in ['c', 'fastc'] {
			selected := cases.filter(backend == 'c' || !it.bootstrap)
			run := run_backend_value_lifetime_case(backend, 'remaining_modules', .no_gc)!
			assert run.output.trim_space() == selected.map(it.expected).join('\n'), run.output
		}
	}
}

fn test_fastc_call_result_fields_lower_array_literal_arguments() {
	run := run_backend_value_lifetime_case('fastc', 'array_call_result', .no_prealloc)!
	assert run.output == 'value\ntrue\ntrue\n'
}

fn test_fastc_nested_collection_casts_execute() {
	$if macos || linux {
		run := run_backend_value_lifetime_case('fastc', 'nested_collection', .no_prealloc)!
		assert run.output == 'nested collections\n'
	}
}

const backend_value_composite_integer_callbacks = r'module main
struct IntegerCallbackHolder[T] { mark int }
const count = 3
const usize = 3
const isize = 3
type Dynamic = fn(map []int) int
type Fixed = fn(map [3]int) int
type Symbolic = fn(map [count]int) int
type UnsignedName = fn(map [usize]int) int
type SignedName = fn(map [isize]int) int
type NamedOption = fn(thread ?int) int
fn dynamic(map []int) int { return map.len }
fn optional(thread ?int) int { return 3 }
fn use_dynamic(callback Dynamic) int {
 values := [int(1), 2, 3]
 return callback(values)
}
fn use_optional(callback NamedOption) int {
 value := ?int(3)
 return callback(value)
}
fn canonical[T](value T) bool {
 $if T is fn([]usize) int || T is fn([2]isize) int || T is fn(?[]usize) int || T is fn(&[]isize) int || T is fn(map[string][]usize) int || T is fn(chan []isize) int || T is fn(thread []usize) int || T is fn(fn([2]isize) int) int || T is fn(IntegerCallbackHolder[usize]) int || T is fn(IntegerCallbackHolder[fn([]isize) int]) int || T is []fn([]usize) int || T is ?fn([]isize) int {
  return false
 } $else {
  $if T !is fn([]usize) int { return true } $else { return false }
 }
}
fn canonical_match[T](value T) bool {
 $match T {
  fn([]usize) int, fn([2]isize) int { return false }
  fn(fn([]usize) int) int { return false }
  $else { return true }
 }
}
fn check_composite_integer_callbacks() {
 assert use_dynamic(dynamic) == 3
 assert use_optional(optional) == 3
 assert canonical(int(1))
 assert canonical(uint(1))
 assert canonical_match(int(1))
 assert canonical_match(uint(1))
}
'

fn test_composite_removed_integer_callback_patterns_never_match() {
	run_backend_value_lifetime_case('fastc', 'composite_integer_callbacks', .cached)!
}

const backend_value_integer_argument_contexts = 'module main
import helper as usize
type Combined = usize.Value | string
struct QualifiedArgumentHolder[T] { mark int }
struct Values {
 qualified QualifiedArgumentHolder[usize.Value]
 callback QualifiedArgumentHolder[fn(usize int) int]
 named QualifiedArgumentHolder[fn(isize int) int]
}
fn matches_import[T](value T) bool {
 $if T is usize.Value { return true } $else { return false }
}
fn rejects_legacy[T](value T) bool {
 $if T is usize { return false } $else { return true }
}
fn identity[T](value T) T { return value }
fn check_integer_argument_contexts() {
 values := Values{}
 assert values.qualified.mark == 0
 assert values.callback.mark == 0
 assert values.named.mark == 0
 assert identity[usize.Value](usize.Value{n: 3}).n == 3
 assert matches_import[usize.Value](usize.Value{n: 3})
 assert rejects_legacy[usize.Value](usize.Value{n: 3})
 combined := Combined(usize.Value{n: 3})
 assert combined is usize.Value
}
'

fn test_removed_integer_names_in_generic_argument_value_contexts() {
	run_backend_value_lifetime_case('fastc', 'integer_argument_contexts', .cached)!
}

fn write_fastc_integer_context_probes(root string) ![]string {
	os.write_file(os.join_path(root, 'composite_integer_callbacks.v'), backend_value_composite_integer_callbacks)!
	os.mkdir_all(os.join_path(root, 'helper'))!
	os.write_file(os.join_path(root, 'helper', 'helper.v'), 'module helper\npub struct Value { pub: n int }\n')!
	os.write_file(os.join_path(root, 'integer_argument_contexts.v'), backend_value_integer_argument_contexts)!
	return ['composite_integer_callbacks', 'integer_argument_contexts']
}

const backend_value_constant_dependency = 'module main
import consumer
fn check_constant_dependency() {
	println(consumer.copied)
	println(consumer.text)
}
'

fn test_fastc_interpolated_constant_keeps_imported_dependencies() {
	$if macos || linux {
		run := run_backend_value_lifetime_case('fastc', 'constant_dependency', .default_gc)!
		assert run.output.trim_space() == 'ready\nready:suffix', run.output
	}
}

const backend_value_producer = "module producer\npub const base = initial()\nfn initial() string { return 'ready' }\n"

const backend_value_consumer = r'module consumer
import producer
pub const text = "${producer.base}:suffix"
pub const copied = producer.base'

const backend_value_native_input = 'module main
fn check_native_input() { println(answer()) }
'

fn test_fastc_declares_functions_from_matching_native_inputs() {
	$if macos || linux {
		run := run_backend_value_lifetime_case('fastc', 'native_input', .default_gc)!
		assert run.output.trim_space() == '42', run.output
	}
}

const backend_value_native_helper = 'int fastc_native_answer(void) { return 42; }\n'

const backend_value_native_bridge = 'module main
#flag @DIR/helper.c
fn C.fastc_native_answer() int
fn answer() int { return C.fastc_native_answer() }
'

fn write_fastc_dependency_probes(root string) ![]string {
	os.mkdir_all(os.join_path(root, 'producer'))!
	os.mkdir_all(os.join_path(root, 'consumer'))!
	os.write_file(os.join_path(root, 'producer', 'value.v'), backend_value_producer)!
	os.write_file(os.join_path(root, 'consumer', 'value.v'), backend_value_consumer)!
	os.write_file(os.join_path(root, 'constant_dependency.v'), backend_value_constant_dependency)!
	os.write_file(os.join_path(root, 'helper.c'), backend_value_native_helper)!
	os.write_file(os.join_path(root, 'helper_nix.c.v'), backend_value_native_bridge)!
	os.write_file(os.join_path(root, 'native_input.v'), backend_value_native_input)!
	return ['constant_dependency', 'native_input']
}

const backend_value_lifetime_typed_pointer_nil_comparisons = r'module main
import os
type Handle = &int
fn check_typed_pointer_nil_comparisons() {
    _ = os.args
    value := 42
    pointer := &value
    missing := unsafe { &int(nil) }
    alias := Handle(pointer)
    assert pointer != nil && nil != pointer
    assert missing == nil && nil == missing
    assert alias != nil && nil != alias
    assert (unsafe { C.getenv(c"PATH") } != nil) == true
    println("pointer comparisons work")
}
'

fn test_fastc_typed_pointer_nil_comparisons_match_the_c_backend() ! {
	for backend in ['c', 'fastc'] {
		run := run_backend_value_lifetime_case(backend, 'typed_pointer_nil_comparisons', .cached)!
		assert run.output.trim_space() == 'pointer comparisons work', run.output
	}
}

fn write_default_backend_storage_probes(root string, backend string) ![]string {
	os.mkdir_all(os.join_path(root, 'clipboard'))!
	os.mkdir_all(os.join_path(root, 'events'))!
	os.write_file(os.join_path(root, 'clipboard', 'event.v'), project_shadow_clipboard_source)!
	os.write_file(os.join_path(root, 'events', 'events.v'), project_shadow_events_source)!
	os.write_file(os.join_path(root, 'project_module_shadow.v'), project_shadow_entry_source)!
	os.write_file(os.join_path(root, 'heap_values.v'), heap_struct_local_values_source)!
	mut names := ['project_module_shadow', 'heap_values']
	if backend == 'fastc' {
		os.write_file(os.join_path(root, 'heap_lifetime.v'), heap_struct_local_lifetime_source)!
		names << 'heap_lifetime'
	}
	return names
}

const project_shadow_clipboard_source = 'module clipboard
pub struct Event {
pub mut:
	stamp f64
}
pub fn Event.make() !&Event {
	return &Event{}
}
pub fn (mut e Event) set_stamp(stamp f64) {
	e.stamp = stamp
}
'

const project_shadow_events_source = 'module events
import clipboard
pub fn stamp() f64 {
	mut event := clipboard.Event.make() or { panic(err) }
	if event.stamp == 0 {
		event.set_stamp(2.5)
	}
	return event.stamp
}
'

const project_shadow_entry_source = 'module main
import events
fn check_project_module_shadow() {
	println(events.stamp())
}
'

// A project module named like a vlib module must win in every importing directory.
fn test_project_module_shadows_vlib_module_in_submodules() ! {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run := run_backend_value_lifetime_case(backend, 'project_module_shadow', .default_gc)!
			assert run.output.trim_space() == '2.5', '${backend}: ${run.output}'
		}
	}
}

const heap_struct_local_values_source = 'module main
@[heap]
struct Box {
mut:
	value int
}
fn box_value(box Box) int {
	return box.value
}
fn bump_box(mut box Box) {
	box.value++
}
fn check_heap_values() {
	mut original := Box{ value: 1 }
	equal := Box{ value: 1 }
	assert original == equal
	assert !(original != equal)
	assert &original != &equal
	parenthesized_copy := (original)
	copy_type := typeof(parenthesized_copy).name
	original_type := typeof(original).name
	assert copy_type == "Box"
	assert original_type == "Box"
	values := [original]
	values_type := typeof(values).name
	assert values_type == "[]Box"
	grouped_pointer := &(original)
	pointers := [&original]
	pointer_type := typeof(grouped_pointer).name
	pointers_type := typeof(pointers).name
	assert pointer_type == "&Box"
	assert pointers_type == "[]&Box"
	assert grouped_pointer == &original
	assert pointers[0] == &original
	unsafe {
		assert voidptr(original) == voidptr(&original)
	}
	assert (original).value == 1
	snapshot := fn [original] () int {
		return original.value
	}
	nested_snapshot := fn [original] () int {
		inner := fn [original] () int {
			return original.value
		}
		return inner()
	}
	mutable_snapshot := fn [mut original] () int {
		original.value++
		return original.value
	}
	rebound_snapshot := fn [mut original] () int {
		original = Box{ value: 7 }
		return original.value
	}
	mut pointer := &original
	pointer_snapshot := fn [pointer] () int {
		return pointer.value
	}
	mutable_pointer_snapshot := fn [mut pointer] () int {
		pointer.value++
		return pointer.value
	}
	assert box_value((original)) == 1
	bump_box(mut (original))
	assert original.value == 2
	original.value = 10
	assert parenthesized_copy.value == 1
	assert values[0].value == 1
	assert snapshot() == 1
	assert nested_snapshot() == 1
	assert mutable_snapshot() == 2
	assert mutable_snapshot() == 3
	assert rebound_snapshot() == 7
	assert original.value == 10
	assert grouped_pointer.value == 10
	assert pointers[0].value == 10
	assert pointer_snapshot() == 10
	assert mutable_pointer_snapshot() == 11
	assert original.value == 11
	assert snapshot() == 1
	assert &original == pointer
	assert pointer != &equal
	println("heap values preserved")
}
'

const heap_struct_local_lifetime_source = 'module main
@[heap]
struct Ctrl {
mut:
	n     int
	name  string
	owner &Owner = unsafe { nil }
}
struct Owner {
mut:
	ctrl &Ctrl = unsafe { nil }
	all  []&Ctrl
}
fn (c Ctrl) describe() string {
	return "\${c.name}:\${c.n}"
}
fn (mut c Ctrl) bump() {
	c.n++
}
fn by_value(c Ctrl) int {
	return c.n
}
fn attach(mut o Owner, mut c Ctrl) {
	o.ctrl = &c
	c.owner = &o
}
fn make_value() Ctrl {
	c := Ctrl{ n: 7, name: "value" }
	return c
}
fn make_ref() &Ctrl {
	mut c := Ctrl{ n: 8 }
	c.bump()
	return &c
}
fn setup(mut o Owner) {
	mut c := Ctrl{ n: 42, name: "setup" }
	attach(mut o, mut c)
	c.bump()
	for i in 0 .. 3 {
		mut item := Ctrl{ n: i }
		o.all << &item
	}
}
@[noinline]
fn clobber() int {
	mut arr := [64]int{}
	for i in 0 .. arr.len { arr[i] = 0x400 + i }
	return arr[3]
}
fn check_heap_lifetime() {
	mut o := Owner{}
	setup(mut o)
	clobber()
	println(o.ctrl.n)
	println(o.ctrl.describe())
	println(o.ctrl.owner == &o)
	println(o.all.map(it.n))
	mut c := make_value()
	println(by_value(c))
	c = Ctrl{ n: 3, name: "re" }
	println(c.describe())
	r := make_ref()
	clobber()
	println(r.n)
	snapshot := c
	c.bump()
	println("\${snapshot.n} \${c.n}")
	f := fn [c] () int {
		return c.n
	}
	println(f())
	println([c, snapshot].map(it.n))
}

'

// A local of a @[heap] struct outlives the frame when a callee keeps its address.
fn test_fastc_heap_struct_locals_outlive_their_frame() {
	$if macos || linux {
		run := run_backend_value_lifetime_case('fastc', 'heap_lifetime', .default_gc)!
		assert run.output.trim_space() == '43\nsetup:43\ntrue\n[0, 1, 2]\n7\nre:3\n9\n3 4\n4\n[4, 3]', run.output
	}
}

// Heap storage preserves value copies, equality, closure captures and pointer identity.
fn test_fastc_heap_struct_locals_keep_value_semantics() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run := run_backend_value_lifetime_case(backend, 'heap_values', .default_gc)!
			assert run.output.trim_space() == 'heap values preserved', '${backend}: ${run.output}'
		}
	}
}

fn write_c_oracle_probe(root string, name string, filename string, source string) ! {
	folder := os.join_path(root, name)
	os.mkdir_all(folder)!
	// Keep file attributes such as @[translated] while isolating unrelated symbols.
	unit := source.replace_once('module main', 'module ${name}').replace_once('fn main()', 'pub fn exercise()')
	os.write_file(os.join_path(folder, filename), unit)!
	write_fastc_process_comparison_entry(root, name, [name])!
}

fn write_c_oracle_probes(root string) ![]string {
	os.mkdir_all(os.join_path(root, 'atomics'))!
	os.write_file(os.join_path(root, 'atomics', 'atomic_host.h'), $embed_file('testdata/oracle_atomic_host.h').to_string())!
	os.write_file(os.join_path(root, 'atomics', 'atomics.c.v'), $embed_file('testdata/oracle_atomics.vv').to_string())!
	write_c_oracle_probe(root, 'oracle_checked_division', 'main.c.v', $embed_file('testdata/oracle_checked_division.vv').to_string())!
	write_c_oracle_probe(root, 'oracle_interface_receiver', 'main.v', $embed_file('testdata/oracle_interface_receiver.vv').to_string())!
	write_c_oracle_probe(root, 'oracle_assert_fallback', 'main.v', $embed_file('testdata/oracle_assert_fallback.vv').to_string())!
	write_c_oracle_probe(root, 'oracle_translated_division', 'main.v', $embed_file('testdata/oracle_translated_division.vv').to_string())!
	write_c_oracle_probe(root, 'oracle_generic_interface_fields', 'main.v', $embed_file('testdata/oracle_generic_interface_fields.vv').to_string())!
	write_c_oracle_probe(root, 'oracle_smartcast_pointer', 'main.v',
		$embed_file('testdata/smartcast_pointer_rebind.vv').to_string())!
	return ['oracle_checked_division', 'oracle_interface_receiver', 'oracle_assert_fallback',
		'oracle_translated_division', 'oracle_generic_interface_fields', 'oracle_smartcast_pointer']
}

fn write_c_globals_oracle_probes(root string) ![]string {
	os.mkdir_all(os.join_path(root, 'sizing'))!
	os.write_file(os.join_path(root, 'sizing', 'sizing.v'), 'module sizing\npub const width = 3\n')!
	write_c_oracle_probe(root, 'oracle_transparent_generic', 'main.v', $embed_file('testdata/oracle_transparent_generic.vv').to_string())!
	write_c_oracle_probe(root, 'oracle_indexed_callback', 'main.v', $embed_file('testdata/oracle_indexed_callback.vv').to_string())!
	write_c_oracle_probe(root, 'oracle_compound_dimensions', 'main.v', $embed_file('testdata/oracle_compound_dimensions.vv').to_string())!
	return c_globals_output_probes
}

fn test_c_reference_for_fastc_runtime_probes() {
	$if macos || linux {
		for name, expected in {
			'oracle_interface_receiver':       'interface receiver ABI works\n'
			'oracle_assert_fallback':          'assert fallback boundaries work\n'
			'oracle_translated_division':      'translated constant division works\n'
			'oracle_generic_interface_fields': 'generic interface atomics work\n'
		} {
			output := no_gc_value_case_output('c', name)!
			assert output == expected, '${name}: ${output}'
		}
	}
}

fn test_c_translated_checked_division() {
	$if macos || linux {
		program := backend_value_lifetime_program('c', .no_gc)!
		run := cmdexec.run_in_merged_with_env(program, [], '', {
			'BACKEND_VALUE_LIFETIME_CASE': 'oracle_checked_division'
			'FASTC_DIVISION_MODE':         ''
		})
		assert run.exit_code == 0, run.output
		assert run.output == 'checked target division works\n', run.output
		for mode, message in {
			'd': 'division by zero'
			'm': 'modulo by zero'
			't': 'division by zero'
			'b': 'division by zero'
			'n': 'modulo by zero'
			'a': 'division by zero'
		} {
			failed := cmdexec.run_in_merged_with_env(program, [], '', {
				'BACKEND_VALUE_LIFETIME_CASE': 'oracle_checked_division'
				'FASTC_DIVISION_MODE':         mode
			})
			assert failed.exit_code != 0, '${mode}: ${failed.output}'
			assert failed.output.contains(message), '${mode}: ${failed.output}'
		}
	}
}

fn test_c_smartcast_pointer_rebinding_preserves_original_storage() {
	$if macos || linux {
		output := no_gc_value_case_output('c', 'oracle_smartcast_pointer')!
		assert output.trim_space() == 'smartcast pointer rebinding preserves original storage', output
	}
}

fn test_c_reference_for_fastc_runtime_probes_with_globals() {
	$if macos || linux {
		for name, expected in {
			'oracle_transparent_generic': 'transparent generic arguments work\n'
			'oracle_indexed_callback':    'indexed callbacks work\n'
			'oracle_compound_dimensions': 'compound dimensions work\n'
		} {
			run := run_backend_value_lifetime_case('c', name, .no_gc_globals)!
			assert run.output == expected, '${name}: ${run.output}'
		}
	}
}
