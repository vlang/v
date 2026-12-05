import os
import time
import v.cmdexec

const backend_value_lifetime_root = os.join_path(os.vtmp_dir(),
	'backend_value_lifetime_${os.getpid()}_${time.now().unix_nano()}')

enum BackendValueLifetimeBuild {
	default_gc
	no_gc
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
			write_backend_import_fixtures(root, backend)!
			os.mkdir_all(os.join_path(root, 'util'))!
			os.write_file(os.join_path(root, 'util', 'util.v'), $embed_file('testdata/nil_context_util.vv').to_string())!
			checks << ['interleaved', 'selected']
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
		.cached {
			{
				'or_conditional_return_struct': backend_value_lifetime_or_conditional_return_struct
				'parallel_option_fields':       backend_value_lifetime_parallel_option_fields
				'promoted_pointer_method':      backend_value_lifetime_promoted_pointer_method
			}
		}
		.no_prealloc {
			{
				'array_literal_names': backend_runtime_array_literal_names
				'pointer_sizeof':      backend_runtime_pointer_sizeof
				'embed_method':        backend_runtime_embed_method
				'range_membership':    $embed_file('testdata/nested_range_membership.vv').to_string().replace_once('fn main()', 'fn check_range_membership()')
				'index_mutation':      $embed_file('testdata/nested_index_mutation.vv').to_string().replace_once('fn main()', 'fn check_index_mutation()')
			}
		}
	}
	$if macos || linux {
		if mode == .cached && backend == 'fastc' {
			checks << write_fastc_cached_runtime_probes(root)!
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
	dispatch += '\t\telse { panic("unknown value lifetime case") }\n\t}\n}\n'
	os.write_file(main_file, dispatch)!
}

fn backend_value_lifetime_program(backend string, mode BackendValueLifetimeBuild) !string {
	profile_root := os.join_path(backend_value_lifetime_root, mode.str())
	// Keep the backend-specific import and cached fixtures in their own directories.
	root := if mode in [.no_gc, .cached] {
		os.join_path(profile_root, backend)
	} else {
		profile_root
	}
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
	if mode in [.no_gc, .no_prealloc] {
		args << ['-gc', 'none']
	}
	if mode == .no_prealloc {
		args << '-no-prealloc'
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
	program := backend_value_lifetime_program(backend, mode)!
	// Keep each probe's process state and output independent.
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'BACKEND_VALUE_LIFETIME_CASE': name
	})
	assert run.exit_code == 0, '${backend}: ${run.output}'
	return run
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
			run_backend_value_lifetime_case(backend, 'callback_signature_key', .default_gc)!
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
			run := run_backend_value_lifetime_case(backend, 'if_guard_option_branch', .default_gc)!
			assert run.output.trim_space() == 'next.html 1\nnone', '${backend}: ${run.output}'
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
			run_backend_value_lifetime_case(backend, 'option_control_flow', .default_gc)!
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

struct Box { number int }

fn missing_box() !Box {
	return error("missing box")
}

fn comptime_return() !Box {
	box := missing_box() or {
		$if true {
			return err
		} $else {
			Box{number: 1}
		}
	}
	return box
}

fn unsafe_return() !Box {
	box := missing_box() or {
		assert err.msg() == "missing box"
		unsafe { return err }
	}
	return box
}

fn nested_return() !Box {
	box := missing_box() or {
		assert err.msg() == "missing box"
		unsafe {
			$if true {
				return err
			} $else {
				Box{number: 1}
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
			run_backend_value_lifetime_case(backend, 'sum_conversion_reference', .default_gc)!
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
			run_backend_value_lifetime_case(backend, 'interface_method_index', .default_gc)!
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
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run := run_backend_value_lifetime_case(backend, 'call_rewrite', .no_gc)!
			assert run.output.trim_space() == 'm.get(2) 4\nm.get(m.id(2)) 6', '${backend}: ${run.output}'
		}
	}
}

const backend_value_lifetime_generic_constant = 'module main
fn transform[T](value T) T { return value }
fn hold(transform fn (int) int) {}
const answer = transform(7)
fn check_generic_constant() { println(answer) }
'

fn test_fastc_generic_in_top_level_constant_does_not_inherit_parameter_shadowing() {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run := run_backend_value_lifetime_case(backend, 'generic_constant', .no_gc)!
			assert run.output.trim_space() == '7', '${backend}: ${run.output}'
		}
	}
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
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run := run_backend_value_lifetime_case(backend, 'mixed_callback_parameters', .no_gc)!
			assert run.output.trim_space() == '70\n70\n7\n7', '${backend}: ${run.output}'
		}
	}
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

fn check_no_gc_value_case(name string, expected string) ! {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run := run_backend_value_lifetime_case(backend, name, .no_gc)!
			assert run.output.trim_space() == expected, '${backend}, ${name}: ${run.output}'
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
	$if !macos && !linux {
		return
	}
	for backend in ['c', 'fastc'] {
		for name in ['generic_implicit', 'generic_explicit'] {
			run := run_backend_value_lifetime_case(backend, name, .no_gc)!
			assert run.exit_code == 0, run.output
			assert run.output.trim_space() == '1.5', run.output
		}
	}
}

fn test_fastc_generic_body_calls_are_deferred_until_specialization() {
	$if !macos && !linux {
		return
	}
	for backend in ['c', 'fastc'] {
		run := run_backend_value_lifetime_case(backend, 'generic_deferred', .no_gc)!
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '7', run.output
	}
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
			run_backend_value_lifetime_case(backend, 'parallel_declaration', .default_gc)!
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
