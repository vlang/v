import os
import time
import v.cmdexec

const fastc_expression_defer_root = os.join_path(os.vtmp_dir(),
	'fastc_expression_defer_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_expression_defer_root) or {}
	os.rmdir_all(fastc_storage_probe_root) or {}
	os.rmdir_all(fastc_fixed_array_cases_root) or {}
}

fn fastc_expression_defer_program(backend string) !string {
	root := os.join_path(fastc_expression_defer_root, backend)
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'expression_defer.v'), fastc_expression_defer_source)!
	mut fallback_case := ''
	if backend == 'fastc' {
		os.write_file(os.join_path(root, 'nested_if_fallback.v'), fastc_nested_if_fallback_source)!
		fallback_case = '"nested_if_fallback" { check_nested_if_fallback() }
		"all_cases" {
			check_expression_defer() or { panic(err) }
			println("expression_defer")
			check_nested_if_fallback()
			println("nested_if_fallback")
		}'
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main
fn C.getenv(&char) &char
fn main() {
	selected := unsafe { C.getenv(c"FASTC_EXPRESSION_DEFER_CASE") }
	if selected == unsafe { nil } { panic("missing test case") }
	match unsafe { cstring_to_vstring(selected) } {
		"expression_defer" { check_expression_defer() or { panic(err) } }
		${fallback_case}
		else { panic("unknown test case") }
	}
}
')!
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', backend, '-enable-globals', '-nocache',
		'-o', program, root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, '${backend}: ${build.output}'
	return program
}

fn run_fastc_expression_defer_case(backend string, name string) ! {
	program := fastc_expression_defer_program(backend)!
	batch := backend == 'fastc' && os.getenv('VTEST_ONLY_FN') == ''
	completed := '${program}.passed'
	if batch && os.is_file(completed) {
		return
	}
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_EXPRESSION_DEFER_CASE': if batch { 'all_cases' } else { name }
	})
	assert run.exit_code == 0, '${backend}: ${run.output}'
	if batch {
		assert run.output.split_into_lines() == ['expression_defer', 'nested_if_fallback'], run.output
		os.write_file(completed, '')!
	}
}

const fastc_expression_defer_source = r'module main
__global events = []string{}
struct Decoder { bytes []u8 }
fn (d Decoder) close() { events << "close" }
fn decode(mode int) ![]u8 {
    defer { events << "function" }
    return match mode {
        0 {
            decoder := Decoder{bytes: [u8(4), 2]}
            defer { decoder.close() }
            decoder.bytes
        }
        1 {
            decoder := "other"
            defer { events << decoder }
            [u8(decoder.len)]
        }
        else {
            decoder := Decoder{}
            defer { decoder.close() }
            if mode > 1 { return error("failed") }
            []u8{}
        }
    }
}
fn nested() int {
    defer { events << "outer" }
    return if true {
        mut value := 7
        defer { value = 0; events << "branch" }
        if true {
            defer { events << "inner" }
            value + 2
        } else { 0 }
    } else { 0 }
}
fn tuple() (int, string) {
    return match 0 {
        0 {
            mut value := 42
            defer { value = 0; events << "tuple" }
            value, "saved"
        }
        else { 0, "other" }
    }
}
fn function_cleanup() int {
    result := match 0 {
        0 {
            captured := "captured"
            defer(fn) { events << captured }
            defer { events << "lexical" }
            captured.len
        }
        else { 0 }
    }
    events << "after"
    return result
}
fn check_expression_defer() ! {
    assert decode(0)! == [u8(4), 2]
    assert events == ["close", "function"]
    events.clear()
    assert decode(1)! == [u8(5)]
    assert events == ["other", "function"]
    events.clear()
    decode(2) or { assert err.msg() == "failed" }
    assert events == ["close", "function"]
    events.clear()
    assert nested() == 9
    assert events == ["inner", "branch", "outer"]
    events.clear()
    a, b := tuple()
    assert a == 42 && b == "saved"
    assert events == ["tuple"]
    events.clear()
    assert function_cleanup() == 8
    assert events == ["lexical", "after", "captured"]
}
'

fn test_expression_blocks_run_their_own_defers_after_preserving_the_value() ! {
	$if macos || linux {
		for backend in ['c', 'fastc'] {
			run_fastc_expression_defer_case(backend, 'expression_defer')!
		}
	}
}

const fastc_nested_if_fallback_source = r'module main

__global fallbacks int

fn choose(values map[string]string, enabled bool) int {
	return if enabled {
		if values["type"] or { fallbacks++; "base" } == "noise" { 1 } else { 0 }
	} else { 2 }
}

fn check_nested_if_fallback() {
	assert choose(map[string]string{}, true) == 0
	assert fallbacks == 1
	assert choose({"type": "noise"}, true) == 1
	assert fallbacks == 1
	assert choose(map[string]string{}, false) == 2
	assert fallbacks == 1
}
'

fn test_fastc_nested_if_value_skips_fallback_braces_in_its_condition() {
	$if macos || linux {
		run_fastc_expression_defer_case('fastc', 'nested_if_fallback')!
	}
}

const fastc_storage_probe_root = os.join_path(os.vtmp_dir(),
	'fastc_storage_probe_${os.getpid()}_${time.now().unix_nano()}')

fn generate_fastc_storage_probe_c(root string, c_path string) ! {
	os.mkdir_all(os.join_path(root, 'registry'))!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'global_assignment' }")!
	os.write_file(os.join_path(root, 'registry', 'registry.v'), fastc_storage_registry)!
	probes := {
		'global_assignment':    fastc_storage_global_assignment
		'map_mutation':         fastc_storage_map_mutation
		'fixed_arrays':         fastc_storage_fixed_arrays
		'postfix':              fastc_storage_postfix
		'option_void_callback': fastc_storage_option_void_callback
	}
	mut dispatch := 'module main
fn C.getenv(&char) &char
fn main() {
	selected := unsafe { C.getenv(c"FASTC_STORAGE_CASE") }
	if selected == unsafe { nil } { panic("missing FastC storage case") }
	match unsafe { cstring_to_vstring(selected) } {
'
	for name, source in probes {
		os.write_file(os.join_path(root, '${name}.v'), source)!
		dispatch += '		"${name}" { check_${name}() }\n'
	}
	// The optimized probes use disjoint state. Run the registry probe last
	// because it stores a reference to its local node.
	dispatch += '
		"optimized_cases" {
			check_map_mutation()
			println("map_mutation")
			check_fixed_arrays()
			println("fixed_arrays")
			check_postfix()
			println("postfix")
			check_global_assignment()
			println("global_assignment")
		}
		else { panic("unknown FastC storage case") }
	}
}
'
	os.write_file(os.join_path(root, 'main.v'), dispatch)!
	generated := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-gc', 'none', '-nocache',
		'-no-prealloc', '-no-parallel', '-d', 'no_backtrace', '-cc', 'clang', '-enable-globals',
		'-o', c_path, root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert generated.exit_code == 0, generated.output
}

fn fastc_storage_probe_program(optimized bool) !string {
	root := fastc_storage_probe_root
	program := os.join_path(root, if optimized { 'program_optimized' } else { 'program' })
	if os.is_executable(program) {
		return program
	}
	c_path := os.join_path(root, 'main.c')
	if !os.is_file(c_path) {
		generate_fastc_storage_probe_c(root, c_path)!
	}
	mut args := ['-std=gnu11', '-pthread', '-Werror=incompatible-pointer-types']
	if optimized {
		args << '-O2'
	}
	args << ['-o', program, c_path]
	build := cmdexec.run('cc', args)
	assert build.exit_code == 0, build.output
	return program
}

fn run_fastc_storage_probe(name string) ! {
	optimized := name != 'option_void_callback'
	program := fastc_storage_probe_program(optimized)!
	batch := optimized && os.getenv('VTEST_ONLY_FN') == ''
	completion := '${program}.passed'
	if batch && os.is_file(completion) {
		return
	}
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_STORAGE_CASE': if batch { 'optimized_cases' } else { name }
	})
	assert run.exit_code == 0, '${name}: ${run.output}'
	if batch {
		assert run.output.split_into_lines() == ['map_mutation', 'fixed_arrays', 'postfix',
			'global_assignment'], run.output
		os.write_file(completion, '')!
	}
}

const fastc_storage_registry = r'module registry
pub struct Node {
pub mut:
	value u64
}
__global (
	enabled bool
	root &Node
	count int
	slots [2]u64
	nodes [2]&Node
)
pub fn install(mut node Node) { root = node }
pub fn at() &Node { return root }
pub fn state() bool { return enabled }
pub fn number() int { return count }
'

const fastc_storage_global_assignment = r'module main
import registry
struct Values {
mut:
	items [2]u64
}
fn C.memcpy(voidptr, voidptr, uint) voidptr
fn C.memset(voidptr, int, uint) voidptr
fn check_global_assignment() {
	enabled = true
	count = int(1) << 40
	assert registry.state() && registry.number() == int(1) << 40
	mut node := registry.Node{value: u64(1) << 55}
	registry.install(mut node)
	assert registry.at() == &node
	node.value += 7
	assert registry.at().value == (u64(1) << 55) + 7
	nodes[0] = &node
	assert nodes[0] == &node && nodes[0].value == node.value
	slots = [u64(1) << 55, u64(9)]!
	assert slots[0] == u64(1) << 55 && slots[1] == 9
	mut state := Values{}
	C.memcpy(state.items, slots, uint(16))
	assert state.items[0] == u64(1) << 55 && state.items[1] == 9
	C.memset(state.items, 0, uint(16))
	assert state.items[0] == 0 && state.items[1] == 0
	slots = [2]u64{}
	assert slots[0] == 0 && slots[1] == 0
	mut slots := [u64(4), u64(6)]!
	assert slots[0] == 4 && slots[1] == 6
	mut enabled := false
	enabled = true
	enabled = false
	assert !enabled && registry.state()
	count, enabled = 42, true
	assert registry.number() == 42 && enabled && registry.state()
}
'

fn test_fastc_global_assignment_resolves_modules_and_preserves_mutable_reference_identity() {
	$if macos || linux {
		run_fastc_storage_probe('global_assignment')!
	}
}

const fastc_storage_map_mutation = r'module main
struct Point {
mut:
	x int
}
fn bump_all(mut values map[int]int) {
	for key, mut value in values {
		if key == 2 {
			continue
		}
		value += key
	}
}
fn check_map_mutation() {
	mut names := map[string]string{}
	names["a"] = "x"
	names["b"] = "y"
	for _, mut value in names {
		value = value + "!"
	}
	assert names["a"] == "x!" && names["b"] == "y!"
	mut ids := map[int]int{}
	ids[1] = 10
	ids[2] = 20
	ids[3] = 30
	bump_all(mut ids)
	assert ids[1] == 11 && ids[2] == 20 && ids[3] == 33
	mut points := map[string]Point{}
	points["p"] = Point{ x: 1 }
	for _, mut point in points {
		point.x = 7
	}
	assert points["p"].x == 7
	mut total := 0
	for key, value in ids {
		total += key + value
	}
	assert total == 70
	// Like cgen, a deleted entry is still visited, through its snapshot value.
	mut pending := map[int]int{}
	pending[1] = 1
	pending[2] = 2
	pending[3] = 3
	mut visited := 0
	for key, mut value in pending {
		if key == 1 {
			pending.delete(2)
		}
		visited++
		value *= 10
	}
	assert visited == 3 && pending.len == 2 && 2 !in pending
	assert pending[1] == 10 && pending[3] == 30
}
'

// `for k, mut v in m` binds `v` to the map's own value slot. FastC iterated a
// copy from `map.values()`, so assigning to `v` was lost; the compiler's map
// clone helpers re-own their values that way, and a FastC-built compiler then
// read names from a released arena.
fn test_fastc_mutable_map_values_write_to_the_map() {
	$if macos || linux {
		run_fastc_storage_probe('map_mutation')!
	}
}

const fastc_storage_fixed_arrays = r'module main
struct FixedValues {
mut:
	items [2]int
}
__global items [2]int
fn update(mut values [2]int, amount int) {
	assert values.len == 2 && values.cap == 2
	values[1] += amount
}
fn first(values &[2]int) int {
	assert values.len == 2 && values.cap == 2
	return values[0]
}
fn change_first(values &[2]int, amount int) {
	unsafe { values[0] += amount }
}
fn check_fixed_arrays() {
	mut matches := 0
	for value in ["console", "pointer", "mouse"]! {
		if value == "pointer" { matches++ }
	}
	assert matches == 1
	large := int(1) << 40
	mut fixed := [large, large + 7]!
	mut total := int(0)
	for value in fixed { total += value }
	assert total == large * 2 + 7
	pointer := &fixed[0]
	unsafe { *pointer += 3 }
	assert fixed[0] == large + 3
	mut state := FixedValues{}
	state.items[0] = large
	state.items[1] = large + 1
	for mut value in state.items { value += 2 }
	assert state.items[0] == large + 2 && state.items[1] == large + 3
	update(mut state.items, large)
	assert state.items[1] == large * 2 + 3
	assert first(&state.items) == large + 2
	change_first(&state.items, 5)
	assert state.items[0] == large + 7
	mut parenthesized := int(0)
	for value in (state.items) { parenthesized += value }
	assert parenthesized == large * 3 + 10
	items[0] = large
	items[1] = large + 4
	mut copied := items
	for mut value in copied { value += 1 }
	assert copied[0] == large + 1 && items[0] == large
	mut dynamic := [large, large + 9]
	for mut value in dynamic { value += 1 }
	assert dynamic[0] == large + 1 && dynamic[1] == large + 10
	counts := {large: large + 11, large + 1: large + 12}
	assert counts[large] == large + 11 && counts[large + 1] == large + 12
	mut map_total := int(0)
	for key, value in counts { map_total += key + value }
	assert map_total == large * 4 + 24
	mut initialized := []int{len: 2, init: large}
	initialized[1] += 3
	assert initialized[0] == large && initialized[1] == large + 3
	assert sizeof(state.items) == 16 && sizeof(fixed) == 16
}
'

fn test_fastc_fixed_array_literals_and_integer_storage_keep_v_width() {
	$if macos || linux {
		run_fastc_storage_probe('fixed_arrays')!
	}
}

const fastc_storage_postfix = r'module main
__global (inode_counter u64 = 9)
struct Stat {
mut:
	ino u64
}
struct Resource {
mut:
	stat Stat
}
fn check_postfix() {
	mut resource := Resource{}
	resource.stat.ino = inode_counter++
	assert resource.stat.ino == 9 && inode_counter == 10
	mut previous := u64(0)
	previous = inode_counter--
	assert previous == 10 && inode_counter == 9
	mut values := [u64(0), u64(0)]
	mut index := 0
	values[index++] = inode_counter++
	assert index == 1 && inode_counter == 10 && values[0] == 9 && values[1] == 0
}
'

fn test_fastc_assignment_uses_old_postfix_value_and_mutates_storage_once() {
	$if macos || linux {
		run_fastc_storage_probe('postfix')!
	}
}

const fastc_storage_option_void_callback = r'module main
struct FramebufferInfo { id int }
struct FramebufferDriver {
mut:
	init fn () = unsafe { nil }
	register_device fn (FramebufferInfo) ? = unsafe { nil }
	reset fn (bool) ! = unsafe { nil }
}
type RegisterDevice = fn (FramebufferInfo) ?
__global (global_register fn (FramebufferInfo) ? = unsafe { nil })
fn register(info FramebufferInfo) ? {
	if info.id < 0 { return none }
}
fn reset(fail bool) ! {
	if fail { return error("reset failed") }
}
fn invoke_alias(callback RegisterDevice, info FramebufferInfo) bool {
	callback(info) or { return false }
	return true
}
fn check_option_void_callback() {
	mut driver := FramebufferDriver{}
	assert driver.init == unsafe { nil }
	assert driver.register_device == unsafe { nil }
	assert driver.reset == unsafe { nil }
	assert global_register == unsafe { nil }
	driver.register_device = register
	mut failures := 0
	driver.register_device(FramebufferInfo{ id: 7 }) or { failures++ }
	assert failures == 0
	driver.register_device(FramebufferInfo{ id: -1 }) or { failures++ }
	assert failures == 1
	assert invoke_alias(RegisterDevice(register), FramebufferInfo{ id: 9 })
	assert !invoke_alias(RegisterDevice(register), FramebufferInfo{ id: -2 })
	global_register = register
	global_register(FramebufferInfo{ id: 11 }) or { failures++ }
	assert failures == 1
	global_register(FramebufferInfo{ id: -3 }) or { failures++ }
	assert failures == 2
	driver.reset = reset
	driver.reset(false) or { failures++ }
	assert failures == 2
	driver.reset(true) or {
		assert err.msg() == "reset failed"
		failures++
	}
	assert failures == 3
}
'

fn test_fastc_option_void_callback_fields_aliases_and_globals() {
	$if macos || linux {
		run_fastc_storage_probe('option_void_callback')!
	}
}

const fastc_fixed_array_cases_root = os.join_path(os.vtmp_dir(),
	'fastc_fixed_array_cases_${os.getpid()}_${time.now().unix_nano()}')

fn fastc_fixed_array_cases_program(compiler string) !string {
	root := os.join_path(fastc_fixed_array_cases_root, compiler)
	suffix := $if windows { '.exe' } $else { '' }
	program := os.join_path(root, 'program${suffix}')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'predicates.v'), fastc_fixed_array_predicates_source)!
	mut defaults_case := ''
	if compiler == 'tcc' {
		os.write_file(os.join_path(root, 'global_defaults.v'), fastc_global_defaults_source)!
		defaults_case = '"global_defaults" { check_global_defaults() }
		"all_cases" {
			check_global_defaults()
			println("global_defaults")
			check_fixed_array_predicates()
			println("predicates")
		}'
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main
fn C.getenv(&char) &char
fn main() {
	selected := unsafe { C.getenv(c"FASTC_FIXED_ARRAY_CASE") }
	if selected == unsafe { nil } { panic("missing test case") }
	match unsafe { cstring_to_vstring(selected) } {
		"predicates" { check_fixed_array_predicates() }
		${defaults_case}
		else { panic("unknown test case") }
	}
}
')!
	built := cmdexec.run(@VEXE, ['-b', 'fastc', '-cc', compiler, '-enable-globals', '-nocache',
		'-o', program, root])
	assert built.exit_code == 0, built.output
	return program
}

fn run_fastc_fixed_array_case(compiler string, name string) ! {
	program := fastc_fixed_array_cases_program(compiler)!
	batch := compiler == 'tcc' && os.getenv('VTEST_ONLY_FN') == ''
	completion := '${program}.passed'
	if batch && os.is_file(completion) {
		return
	}
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_FIXED_ARRAY_CASE': if batch { 'all_cases' } else { name }
	})
	assert run.exit_code == 0, run.output
	if batch {
		assert run.output.split_into_lines() == ['global_defaults', 'predicates'], run.output
		os.write_file(completion, '')!
	}
}

fn test_fixed_array_predicates_and_temporary_equality_with_tcc() ! {
	run_fastc_fixed_array_case('tcc', 'predicates')!
	if os.find_abs_path_of_executable('clang') != none {
		run_fastc_fixed_array_case('clang', 'predicates')!
	}
}

fn test_runtime_constants_observe_global_optional_defaults() ! {
	run_fastc_fixed_array_case('tcc', 'global_defaults')!
}

const fastc_fixed_array_predicates_source = r'module main
__global calls = 0
enum Destination { image style }
type RequestDestination = Destination
struct Preload { destination ?RequestDestination }
fn description(key Preload) string {
	return if value := key.destination { value.str() } else { "-" }
}
struct Values { items [4]f64 }
type NamedValues = []Values
fn optional(values &Values) ?[4]f64 { return values.items }
fn result(values &Values) ![4]f64 { return values.items }
struct Edges { top f64 right f64 bottom f64 left f64 }
fn filtered(edges Edges) int {
	sizes := [edges.top, edges.right, edges.bottom, edges.left]!
	return sizes.filter(it > 0).len
}
fn numbers() [4]f64 { calls++; return [1.0, 2.0, 3.0, 4.0]! }
fn check_fixed_array_predicates() {
	mut named := NamedValues{cap: 4}
	named << Values{[1.0, 2.0, 3.0, 4.0]!}
	assert named.len == 1 && named[0].items[3] == 4
	initialized := NamedValues{len: 2, init: Values{[1.0, 2.0, 3.0, 4.0]!}}
	assert initialized[1].items[2] == 3
	assert description(Preload{destination: RequestDestination(.image)}) == "image"
	assert description(Preload{}) == "-"
	values := Values{[1.0, 2.0, 3.0, 4.0]!}
	assert (optional(&values) or { panic("missing") }) == values.items
	assert (result(&values) or { panic(err) }) == values.items
	assert values.items == [1.0, 2.0, 3.0, 4.0]!
	assert [1.0, 2.0, 3.0, 4.0]! == values.items
	assert values.items != [1.0, 1.0, 1.0, 1.0]! && values.items.all(it >= 0)
	assert values.items.any(it == 3.0)
	assert !values.items.any(it < 0)
	assert values.items.count(it >= 3) == 2
	assert numbers() == numbers()
	assert calls == 2
	assert numbers().all(it > 0)
	assert calls == 3
	assert filtered(Edges{0, 2, 0, 0}) == 1
	assert values.items.map(it + 1) == [2.0, 3.0, 4.0, 5.0]
}
'

const fastc_global_defaults_source = r'module main
struct Defaults { item ?&int values []int }
__global empty = Defaults{}
const ready = initialized()
__global dependent = ready
fn initialized() bool {
	assert empty.item == none
	assert empty.values.len == 0
	return true
}
fn check_global_defaults() { assert ready && dependent }
'

fn test_fastc_owned_pointers_and_map_keys_can_be_freed_without_gc() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_manual_memory_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main
import json2

struct Plain {
	value int
}

interface Value {
	value int
}

type Number = int | string

struct Defaulted {
	value int = 42
}

struct Page {
	values [64]int
}

fn local_pointer() &Plain {
	value := Plain{value: 43}
	return &value
}

fn updated_pointer(base &Plain) &Plain {
	return &Plain{...base, value: 44}
}

fn main() {
	for _ in 0 .. 32 {
		plain := &Plain{value: 42}
		local := local_pointer()
		updated := updated_pointer(plain)
		defaulted := &Defaulted{}
		page := &Page{values: [64]int{init: 7}}
		positional := &Plain{45}
		interface_pointer := &Value(Plain{value: 46})
		sum_pointer := &Number(47)
		map_pointer := &map[string]int{}
		assert plain.value == 42
		assert local.value == 43
		assert updated.value == 44
		assert defaulted.value == 42
		assert page.values[63] == 7
		assert positional.value == 45
		assert interface_pointer.value == 46
		assert *sum_pointer == Number(47)
		assert map_pointer.len == 0
		unsafe {
			free(plain)
			free(local)
			free(updated)
			free(defaulted)
			free(page)
			free(positional)
			free(interface_pointer)
			free(sum_pointer)
			map_pointer.free()
			free(map_pointer)
		}
		mut numbers := map[u64]int{}
		numbers[1] = 42
		assert numbers[1] == 42
		unsafe { numbers.free() }
		mut values := {"answer": 42}
		assert json2.encode(values) == "{\"answer\":42}"
		assert json2.encode(values) == "{\"answer\":42}"
		assert values["answer"] == 42
		unsafe { values.free() }
	}
}
')!
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-gc', 'none', '-no-prealloc',
		'-nocache', '-o', program, root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}

const parallel_declaration_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

fn test_parallel_declaration_preserves_per_name_mutability() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_parallel_declaration_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	// A later per-name modifier does not make subsequent targets mutable.
	source := $embed_file('testdata/parallel_immutable_assignment.vv').to_string()
	os.write_file(os.join_path(root, 'main.v'), source)!
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-o',
		os.join_path(root, 'invalid'), root], '', parallel_declaration_compiler_env)
	assert build.exit_code != 0, 'FastC accepted an immutable assignment'
	assert build.output.contains('third') && build.output.contains('immutable'), build.output
}

fn test_fastc_if_expression_smartcast_subjects_are_evaluated_lazily() {
	$if !macos && !linux {
		return
	}
	vroot := os.real_path(os.join_path(@DIR, '../../../..'))
	root := os.join_path(os.vtmp_dir(), 'fastc_lazy_sum_subjects_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main
struct Record { count int }
type Item = Record | int
__global calls int
fn choose() int { calls++; return 0 }
fn guarded(items []Item, enabled bool) int {
	return if enabled && items.len > 0 && items[items.len - 1] is Record { items[items.len - 1].count } else { -1 }
}
fn main() {
	empty := []Item{}
	assert guarded(empty, true) == -1
	assert guarded(empty, false) == -1
	items := [Item(Record{count: 42})]
	assert guarded(items, true) == 42
	assert guarded(items, false) == -1
	variant := items[0]
	count := if true && variant is Record { variant.count } else { -1 }
	assert count == 42
	blocked := if false && items[choose()] is Record { 7 } else { -1 }
	assert blocked == -1
	assert calls == 0
	selected := if true && items[choose()] is Record { 7 } else { -1 }
	assert selected == 7
	assert calls == 1
	println("lazy sum subjects work")
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none',
		'-enable-globals', '-o', program, root], vroot, {
		'VEXE':   @VEXE
		'VFLAGS': ''
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'lazy sum subjects work', run.output
}

fn fastc_write_stamp_module(dir string, name string, stamp string) ! {
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, '${name}.v'), 'module ${name}\npub fn stamp() string {\n\treturn "${stamp}"\n}\n')!
}

fn fastc_build_and_run(root string, args []string) string {
	program := os.join_path(root, 'program')
	mut build_args := ['-b', 'fastc', '-nocache']
	build_args << args
	build_args << ['-o', program, os.join_path(root, 'project')]
	build := cmdexec.run_in_merged_with_env(@VEXE, build_args, '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

// Explicit `-path` search roots keep their order, also over a project module.
fn test_explicit_search_path_module_is_kept_over_project_module() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_project_module_search_path_${os.getpid()}')
	project := os.join_path(root, 'project')
	defer { os.rmdir_all(root) or {} }
	fastc_write_stamp_module(os.join_path(project, 'clipboard'), 'clipboard', 'project')!
	fastc_write_stamp_module(os.join_path(root, 'deps', 'clipboard'), 'clipboard', 'search path')!
	os.mkdir_all(os.join_path(project, 'events'))!
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'project' }")!
	os.write_file(os.join_path(project, 'events', 'events.v'), 'module events\nimport clipboard\npub fn stamp() string {\n\treturn clipboard.stamp()\n}\n')!
	os.write_file(os.join_path(project, 'main.v'), 'module main\nimport events\nfn main() {\n\tprintln(events.stamp())\n}\n')!
	assert fastc_build_and_run(root, ['-path', '${os.join_path(root, 'deps')}|@vlib']) == 'search path'
}

// A dependency outside the project keeps its own sibling module, even when the project
// holds a module of the same name (one program cannot load both).
fn test_dependency_keeps_its_own_sibling_module() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_project_module_dependency_${os.getpid()}')
	project := os.join_path(root, 'project')
	defer { os.rmdir_all(root) or {} }
	fastc_write_stamp_module(os.join_path(project, 'helper'), 'helper', 'project')!
	fastc_write_stamp_module(os.join_path(root, 'dep', 'helper'), 'helper', 'dependency')!
	os.write_file(os.join_path(root, 'dep', 'dep.v'), 'module dep\nimport helper\npub fn stamp() string {\n\treturn helper.stamp()\n}\n')!
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'project' }")!
	os.write_file(os.join_path(project, 'main.v'), 'module main\nimport dep\nfn main() {\n\tprintln(dep.stamp())\n}\n')!
	assert fastc_build_and_run(root, []) == 'dependency'
}

fn test_fastc_selfhost_enum_context_and_imported_flag_receiver() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_flag_receiver_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'features')) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "flag_receiver" }') or { panic(err) }
	os.write_file(os.join_path(root, 'features', 'features.v'), r'module features

@[flag]
pub enum Flags {
	read
	write
}

pub struct Counter {
pub mut:
	value int
}

pub fn select(mut calls Counter) Flags {
	calls.value++
	return .read
}

pub fn accepts(flag Flags) bool {
	return flag == .read
}

pub fn has_read(flag Flags) ?bool {
	return flag.has(.read)
}

pub fn assign(mut flag Flags) {
	mut count := 0
	count, flag = 1, .read
	assert count == 1
}
') or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), r'module main

import features

fn main() {
	mut calls := features.Counter{}
	required := features.Flags.read
	excluded := features.Flags.write
	assert features.select(mut calls).has(required)
	assert features.select(mut calls).has(.read)
	assert !features.select(mut calls).has(excluded)
	assert calls.value == 3
	mut flag := features.Flags.write
	assert flag.has(excluded)
	mut count := 0
	count, flag = 7, .read
	assert count == 7
	assert flag == .read
	calls.value, flag = 8, .write
	assert calls.value == 8
	assert flag == .write
	flag, calls.value = .read, 9
	assert calls.value == 9
	assert flag == .read
	flag = .write
	features.assign(mut flag)
	assert flag == .read
	assert features.accepts(if count == 7 { .read } else { .write })
	assert !features.accepts(if count == 8 { .read } else { .write })
	assert features.has_read(required) or { false }
	assert !(features.has_read(excluded) or { true })
	println("flag receivers work")
}
') or { panic(err) }
	for backend in ['c', 'fastc'] {
		executable := os.join_path(root, 'program_${backend}')
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', backend, '-building-v', '-nocache',
			'-gc', 'none', '-o', executable, root], '', {
			'VFLAGS':  ''
			'VOSARGS': ''
		})
		assert build.exit_code == 0, '${backend}: ${build.output}'
		run := cmdexec.run(executable, [])
		assert run.exit_code == 0, '${backend}: ${run.output}'
		assert run.output.trim_space() == 'flag receivers work', '${backend}: ${run.output}'
	}
}
