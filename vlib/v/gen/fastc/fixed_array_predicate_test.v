import os
import time
import v.cmdexec

const fastc_fixed_array_cases_root = os.join_path(os.vtmp_dir(),
	'fastc_fixed_array_cases_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_fixed_array_cases_root) or {}
}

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
