// vtest build: macos && arm64

module arm64

import os
import v.parser
import v.pref
import v.ssa
import v.transform
import v.types

fn run_native_allocation_fixture(name string, source string) {
	path := os.join_path(os.vtmp_dir(), 'arm64_allocation_${name}_${os.getpid()}.v')
	output := path.all_before_last('.')
	defer {
		os.rm(path) or {}
		os.rm(output) or {}
	}
	os.write_file(path, source) or { panic(err) }
	build_native_allocation_fixture(path, output, true)
	result := os.exec([output])
	assert result.exit_code == 0, '${name}: exit ${result.exit_code}: ${result.output}'
	c_output := output + '_c'
	defer { os.rm(c_output) or {} }
	compiled := os.exec([@VEXE, '-b', 'c', '-nocache', '-gc', 'none', '-o', c_output, path])
	assert compiled.exit_code == 0, compiled.output
	c_result := os.exec([c_output])
	assert c_result.exit_code == 0, '${name}: C exit ${c_result.exit_code}: ${c_result.output}'
}

fn test_native_conditional_void_pointer_values_preserve_addresses() {
	$if macos && arm64 {
		run_native_allocation_fixture('conditional_pointers', 'module main
fn C.exit(int)
fn receive(value voidptr) voidptr { return value }
fn choose(flag bool, first voidptr, second voidptr) voidptr {
	value := if flag { first } else { second }
	return receive(value)
}
fn main() {
	mut values := [2]int{}
	values[0] = 7
	values[1] = 11
	// These references borrow the fixed array storage only for this function.
	first := unsafe { voidptr(&values[0]) }
	second := unsafe { voidptr(&values[1]) }
	if choose(true, first, second) != first { C.exit(1) }
	if choose(false, first, second) != second { C.exit(2) }
	if values[0] != 7 || values[1] != 11 { C.exit(3) }
}
')
	}
}

fn test_native_allocation_fixtures() {
	$if macos && arm64 {
		dir := os.join_path(os.vtmp_dir(), 'arm64_allocation_batch_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		path := os.join_path(dir, 'main.v')
		output := os.join_path(dir, 'program')
		os.cp(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'testdata', 'native_allocation.vv'), path)!
		build_native_allocation_fixture(path, output, false)
		for name in ['aligned', 'array', 'pointers'] {
			result := os.exec([output, name])
			assert result.exit_code == 0, 'fixture ${name}: ${result.exit_code}: ${result.output}'
		}
	}
}

fn build_native_allocation_fixture(path string, output string, lower bool) {
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	assert tc.errors.len == 0, tc.errors.str()
	if lower {
		transform.transform(mut a, tc)
	}
	m := ssa.build_with_used(a, map[string]bool{}, tc)
	mut g := Gen.new(m)
	g.gen()
	g.write_and_link(output)
}
