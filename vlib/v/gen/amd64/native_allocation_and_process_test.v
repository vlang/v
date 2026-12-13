module amd64

import os
import v.parser
import v.pref
import v.ssa
import v.transform
import v.types
import v.util.vtest.native_fixture

fn run_native_allocation_fixture(name string, source string) {
	path := os.join_path(os.vtmp_dir(), 'amd64_allocation_${name}_${os.getpid()}.v')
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
	$if linux && amd64 {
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
	$if linux && amd64 {
		dir := os.join_path(os.vtmp_dir(), 'amd64_allocation_batch_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		path := os.join_path(dir, 'main.v')
		output := os.join_path(dir, 'program')
		os.cp(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'testdata', 'native_allocation.vv'), path)!
		build_native_allocation_fixture(path, output, false)
		result := os.exec([output, 'all'])
		assert result.exit_code == 0, result.output
		assert result.output.split_into_lines() == ['aligned', 'array', 'pointers'], result.output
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

fn test_native_process_exec_preserves_split_and_quoted_argv() ! {
	$if !linux || !amd64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'amd64_process_argv_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	child_source := os.join_path(root, 'child.v')
	child := os.join_path(root, 'child with spaces')
	parent_source := os.join_path(root, 'parent.v')
	parent := os.join_path(root, 'parent')
	test_compiler := os.join_path(root, 'compiler')
	os.write_file(child_source, r'module main
import os
fn main() {
    println(os.args.len)
    for index, argument in os.args {
        println("${index} ${argument.len} ${argument.bytes().hex()}")
    }
    if os.args.len == 2 && os.args[1] == "--exit7" { exit(7) }
}
')!
	os.write_file(parent_source, 'module main\nimport os\nfn main() {\n' +
		'arguments := ["${child}", "", "one", "two words", "back\\\\slash", "double\\\"quote", "single\'quote"]\n' + r'
    mut quoted := []string{cap: arguments.len}
    for argument in arguments { quoted << os.quoted_path(argument) }
    split := os.split_args(quoted.join(" ")) or { panic(err) }
    assert split == arguments
    mut expected := "${arguments.len}\n"
    for index, argument in arguments {
        expected += "${index} ${argument.len} ${argument.bytes().hex()}\n"
    }
    direct := os.exec(arguments)
    assert direct.exit_code == 0, direct.output
    assert direct.output == expected
    roundtrip := os.exec(split)
    assert roundtrip.exit_code == 0, roundtrip.output
    assert roundtrip.output == expected
    unsuccessful := os.exec([arguments[0], "--exit7"])
    assert unsuccessful.exit_code == 7, unsuccessful.output
    assert unsuccessful.output.contains("1 7 2d2d6578697437\n")
}
')!
	compiler := os.getenv_opt('VEXE') or { @VEXE }
	child_build := os.exec([compiler, '-gc', 'none', '-nocache', '-cc', 'cc', '-b', 'c', '-o',
		child, child_source])
	assert child_build.exit_code == 0, child_build.output
	assert os.exists(child), child_build.output
	parent_args := [compiler, '-gc', 'none', '-nocache', '-b', 'amd64', '-o', parent, parent_source]
	parent_build := native_fixture.run('amd64', compiler, test_compiler, parent_args)
	assert parent_build.exit_code == 0, parent_build.output
	assert os.exists(parent), parent_build.output
	result := os.exec([parent])
	assert result.exit_code == 0, result.output
}
