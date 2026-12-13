module main

import os
import v.cmdexec

fn test_fixed_array_mutable_value_copies_are_independent_without_alias_notices() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fixed_array_copy_notice_codegen_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), 'module main
type Samples = [4]u16
fn from_parameter(inverse [4]u16) {
	mut expected := inverse
	expected[0] = 9
	assert expected[0] == 9
	assert inverse[0] == 1
}
fn branches(flag bool, initial [4]u16) {
	mut first := if flag { initial } else { initial }
	mut second := match flag { true { initial } else { initial } }
	first[0] = 10
	second[0] = 11
	assert first[0] == 10
	assert second[0] == 11
	assert initial[0] == 1
}
fn main() {
	initial := [u16(1), 2, 3, 4]!
	mut actual := initial
	actual[0] = 12
	assert initial[0] == 1
	assert actual[0] == 12
	aliased := Samples(initial)
	mut alias_copy := aliased
	alias_copy[0] = 13
	assert aliased[0] == 1
	assert alias_copy[0] == 13
	nested := [2][2]u16{}
	mut nested_copy := nested
	nested_copy[0][0] = 14
	assert nested[0][0] == 0
	assert nested_copy[0][0] == 14
	from_parameter(initial)
	branches(true, initial)
	branches(false, initial)
	println("OK")
}
') or { panic(err) }
	for backend in ['c', 'fastc'] {
		program := os.join_path(root, 'program_${backend}')
		compile := cmdexec.run(@VEXE, ['-b', backend, '-gc', 'none', '-nocache', '-o', program,
			root])
		assert compile.exit_code == 0, '${backend}: ${compile.output}'
		assert !compile.output.contains('left-side of assignment expects a mutable reference'), '${backend}: ${compile.output}'
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, '${backend}: ${run.output}'
		assert run.output.trim_space() == 'OK', '${backend}: ${run.output}'
	}
}
