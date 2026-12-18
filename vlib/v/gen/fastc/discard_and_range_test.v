module fastc

import os
import v.cmdexec
import v.pref

fn test_fastc_repeated_discard_declarations_preserve_side_effects() {
	prefs := pref.new_preferences()
	c_source := generate('module main
fn step(mut count int) int { count++; return count }
fn main() {
	mut count := 0
	_ := step(mut count)
	_ := step(mut count)
	_ := step(mut count)
	println(count)
}
', 'discard_declarations.v', prefs) or { panic(err) }
	assert !c_source.contains(' _ ='), c_source
	root := os.join_path(os.vtmp_dir(), 'fastc_discard_declarations_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	c_file := os.join_path(root, 'program.c')
	program := os.join_path(root, 'program')
	os.write_file(c_file, c_source) or { panic(err) }
	tcc := os.join_path(prefs.vroot, 'thirdparty', 'tcc', 'tcc.exe')
	compiled := cmdexec.run(tcc, ['-std=gnu11', '-o', program, c_file])
	assert compiled.exit_code == 0, compiled.output
	executed := cmdexec.run(program, [])
	assert executed.exit_code == 0, executed.output
	assert executed.output == '3\n'
}

const nested_range_source = $embed_file('testdata/nested_range_membership.vv').to_string()

fn test_fastc_nested_range_membership_generated_c() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	c_source := generate(nested_range_source, 'nested_range_membership.v', prefs) or {
		panic(err)
	}
	assert !c_source.contains('!in'), c_source
}
