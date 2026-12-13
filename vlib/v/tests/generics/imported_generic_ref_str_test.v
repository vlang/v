import os
import v.cmdexec
import generic_ref_str_mod

// The display type of an explicit generic call into another module keeps that module.
fn test_explicit_generic_call_returns_module_qualified_type() {
	a := generic_ref_str_mod.Matrix.new[f64](1)
	assert typeof(a).name == '&generic_ref_str_mod.Matrix[f64]'
	b := generic_ref_str_mod.Matrix.new_value[f64](2)
	assert typeof(b).name == 'generic_ref_str_mod.Matrix[f64]'
	c := generic_ref_str_mod.new_matrix[f64](3)
	assert typeof(c).name == '&generic_ref_str_mod.Matrix[f64]'
	assert '${a} ${b} ${c}' == '&custom 1 custom 2 &custom 3'
}

const generic_ref_str_body = 'a := generic_ref_str_mod.Matrix.new[f64](3)
println(a)
b := generic_ref_str_mod.Matrix.new_value[f64](4)
println(b)
c := generic_ref_str_mod.new_matrix[f64](5)
println(c)
'

const generic_ref_str_expected = '&custom 3\ncustom 4\n&custom 5'

// println selects the custom str() of the imported generic type in a script and in fn main,
// with and without the module cache. Without the cache, the automatic formatter it used
// instead called an unmarked f64__str and failed to link (issue #32302).
fn test_println_uses_imported_generic_custom_str_with_and_without_cache() ! {
	os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'imported_generic_ref_str_${os.getpid()}')
	module_dir := os.join_path(root, 'modules', 'generic_ref_str_mod')
	os.mkdir_all(module_dir)!
	defer { os.rmdir_all(root) or {} }
	os.cp(os.join_path(@DIR, 'generic_ref_str_mod', 'generic_ref_str_mod.v'), os.join_path(module_dir,
		'generic_ref_str_mod.v'))!
	// Select cache use explicitly; a parent test runner may pass -nocache in VFLAGS.
	environment := {
		'VFLAGS':   ''
		'VOSARGS':  ''
		'VMODULES': os.join_path(root, 'modules')
	}
	script := os.join_path(root, 'script.v')
	os.write_file(script, 'import generic_ref_str_mod\n\n${generic_ref_str_body}')!
	in_main := os.join_path(root, 'in_main.v')
	os.write_file(in_main, 'import generic_ref_str_mod\n\nfn main() {\n${generic_ref_str_body}}\n')!
	output := os.join_path(root, 'program')
	for source in [script, in_main] {
		for nocache in [true, false] {
			mut args := ['-gc', 'none', '-cc', 'cc']
			if nocache {
				args << '-nocache'
			}
			args << ['-o', output, source]
			build := cmdexec.run_in_merged_with_env(@VEXE, args, '', environment)
			assert build.exit_code == 0, '${source} nocache=${nocache}: ${build.output}'
			run := cmdexec.run_in_merged_with_env(output, [], '', environment)
			assert run.exit_code == 0, run.output
			assert run.output.trim_space() == generic_ref_str_expected, '${source} nocache=${nocache}: ${run.output}'
		}
	}
}
