import os
import v.cmdexec

// The address of a map entry must stay valid for the rest of the function, also when
// the key is missing. The fixture is built with `-prod`, because an unoptimized build can
// still read the right value from storage whose block has ended.
// autofree_map_lookup_default_test.v builds the same fixture with `-autofree`.
fn test_address_of_map_entry_outlives_the_lookup() {
	check_fixture('map_missing_key_address')!
}

// Top-level statements are the program's main function: the same rule holds there.
fn test_address_of_map_entry_outlives_the_lookup_in_top_level_statements() {
	check_fixture('map_missing_key_address_script')!
}

fn check_fixture(name string) ! {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/${name}.vv'), source)!
	program := os.join_path(root, $if windows { 'program.exe' } $else { 'program' })
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-no-retry-compilation', '-no-memory-limit',
		'-prod', '-o', program, source], '', {
		'VFLAGS': ''
	})
	assert build.exit_code == 0, build.output
	out := os.exec([program])
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == 'ok', out.output
}
