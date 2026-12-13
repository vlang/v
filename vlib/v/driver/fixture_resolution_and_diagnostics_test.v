module driver

import os

fn test_diagnostic_module_directory_uses_the_same_fixture_mode_as_vv_files() {
	root := os.join_path(os.vtmp_dir(), 'diagnostic_fixture_input_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	module_dir := os.join_path(root, 'vlib', 'v', 'checker', 'tests', 'modules', 'sample')
	os.mkdir_all(module_dir)!
	os.write_file(os.join_path(module_dir, 'main.v'), 'fn main() {}')!
	assert !input_is_legacy_diagnostic_fixture(module_dir)
	os.write_file(module_dir + '.out', 'expected diagnostic')!
	assert input_is_legacy_diagnostic_fixture(module_dir)
	assert input_is_legacy_diagnostic_fixture(module_dir + os.path_separator)
	previous_dir := os.getwd()
	os.chdir(module_dir)!
	defer { os.chdir(previous_dir) or {} }
	assert input_is_legacy_diagnostic_fixture('.')
	assert input_is_legacy_diagnostic_fixture('.' + os.path_separator)
	os.chdir(previous_dir)!

	vv_path := os.join_path(root, 'vlib', 'v', 'checker', 'tests', 'sample.vv')
	os.write_file(vv_path, 'fn main() {}')!
	os.write_file(vv_path.all_before_last('.vv') + '.out', 'expected diagnostic')!
	assert input_is_legacy_diagnostic_fixture(vv_path)

	project_dir := os.join_path(root, 'application')
	os.mkdir_all(project_dir)!
	os.write_file(os.join_path(project_dir, 'main.v'), 'fn main() {}')!
	os.write_file(project_dir + '.out', 'application output')!
	assert !input_is_legacy_diagnostic_fixture(project_dir)
}

fn test_building_v_detection_requires_compiler_entry_paths() {
	assert input_implies_building_v(os.join_path(@VEXEROOT, 'cmd', 'v'))
	assert input_implies_building_v(os.join_path(@VEXEROOT, 'cmd', 'v', 'v.v'))
	assert input_implies_building_v(os.join_path(@VEXEROOT, 'vlib', 'v'))
	assert input_implies_building_v(os.join_path(@VEXEROOT, 'vlib', 'v', 'v.v'))
	assert !input_implies_building_v('v.v')
	assert !input_implies_building_v(os.join_path(os.vtmp_dir(), 'ordinary_program', 'v.v'))
}

// test_nearest_vroot_for_path_does_not_fall_back_to_cwd pins the regression from
// https://github.com/vlang/v/issues/28583: the parent walk must stop at a
// filesystem root instead of continuing through the relative `.` that `os.dir`
// returns for a path without a separator (`os.dir('S:') == '.'` on Windows).
// A walk that continued from `.` probed `./vlib/builtin`, which matches exactly
// when V is run from the V root, so every input outside a V checkout resolved
// `vroot` to `.` and every derived tcc/include path became relative.
fn test_nearest_vroot_for_path_does_not_fall_back_to_cwd() {
	outside := os.join_path(os.vtmp_dir(), 'v_vroot_outside_${os.getpid()}', 'a', 'b')
	os.mkdir_all(outside) or { panic(err) }
	defer {
		os.rmdir_all(os.dir(os.dir(outside))) or {}
	}
	cwd := os.getwd()
	os.chdir(@VMODROOT) or { panic(err) }
	defer {
		os.chdir(cwd) or {}
	}
	input := os.join_path(outside, 'hello.v')
	if root := nearest_vroot_for_path(input) {
		assert root != '.'
		assert os.is_abs_path(root)
		assert is_valid_vroot(root)
	}
}

// test_nearest_vroot_for_path_finds_the_enclosing_checkout keeps the ordinary
// case working: an input inside a V checkout resolves to that checkout.
fn test_nearest_vroot_for_path_finds_the_enclosing_checkout() {
	vroot := @VMODROOT
	input := os.join_path(vroot, 'vlib', 'v', 'driver', 'driver.v')
	root := nearest_vroot_for_path(input) or { panic('vroot not detected for ${input}') }
	assert os.real_path(root) == os.real_path(vroot)
}

// A build that restarts itself after its checker printed warnings, for example to
// leave the module cache, must tell the new process, or the warnings appear twice.
fn test_restart_forwards_printed_checker_notices_once() {
	assert v3_internal_checker_notices_printed_flag !in v3_restart_diagnostics_flags([])
	v3_checker_notices_printed(true)
	assert v3_restart_diagnostics_flags([]) == [v3_internal_checker_notices_printed_flag]
	assert v3_restart_diagnostics_flags(['-nocache', v3_internal_checker_notices_printed_flag]) == []string{}
	v3_parser_diagnostics_printed(true)
	assert v3_restart_diagnostics_flags(['file.v']) == [
		v3_internal_parser_diagnostics_printed_flag,
		v3_internal_checker_notices_printed_flag,
	]
}
