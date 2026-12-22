import os
import v.cmdexec

const test_root = os.join_path(os.vtmp_dir(), 'vpm_install_manifest_${os.getpid()}')

fn testsuite_end() {
	os.rmdir_all(test_root) or {}
}

fn run_install(dir string) os.Result {
	// VMODULES is part of the VPM tool cache key. Both failures occur before installation.
	modules := os.join_path(test_root, 'modules')
	return cmdexec.run_in_merged_with_env(@VEXE, ['-no-prod-options', 'install'], dir, {
		'VMODULES':           modules
		'VTMP':               os.join_path(modules, 'vtmp')
		'VPM_LOCAL_INSTALLS': os.join_path(modules, 'local_installs')
		'VPM_DEBUG':          ''
		'VPM_NO_INCREMENT':   '1'
		'VPM_FAIL_ON_PROMPT': '1'
	})
}

fn test_install_reports_a_broken_project_v_mod_instead_of_panicking() {
	dir := os.join_path(test_root, 'broken')
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, 'v.mod'), "Module { name: 'x' dependencies: [broken }")!
	res := run_install(dir)
	assert res.exit_code == 1, res.output
	assert !res.output.contains('V panic'), res.output
	// The parser detail is part of the always-visible message, not a verbose-only detail.
	assert res.output.contains('failed to read `./v.mod`: vmod: invalid separator'), res.output
}

fn test_install_without_a_project_reports_a_missing_module() {
	dir := os.join_path(test_root, 'empty')
	os.mkdir_all(dir)!
	res := run_install(dir)
	assert res.exit_code == 2, res.output
	assert res.output.contains('specify at least one module for installation.'), res.output
	assert !res.output.contains('failed to read'), res.output
}
