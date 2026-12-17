import os
import v.cmdexec

fn test_install_reports_a_broken_project_v_mod_instead_of_panicking() {
	dir := os.join_path(os.vtmp_dir(), 'vpm_install_manifest_error_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	os.write_file(os.join_path(dir, 'v.mod'), "Module { name: 'x' dependencies: [broken }")!
	modules := os.join_path(dir, 'modules')

	res := cmdexec.run_in_merged_with_env(@VEXE, ['-no-prod-options', 'install'], dir, {
		'VMODULES':           modules
		'VTMP':               os.join_path(modules, 'vtmp')
		'VPM_LOCAL_INSTALLS': os.join_path(modules, 'local_installs')
		'VPM_DEBUG':          ''
		'VPM_NO_INCREMENT':   '1'
		'VPM_FAIL_ON_PROMPT': '1'
	})
	assert res.exit_code == 1, res.output
	assert !res.output.contains('V panic'), res.output
	// The parser detail is part of the always-visible message, not a verbose-only detail.
	assert res.output.contains('failed to read `./v.mod`: vmod: invalid separator'), res.output
}

fn test_install_without_a_project_reports_a_missing_module() {
	dir := os.join_path(os.vtmp_dir(), 'vpm_install_no_project_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	modules := os.join_path(dir, 'modules')
	res := cmdexec.run_in_merged_with_env(@VEXE, ['-no-prod-options', 'install'], dir, {
		'VMODULES':           modules
		'VTMP':               os.join_path(modules, 'vtmp')
		'VPM_LOCAL_INSTALLS': os.join_path(modules, 'local_installs')
		'VPM_DEBUG':          ''
		'VPM_NO_INCREMENT':   '1'
		'VPM_FAIL_ON_PROMPT': '1'
	})
	assert res.exit_code == 2, res.output
	assert res.output.contains('specify at least one module for installation.'), res.output
	assert !res.output.contains('failed to read'), res.output
}
