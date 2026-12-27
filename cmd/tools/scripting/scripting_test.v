module scripting

import os

fn test_array_execution_helpers() {
	result := exec_args([@VEXE, 'version'])!
	assert result.exit_code == 0, result.output
	assert result.output.contains('V ')
	assert run_args([@VEXE, 'version']).starts_with('V ')
	assert frun_args([@VEXE, 'version'])!.starts_with('V ')
	assert exit_0_status_args([@VEXE, 'version'])
	assert !exit_0_status_args([]string{})
	assert run_args([]string{}) == ''
	exec_args([]string{}) or {
		assert err.msg() == 'exec requires at least one argument'
		return
	}
	assert false
}

fn test_rmrf_removes_dangling_symlink() ! {
	$if windows {
		// Creating symbolic links can require elevated privileges.
		return
	}
	root := os.join_path(os.temp_dir(), 'v_scripting_rmrf_${os.getpid()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	link := os.join_path(root, 'broken')
	os.symlink(os.join_path(root, 'missing'), link)!
	assert os.is_link(link)
	rmrf(link)
	assert !os.is_link(link)
	rmrf(link)
}
