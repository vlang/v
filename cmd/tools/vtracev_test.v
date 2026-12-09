import os

fn test_tracev_reports_retirement_without_building_a_compiler() {
	root := os.join_path(os.vtmp_dir(), 'vtracev_test_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	mut tool := os.join_path(root, 'vtracev')
	$if windows {
		tool += '.exe'
	}
	built := os.exec([@VEXE, '-o', tool, os.join_path(@VEXEROOT, 'cmd', 'tools', 'vtracev.v')])
	assert built.exit_code == 0, built.output

	old_vexe := os.getenv_opt('VEXE')
	defer {
		if value := old_vexe {
			os.setenv('VEXE', value, true)
		} else {
			os.unsetenv('VEXE')
		}
	}
	// An absent compiler keeps the previous implementation from starting a self-build.
	os.setenv('VEXE', os.join_path(root, 'absent-compiler'), true)
	result := os.exec([tool, 'tracev'])
	assert result.exit_code == 1, result.output
	assert result.output.contains('`v tracev` is retired'), result.output
	for flag in ['-v', '-show-timings', '-show-instructions'] {
		assert result.output.contains('v ${flag} file.v'), result.output
	}
}
