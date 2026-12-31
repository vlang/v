import os

fn test_missing_work_folder_names_the_requested_path() {
	path := os.join_path(os.vtmp_dir(), 'missing folder ${os.getpid()}')
	source := os.join_path(@VEXEROOT, 'cmd', 'tools', 'performance_compare.v')
	res := os.exec([@VEXE, 'run', source, '--workdir', path, 'HEAD'])
	assert res.exit_code == 2, res.output
	assert res.output.contains(path), res.output
}
