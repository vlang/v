import os

fn test_vls_local_install_and_check() ! {
	$if windows {
		return
	}
	home := os.join_path(os.vtmp_dir(), 'vls local ${os.getpid()}')
	os.mkdir_all(home)!
	defer { os.rmdir_all(home) or {} }
	server := os.join_path(home, 'local server')
	os.write_file(server, '#!/bin/sh\necho vls version test\n')!
	os.chmod(server, 0o755)!
	tool := os.join_path(home, 'vls')
	build := os.exec([@VEXE, '-o', tool, os.join_path(@VEXEROOT, 'cmd', 'tools', 'vls.v')])
	assert build.exit_code == 0, build.output
	inst := os.exec(['env', 'HOME=' + home, tool, '--install', '-p', server])
	assert inst.exit_code == 0, inst.output
	check := os.exec(['env', 'HOME=' + home, tool, '--check'])
	assert check.exit_code == 0, check.output
	assert check.output.contains(os.join_path(home, '.vls', 'bin')), check.output
}
