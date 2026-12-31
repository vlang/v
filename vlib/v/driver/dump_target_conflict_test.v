import os

fn test_dump_target_rejects_conflicting_platform_flags() ! {
	root := os.join_path(os.vtmp_dir(), 'dump_target_conflict_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'linux.target.json')
	os.write_file(path, '{"schema":1,"name":"linux","os":"linux","arch":"amd64"}')!
	for args in [['-os', 'windows'], ['-arch', 'arm64']] {
		res := os.exec([@VEXE, '-target', path, '-dump-target', ...args])
		assert res.exit_code != 0, res.output
		assert res.output.contains('conflicts with'), res.output
	}
	ok := os.exec([@VEXE, '-os', 'linux', '-target', path, '-arch', 'amd64', '-dump-target'])
	assert ok.exit_code == 0, ok.output
}

fn test_manifest_arch_is_not_replaced_by_windows_cross_default() ! {
	root := os.join_path(os.vtmp_dir(), 'target_manifest_arch_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'windows.target.json')
	os.write_file(path, '{"schema":1,"name":"windows","os":"windows","arch":"arm64"}')!
	program := os.join_path(root, 'hello.v')
	os.write_file(program, 'fn main() {}')!
	res := os.exec([@VEXE, '-target', path, '-b', 'amd64', '-check', program])
	assert res.exit_code != 0, res.output
	assert res.output.contains('the amd64 backend currently supports only'), res.output
}
