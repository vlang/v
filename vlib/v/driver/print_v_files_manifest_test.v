module driver

import os

fn test_print_v_files_manifest_lists_each_input_cone() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_manifest_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'lib'))!
	defer {
		os.rmdir_all(root) or {}
	}
	lib := os.join_path(root, 'lib', 'lib.v')
	a := os.join_path(root, 'a_test.v')
	b := os.join_path(root, 'b_test.v')
	os.write_file(lib, 'module lib\n\npub fn value() int { return 1 }\n')!
	os.write_file(a, 'import lib\n\nfn test_a() { assert lib.value() == 1 }\n')!
	os.write_file(b, 'fn test_b() { assert true }\n')!
	manifest := os.join_path(root, 'manifest.txt')
	os.write_file(manifest, '${a}\n${b}\n')!
	res := os.exec([@VEXE, '-print-v-files-manifest', manifest])
	assert res.exit_code == 0, res.output
	lines := res.output.split_into_lines()
	assert lines.any(it == '${a}\t${a}'), res.output
	assert lines.any(it == '${b}\t${b}'), res.output
	assert lines.any(it == '${a}\t${lib}'), res.output
	assert !lines.any(it == '${b}\t${lib}'), res.output
	builtin := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'builtin.v')
	assert lines.any(it == '${a}\t${builtin}'), res.output
}

fn test_manifest_project_root_stops_at_vmod() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_root_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'sub', 'deep'))!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'v.mod'), "name: 'probe'\n")!
	assert manifest_project_root(os.join_path(root, 'sub', 'deep')) == os.real_path(root)
}
