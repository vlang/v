module main

import os

fn test_windows_gl_loader_preserves_public_gl_function_names() {
	compiler := os.find_abs_path_of_executable('gcc') or {
		os.find_abs_path_of_executable('clang') or {
			eprintln('skipping GL loader namespace compilation: no GCC or Clang available')
			return
		}
	}
	root := os.join_path(os.vtmp_dir(), 'sokol_gl_loader_namespace_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	fixture := os.join_path(@VMODROOT, 'vlib', 'sokol', 'gfx', 'testdata',
		'gl_loader_namespace')
	output := os.join_path(root, 'probe' + $if windows { '.exe' } $else { '' })
	result := os.exec([compiler, '-std=c99', '-I', fixture, '-I', os.join_path(@VMODROOT,
		'thirdparty', 'sokol'), os.join_path(fixture, 'probe.c'), '-o', output])
	assert result.exit_code == 0, result.output
	run := os.exec([output])
	assert run.exit_code == 0, run.output
}
