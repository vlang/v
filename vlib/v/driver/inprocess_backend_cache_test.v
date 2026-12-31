// The cached in-process backend compiler must be rebuilt when the backend
// sources change.
//
// This test builds two on-demand compilers. With serial C compilation
// (`VJOBS=1`) raise the per-test limit, e.g. `VTEST_TIMEOUT=1200`.
module driver

import os
import v.cmdexec

fn inprocess_backend_cache_copy_dir(from string, to string) ! {
	os.mkdir_all(to)!
	for entry in os.ls(from)! {
		source := os.join_path(from, entry)
		target := os.join_path(to, entry)
		if os.is_dir(source) {
			inprocess_backend_cache_copy_dir(source, target)!
		} else {
			os.cp(source, target)!
		}
	}
}

fn inprocess_backend_cache_build(backend_dir string, output string, source string) os.Result {
	return cmdexec.run(@VEXE, ['-backend-source', backend_dir, '-b', 'demo', '-o', output, source])
}

fn test_changed_backend_source_rebuilds_the_cached_compiler() {
	$if inprocess_backend ? {
		return
	}
	if !os.is_dir(os.join_path(@VEXEROOT, 'cmd', 'v')) {
		eprintln('skipping: the V source tree is not available')
		return
	}
	root := inprocess_backend_test_root('inprocess_backend_cache')!
	defer {
		os.rmdir_all(root) or {}
	}
	hello := inprocess_backend_hello_file(root)!

	// Build the helper for the sources as they are.
	backend_dir := os.join_path(root, 'backend')
	inprocess_backend_cache_copy_dir(inprocess_backend_demo_dir(), backend_dir)!
	first_output := os.join_path(root, 'first${inprocess_backend_exe_suffix()}')
	first_build := inprocess_backend_cache_build(backend_dir, first_output, hello)
	assert first_build.exit_code == 0, first_build.output
	first := os.exec([first_output])
	assert first.exit_code == 0, first.output
	assert first.output.trim_space() == 'hello from the in-process demo backend', first.output

	// Change what the backend prints, keeping the file size the same. The cached
	// compiler was built from the old sources, so reusing it would print the old
	// message.
	source_path := os.join_path(backend_dir, 'demo_backend.v')
	source := os.read_file(source_path)!
	os.write_file(source_path, source.replace('hello from the in-process demo backend',
		'hello from the in-process DEMO backend'))!
	second_output := os.join_path(root, 'second${inprocess_backend_exe_suffix()}')
	second_build := inprocess_backend_cache_build(backend_dir, second_output, hello)
	assert second_build.exit_code == 0, second_build.output
	second := os.exec([second_output])
	assert second.exit_code == 0, second.output
	assert second.output.trim_space() == 'hello from the in-process DEMO backend', second.output
}
