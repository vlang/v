module main

import os

// exe_suffix is needed because os.exec spawns an absolute path as written, without adding .exe.
const exe_suffix = $if windows { '.exe' } $else { '' }

fn test_no_main_object_keeps_void_returns() {
	root := os.join_path(os.vtmp_dir(), 'no_main_returns_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main
import os
fn main() {
 if os.args.len > 0 { return }
 println("unreachable")
}
')!
	for flags in ['', '-no-parallel -nocache'] {
		object := os.join_path(root, 'main.o')
		result := os.exec([@VEXE, ...(os.split_args(flags) or { panic(err) }), '-gc', 'none', '-d',
			'no_main', '-o', '${object}', source])
		assert result.exit_code == 0, result.output
		assert os.exists(object)
	}
	mut compiler := [@VEXE]
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			// Keep the inferred define order to share the module cache.
			compiler << '-glibc'
		}
	}
	executable := os.join_path(root, 'program${exe_suffix}')
	result := os.exec([...compiler, '-gc', 'none', '-o', executable, source])
	assert result.exit_code == 0, result.output
	run := os.exec([executable])
	assert run.exit_code == 0, run.output
	assert run.output == ''
}
