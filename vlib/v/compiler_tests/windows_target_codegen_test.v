import os

fn test_msvc_rejects_non_windows_targets_before_c_compilation() {
	root := os.join_path(os.vtmp_dir(), 'msvc_target_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'hello.v')
	os.write_file(source, 'fn main() {}')!
	for target in ['linux', 'macos', 'freebsd'] {
		for compiler in ['msvc', 'cl', 'cl.exe'] {
			result := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-os', target, '-cc',
				compiler, '-o', os.join_path(root, 'hello.c'), source])
			assert result.exit_code != 0
			assert result.output.contains('MSVC requires a Windows target; cannot compile target `${target}`'), result.output
			assert !result.output.contains('Cannot open include file'), result.output
		}
	}
}

fn test_windows_executable_suffix_does_not_rename_generated_c() {
	root := os.join_path(os.vtmp_dir(), 'windows_c_output_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'hello.v')
	os.write_file(source, 'fn main() { println("hello") }')!
	for backend in ['c'] {
		output := os.join_path(root, 'hello_${backend}')
		result := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-os', 'windows',
			'-b', backend, '-cc', $if windows { 'cc' } $else { '/usr/bin/false' }, '-o', output,
			source])
		$if windows {
			assert result.exit_code == 0, result.output
			assert os.is_file(output + '.exe')
		} $else {
			// C is retained before a deliberately failing compiler, without a Windows SDK.
			assert result.exit_code != 0
		}
		assert os.is_file(output + '.c')
		assert !os.exists(output + '.exe.c')
	}
}
