module main

import os

fn test_string_index_without_bounds_checking() {
	root := os.join_path(os.vtmp_dir(), 'unchecked_string_index_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { s := "abc"; i := 3; assert s[i] == 0 }')!
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	cc := $if windows { 'gcc' } $else { 'clang' }
	mut compiler := [@VEXE, '-cc', cc, '-gc', 'none', '-no-retry-compilation']
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			compiler << '-glibc'
		}
	}
	result := os.exec([...compiler, '-no-bounds-checking', 'run', source])
	assert result.exit_code == 0, result.output
}
