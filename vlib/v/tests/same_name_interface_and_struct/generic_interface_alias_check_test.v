import os

// These regressions exercise type checking of generic interfaces from other modules.
fn test_generic_interface_aliases_resolve_in_the_declaring_file() {
	project := os.join_path(@DIR, 'generic_interface_alias_cross_file_project')
	mut args := [@VEXE]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			args << '-glibc'
		}
	}
	args << ['-no-builtin', '-check', project]
	res := os.exec(args)
	assert res.exit_code == 0, res.output
}
