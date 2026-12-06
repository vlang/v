import os

// These regressions exercise type checking of generic interfaces from other modules.
fn test_generic_interface_aliases_resolve_in_the_declaring_file() {
	project := os.join_path(@DIR, 'generic_interface_alias_cross_file_project')
	mut args := [@VEXE]
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			args << '-glibc'
		}
	}
	args << ['-check', project]
	res := os.exec(args)
	assert res.exit_code == 0, res.output
}
