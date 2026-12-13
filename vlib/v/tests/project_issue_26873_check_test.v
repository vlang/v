import os

const issue_26873_project = os.join_path(os.dir(@FILE), 'project_issue_26873')

fn test_project_with_top_level_tokens_and_private_c_redeclarations() {
	mut args := [@VEXE]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			args << '-glibc'
		}
	}
	args << ['-check', issue_26873_project]
	res := os.exec(args)
	assert res.exit_code == 0, res.output
}
