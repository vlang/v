import os

const issue_27078_project = os.join_path(os.dir(@FILE), 'project_issue_27078')

fn test_fixed_array_with_int_cast_enum_const_in_separate_file_runs() {
	job := os.getenv('GITHUB_JOB')
	msan := job == 'sanitize-memory-clang'
	mut probe_flags := if msan { ['-gc', 'none'] } else { []string{} }
	$if linux {
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if msan {
			probe_flags << ['-d', 'glibc']
		} else if asan_glibc {
			// Match host inference's define order so the builds share the module cache.
			probe_flags << '-glibc'
		}
	}
	res := os.exec([@VEXE, ...probe_flags, 'run', issue_27078_project])
	assert res.exit_code == 0, res.output
}
