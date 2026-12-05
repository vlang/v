import os

const issue_27078_project = os.join_path(os.dir(@FILE), 'project_issue_27078')

fn test_fixed_array_with_int_cast_enum_const_in_separate_file_runs() {
	gc_flags := if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
		['-gc', 'none']
	} else {
		[]string{}
	}
	res := os.exec([@VEXE, ...gc_flags, 'run', issue_27078_project])
	assert res.exit_code == 0, res.output
}
