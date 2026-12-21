import os

// Keep the empty directory warning in v-workflow/references/FLAGS.md accurate.
fn test_empty_directory_check() {
	dir := os.join_path(os.vtmp_dir(), 'skill_empty_directory_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	flags := ['-check', '-W', '-prod']
	mut checks := []thread os.Result{}
	for flag in flags {
		mut args := [@VEXE, '-nocache', '-nocolor', '-check']
		if flag != '-check' {
			args << flag
		}
		args << dir
		checks << spawn os.exec(args)
	}
	for i, result in checks.wait() {
		flag := flags[i]
		severity := if flag == '-check' { 'warning' } else { 'error' }
		assert result.exit_code == int(flag != '-check'), result.output
		assert result.output.contains('${severity}: no V source files were found in directory'), result.output
		assert !result.output.contains('will be built'), result.output
	}
}
