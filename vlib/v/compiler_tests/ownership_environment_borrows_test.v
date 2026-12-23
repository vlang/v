import os

fn test_ownership_environment_helpers_preserve_arguments() {
	root := os.join_path(os.vtmp_dir(), 'ownership_environment_borrows_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import os

fn main() {
	key := "V_OWNERSHIP_ENV_TEST".to_owned()
	value := "enabled".to_owned()
	assert os.setenv(key, value, true) == 0
	assert key == "V_OWNERSHIP_ENV_TEST"
	assert value == "enabled"
	assert os.getenv_opt(key)? == value
	assert os.getenv(key) == value
	assert os.unsetenv(key) == 0
	assert os.getenv_opt(key) == none
	assert key == "V_OWNERSHIP_ENV_TEST"
}
')!
	modes := [['-no-parallel'], []string{}]
	mut jobs := []thread os.Result{}
	for i, mode in modes {
		output := os.join_path(root, 'program_${i}')
		jobs << spawn os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', ...mode, '-o', output,
			'run', source])
	}
	results := jobs.wait()
	for i, out in results {
		assert out.exit_code == 0, '${modes[i]}: ${out.output}'
	}
}
