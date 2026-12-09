import os

fn test_missing_c_header_prints_a_dependency_hint() {
	dir := os.join_path(os.vtmp_dir(), 'missing_c_header_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'missing.c.v')
	os.write_file(source, '#include <v_missing_dependency_for_test.h>\nfn main() {}\n')!
	mut process := os.new_process(@VEXE)
	process.set_args(['-nocache', '-nocolor', '-o', os.join_path(dir, 'missing'), source])
	mut environment := os.environ()
	environment['V_C_ERROR_BUG_REPORT_DISABLED'] = '1'
	environment['VOSARGS'] = ''
	process.set_environment(environment)
	process.set_redirect_stdio()
	process.run()
	process.wait()
	output := process.stdout_slurp() + process.stderr_slurp()
	code := process.code
	process.close()
	assert code != 0, output
	assert output.contains('hint: C header `v_missing_dependency_for_test.h` was not found.'), output
}
