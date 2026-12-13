import os

const vexe = os.getenv('VEXE')

fn test_vexe_is_set() {
	assert vexe != ''
}

fn pipe_to_v_run() ! {
	vtmp_folder := os.join_path(os.vtmp_dir(), 'run_v_code_tests_${os.getpid()}')
	os.mkdir(vtmp_folder)!
	defer {
		os.rmdir_all(vtmp_folder) or {}
	}
	tmp_v_file := os.join_path(os.real_path(vtmp_folder), 'generated_piped_program.v')
	// eprintln('>>> tmp_v_file: ${tmp_v_file}')
	os.write_file(tmp_v_file, 'println(1 + 3)\nprintln("hello")\n')!
	assert os.is_file(tmp_v_file)
	mut environment := os.environ()
	environment['VCOLORS'] = 'never'
	mut args := []string{}
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
			// Keep the inferred define order to share the module cache.
			args << ['-glibc', '-gc', 'none']
		}
	}
	args << ['run', '-']
	mut process := os.new_process(vexe)
	process.set_environment(environment)
	process.set_args(args)
	process.set_redirect_stdio_merged()
	process.set_stdin_path(tmp_v_file)
	process.run()
	output := process.stdout_slurp()
	process.wait()
	res := os.Result{ exit_code: process.code, output: output }
	process.close()
	// eprintln('>> cmd: ${cmd} | res: ${res}')
	assert res.exit_code == 0
	assert res.output.replace('\r', '').trim_space().split('\n') == ['4', 'hello']
	os.rm(tmp_v_file) or { panic(err) }
	assert !os.exists(tmp_v_file)
}

fn test_pipe_to_v_run() {
	pipe_to_v_run() or { panic(err) }
}
