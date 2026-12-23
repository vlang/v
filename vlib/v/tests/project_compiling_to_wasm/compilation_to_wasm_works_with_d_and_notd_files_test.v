import os

const vexe = os.quoted_path(@VEXE)
const project_folder = os.dir(@FILE)
const output_path = os.join_path(os.vtmp_dir(), 'check_wasm_works_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir(output_path)!
	os.chdir(output_path)!
	dump(os.getwd())
}

fn testsuite_end() {
	os.system_args(['ls', '-la', '.'])
	os.chdir(os.home_dir()) or {}
	os.rmdir_all(output_path) or {}
}

fn test_normal() {
	if os.user_os() == 'windows' {
		return
	}
	defer { println('done ${@FN}') }
	dump(vexe)
	mut args := [@VEXE]
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			// The hosted file-selection check can use the shard's GC mode and libc.
			args << ['-gc', 'none', '-glibc']
		}
	}
	args << ['-o', 'normal.exe', project_folder]
	res := os.system_args(args)
	assert res == 0
	dump(res)
	assert os.exists('normal.exe')
	content := os.read_file('normal.exe')!
	assert content.contains('This is abc_notd_wasm32_emscripten.c.v')
}

fn test_emcc() {
	if os.user_os() == 'windows' {
		return
	}
	defer { println('done ${@FN}') }
	emcc := os.find_abs_path_of_executable('emcc') or {
		println('skipping ${@FN} since `emcc` is not found')
		return
	}
	dump(emcc)
	res :=
		os.system_args([@VEXE, '-os', 'wasm32_emscripten', '-o', 'wasm_check.html',
			'${project_folder}'])
	assert res == 0
	dump(res)
	assert os.exists('wasm_check.html')
	assert os.exists('wasm_check.js')
	assert os.exists('wasm_check.wasm')
	content := os.read_file('wasm_check.wasm')!
	assert content.contains('This is abc_d_wasm32_emscripten.c.v')
}
