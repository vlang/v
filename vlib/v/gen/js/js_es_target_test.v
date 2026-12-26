module js

import os
import time
import v.cmdexec

// probe_source exercises every construct the ES target can downgrade:
// let/const declarations, for-of over arrays and maps, `**`, and the
// includes/startsWith/endsWith spellings.
const probe_source = 'fn add(a int, b int) int {
	return a + b
}

fn divide(a int, b int) int {
	return a / b
}

fn main() {
	xs := [3, 1, 2]
	for x in xs {
		println(x)
	}
	m := {
		"a": 1
		"b": 2
	}
	for k, v in m {
		println(k)
		println(v)
	}
	println(add(20, 22))
	println(2 ** 10)
	println("hello".contains("ell"))
	println("hello".starts_with("he"))
	println("hello".ends_with("lo"))
	println("a".ends_with("ba"))
	println("a".ends_with(""))
	println(divide(-7, 2))
	println(divide(7, 2))
	println(7.0 / 2.0)
	mut quotient := -7
	quotient /= 2
	println(quotient)
	println([1, 2].contains(2))
}
'

const probe_output = ['1', '1', '1024', '2', '2', '3', '42', 'a', 'b', 'true', 'true', 'true',
	'true', 'false', 'true', '-3', '3', '3.5', '-3']

// es_target_root makes a private scratch directory for one test.
fn es_target_root(name string) !string {
	root := os.join_path(os.vtmp_dir(), 'js_es_${name}_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	return root
}

// es_target_vexe is the compiler under test: the real driver, never the V1
// fallback binary a test run may report.
fn es_target_vexe() string {
	if os.base(@VEXE) in ['v1_fallback', 'v1_fallback.exe'] {
		return os.join_path(os.dir(@VEXE), 'v' + $if windows { '.exe' } $else { '' })
	}
	return @VEXE
}

// es_compile runs the JS backend over `program` with `extra` options and
// returns the process result. Ambient V flags are cleared so the target comes
// only from the explicit arguments.
fn es_compile(vexe string, program string, output string, extra []string) os.Result {
	keys := ['VFLAGS', 'VOSARGS', 'V_MACOS_V3_NO_FALLBACK', 'V_C_ERROR_BUG_REPORT_DISABLED']
	mut old_values := map[string]string{}
	for key in keys {
		if value := os.getenv_opt(key) {
			old_values[key] = value
		}
	}
	defer {
		for key in keys {
			if value := old_values[key] {
				os.setenv(key, value, true)
			} else {
				os.unsetenv(key)
			}
		}
	}
	os.unsetenv('VFLAGS')
	os.unsetenv('VOSARGS')
	os.setenv('V_MACOS_V3_NO_FALLBACK', '1', true)
	os.setenv('V_C_ERROR_BUG_REPORT_DISABLED', '1', true)
	cc := $if windows { 'gcc' } $else { 'cc' }
	mut args := ['-no-retry-compilation', '-nocache', '-cc', cc, '-b', 'js']
	args << extra
	args << ['-o', output, program]
	return cmdexec.run_with_timeout(vexe, args, 120_000)
}

// es_declares reports whether some line declares a binding with `keyword`,
// ignoring the word inside identifiers or comments.
fn es_declares(text string, keyword string) bool {
	for line in text.split_into_lines() {
		if line.trim_space().starts_with(keyword + ' ') {
			return true
		}
	}
	return false
}

fn test_es_target_controls_emitted_syntax() {
	root := es_target_root('syntax')!
	defer {
		os.rmdir_all(root) or {}
	}
	vexe := es_target_vexe()
	program := os.join_path(root, 'probe.v')
	os.write_file(program, probe_source)!

	es5_out := os.join_path(root, 'probe_es5.js')
	es5 := es_compile(vexe, program, es5_out, ['-es', '5'])
	assert es5.exit_code == 0, es5.output
	es5_text := os.read_file(es5_out)!
	assert es_declares(es5_text, 'var')
	assert !es_declares(es5_text, 'let')
	assert !es_declares(es5_text, 'const')
	assert !es5_text.contains('=>')
	assert !es5_text.contains('for (const')
	assert es5_text.contains('Math.pow(2, 10)')

	es2015_out := os.join_path(root, 'probe_es2015.js')
	es2015 := es_compile(vexe, program, es2015_out, ['-es', '2015'])
	assert es2015.exit_code == 0, es2015.output
	es2015_text := os.read_file(es2015_out)!
	assert es_declares(es2015_text, 'let')
	assert !es2015_text.contains('2 ** 10')
	assert es2015_text.contains('Math.pow(2, 10)')

	es2016_out := os.join_path(root, 'probe_es2016.js')
	es2016 := es_compile(vexe, program, es2016_out, ['-es', '2016'])
	assert es2016.exit_code == 0, es2016.output
	assert os.read_file(es2016_out)!.contains('2 ** 10')

	latest_out := os.join_path(root, 'probe_latest.js')
	latest := es_compile(vexe, program, latest_out, [])
	assert latest.exit_code == 0, latest.output
	latest_text := os.read_file(latest_out)!
	assert es_declares(latest_text, 'let')
	assert latest_text.contains('for (const')
	assert latest_text.contains('2 ** 10')

	bad := es_compile(vexe, program, os.join_path(root, 'bad.js'), ['-es', '1999'])
	assert bad.exit_code != 0
	assert bad.output.contains('invalid value')

	ignored := cmdexec.run_with_timeout(vexe, ['-es', '5', '-check', program], 60_000)
	assert ignored.exit_code == 0, ignored.output
}

fn test_es5_output_runs_under_node() {
	if _ := os.find_abs_path_of_executable('node') {
	} else {
		eprintln('skipping node execution: node is not available')
		return
	}
	root := es_target_root('run')!
	defer {
		os.rmdir_all(root) or {}
	}
	vexe := es_target_vexe()
	program := os.join_path(root, 'probe.v')
	os.write_file(program, probe_source)!
	for target in ['5', '2015', 'latest'] {
		out := os.join_path(root, 'probe_${target}.js')
		compiled := es_compile(vexe, program, out, if target == 'latest' {
			[]string{}
		} else {
			['-es', target]
		})
		assert compiled.exit_code == 0, compiled.output
		run := cmdexec.run_with_timeout('node', [out], 60_000)
		assert run.exit_code == 0, run.output
		mut lines := run.output.trim_space().split_into_lines()
		lines.sort()
		mut expected := probe_output.clone()
		expected.sort()
		assert lines == expected, '${target}: ${run.output}'
	}
}
