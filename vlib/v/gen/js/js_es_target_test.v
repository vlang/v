module main

import os
import v.cmdexec
import v.tempname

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

const es_target_dir = os.join_path(os.vtmp_dir(), 'js_es_${tempname.unique_token()}')
const es_target_program = os.join_path(es_target_dir, 'probe.v')

fn testsuite_begin() {
	os.mkdir_all(es_target_dir) or { panic(err) }
	os.write_file(es_target_program, probe_source) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(es_target_dir) or {}
}

// es_target_vexe is the compiler under test: the real driver, never the V1
// fallback binary a test run may report.
fn es_target_vexe() string {
	if os.base(@VEXE) in ['v1_fallback', 'v1_fallback.exe'] {
		return os.join_path(os.dir(@VEXE), 'v' + $if windows { '.exe' } $else { '' })
	}
	return @VEXE
}

// es_compile runs the JS backend over the probe with `extra` options and
// returns the process result. Ambient V flags are cleared so the target comes
// only from the explicit arguments.
fn es_compile(output string, extra []string) os.Result {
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
	args << ['-o', output, es_target_program]
	return cmdexec.run_with_timeout(es_target_vexe(), args, 120_000)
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

// Compile each target once, even when the syntax and Node tests run in reverse order.
fn es_target_output(target string) string {
	out := os.join_path(es_target_dir, 'probe_${target}.js')
	if os.is_file(out) {
		return out
	}
	flags := if target == 'latest' { []string{} } else { ['-es', target] }
	compiled := es_compile(out, flags)
	assert compiled.exit_code == 0, compiled.output
	assert os.is_file(out), compiled.output
	return out
}

fn test_es_target_controls_emitted_syntax() {
	es5_text := os.read_file(es_target_output('5'))!
	assert es_declares(es5_text, 'var')
	assert !es_declares(es5_text, 'let')
	assert !es_declares(es5_text, 'const')
	assert !es5_text.contains('=>')
	assert !es5_text.contains('for (const')
	assert es5_text.contains('Math.pow(2, 10)')

	es2015_text := os.read_file(es_target_output('2015'))!
	assert es_declares(es2015_text, 'let')
	assert !es2015_text.contains('2 ** 10')
	assert es2015_text.contains('Math.pow(2, 10)')

	assert os.read_file(es_target_output('2016'))!.contains('2 ** 10')

	latest_text := os.read_file(es_target_output('latest'))!
	assert es_declares(latest_text, 'let')
	assert latest_text.contains('for (const')
	assert latest_text.contains('2 ** 10')

	bad := es_compile(os.join_path(es_target_dir, 'bad.js'), ['-es', '1999'])
	assert bad.exit_code != 0
	assert bad.output.contains('invalid value')

	ignored := cmdexec.run_with_timeout(es_target_vexe(), ['-es', '5', '-check', es_target_program], 60_000)
	assert ignored.exit_code == 0, ignored.output
}

fn test_es5_output_runs_under_node() {
	if _ := os.find_abs_path_of_executable('node') {
	} else {
		eprintln('skipping node execution: node is not available')
		return
	}
	for target in ['5', '2015', 'latest'] {
		out := es_target_output(target)
		run := cmdexec.run_with_timeout('node', [out], 60_000)
		assert run.exit_code == 0, run.output
		mut lines := run.output.trim_space().split_into_lines()
		lines.sort()
		mut expected := probe_output.clone()
		expected.sort()
		assert lines == expected, '${target}: ${run.output}'
	}
}
