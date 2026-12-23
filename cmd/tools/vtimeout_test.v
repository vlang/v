// vtest retry: 3
import os
import time

const qvexe = os.quoted_path(@VEXE)

fn testsuite_begin() {
	// Use the same timeout build as the doctor fetch test.
	flags := os.getenv('VFLAGS')
	if '-no-prod-options' !in flags.fields() {
		os.setenv('VFLAGS', (flags + ' -no-prod-options').trim_space(), true)
	}
}

fn depend_on_command(cmd string) ? {
	path := os.find_abs_path_of_executable(cmd) or {
		println('skip: ${cmd} not found')
		return none
	}
	res := os.exec([path, '--version'])
	if res.exit_code != 0 {
		println('skip: ${cmd} does not support --version')
		return none
	}
	if !res.output.contains('GNU coreutils') {
		println('skip: ${cmd} is not from coreutils')
		return none
	}
}

fn execute(cmd string) os.Result {
	sw := time.new_stopwatch()
	res := os.exec(os.split_args(cmd) or { panic(err) })
	dt := sw.elapsed().milliseconds()
	eprintln('>> command: `${cmd:-60s}`, took: ${dt:5} ms, exit_code: ${res.exit_code:3}, output.len: ${res.output.len}')
	return res
}

fn test_normal_exit_without_timeout_echo() {
	depend_on_command('echo') or { return }
	ee := execute('${qvexe} timeout 0.5 echo')
	assert ee.exit_code == 0, ee.output
	res := execute('${qvexe} timeout 0.5 echo z123')
	assert res.exit_code == 0, res.output
	assert res.output.contains('z123')
}

fn test_normal_exit_without_timeout_sleep() {
	depend_on_command('sleep') or { return }
	res := execute('${qvexe} timeout 0.5 sleep 0.1')
	assert res.exit_code == 0, res.output
	assert res.output == ''
}

fn test_exit_with_timeout() {
	depend_on_command('sleep') or { return }
	res := execute('${qvexe} timeout 0.5 sleep 3')
	assert res.exit_code == 124, res.output
}
