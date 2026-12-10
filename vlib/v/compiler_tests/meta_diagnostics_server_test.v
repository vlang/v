import os
import time
import v.cmdexec
import v.tempname

fn meta_server_read_until(mut process os.Process, marker string) string {
	mut watch := time.new_stopwatch()
	mut output := ''
	for watch.elapsed() < 60 * time.second {
		output += process.stdout_read()
		if output.contains(marker) || !process.is_alive() {
			break
		}
		time.sleep(5 * time.millisecond)
	}
	return output
}

fn test_meta_requests_keep_diagnostics_server_queries_and_completion() ! {
	$if !linux && !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'meta_server_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	valid_source := 'fn value() int { return 42 }\nconst answer = $comptime(value())\nfn main() { println(answer) }\n'
	os.write_file(source, valid_source)!
	question := '${source}:3:hv^23'
	// This also warms the optional compiler outside the server protocol.
	expected, timed_out := cmdexec.run_merged_timed_with_env(@VEXE,
		['-no-memory-limit', '-w', '-check', '-nocolor', '-vls-mode', '-line-info', question, source], 180_000, {
			'VFLAGS':                ''
			'V_DIAGNOSTICS_SERVER':  ''
			'V_DIAGNOSTICS_PREPARE': ''
		}, false)
	assert !timed_out && expected.exit_code == 0, expected.output
	assert expected.output.contains('answer'), expected.output
	for prepare in ['', '1'] {
		os.write_file(source, valid_source)!
		mut process := os.new_process(@VEXE)
		process.set_args(['-no-memory-limit', '-w', '-check', '-nocolor', '-vls-mode', source])
		mut environment := os.environ()
		environment['VFLAGS'] = ''
		environment['VJOBS'] = '1'
		environment['V_DIAGNOSTICS_SERVER'] = '1'
		environment['V_DIAGNOSTICS_PREPARE'] = prepare
		process.set_environment(environment)
		process.use_pgroup = true
		process.set_redirect_stdio()
		process.run()
		defer {
			if process.is_alive() {
				process.signal_pgkill()
				process.wait()
			}
			process.close()
		}
		ready := meta_server_read_until(mut process, 'v-diagnostics-server: ready')
		assert ready.contains('v-diagnostics-server: ready'), ready
		process.stdin_write('query meta-query ${question}\n')
		answer := meta_server_read_until(mut process, 'v-diagnostics-server: end 0 meta-query')
		assert answer.contains('v-diagnostics-server: end 0 meta-query'), answer
		assert answer.contains(expected.output.trim_space()), answer
		os.write_file(source, 'fn value() int { panic("meta server failure") }\nconst answer = $comptime(value())\nfn main() { println(answer) }\n')!
		process.stdin_write('check meta-check\n')
		checked := meta_server_read_until(mut process, 'v-diagnostics-server: end 1 meta-check')
		assert checked.contains('v-diagnostics-server: end 1 meta-check'), checked
		assert checked.contains('compile-time evaluation failed: meta server failure'), checked
		process.stdin_write('quit\n')
		process.wait()
		assert process.code == 0
	}
}
