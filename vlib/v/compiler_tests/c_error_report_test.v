import io
import json2
import net
import net.http
import os
import time
import v.cmdexec
import v.tempname

struct ReceivedCErrorReport {
	kind      string
	v_version string
	c_error   string
	v_source  string
}

fn receive_c_error_report(mut listener net.TcpListener) !http.Request {
	mut conn := listener.accept()!
	defer { conn.close() or {} }
	conn.set_read_timeout(3 * time.second)
	mut reader := io.new_buffered_reader(reader: conn)
	request := http.parse_request(mut reader)!
	body := '{"id":"test-report"}'
	conn.write_string('HTTP/1.1 200 OK\r\nContent-Length: ${body.len}\r\nConnection: close\r\n\r\n${body}')!
	return request
}

fn test_linker_failure_reports_the_missing_symbol_without_paths() {
	// Build the tool that sends the reports first. That takes longer on a busy host than the time
	// that the compiler gives one report.
	sender := cmdexec.run_in_merged_with_env(@VEXE, ['bug-report-send', '--help'], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert sender.exit_code == 0, sender.output
	for cc_name in ['gcc', 'clang'] {
		cc := os.find_abs_path_of_executable(cc_name) or { continue }
		root := os.join_path(os.vtmp_dir(), 'v_private_linker_report_${tempname.unique_token()}')
		os.mkdir(root)!
		defer { os.rmdir_all(root) or {} }
		source := os.join_path(root, 'main.c.v')
		os.write_file(source, 'fn C.v_c_error_report_missing_symbol()
fn main() {
	unsafe { C.v_c_error_report_missing_symbol() }
}
')!
		mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
		defer { listener.close() or {} }
		listener.set_accept_timeout(110 * time.second)
		url := 'http://127.0.0.1:${listener.addr()!.port()!}/bug-report'
		receiver := spawn receive_c_error_report(mut listener)
		args := ['-cc', cc, '-o', os.join_path(root, 'program'), source]
		result, timed_out := cmdexec.run_merged_timed_with_env(@VEXE, args, 105_000, {
			'V_C_ERROR_BUG_REPORT_URL':      url
			'V_C_ERROR_BUG_REPORT_DISABLED': ''
			'NO_PROXY':                      '127.0.0.1'
			'no_proxy':                      '127.0.0.1'
		}, false)
		assert !timed_out, result.output
		assert result.exit_code == 1, result.output
		assert result.output.contains('Report id: test-report'), result.output
		request := receiver.wait()!
		report := json2.decode[ReceivedCErrorReport](request.data)!
		assert report.c_error.contains('v_c_error_report_missing_symbol'), report.c_error
		assert !report.c_error.contains('v_private_linker_report_'), report.c_error
		assert !report.c_error.contains('linker command failed'), report.c_error
		assert !report.c_error.contains('ld returned'), report.c_error
		assert report.v_source == ''
	}
}

fn write_reportable_c_error(source string) ! {
	header := os.join_path(os.dir(source), 'reportable.h').replace('\\', '/')
	os.write_file(header, '#error v_c_error_report_forced_failure\n')!
	os.write_file(source, '#include "${header}"\nfn main() {}\n')!
}

fn test_final_c_compilation_failure_sends_a_report() {
	cc := os.find_abs_path_of_executable('clang') or {
		os.find_abs_path_of_executable('gcc') or { return }
	}
	root := os.join_path(os.vtmp_dir(), 'v_c_error_report_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, '#include "v_c_error_report_test_missing_header.h"\nfn main() {}\n')!
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	listener.set_accept_timeout(215 * time.second)
	url := 'http://127.0.0.1:${listener.addr()!.port()!}/bug-report'
	receiver := spawn receive_c_error_report(mut listener)
	args := ['-nocache', '-cc', cc, '-o', os.join_path(root, 'program'), source]
	env := {
		'V_C_ERROR_BUG_REPORT_URL':      url
		'V_C_ERROR_BUG_REPORT_DISABLED': ''
		'NO_PROXY':                      '127.0.0.1'
		'no_proxy':                      '127.0.0.1'
	}
	// The receiver must still be waiting for the first report after the missing header.
	missing, missing_timed_out := cmdexec.run_merged_timed_with_env(@VEXE, args, 105_000, env, false)
	assert !missing_timed_out, missing.output
	assert missing.exit_code == 1, missing.output
	assert missing.output.contains('hint: C header `v_c_error_report_test_missing_header.h` was not found.'), missing.output
	assert !missing.output.contains('Report id:'), missing.output

	write_reportable_c_error(source)!
	result, timed_out := cmdexec.run_merged_timed_with_env(@VEXE, args, 105_000, env, false)
	assert !timed_out, result.output
	assert result.exit_code == 1, result.output
	assert result.output.contains('Report id: test-report'), result.output
	request := receiver.wait()!
	assert request.method == .post
	assert request.url == '/bug-report'
	report := json2.decode[ReceivedCErrorReport](request.data)!
	assert report.kind == 'v-c-compiler-error'
	assert report.v_version.starts_with('V ')
	assert report.c_error.contains('v_c_error_report_forced_failure'), report.c_error
	assert report.v_source == ''
}

fn test_test_runs_disable_reports_for_nested_c_compilation_failures() {
	cc := os.find_abs_path_of_executable('clang') or {
		os.find_abs_path_of_executable('gcc') or { return }
	}
	root := os.join_path(os.vtmp_dir(), 'v_c_error_report_nested_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	input_dir := os.join_path(root, 'input')
	os.mkdir(input_dir)!
	source := os.join_path(input_dir, 'main.c.v')
	write_reportable_c_error(source)!
	fixture := os.join_path(root, 'nested_test.v')
	os.write_file(fixture, 'import os

fn test_expected_c_failure() {
	assert os.getenv("V_C_ERROR_BUG_REPORT_DISABLED") == "1"
	result := os.exec([@VEXE, "-cc", os.getenv("V_C_ERROR_REPORT_TEST_CC"),
		"-o", os.getenv("V_C_ERROR_REPORT_TEST_OUTPUT"),
		os.getenv("V_C_ERROR_REPORT_TEST_SOURCE")])
	assert result.exit_code == 1, result.output
	assert result.output.contains("v_c_error_report_forced_failure"), result.output
	assert !result.output.contains("Report id:"), result.output
}
')!
	for args in [[fixture], ['test', fixture], ['test', '-timeout', '0', fixture],
		['-stats', 'test', fixture]] {
		result, timed_out := cmdexec.run_merged_timed_with_env(@VEXE, args, 105_000, {
			'V_C_ERROR_BUG_REPORT_DISABLED': ''
			'V_C_ERROR_BUG_REPORT_URL':      'http://127.0.0.1:1/bug-report'
			'V_C_ERROR_REPORT_TEST_CC':      cc
			'V_C_ERROR_REPORT_TEST_OUTPUT':  os.join_path(root, 'program')
			'V_C_ERROR_REPORT_TEST_SOURCE':  source
			'VTEST_ONLY':                    ''
			'VTEST_ONLY_FN':                 ''
		}, false)
		assert !timed_out, result.output
		assert result.exit_code == 0, '${args}\n${result.output}'
	}
}
