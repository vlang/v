module optimize

import os

fn pgo_write_report(content string) !string {
	path := os.join_path(os.vtmp_dir(), 'pgo_report_${os.getpid()}.txt')
	os.write_file(path, content)!
	return path
}

fn test_parse_pgo_report() {
	path := pgo_write_report('        400  1.000ms  0.500ms      2500ns main__hot\n' +
		'         50  0.100ms  0.090ms      1000ns main__cold\n' +
		'\n' +
		'# comment\n')!
	defer { os.rm(path) or {} }
	data := parse_pgo_report(path)!
	assert data.calls['main__hot'] == 400
	assert data.calls['main__cold'] == 50
	assert data.max_calls == 400
	assert data.self_ns['main__hot'] > 499_000.0 && data.self_ns['main__hot'] < 501_000.0
	assert pgo_is_hot(&data, 'main__hot')
	assert !pgo_is_hot(&data, 'main__cold')
	assert !pgo_is_hot(&data, 'main__missing')
}

fn test_parse_pgo_report_missing_file_errors() {
	_ := parse_pgo_report(os.join_path(os.vtmp_dir(), 'no_such_pgo_${os.getpid()}.txt')) or { return }
	assert false, 'missing profile file must error'
}

fn test_parse_pgo_report_ignores_malformed_rows() {
	path := pgo_write_report('garbage\n' +
		' 42 1.0ms 0.1ms 23ns main__ok\n' +
		'not-a-number 1.0ms 0.1ms 23ns main__bad\n')!
	defer { os.rm(path) or {} }
	data := parse_pgo_report(path)!
	assert data.calls.len == 1
	assert data.calls['main__ok'] == 42
}
