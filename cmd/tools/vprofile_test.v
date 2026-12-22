import os

const root = os.join_path(os.vtmp_dir(), 'v profile ${os.getpid()}')
const tool = os.join_path(root, 'vprofile' + $if windows { '.exe' } $else { '' })
const report = os.join_path(root, 'input report.txt')

fn testsuite_begin() {
	os.mkdir_all(root)!
	build := os.exec([@VEXE, '-o', tool, os.join_path(@VEXEROOT, 'cmd', 'tools', 'vprofile.v')])
	assert build.exit_code == 0, build.output
	os.write_file(report, ' 10  100.000ms  10.000ms  10000000ns work \r\n' +
		'20\t20.000ms 20.000ms 1000000ns saved\n' +
		'3 30.000ms 30.000ms 10000000ns unused\n')!
}

fn testsuite_end() {
	os.rmdir_all(root)!
}

fn table(args []string) []string {
	result := os.exec([tool, ...args])
	assert result.exit_code == 0, result.output
	lines := result.output.trim_space().split_into_lines()
	assert lines[0].ends_with('Function')
	return lines[1..].map(it.split_by_space().join(' '))
}

fn test_single_report() {
	assert table([report, '--limit', '1']) == ['3 30.000 30.000 10000000 unused']
	assert table(['--sort', 'total', '--limit', '1', report]) == ['10 100.000 10.000 10000000 work']
	assert table(['--sort', 'avg', '--filter', 'w', report]) == ['10 100.000 10.000 10000000 work']
	assert table(['--sort', 'calls', '--limit', '1', report]) == ['20 20.000 20.000 1000000 saved']
}

fn test_self_delta_and_offsetting_call_count_and_cost_changes() {
	after := os.join_path(root, 'after.txt')
	os.write_file(after, '40 40.000ms 20.000ms 1000000ns saved\n' +
		'1 10.000ms 10.000ms 10000000ns added\n' +
		'20 200.000ms 40.000ms 10000000ns work\n')!
	// Equal magnitudes sort by name. The inclusive averages do not change.
	assert table(['--base', report, after]) == [
		'-3 30.000 0.000 -30.000 gone - unused',
		'10 10.000 40.000 30.000 15.000 15.000 work',
		'1 0.000 10.000 10.000 new - added',
		'20 20.000 20.000 0.000 15.000 -15.000 saved',
	]
	assert table(['--sort', 'cost', '--limit', '1', '--base', after, report]) == [
		'-20 20.000 20.000 0.000 -15.000 15.000 saved',
	]
}

fn test_preserve_negative_self_and_reported_average_when_total_rounds_to_zero() {
	path := os.join_path(root, 'tiny.txt')
	os.write_file(path, '2 0.000ms -0.001ms 42ns main__tiny\n')!
	assert table([path]) == ['2 0.000 -0.001 42 main__tiny']
}

fn test_errors_include_file_and_line_and_do_not_print_partial_tables() {
	path := os.join_path(root, 'bad.txt')
	good := '1 0.001ms 0.001ms 1000ns ok'
	for bad in ['truncated', '1 0.000us 0.000ms 0ns f', '0 0.000ms 0.000ms 0ns f',
		'1 0.001ms 0.0x0ms 42ns f', '1 0.001ms 0.000ms xns f', good] {
		os.write_file(path, good + '\n\n' + bad)!
		result := os.exec([tool, '--base', path, report])
		assert result.exit_code != 0
		assert result.output.contains('${path}:3:'), result.output
		assert !result.output.contains('Function')
	}
	for args in [['--limit', '-1'], ['--sort', 'cost'], ['--base'], ['--unknown']] {
		assert os.exec([tool, report, ...args]).exit_code != 0
	}
}

fn test_shell_retains_settings_and_exits_on_eof() {
	commands := os.join_path(root, 'commands')
	os.write_file(commands, 'filter work\nsort calls\nsort invalid\nfilter\n')!
	mut p := os.new_process(tool)
	p.set_args(['-i', '--limit', '1', report])
	p.set_redirect_stdio()
	p.set_stdin_path(commands)
	p.run()
	defer { p.close() }
	lines := p.stdout_slurp().split_into_lines()
	errors := p.stderr_slurp()
	p.wait()
	assert p.code == 0
	assert errors.contains('sort by'), errors
	assert lines.filter(!it.ends_with('Function')).map(it.split_by_space().last()) == [
		'unused',
		'work',
		'work',
		'saved',
	]
}

fn test_equal_decimal_changes_use_name_order() {
	before := os.join_path(root, 'base.txt')
	after := os.join_path(root, 'current.txt')
	os.write_file(before, '1 0.300ms 0.300ms 300000ns zz\n1 0.100ms 0.100ms 100000ns aa\n')!
	os.write_file(after, '1 0.400ms 0.400ms 400000ns zz\n1 0.200ms 0.200ms 200000ns aa\n')!
	assert table(['--base', before, after, '--limit', '1']) == [
		'0 0.100 0.200 0.100 0.000 0.100 aa',
	]
}
