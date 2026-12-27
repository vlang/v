import os

const repeat_cmd = [@VEXE, '-no-prod-options', 'repeat', '-r', '1', '-w', '0']

fn test_repeat_keeps_literal_braces() {
	result := os.exec([...repeat_cmd, '-S', '-v', 'echo {literal}'])
	assert result.exit_code == 0, result.output
	assert result.output.split_into_lines().any(it.trim_space() == '{literal}'), result.output
}

fn test_repeat_keeps_equals_in_parameter_values() {
	result := os.exec([...repeat_cmd, '-S', '-v', '-p', 'arg=a=1,b=2', '-p', 'suffix=x,y', '-t',
		'{T} {arg}{suffix}', 'echo'])
	assert result.exit_code == 0, result.output
	lines := result.output.split_into_lines().map(it.trim_space())
	for expected in ['a=1x', 'a=1y', 'b=2x', 'b=2y'] {
		assert expected in lines, result.output
	}
	assert lines.count(it == 'exit code: 0') == 4, result.output
}

fn test_repeat_output_shows_current_run() {
	os.unsetenv('VREPEAT_SILENT')
	result := os.exec([...repeat_cmd, '-n', '-O', 'echo current_run'])
	assert result.exit_code == 0, result.output
	assert result.output.contains(' | result: current_run'), result.output
}
