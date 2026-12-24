import os

const repeat_cmd = [@VEXE, '-no-prod-options', 'repeat']

fn test_verbose_prints_command_result() {
	command := 'echo vrepeat_verbose_output'
	for option in ['-v', '--verbose'] {
		result :=
			os.exec([...repeat_cmd, '-S', '-r', '1', '-w', '0', '${option}', '${command}'])
		assert result.exit_code == 0, result.output
		assert result.output.contains('exit code: 0'), result.output
		assert result.output.split_into_lines().any(it.trim_space() == 'vrepeat_verbose_output'), result.output
	}
}

fn test_fail_percent_compares_the_first_command_with_the_fastest_other_one() {
	$if windows {
		return
	}
	options := ['-S', '-r', '1', '-w', '0', '--fail_percent', '100']
	slow, fast := 'sleep 0.6', 'sleep 0.01'
	regression := os.exec([...repeat_cmd, ...options, slow, fast])
	assert regression.exit_code == 3, regression.output
	assert regression.output.contains('> 100.0% threshold.'), regression.output
	improvement := os.exec([...repeat_cmd, ...options, fast, slow])
	assert improvement.exit_code == 0, improvement.output
	// One slower command among the others does not hide a faster one.
	mixed := os.exec([...repeat_cmd, ...options, slow, slow, fast])
	assert mixed.exit_code == 3, mixed.output
}
