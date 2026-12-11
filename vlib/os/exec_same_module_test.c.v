module os

fn test_exec_from_module_os() {
	result := exec([@VEXE, '-version'])
	assert result.exit_code == 0, result.output
	assert result.output.starts_with('V '), result.output
}

fn test_execute_from_module_os() {
	result := execute('"${@VEXE}" -version')
	assert result.exit_code == 0, result.output
	assert result.output.starts_with('V '), result.output
}
