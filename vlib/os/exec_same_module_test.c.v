// vtest vflags: -w
// Exercise the deprecated shell-string `execute` alongside `exec`.
module os

fn test_exec_from_module_os() {
	result := exec([@VEXE, '-version'])
	assert result.exit_code == 0, result.output
	assert result.output.starts_with('V '), result.output
}

fn test_execute_from_module_os() {
	result := execute('${quoted_path(@VEXE)} -version')
	assert result.exit_code == 0, result.output
	assert result.output.starts_with('V '), result.output
}
