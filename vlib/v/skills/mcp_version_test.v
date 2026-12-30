import os

fn test_mcp_version_resource_matches_compiler() {
	mut process := os.new_process(@VEXE)
	process.set_args(['-no-prod-options', 'mcp', 'cat', 'resources/v/version', '--stdio', '--',
		@VEXE, '-no-prod-options', 'mcp', 'serve', '--read-only'])
	process.set_redirect_stdio()
	process.run()
	output := process.stdout_slurp()
	errors := process.stderr_slurp()
	process.wait()
	process.close()
	assert process.code == 0, errors
	expected := os.exec([@VEXE, 'version'])
	assert expected.exit_code == 0
	assert output.trim_space() == expected.output.trim_space()
}
