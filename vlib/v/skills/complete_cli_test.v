import os

fn test_complete_suggests_external_commands() {
	res := os.exec([@VEXE, '-no-prod-options', 'complete', 'fish', 'v'])
	assert res.exit_code == 0, res.output
	commands := res.output.split_into_lines()
	for command in ['agent_ir', 'api', 'attest', 'browser', 'bug-report', 'bug-report-send', 'diff',
		'generate', 'mcp', 'memory', 'orm', 'self', 'share', 'should-compile-all', 'show', 'skills',
		'sqlite', 'time', 'timeout', 'vendor', 'wasm'] {
		assert commands.count(it == command) == 1, command
	}
	assert 'tracev' !in commands
}
