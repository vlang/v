module main

fn test_browser_command_preserves_serve_arguments() {
	args := ['-cc', 'gcc', 'browser', 'serve', 'www', '--port', '8000']
	i, command := find_command(args)
	assert i == 2
	assert command == 'browser'
	assert external_tool_runtime_args(command, args[..i], args[i..]) == args[i..]
}
