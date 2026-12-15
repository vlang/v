import v.util.vprocessguard

fn test_windows_tool_guard_options() {
	for command in ['up', 'wipe-cache', 'clean', 'ls', 'build-tools'] {
		skip := vprocessguard.parse_options([command, '--no-mcp'])!
		assert skip.opts.skip_check
		assert !skip.opts.auto_kill
		stop := vprocessguard.parse_options([command, '--kill-mcp'])!
		assert stop.opts.auto_kill
		assert !stop.opts.skip_check
	}
}
