module main

import os
import time

fn test_mcp_reads_final_line_then_reports_exit_and_stderr() {
	mut process := $if windows { os.new_process('cmd.exe') } $else { os.new_process('sh') }
	$if windows {
		process.set_args(['/c', 'echo final& echo startup failed 1>&2& exit /b 23'])
	} $else {
		process.set_args(['-c', 'echo final; echo startup failed >&2; exit 23'])
	}
	process.set_redirect_stdio()
	process.run()
	process.wait()
	mut client := McpClient{
		process: process
	}
	defer {
		client.close()
	}
	deadline := time.sys_mono_now() + u64(time.second)
	assert client.read_line(deadline)!.trim_space() == 'final'
	client.read_line(deadline) or {
		assert err.msg() == 'MCP server exited with code 23; stderr: startup failed'
		return
	}
	assert false, 'expected the server exit to be reported'
}
