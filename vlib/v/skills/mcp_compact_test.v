import json2 as json
import mcp
import os

fn test_mcp_compact_catalog_and_instructions() {
	input := os.join_path(os.vtmp_dir(), 'compact_mcp_${os.getpid()}.jsonl')
	defer { os.rm(input) or {} }
	os.write_file(input, '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"${mcp.protocol_version}","capabilities":{},"clientInfo":{"name":"test","version":"1"}}}\n' +
		'{"jsonrpc":"2.0","method":"notifications/initialized"}\n' +
		'{"jsonrpc":"2.0","id":2,"method":"tools/list"}\n')!
	mut process := os.new_process(@VEXE)
	process.set_args(['-no-prod-options', 'mcp', 'serve', '--compact'])
	process.set_redirect_stdio()
	process.set_stdin_path(input)
	process.run()
	output := process.stdout_slurp()
	errors := process.stderr_slurp()
	process.wait()
	process.close()
	assert process.code == 0, errors
	lines := output.split_into_lines()
	assert lines.len == 2, output
	init := json.decode[map[string]json.Any](lines[0])!
	instructions := init['result']!.as_map()['instructions']!.str()
	assert instructions.len <= 200
	assert lines[1].len + 1 <= 1500
	list := json.decode[map[string]json.Any](lines[1])!
	tools := list['result']!.as_map()['tools']!.as_array()
	mut names := []string{}
	for tool in tools {
		name := tool.as_map()['name']!.str()
		assert instructions.contains(name)
		names << name
	}
	assert names == ['v_check', 'v_stdlib_doc']
}
