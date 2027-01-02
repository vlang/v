// The agent loop: extract the Agent IR, hand it to an MCP agent tool, and
// optionally verify the V code that comes back.
module main

import flag
import json2
import os

// cmd_rewrite is the `v agent_ir rewrite` entry point.
fn cmd_rewrite(args []string) {
	mut fp := flag.new_flag_parser(args)
	fp.application('v agent_ir rewrite')
	fp.description('Send the Agent IR to an MCP agent tool and receive residual V code.')
	fp.usage_example('v agent_ir rewrite --mcp-cmd=agent-server --target-fn=handle --out=residual.v http_server.v')
	mcp_cmd := fp.string('mcp-cmd', 0, '', 'MCP server executable')
	mcp_args := fp.string_multi('mcp-arg', 0, 'argument passed to the MCP server')
	mcp_tool := fp.string('mcp-tool', 0, 'rewrite', 'MCP tool that performs the rewrite')
	target_fn := fp.string('target-fn', 0, '', 'function to root the reachable subgraph at')
	out_path := fp.string('out', 0, '', 'write the residual source here instead of stdout')
	do_check := fp.bool('check', 0, true, 'run the compiler checker before extracting the IR')
	do_verify := fp.bool('verify', 0, false, 'run both programs locally without isolation (requires --out)')
	fp.limit_free_args_to_at_least(1) or {
		eprintln('rewrite: missing input file')
		exit(2)
	}
	if mcp_cmd == '' {
		eprintln('rewrite: --mcp-cmd is required')
		exit(2)
	}
	params := fp.remaining_parameters()
	path := params[0]
	validate_output_path(out_path, [path], do_verify) or {
		eprintln('rewrite: ${err.msg()}')
		exit(2)
	}
	ir := build_agent_ir(path, target_fn, do_check) or {
		eprintln('rewrite: ${err.msg()}')
		exit(2)
	}
	ir_json := json2.encode(ir, escape_unicode: true)
	source := os.read_file(path) or {
		eprintln('rewrite: cannot read `${path}`: ${err.msg()}')
		exit(1)
	}
	mut client := start_mcp_client(mcp_cmd, mcp_args) or {
		eprintln('rewrite: cannot start the MCP server: ${err.msg()}')
		exit(1)
	}
	defer {
		client.close()
	}
	tools := client.list_tools() or {
		eprintln('rewrite: ${err.msg()}')
		exit(1)
	}
	if mcp_tool !in tools.map(it.name) {
		eprintln('rewrite: the MCP server has no tool `${mcp_tool}`; available: ${tools.map(it.name)}')
		exit(2)
	}
	call_arguments := '{"ir":${ir_json},"source":${json2.encode(source)}}'
	result := client.call_tool(mcp_tool, call_arguments) or {
		eprintln('rewrite: ${err.msg()}')
		exit(1)
	}
	residual := extract_tool_text(result) or {
		eprintln('rewrite: ${err.msg()}')
		exit(1)
	}
	if out_path == '' {
		println(residual)
		return
	}
	os.write_file(out_path, residual) or {
		eprintln('rewrite: cannot write `${out_path}`: ${err.msg()}')
		exit(1)
	}
	println('rewrite: residual source written to ${out_path}')
	if do_verify {
		report := verify_programs(path, out_path, default_cases()) or {
			eprintln('rewrite: verification error: ${err.msg()}')
			exit(1)
		}
		println('rewrite: ${report.passed} passed, ${report.failed} failed')
		if report.failed > 0 {
			exit(4)
		}
	}
}
