// Minimal MCP client over the stdio transport.
//
// The client speaks JSON-RPC 2.0, one JSON object per line, which is the MCP
// stdio framing. It is intentionally small: initialize, tools/list and
// tools/call are all the specialization loop needs.
module main

import json2
import os
import time

// McpClient owns the server process and the bytes read from it.
struct McpClient {
mut:
	process    os.Process
	buffer     string
	next_id    int = 1
	timeout_ms int = 120000
}

// McpTool is one tool advertised by the server.
struct McpTool {
	name        string
	description string
}

// start_mcp_client launches the server and performs the MCP handshake.
fn start_mcp_client(command string, args []string) !McpClient {
	mut process := os.new_process(command)
	process.set_args(args)
	process.set_redirect_stdio()
	process.run()
	mut client := McpClient{
		process: process
	}
	client.initialize()!
	return client
}

// initialize performs the MCP handshake.
fn (mut c McpClient) initialize() ! {
	params := '{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"vagent_ir","version":"0.1"}}'
	c.request('initialize', params)!
	c.notify('notifications/initialized')
}

// send writes one JSON-RPC message.
fn (mut c McpClient) send(message string) {
	c.process.stdin_write(message + '\n')
}

// notify sends a notification (a message without an id).
fn (mut c McpClient) notify(method string) {
	method_json := json2.encode(method)
	c.send('{"jsonrpc":"2.0","method":${method_json}}')
}

// request sends a request and returns its result as JSON text.
fn (mut c McpClient) request(method string, params string) !string {
	id := c.next_id
	c.next_id++
	method_json := json2.encode(method)
	c.send('{"jsonrpc":"2.0","id":${id},"method":${method_json},"params":${params}}')
	// Notifications and unrelated messages share the request's time budget.
	deadline := time.sys_mono_now() + u64(c.timeout_ms) * u64(time.millisecond)
	for {
		line := c.read_line(deadline)!
		message := json2.decode[map[string]json2.Any](line)!
		response_id := message['id'] or { continue }
		if 'method' in message || json2.encode(response_id) != id.str() {
			continue
		}
		if 'error' in message {
			error_value := message['error'] or { return error('MCP error for ${method}') }
			return error('MCP error for ${method}: ${json2.encode(error_value)}')
		}
		result := message['result'] or {
			return error('MCP response for ${method} has no result')
		}
		return json2.encode(result)
	}
}

// read_line returns the next complete line, polling the child's stdout.
fn (mut c McpClient) read_line(deadline u64) !string {
	for time.sys_mono_now() < deadline {
		if newline := c.buffer.index('\n') {
			line := c.buffer[..newline]
			c.buffer = c.buffer[newline + 1..]
			if line.trim_space() != '' {
				return line
			}
			continue
		}
		// Poll before reading so a final response written just before exit wins.
		alive := c.process.is_alive()
		chunk := c.process.stdout_read()
		if chunk != '' {
			c.buffer += chunk
		} else if !alive {
			c.process.wait()
			message := 'MCP server exited with code ${c.process.code}'
			stderr_text := c.process.stderr_read().trim_space()
			if stderr_text != '' {
				return error('${message}; stderr: ${stderr_text}')
			}
			return error(message)
		} else {
			time.sleep(10 * time.millisecond)
		}
	}
	stderr_text := c.process.stderr_read().trim_space()
	if stderr_text != '' {
		return error('MCP server did not answer within ${c.timeout_ms} ms; stderr: ${stderr_text}')
	}
	return error('MCP server did not answer within ${c.timeout_ms} ms')
}

// list_tools returns the tools the server advertises.
fn (mut c McpClient) list_tools() ![]McpTool {
	result := c.request('tools/list', '{}')!
	decoded := json2.decode[map[string]json2.Any](result)!
	tools_value := decoded['tools'] or { return error('tools/list returned no tools field') }
	return json2.decode[[]McpTool](json2.encode(tools_value))!
}

// call_tool invokes `name` with `arguments` and returns the raw result.
fn (mut c McpClient) call_tool(name string, arguments string) !string {
	name_json := json2.encode(name)
	params := '{"name":${name_json},"arguments":${arguments}}'
	return c.request('tools/call', params)!
}

// close tears the server process down.
fn (mut c McpClient) close() {
	c.process.close()
}

// extract_tool_text reads the first text block of a tools/call result.
fn extract_tool_text(result string) !string {
	decoded := json2.decode[map[string]json2.Any](result)!
	content := decoded['content'] or { return error('tool result has no content') }
	blocks := content as []json2.Any
	if blocks.len == 0 {
		return error('tool result has empty content')
	}
	block := blocks[0] as map[string]json2.Any
	text := block['text'] or { return error('tool result block has no text') }
	return text as string
}
