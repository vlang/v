module viltrum

import mcp
import net.http

fn mcp_session_header(session_id string) http.Header {
	mut header := http.new_header(http.HeaderConfig{
		key:   .content_type
		value: 'application/json'
	}, http.HeaderConfig{
		key:   .accept
		value: 'application/json, text/event-stream'
	})
	header.set_custom('MCP-Protocol-Version', mcp.protocol_version) or {}
	header.set_custom('MCP-Session-Id', session_id) or {}
	return header
}

fn mcp_initialize(mut server mcp.Server) !string {
	mut header := http.new_header(http.HeaderConfig{
		key:   .content_type
		value: 'application/json'
	}, http.HeaderConfig{
		key:   .accept
		value: 'application/json, text/event-stream'
	})
	header.set_custom('MCP-Protocol-Version', mcp.protocol_version) or {}
	response := server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"${mcp.protocol_version}","capabilities":{},"clientInfo":{"name":"adapter-test","version":"0"}}}'
		header: header
	})
	if response.status_code != 200 {
		return error('initialize failed: ${response.status_code} ${response.body}')
	}
	return response.header.get_custom('MCP-Session-Id') or {
		return error('initialize response has no MCP-Session-Id header')
	}
}

fn mcp_notify_initialized(mut server mcp.Server, session_id string) {
	mut header := mcp_session_header(session_id)
	response := server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   '{"jsonrpc":"2.0","method":"notifications/initialized"}'
		header: header
	})
	assert response.status_code == 202, 'notifications/initialized failed: ${response.status_code} ${response.body}'
}

fn mcp_tools_call(mut server mcp.Server, session_id string, name string, arguments string) string {
	mut header := mcp_session_header(session_id)
	response := server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   '{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"${name}","arguments":${arguments}}}'
		header: header
	})
	assert response.status_code == 200, 'tools/call failed: ${response.status_code} ${response.body}'
	return response.body
}

struct McpTestController {}

@[McpTool('respond')]
fn (app McpTestController) respond(mut ctx Ctx, status int) ! {
	ctx.text(status, 'response body')
}

@[McpTool('fail')]
fn (app McpTestController) fail(mut ctx Ctx) ! {
	return error('handler failed')
}

@[McpTool('number')]
fn (app McpTestController) number(mut ctx Ctx, value int) ! {
	return error('received ${value}')
}

fn test_viltrum_mcp_reports_handler_errors_and_rejects_overflow() {
	mut server := mcp.new_server(name: 'viltrum-test', version: '0')
	app := &McpTestController{}
	register_mcp_tools[McpTestController, Ctx](mut server, app)!
	sid := mcp_initialize(mut server)!
	mcp_notify_initialized(mut server, sid)
	ok := mcp_tools_call(mut server, sid, 'respond', '{"status":200}')
	assert ok.contains('response body') && !ok.contains('"isError":true'), ok
	missing := mcp_tools_call(mut server, sid, 'respond', '{"status":404}')
	assert missing.contains('response body') && missing.contains('"isError":true'), missing
	failed := mcp_tools_call(mut server, sid, 'fail', '{}')
	assert failed.contains('"isError":true') && failed.contains('handler failed'), failed
	valid := mcp_tools_call(mut server, sid, 'number', '{"value":2}')
	assert valid.contains('"isError":true') && valid.contains('received 2'), valid
	wide := mcp_tools_call(mut server, sid, 'number', '{"value":2147483648}')
	if max_int > max_i32 {
		assert wide.contains('received 2147483648'), wide
	} else {
		assert wide.contains('out of range'), wide
	}
	for value in ['9223372036854775808', '-9223372036854775809'] {
		invalid := mcp_tools_call(mut server, sid, 'number', '{"value":${value}}')
		assert invalid.contains('"isError":true') && invalid.contains('argument `value`'), invalid
		assert !invalid.contains('received'), invalid
	}
}

@[McpTool('optional')]
fn (app McpTestController) optional(mut ctx Ctx, value ?string) ! {
	ctx.text(200, 'received [${value or { 'absent' }}]')
}

@[McpTool('mixed')]
fn (app McpTestController) mixed(mut ctx Ctx, count int, value ?string) ! {
	ctx.text(200, '${count} [${value or { 'absent' }}]')
}

@[McpTool('pair')]
fn (app McpTestController) pair(mut ctx Ctx, first ?string, second ?string) ! {
	ctx.text(200, '[${first or { 'absent' }}] [${second or { 'absent' }}]')
}

@[McpTool('required')]
fn (app McpTestController) required(mut ctx Ctx, label string, count int, flag bool) ! {
	ctx.text(200, '${label} ${count} ${flag}')
}

fn test_viltrum_mcp_distinguishes_missing_and_empty_strings() {
	mut server := mcp.new_server(name: 'viltrum-test', version: '0')
	app := &McpTestController{}
	register_mcp_tools[McpTestController, Ctx](mut server, app)!
	sid := mcp_initialize(mut server)!
	mcp_notify_initialized(mut server, sid)
	missing := mcp_tools_call(mut server, sid, 'optional', '{}')
	assert missing.contains('received [absent]'), missing
	empty := mcp_tools_call(mut server, sid, 'optional', '{"value":""}')
	assert empty.contains('received []'), empty
	present := mcp_tools_call(mut server, sid, 'optional', '{"value":"hello"}')
	assert present.contains('received [hello]'), present
	omitted := mcp_tools_call(mut server, sid, 'mixed', '{"count":42}')
	assert omitted.contains('42 [absent]'), omitted
	supplied := mcp_tools_call(mut server, sid, 'mixed', '{"count":42,"value":""}')
	assert supplied.contains('42 []'), supplied
	pair := mcp_tools_call(mut server, sid, 'pair', '{"second":"hello"}')
	assert pair.contains('[absent] [hello]'), pair
	required := mcp_tools_call(mut server, sid, 'required', '{"label":"test","count":7,"flag":true}')
	assert required.contains('test 7 true'), required
	invalid := mcp_tools_call(mut server, sid, 'optional', '{"value":null}')
	assert invalid.contains('"isError":true'), invalid
}

struct McpUnsupportedController {}

@[McpTool('unsupported')]
fn (app McpUnsupportedController) unsupported(mut ctx Ctx, a string, b string, c ?string) ! {
	ctx.text(200, a + b + (c or { '' }))
}

fn test_viltrum_mcp_rejects_unsupported_optional_layout_at_registration() {
	mut server := mcp.new_server(name: 'viltrum-test', version: '0')
	app := &McpUnsupportedController{}
	register_mcp_tools[McpUnsupportedController, Ctx](mut server, app) or {
		assert err.msg().contains('at most one required argument')
		return
	}
	assert false, 'expected registration to reject the unsupported layout'
}
