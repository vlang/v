module veb

import mcp
import net.http

pub struct McpToolTestContext {
	Context
}

pub struct McpToolTestApp {
mut:
	count int
}

@['/users/:id'; get; McpTool('Fetch a user by id', name: 'get_user')]
pub fn (mut app McpToolTestApp) user(mut ctx McpToolTestContext, id string) Result {
	return ctx.json({
		'id':    id
		'count': '${app.count}'
	})
}

@['/fail'; get; McpTool('Always fails')]
pub fn (mut app McpToolTestApp) fail(mut ctx McpToolTestContext) Result {
	ctx.res.set_status(.not_found)
	return ctx.text('nope')
}

@['/boom'; post; McpTool('Fails with an error')]
pub fn (mut app McpToolTestApp) boom(mut ctx McpToolTestContext) !Result {
	return error('boom')
}

@['/plain'; get]
pub fn (mut app McpToolTestApp) plain(mut ctx McpToolTestContext) Result {
	return ctx.text('plain')
}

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
		data:   '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"${mcp.protocol_version}","capabilities":{},"clientInfo":{"name":"veb-test","version":"0"}}}'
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

fn test_mcp_tool_registration_and_call() {
	mut app := &McpToolTestApp{}
	mut server := mcp.new_server(name: 'veb-mcp-test', version: '0')
	register_mcp_tools[McpToolTestApp, McpToolTestContext](mut server, app)!
	session_id := mcp_initialize(mut server)!
	mcp_notify_initialized(mut server, session_id)
	// The marked route is callable as a tool; arguments bind by parameter name.
	body := mcp_tools_call(mut server, session_id, 'get_user', '{"id":"42"}')
	assert body.contains('\\"id\\":\\"42\\"'), body
	assert !body.contains('"isError":true'), body
	missing_id := mcp_tools_call(mut server, session_id, 'get_user', '{}')
	assert missing_id.contains('"isError":true'), missing_id
	assert missing_id.contains('missing required argument `id`'), missing_id
	// The unmarked route is not a tool: the call is rejected before dispatch.
	missing := mcp_tools_call(mut server, session_id, 'plain', '{}')
	assert missing.contains('"error"'), missing
	assert missing.contains('-32602'), missing
	// A 404 handler response is reported as an error.
	failed := mcp_tools_call(mut server, session_id, 'fail', '{}')
	assert failed.contains('"isError":true'), failed
	assert failed.contains('nope'), failed
	// A returned error becomes an error response through error_with.
	boom := mcp_tools_call(mut server, session_id, 'boom', '{}')
	assert boom.contains('"isError":true'), boom
}

pub struct McpToolBadApp {
}

@['/bad'; get; McpTool('bad')]
pub fn (mut app McpToolBadApp) bad(mut ctx McpToolTestContext) int {
	return 1
}

fn test_mcp_tool_rejects_non_result_handler() {
	mut app := &McpToolBadApp{}
	mut server := mcp.new_server(name: 'veb-mcp-bad', version: '0')
	register_mcp_tools[McpToolBadApp, McpToolTestContext](mut server, app) or {
		assert err.msg().contains('@[McpTool]'), err.msg()
		return
	}
	assert false, 'register_mcp_tools should have rejected the non-Result handler'
}

pub struct McpToolHeaderApp {
}

@['/items/:region'; get; McpTool('Get item', headers: 'region:Region,limit:Limit')]
pub fn (mut app McpToolHeaderApp) item(mut ctx McpToolTestContext, region string, limit int, query string) Result {
	return ctx.json({
		'region': region
	})
}

fn test_mcp_tool_x_mcp_header_schema() {
	mut app := &McpToolHeaderApp{}
	mut server := mcp.new_server(name: 'veb-mcp-header', version: '0')
	register_mcp_tools[McpToolHeaderApp, McpToolTestContext](mut server, app)!
	session_id := mcp_initialize(mut server)!
	mcp_notify_initialized(mut server, session_id)
	mut header := mcp_session_header(session_id)
	response := server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   '{"jsonrpc":"2.0","id":3,"method":"tools/list","params":{}}'
		header: header
	})
	assert response.status_code == 200, response.body
	assert response.body.contains('"x-mcp-header":"Region"'), response.body
	assert response.body.contains('"x-mcp-header":"Limit"'), response.body
	// query has no header annotation.
	assert !response.body.contains('"query":{"type":"string","x-mcp-header"'), response.body
}

pub struct McpToolInvalidHeaderApp {
}

@[McpTool('Invalid header', headers: 'region:Bad"Name')]
pub fn (mut app McpToolInvalidHeaderApp) item(mut ctx McpToolTestContext, region string) Result {
	return ctx.text(region)
}

fn test_mcp_tool_invalid_header() {
	mut app := &McpToolInvalidHeaderApp{}
	mut server := mcp.new_server(name: 'veb-mcp-invalid-header', version: '0')
	register_mcp_tools[McpToolInvalidHeaderApp, McpToolTestContext](mut server, app) or {
		assert err.msg().contains('x-mcp-header'), err.msg()
		return
	}
	assert false, 'invalid header should fail registration'
}

// update records dispatch and echoes the values received after argument conversion.
@['/update/:label/:amount/:active'; post; McpTool('Update')]
pub fn (mut app McpToolTestApp) update(mut ctx McpToolTestContext, label string, amount int, active bool) !Result {
	app.count++
	return ctx.text('${label}:${amount}:${active}')
}

fn test_mcp_tool_validates_arguments_before_dispatch() {
	mut app := &McpToolTestApp{}
	mut server := mcp.new_server(name: 'veb-mcp-test', version: '0')
	register_mcp_tools[McpToolTestApp, McpToolTestContext](mut server, app)!
	session_id := mcp_initialize(mut server)!
	mcp_notify_initialized(mut server, session_id)
	list := server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   '{"jsonrpc":"2.0","id":3,"method":"tools/list","params":{}}'
		header: mcp_session_header(session_id)
	})
	assert list.body.contains('"amount":{"type":"integer"}'), list.body
	assert list.body.contains('"active":{"type":"boolean"}'), list.body
	assert list.body.contains('"required":["label","amount","active"]'), list.body
	for arguments in [
		'{"amount":1,"active":true}',
		'{"label":"x","active":true}',
		'{"label":"x","amount":1}',
		'{"label":null,"amount":1,"active":true}',
		'{"label":[],"amount":1,"active":true}',
		'{"label":{},"amount":1,"active":true}',
		'{"label":42,"amount":1,"active":true}',
		'{"label":"x","amount":"1","active":true}',
		'{"label":"x","amount":1.5,"active":true}',
		'{"label":"x","amount":9223372036854775808,"active":true}',
		'{"label":"x","amount":1,"active":"false"}',
	] {
		body := mcp_tools_call(mut server, session_id, 'update', arguments)
		assert app.count == 0, body
		assert body.contains('"isError":true'), body
	}
	for arguments, expected in {
		'{"active":true,"amount":-42,"label":"ok"}': 'ok:-42:true'
		'{"label":"","amount":0,"active":false}':    ':0:false'
	} {
		body := mcp_tools_call(mut server, session_id, 'update', arguments)
		assert body.contains(expected), body
	}
	body := mcp_tools_call(mut server, session_id, 'update', '{"label":"max","amount":${max_int},"active":true}')
	assert body.contains('max:${max_int}:true'), body
	assert app.count == 3
}
