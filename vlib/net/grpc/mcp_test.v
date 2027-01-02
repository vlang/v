module grpc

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

struct McpTestService {
mut:
	calls int
}

fn (mut svc McpTestService) grpc_call(path string, reqs [][]u8, mut ctx ServerContext) !([][]u8, bool) {
	svc.calls++
	if path == '/empty' {
		return [][]u8{}, true
	}
	if path == '/stream' {
		return [reqs[0], reqs[0]], true
	}
	return reqs, true
}

fn test_grpc_mcp_requires_one_reply_and_valid_input() {
	mut server := mcp.new_server(name: 'grpc-test', version: '0')
	mut svc := McpTestService{}
	for name in ['echo', 'empty', 'stream'] {
		register_mcp_tool(mut server, mut svc, '/${name}', name, 'test', '', '')!
	}
	sid := mcp_initialize(mut server)!
	mcp_notify_initialized(mut server, sid)
	for name in ['empty', 'stream'] {
		body := mcp_tools_call(mut server, sid, name, '{"input":"YQ=="}')
		assert body.contains('"isError":true'), body
	}
	calls := svc.calls
	for arguments in ['{}', '{"input":null}', '{"input":42}', '{"input":"!bad"}'] {
		invalid := mcp_tools_call(mut server, sid, 'echo', arguments)
		assert invalid.contains('"isError":true'), invalid
	}
	assert svc.calls == calls
	empty := mcp_tools_call(mut server, sid, 'echo', '{"input":""}')
	assert empty.contains('"result"') && !empty.contains('"isError":true'), empty
	assert svc.calls == calls + 1
	valid := mcp_tools_call(mut server, sid, 'echo', '{"input":"YQ=="}')
	assert valid.contains('YQ==') && !valid.contains('"isError":true'), valid
}
