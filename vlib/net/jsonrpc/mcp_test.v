module jsonrpc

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

fn test_jsonrpc_mcp_reports_only_envelope_errors() {
	mut server := mcp.new_server(name: 'jsonrpc-test', version: '0')
	mut router := &Router{}
	router.register('fail', fn (_ &Request, mut wr ResponseWriter) {
		wr.write_error(invalid_params)
	})
	router.register('ok', fn (_ &Request, mut wr ResponseWriter) {
		wr.write({
			'error': 'nested'
		})
	})
	register_mcp_tools(mut server, router, '')!
	sid := mcp_initialize(mut server)!
	mcp_notify_initialized(mut server, sid)
	failed := mcp_tools_call(mut server, sid, 'fail', '{}')
	assert failed.contains('"isError":true') && failed.contains('-32602'), failed
	ok := mcp_tools_call(mut server, sid, 'ok', '{}')
	assert ok.contains('nested') && !ok.contains('"isError":true'), ok
}
