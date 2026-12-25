module mcp

import io
import net
import json2 as json
import net.http
import os
import strings
import time

const stdio_listen_probe = '--vtest-mcp-stdio-listen'

fn testsuite_begin() {
	if os.args.len < 3 || os.args[1] != stdio_listen_probe {
		return
	}
	match os.args[2] {
		'server' { serve_stdio_listen_probe() or { panic(err) } }
		'client' { run_stdio_listen_probe() or { panic(err) } }
		'oversized' {
			println('x'.repeat(12 * 1024))
			println('{"jsonrpc":"2.0","method":"ping"}')
		}
		'graceful' { run_graceful_exit_probe(os.args[3] or { '' }) or { panic(err) } }
		else { panic('expected server or client mode') }
	}
	exit(0)
}

// graceful_exit_probe_ready is the message of a probe that has started.
const graceful_exit_probe_ready = '{"jsonrpc":"2.0","method":"ready"}'

// run_graceful_exit_probe reports that it runs, waits for EOF on stdin, the stdio
// shutdown signal, and only then records that it exited on its own.
fn run_graceful_exit_probe(marker_path string) ! {
	println(graceful_exit_probe_ready)
	flush_stdout()
	mut stdin_reader := os.stdin()
	mut buf := []u8{len: 1024}
	for {
		n := stdin_reader.read(mut buf) or { break }
		if n == 0 {
			break
		}
	}
	os.write_file(marker_path, 'graceful-exit')!
}

struct MockTransport {
mut:
	incoming []string
	sent     []string
	closed   bool
}

fn (mut transport MockTransport) send(message string) ! {
	transport.sent << message
}

fn (mut transport MockTransport) receive() !string {
	if transport.incoming.len == 0 {
		return error('no messages queued in MockTransport')
	}
	message := transport.incoming[0]
	transport.incoming = if transport.incoming.len == 1 {
		[]string{}
	} else {
		transport.incoming[1..].clone()
	}
	return message
}

fn (mut transport MockTransport) close() {
	transport.closed = true
}

fn test_initialize_sends_the_mcp_handshake() {
	mut transport := &MockTransport{
		incoming: [
			new_response(1, InitializeResult{
				protocol_version: protocol_version
				capabilities:     '{"tools":{}}'
				server_info:      Implementation{
					name:    'mock-server'
					version: '1.0.0'
				}
			}, ResponseError{}).encode(),
		]
	}
	mut client := new_client(transport, ClientConfig{
		client_info:  Implementation{
			name:    'mcp-test-client'
			version: '0.1.0'
		}
		capabilities: '{"roots":{"listChanged":true}}'
	})

	result := client.initialize()!

	assert result.server_info.name == 'mock-server'
	assert transport.sent.len == 2

	request := decode_request(transport.sent[0])!
	params := request.decode_params[InitializeParams]()!
	assert request.method == 'initialize'
	assert params.protocol_version == protocol_version
	assert params.client_info.name == 'mcp-test-client'
	assert params.capabilities == '{"roots":{"listChanged":true}}'

	notification := decode_notification(transport.sent[1])!
	assert notification.method == 'notifications/initialized'
	assert notification.params == ''
}

fn test_request_buffers_server_messages_after_initialize() {
	mut transport := &MockTransport{
		incoming: [
			new_response(1, InitializeResult{
				protocol_version: protocol_version
				capabilities:     '{"tools":{}}'
				server_info:      Implementation{
					name:    'mock-server'
					version: '1.0.0'
				}
			}, ResponseError{}).encode(),
			new_notification('notifications/tools/list_changed', empty).encode(),
			new_request('server-1', 'roots/list', empty).encode(),
			new_response(2, true, ResponseError{}).encode(),
		]
	}
	mut client := new_client(transport, ClientConfig{})
	client.initialize()!

	response := client.request_message('ping', empty)!

	assert response.result == 'true'
	assert transport.sent.len == 3
	assert decode_request(transport.sent[2])!.method == 'ping'

	notifications := client.take_notifications()
	assert notifications.len == 1
	assert notifications[0].method == 'notifications/tools/list_changed'

	requests := client.take_requests()
	assert requests.len == 1
	assert requests[0].method == 'roots/list'
	assert requests[0].id == '"server-1"'
}

fn test_parse_sse_messages_reads_json_rpc_events() {
	body := 'event: message\r\n' +
		'data: {"jsonrpc":"2.0","method":"notifications/progress","params":{"progress":0.5}}\r\n' +
		'\r\n' + 'event: message\r\n' + 'data: {"jsonrpc":"2.0","id":1,"result":true}\r\n' + '\r\n'

	messages := parse_sse_messages(body)!

	assert messages.len == 2
	assert decode_notification(messages[0])!.method == 'notifications/progress'
	assert decode_response(messages[1])!.result == 'true'
}

fn test_stdio_messages_handle_partial_reads() {
	first := new_notification('first', empty).encode()
	second := new_notification('second', empty).encode()
	third := new_notification('third', empty).encode()
	mut framer := new_stdio_framer(first.len + 1)
	framer.chunk = '${first}\r'.bytes()
	assert framer.next()! == ''
	framer.chunk = '\n${second}\n${third[..12]}'.bytes()
	assert framer.next()! == first
	assert framer.next()! == second
	assert framer.next()! == ''
	framer.chunk = '${third[12..]}\n'.bytes()
	assert framer.next()! == third
	assert framer.next()! == ''
}

fn test_stdio_messages_strip_embedded_newlines() {
	payload := '{"jsonrpc":"2.0",\n"method":"ping"}'
	frame := encode_stdio_message(payload)
	assert frame == '{"jsonrpc":"2.0","method":"ping"}\n'
}

fn test_stdio_messages_skip_blank_lines() {
	payload := new_notification('ping', empty).encode()
	mut framer := new_stdio_framer(0)
	framer.chunk = []u8{len: 100_000, init: `\n`}
	assert framer.next()! == ''
	framer.chunk = ' \t \r\n \t'.bytes()
	assert framer.next()! == ''
	assert framer.pending.len == 0
	framer.chunk = '\n \t${payload} \t\r\n'.bytes()
	assert framer.next()! == payload
	assert framer.next()! == ''
}

fn stdio_chunk_bytes(text string) []u8 {
	// The framer only reads chunks and the test strings outlive their views.
	return unsafe { text.str.vbytes(text.len) }
}

fn test_stdio_messages_flush_a_final_frame_without_a_delimiter() {
	payload := new_notification('ping', empty).encode()
	mut framer := new_stdio_framer(0)
	data := stdio_chunk_bytes(payload)
	framer.chunk = data[..10]
	assert framer.next()! == ''
	framer.chunk = data[10..]
	assert framer.next()! == ''
	assert framer.flush() == payload
	assert framer.flush() == ''
	// a frame that holds only whitespace is not a message
	framer.chunk = stdio_chunk_bytes(' \t\r')
	assert framer.next()! == ''
	assert framer.flush() == ''
}

fn test_stdio_messages_flush_discards_an_oversized_frame() {
	mut framer := new_stdio_framer(4)
	framer.chunk = 'xxxxx'.bytes()
	framer.next() or { assert err.code() == invalid_request.code }
	assert framer.flush() == ''
}

fn test_stdio_messages_accept_a_large_frame_at_the_byte_limit() {
	payload := '{"jsonrpc":"2.0","method":"ping","params":{"padding":"${strings.repeat(`x`, 256 * 1024)}"}}'
	data := stdio_chunk_bytes(payload)
	mut framer := new_stdio_framer(payload.len)
	for start := 0; start < payload.len; start += 4096 {
		end := if start + 4096 < payload.len { start + 4096 } else { payload.len }
		framer.chunk = data[start..end]
		assert framer.next()! == ''
	}
	framer.chunk = stdio_chunk_bytes('\n')
	assert framer.next()! == payload
}

fn test_stdio_messages_count_whitespace_and_discard_oversized_frames() {
	mut framer := new_stdio_framer(64)
	framer.chunk = []u8{len: 64, init: `x`}
	assert framer.next()! == ''
	framer.chunk = stdio_chunk_bytes(' ')
	framer.next() or { assert err.code() == invalid_request.code }
	assert framer.pending.len == 0
	capacity := framer.pending.cap
	chunk := []u8{len: 4096, init: `x`}
	for _ in 0 .. 64 {
		framer.chunk = chunk
		assert framer.next()! == ''
		assert framer.pending.cap == capacity
	}
	framer.chunk = stdio_chunk_bytes('\r\n{}\n')
	assert framer.next()! == '{}'

	mut whitespace := new_stdio_framer(4)
	whitespace.chunk = stdio_chunk_bytes(' \t \t')
	assert whitespace.next()! == ''
	assert whitespace.pending.len == 0
	whitespace.chunk = stdio_chunk_bytes(' \n{}\n')
	whitespace.next() or { assert err.code() == invalid_request.code }
	assert whitespace.next()! == '{}'
}

fn test_stdio_process_rejects_an_oversized_frame_and_reads_the_next_frame() {
	mut client := connect_stdio(os.executable(), [stdio_listen_probe, 'oversized'],
		max_stdio_frame_bytes: 64
	)!
	defer {
		client.close()
	}
	message := client.transport.receive() or {
		assert err.code() == invalid_request.code
		assert err.msg() == 'mcp.stdio: frame exceeds 64 bytes'
		''
	}
	assert message == ''
	assert decode_notification(client.transport.receive()!)!.method == 'ping'
}

fn test_stdio_stdin_stays_readable_past_a_control_sub_byte() {
	$if !windows {
		return
	}
	mut transport := new_process_transport(os.executable(), [stdio_listen_probe, 'server'], 0)!
	defer {
		transport.close()
	}
	// In text mode the CRT treats 0x1A as end of file: everything after it,
	// including this initialize, would never reach the server.
	transport.process.stdin_write('x\x1a\n')
	transport.send('{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"${protocol_version}","capabilities":{},"clientInfo":{"name":"c","version":"0"}}}')!
	mut answered := false
	for _ in 0 .. 50 {
		message := transport.receive() or { break }
		if message.contains('"id":1') {
			answered = true
			break
		}
	}
	assert answered, 'the server stopped reading stdin at the 0x1A byte'
}

fn test_close_delegates_to_the_transport() {
	mut transport := &MockTransport{}
	mut client := new_client(transport, ClientConfig{})

	client.close()

	assert transport.closed
}

fn discover_response_json() string {
	return new_response(1, DiscoverResult{
		supported_versions: [protocol_version_2025_11_25, protocol_version_2026_07_28]
		capabilities:       '{"tools":{}}'
	}, ResponseError{}).encode()
}

fn test_client_2026_skips_the_handshake_and_injects_meta() {
	mut transport := &MockTransport{
		incoming: [
			discover_response_json(),
			new_response(2, map[string]string{
				'ok': 'yes'
			}, ResponseError{}).encode(),
		]
	}
	mut client := new_client(transport, ClientConfig{
		stateless_2026:   true
		protocol_version: protocol_version_2026_07_28
		log_level:        'debug'
		client_info:      Implementation{
			name:    'c'
			version: '1'
		}
	})

	result := client.initialize()!
	assert result.protocol_version == protocol_version_2026_07_28
	// The only message on the wire is `server/discover`: no initialize, and no
	// `notifications/initialized`.
	assert transport.sent.len == 1
	discover := decode_request(transport.sent[0])!
	assert discover.method == 'server/discover'
	assert discover.params.contains('io.modelcontextprotocol/protocolVersion')
	assert discover.params.contains('io.modelcontextprotocol/clientInfo')
	assert discover.params.contains('io.modelcontextprotocol/logLevel')

	reply := client.request_message('tools/list', empty)!
	assert reply.error.code == 0
	list := decode_request(transport.sent[1])!
	assert list.method == 'tools/list'
	// Every request re-declares the revision, as the spec requires.
	assert list.params.contains('io.modelcontextprotocol/protocolVersion')
}

fn test_client_2026_answers_input_required_and_retries() {
	for result_json in [
		'{"resultType":"input_required","inputRequests":{"ask":{"method":"elicitation/create","params":{"message":"May I?"}}},"requestState":"rs-1"}',
		'{"inputRequests":{"ask":{"method":"elicitation/create","params":{"message":"May I?"}}},"requestState":"rs-1","resultType":"input_required"}',
		' {\n  "inputRequests": {"ask": {"method": "elicitation/create", "params": {"message": "May I?"}}},\n  "requestState": "rs-1",\n  "resultType": "input_required"\n } ',
	] {
		assert_client_2026_input_retry(result_json)!
	}
}

fn assert_client_2026_input_retry(result_json string) ! {
	input_required := Response{
		id:     '1'
		result: result_json
	}.encode()
	// The retry is an independent request, so it gets a fresh id: 1 was the
	// first call, 2 the lazy discover probe, 3 the retry.
	complete := Response{
		id:     '3'
		result: '{"content":"done","isError":false,"resultType":"complete"}'
	}.encode()
	mut transport := &MockTransport{
		incoming: [
			// `request_message` allocates the caller's id first, so the lazy
			// discover probe is the one that answers with id 2.
			Response{
				id:     '2'
				result: '{"supportedVersions":["2026-07-28"],"capabilities":"{}"}'
			}.encode(),
			input_required,
			complete,
		]
	}
	mut client := new_client(transport, ClientConfig{
		stateless_2026:      true
		protocol_version:    protocol_version_2026_07_28
		elicitation_handler: fn (_ string) string {
			return '{"action":"accept","content":{}}'
		}
	})

	reply := client.request_message('tools/call', ToolCallParams{
		name:      'confirm'
		arguments: '{}'
	})!
	assert reply.error.code == 0
	assert reply.result.contains('"resultType":"complete"')
	// discover, the first attempt, then the automatic retry.
	assert transport.sent.len == 3
	retry := decode_request(transport.sent[2])!
	assert retry.method == 'tools/call'
	assert retry.id == '3'
	assert retry.id != decode_request(transport.sent[1])!.id
	assert retry.params.contains('"inputResponses"')
	assert retry.params.contains('"ask"')
	assert retry.params.contains('"action":"accept"')
	// The opaque state the server sent is echoed back.
	assert retry.params.contains('"requestState":"rs-1"')
	// The original request fields survive the retry.
	assert retry.params.contains('"name":"confirm"')
}

fn test_result_type_defaults_to_complete_without_top_level_member() {
	for result_json in ['{}', '{"content":"done"}', '{"content":{"resultType":"input_required"}}'] {
		assert result_type_of(result_json) == result_type_complete
	}
}

fn test_client_2026_downgrades_when_the_version_is_unsupported() {
	unsupported := Response{
		id:    '1'
		error: ResponseError{
			code:    unsupported_protocol_version.code
			message: unsupported_protocol_version.message
			data:    '{"supported":["2025-11-25"],"requested":"2026-07-28"}'
		}
	}.encode()
	mut transport := &MockTransport{
		incoming: [
			unsupported,
			new_response(2, InitializeResult{
				protocol_version: protocol_version
				capabilities:     '{}'
				server_info:      Implementation{
					name:    'legacy-server'
					version: '1'
				}
			}, ResponseError{}).encode(),
			new_response(3, map[string]string{
				'ok': 'yes'
			}, ResponseError{}).encode(),
		]
	}
	mut client := new_client(transport, ClientConfig{
		stateless_2026:   true
		protocol_version: protocol_version_2026_07_28
	})

	result := client.initialize()!
	// The client fell back to the revision the server named and ran the
	// 2025-11-25 handshake instead.
	assert result.protocol_version == protocol_version
	assert result.server_info.name == 'legacy-server'
	discover := decode_request(transport.sent[0])!
	assert discover.method == 'server/discover'
	handshake := decode_request(transport.sent[1])!
	assert handshake.method == 'initialize'
	assert handshake.decode_params[InitializeParams]()!.protocol_version == protocol_version
}

fn test_client_2026_does_not_downgrade_to_a_version_it_does_not_support() {
	mut transport := &MockTransport{
		incoming: [
			Response{
				id:    '1'
				error: ResponseError{
					code:    unsupported_protocol_version.code
					message: unsupported_protocol_version.message
					data:    '{"supported":["2099-01-01"],"requested":"2026-07-28"}'
				}
			}.encode(),
		]
	}
	mut client := new_client(transport, ClientConfig{
		stateless_2026:   true
		protocol_version: protocol_version_2026_07_28
	})
	client.initialize() or {
		// No handshake was attempted with a revision the client cannot speak.
		assert transport.sent.len == 1
		return
	}
	assert false, 'initialize must fail when no offered version is supported'
}

fn test_client_falls_back_to_the_handshake_when_discover_is_unknown() {
	mut transport := &MockTransport{
		incoming: [
			Response{
				id:    '1'
				error: ResponseError{
					code:    method_not_found.code
					message: method_not_found.message
				}
			}.encode(),
			new_response(2, InitializeResult{
				protocol_version: protocol_version
				capabilities:     '{}'
				server_info:      Implementation{
					name:    'legacy-server'
					version: '1'
				}
			}, ResponseError{}).encode(),
		]
	}
	mut client := new_client(transport, ClientConfig{
		stateless_2026:   true
		protocol_version: protocol_version_2026_07_28
	})
	result := client.initialize()!
	assert result.server_info.name == 'legacy-server'
	assert decode_request(transport.sent[0])!.method == 'server/discover'
	assert decode_request(transport.sent[1])!.method == 'initialize'
}

fn discover_not_found_response(id string) string {
	return Response{
		id:    id
		error: ResponseError{
			code:    method_not_found.code
			message: method_not_found.message
		}
	}.encode()
}

fn test_client_legacy_fallback_uses_the_configured_versions() {
	mut transport := &MockTransport{
		incoming: [
			discover_not_found_response('1'),
			new_response(2, InitializeResult{
				protocol_version: '2025-06-18'
				capabilities:     '{}'
			}, ResponseError{}).encode(),
		]
	}
	mut client := new_client(transport, ClientConfig{
		protocol_version:   protocol_version_2026_07_28
		supported_versions: [protocol_version_2026_07_28, '2025-06-18']
	})
	assert client.initialize()!.protocol_version == '2025-06-18'
	handshake := decode_request(transport.sent[1])!
	assert handshake.method == 'initialize'
	assert handshake.decode_params[InitializeParams]()!.protocol_version == '2025-06-18'
}

fn test_client_without_a_legacy_version_reports_the_discover_error() {
	mut transport := &MockTransport{
		incoming: [discover_not_found_response('1')]
	}
	mut client := new_client(transport, ClientConfig{
		protocol_version:   protocol_version_2026_07_28
		supported_versions: [protocol_version_2026_07_28]
	})
	client.initialize() or {
		assert err.msg().contains(method_not_found.message)
		assert transport.sent.len == 1
		assert decode_request(transport.sent[0])!.method == 'server/discover'
		return
	}
	assert false, 'initialize must fail when the client has no legacy version'
}

// LegacyHttpExchange is what the legacy HTTP mock saw of one request.
struct LegacyHttpExchange {
	method  string
	version string
	session string
}

// serve_legacy_http answers the four requests of a fallback session as a server
// that predates 2026-07-28 and negotiates 2025-06-18. An empty `session_id`
// makes it a server without sessions.
fn serve_legacy_http(mut listener net.TcpListener, session_id string) []LegacyHttpExchange {
	mut seen := []LegacyHttpExchange{}
	for seen.len < 4 {
		mut conn := listener.accept() or { break }
		conn.set_read_timeout(5 * time.second)
		mut reader := io.new_buffered_reader(reader: conn)
		request := http.parse_request(mut reader) or {
			conn.close() or {}
			break
		}
		envelope := decode_envelope(request.data) or { MessageEnvelope{} }
		version := request.header.get_custom(mcp_protocol_version_header) or { '' }
		seen << LegacyHttpExchange{
			method:  envelope.method
			version: version
			session: request.header.get_custom(mcp_session_id_header) or { '' }
		}
		mut status := '200 OK'
		mut session_header := ''
		mut body := ''
		match envelope.method {
			'server/discover' {
				body = discover_not_found_response(envelope.id)
			}
			'initialize' {
				if session_id != '' {
					session_header = 'Mcp-Session-Id: ${session_id}\r\n'
				}
				body = '{"jsonrpc":"2.0","id":${envelope.id},"result":{"protocolVersion":"2025-06-18","capabilities":{},"serverInfo":{"name":"legacy","version":"1"}}}'
			}
			else {
				if version != '2025-06-18' {
					status = '400 Bad Request'
				} else if envelope.method == 'notifications/initialized' {
					status = '202 Accepted'
				} else {
					body = '{"jsonrpc":"2.0","id":${envelope.id},"result":{"tools":[]}}'
				}
			}
		}
		conn.write_string('HTTP/1.1 ${status}\r\nContent-Type: application/json\r\n${session_header}Content-Length: ${body.len}\r\nConnection: close\r\n\r\n${body}') or {}
		conn.close() or {}
	}
	return seen
}

fn check_http_fallback_negotiation(session_id string) ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	listener.set_accept_timeout(10 * time.second)
	port := listener.addr()!.port()!
	server := spawn serve_legacy_http(mut listener, session_id)
	mut client := connect_http('http://127.0.0.1:${port}/mcp', ClientConfig{
		protocol_version: protocol_version_2026_07_28
	})!
	mut failure := ''
	mut result := ''
	if response := client.request_message('tools/list', empty) {
		result = response.result
	} else {
		failure = err.msg()
	}
	listener.close() or {}
	seen := server.wait()
	assert failure == ''
	assert result == '{"tools":[]}'
	assert seen.map(it.method) == ['server/discover', 'initialize', 'notifications/initialized',
		'tools/list']
	// The handshake itself carries no version header; everything after it
	// carries the negotiated version, not the proposed one.
	assert seen.map(it.version) == [protocol_version_2026_07_28, '', '2025-06-18', '2025-06-18']
	assert seen.map(it.session) == ['', '', session_id, session_id]
}

fn test_client_http_fallback_sends_the_negotiated_version() {
	check_http_fallback_negotiation('session-1')!
}

fn test_client_http_fallback_sends_the_negotiated_version_without_a_session() {
	check_http_fallback_negotiation('')!
}

fn test_client_reinitializes_after_a_mid_session_downgrade() {
	unsupported := Response{
		id:    '1'
		error: ResponseError{
			code:    unsupported_protocol_version.code
			message: unsupported_protocol_version.message
			data:    '{"supported":["2025-11-25"],"requested":"2026-07-28"}'
		}
	}.encode()
	mut transport := &MockTransport{
		incoming: [
			new_response(2, DiscoverResult{
				supported_versions: [protocol_version_2025_11_25, protocol_version_2026_07_28]
				capabilities:       '{"tools":{}}'
			}, ResponseError{}).encode(),
			unsupported,
			new_response(3, InitializeResult{
				protocol_version: protocol_version
				capabilities:     '{}'
				server_info:      Implementation{
					name:    'legacy-server'
					version: '1'
				}
			}, ResponseError{}).encode(),
			new_response(1, map[string]string{
				'ok': 'yes'
			}, ResponseError{}).encode(),
		]
	}
	mut client := new_client(transport, ClientConfig{
		stateless_2026:   true
		protocol_version: protocol_version_2026_07_28
	})
	response := client.request_message('tools/list', empty)!
	assert response.error.code == 0
	methods := transport.sent.map(decode_request(it)!.method)
	// discover, the rejected request, the downgraded handshake, then the retry.
	assert methods == ['server/discover', 'tools/list', 'initialize', 'notifications/initialized',
		'tools/list']
	assert client.config.protocol_version == protocol_version
}

fn test_client_downgrade_updates_the_http_transport() {
	mut transport := new_http_transport('http://127.0.0.1:1/mcp', ClientConfig{
		protocol_version: protocol_version_2026_07_28
	})!
	mut client := new_client(transport, ClientConfig{
		protocol_version: protocol_version_2026_07_28
	})
	response := Response{
		id:    '1'
		error: ResponseError{
			code:    unsupported_protocol_version.code
			message: unsupported_protocol_version.message
			data:    '{"supported":["2025-11-25"],"requested":"2026-07-28"}'
		}
	}
	assert client.downgrade_to_supported(response)
	// The transport leaves stateless mode and forgets its version: only the
	// handshake that follows knows which one the server negotiates.
	if mut client.transport is HttpTransport {
		assert !client.transport.stateless_2026
		assert client.transport.protocol_version == ''
	} else {
		assert false, 'expected an HttpTransport'
	}
}

fn test_discover_meta_provides_server_info() {
	result := '{"supportedVersions":["2026-07-28"],"capabilities":{},"_meta":{"io.modelcontextprotocol/serverInfo":{"name":"demo","version":"1.2.3"}}}'
	info := server_info_from_discover(result)
	assert info.name == 'demo'
	assert info.version == '1.2.3'
	assert server_info_from_discover('{"supportedVersions":["2026-07-28"]}').name == ''
}

fn test_client_listen_returns_the_acknowledged_subset() {
	acknowledged := build_notification_message('notifications/subscriptions/acknowledged',
		'{"notifications":{"toolsListChanged":true},"_meta":{"io.modelcontextprotocol/subscriptionId":2}}')
	mut transport := &MockTransport{
		incoming: [
			discover_response_json(),
			acknowledged,
			Response{
				id:     '2'
				result: '{"_meta":{"io.modelcontextprotocol/subscriptionId":2}}'
			}.encode(),
		]
	}
	mut client := new_client(transport, ClientConfig{
		stateless_2026:   true
		protocol_version: protocol_version_2026_07_28
	})

	filter := client.listen(SubscriptionListenParams{
		notifications: SubscriptionFilter{
			tools_list_changed:     true
			prompts_list_changed:   true
			resources_list_changed: true
		}
	})!
	// The server acknowledged only what it honors.
	assert filter.tools_list_changed
	assert !filter.prompts_list_changed
	assert !filter.resources_list_changed

	// The notification is delivered, tagged with the subscription id.
	notifications := client.take_notifications()
	assert notifications.len == 1
	assert subscription_id_of(notifications[0]) or { '' } == '2'
}

fn test_client_listen_returns_on_the_acknowledgment_without_a_response() {
	// A live stdio subscription never answers the listen request: the
	// acknowledged notification alone must unblock `listen`, and nothing past
	// it may be consumed.
	mut transport := &MockTransport{
		incoming: [
			discover_response_json(),
			build_notification_message('notifications/subscriptions/acknowledged',
				'{"notifications":{"toolsListChanged":true},"_meta":{"io.modelcontextprotocol/subscriptionId":2}}'),
		]
	}
	mut client := new_client(transport, ClientConfig{
		stateless_2026:   true
		protocol_version: protocol_version_2026_07_28
	})

	filter := client.listen(SubscriptionListenParams{
		notifications: SubscriptionFilter{
			tools_list_changed: true
		}
	})!

	assert filter.tools_list_changed
	assert transport.incoming.len == 0
	// The acknowledgment is delivered like any other notification.
	notifications := client.take_notifications()
	assert notifications.len == 1
	assert subscription_id_of(notifications[0]) or { '' } == '2'
}

fn test_client_listen_requires_the_2026_protocol() {
	mut transport := &MockTransport{}
	mut client := new_client(transport, ClientConfig{})
	client.listen(SubscriptionFilter{}) or {
		assert err.msg().contains('2026-07-28')
		return
	}
	assert false
}

fn test_client_listen_returns_on_its_ack_without_a_final_response() {
	mut transport := &MockTransport{
		incoming: [discover_response_json(),
			encode_listen_acknowledged(SubscriptionFilter{ prompts_list_changed: true }, '99'),
			new_notification('notifications/tools/list_changed', empty_object).encode(),
			new_request(77, 'roots/list', empty_object).encode(),
			encode_listen_acknowledged(SubscriptionFilter{ tools_list_changed: true }, '2')]
	}
	mut client := new_client(transport, ClientConfig{
		protocol_version: protocol_version_2026_07_28
	})
	filter := client.listen(SubscriptionListenParams{
		notifications: SubscriptionFilter{ tools_list_changed: true }
	})!
	assert filter.tools_list_changed
	assert !filter.prompts_list_changed
	assert transport.incoming.len == 0
	assert client.take_notifications().len == 3
	assert client.take_requests()[0].id == '77'
	assert decode_request(transport.sent[1])!.id == '2'
	transport.incoming << new_response(3, empty_object, ResponseError{}).encode()
	assert client.request_message('tools/list', empty_object)!.error.code == 0
}

fn test_client_listen_reports_a_response_error_before_acknowledgment() {
	mut transport := &MockTransport{
		incoming: [discover_response_json(), new_response(2, empty, invalid_params).encode()]
	}
	mut client := new_client(transport, ClientConfig{
		protocol_version: protocol_version_2026_07_28
	})
	client.listen(SubscriptionListenParams{}) or {
		assert err.code() == invalid_params.code
		return
	}
	assert false, 'expected listen error'
}

fn test_client_listen_matches_a_numeric_subscription_id() {
	mut transport := &MockTransport{
		incoming: [discover_response_json(), build_notification_message(listen_acknowledged_method,
			'{"notifications":{"toolsListChanged":true},"_meta":{"io.modelcontextprotocol/subscriptionId":2}}')]
	}
	mut client := new_client(transport, ClientConfig{
		protocol_version: protocol_version_2026_07_28
	})
	assert client.listen(SubscriptionListenParams{
		notifications: SubscriptionFilter{ tools_list_changed: true }
	})!.tools_list_changed
}

fn test_client_listen_distinguishes_numeric_and_string_subscription_ids() {
	mut transport := &MockTransport{
		incoming: [discover_response_json(), build_notification_message(listen_acknowledged_method,
			'{"notifications":{"promptsListChanged":true},"_meta":{"io.modelcontextprotocol/subscriptionId":"2"}}'),
			build_notification_message(listen_acknowledged_method,
				'{"notifications":{"toolsListChanged":true},"_meta":{"io.modelcontextprotocol/subscriptionId":2}}')]
	}
	mut client := new_client(transport, ClientConfig{
		protocol_version: protocol_version_2026_07_28
	})
	filter := client.listen(SubscriptionListenParams{
		notifications: SubscriptionFilter{ tools_list_changed: true }
	})!
	assert filter.tools_list_changed
	assert !filter.prompts_list_changed
	assert transport.incoming.len == 0
	assert client.take_notifications().len == 2
	assert decode_request(transport.sent[1])!.id == '2'
}

fn test_client_listen_matches_typed_string_and_large_integer_ids() {
	for request_id, acknowledged_id in {
		'"2"':               '"2"'
		'"listen-2"':        '"listen\\u002d2"'
		'"listen\\u002d3"':  '"listen-3"'
		'"listen-\\"\\\\2"': '"listen-\\u0022\\u005c2"'
		'""':                '""'
		'9007199254740993':  '9007199254740993'
	} {
		unrelated_id := if request_id.starts_with('"') { '2' } else { '"9007199254740993"' }
		mut transport := &MockTransport{
			incoming: [
				build_notification_message(listen_acknowledged_method,
					'{"notifications":{"promptsListChanged":true},"_meta":{"io.modelcontextprotocol/subscriptionId":${unrelated_id}}}'),
				build_notification_message(listen_acknowledged_method,
					'{"notifications":{"promptsListChanged":true},"_meta":{"io.modelcontextprotocol/subscriptionId":9007199254740992}}'),
				build_notification_message(listen_acknowledged_method,
					'{"notifications":{"toolsListChanged":true},"_meta":{"io.modelcontextprotocol/subscriptionId":${acknowledged_id}}}'),
			]
		}
		mut client := new_client(transport, ClientConfig{})
		filter := client.wait_for_listen_ack(request_id)!
		assert filter.tools_list_changed
		assert !filter.prompts_list_changed
		assert transport.incoming.len == 0
		assert client.take_notifications().len == 3
	}
}

fn test_client_listen_rechecks_protocol_after_discovery_downgrade() {
	mut transport := &MockTransport{
		incoming: [Response{
			id:    '1'
			error: ResponseError{
				code: unsupported_protocol_version.code
				data: '{"supported":["2025-11-25"],"requested":"2026-07-28"}'
			}
		}.encode(), new_response(2, InitializeResult{ protocol_version: protocol_version },
			ResponseError{}).encode()]
	}
	mut client := new_client(transport, ClientConfig{
		protocol_version: protocol_version_2026_07_28
	})
	client.listen(SubscriptionListenParams{}) or {
		assert err.msg().contains('requires the 2026-07-28 protocol')
		assert transport.sent.len == 3
		assert !transport.sent.any(it.contains('subscriptions/listen'))
		return
	}
	assert false, 'expected protocol error after discovery downgrade'
}

fn test_external_stdio_client_returns_after_acknowledgment() {
	mut process := os.new_process(os.executable())
	process.set_args([stdio_listen_probe, 'client'])
	process.set_redirect_stdio()
	process.run()
	timer := time.new_stopwatch()
	mut timed_out := false
	for process.is_alive() {
		if timer.elapsed() >= 30 * time.second {
			timed_out = true
			process.signal_kill()
			break
		}
		time.sleep(time.millisecond)
	}
	process.wait()
	output := process.stdout_slurp() + process.stderr_slurp()
	code := process.code
	process.close()
	assert !timed_out, 'stdio listen did not return after acknowledgment: ${output}'
	assert code == 0, output
}

fn serve_stdio_listen_probe() ! {
	mut server := new_server(name: 'listen-regression', version: '1')
	server.add_tool(Tool{ name: 'ping' }, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('pong')
	})!
	server.serve_stdio()!
}

fn run_stdio_listen_probe() ! {
	mut client := connect_stdio(os.executable(), [stdio_listen_probe, 'server'], ClientConfig{
		protocol_version: protocol_version_2026_07_28
	})!
	defer { client.close() }
	filter := client.listen(SubscriptionListenParams{
		notifications: SubscriptionFilter{ tools_list_changed: true }
	})!
	if !filter.tools_list_changed {
		return error('the acknowledgment did not include the requested tools filter')
	}
	notifications := client.take_notifications()
	if notifications.len != 1 {
		return error('expected one notification after the acknowledgment, got ${notifications.len}')
	}
	if subscription_id_of(notifications[0]) or { '' } != '2' {
		return error('the notification did not carry subscription ID 2')
	}
	response := client.request_message('tools/list', empty_object)!
	if response.error.code != 0 || !response.result.contains('ping') {
		return error('the follow-up tools/list request did not return the ping tool: ${response}')
	}
}

fn test_subscription_id_accepts_strings_and_numbers_only() {
	for id, expected in {
		'"2"':              '2'
		'2':                '2'
		'"listen\\u002d2"': 'listen-2'
	} {
		notification := Notification{
			params: '{"_meta":{"io.modelcontextprotocol/subscriptionId":${id}}}'
		}
		assert subscription_id_of(notification) or { '' } == expected
	}
	for id in ['null', 'true', '{}', '[]'] {
		notification := Notification{
			params: '{"_meta":{"io.modelcontextprotocol/subscriptionId":${id}}}'
		}
		assert subscription_id_of(notification) == none
	}
}

fn test_split_json_payloads_reencodes_batched_envelopes() {
	body := '[{"jsonrpc":"2.0","method":"notifications/progress","params":{"progress":1}},' +
		'{"jsonrpc":"2.0","id":7,"method":"ping"},' +
		'{"jsonrpc":"2.0","id":7,"result":{"ok":true}}]'
	messages := split_json_payloads(body)!
	assert messages.len == 3
	assert decode_notification(messages[0])!.method == 'notifications/progress'
	request := decode_request(messages[1])!
	assert request.id == '7'
	assert request.method == 'ping'
	assert decode_response(messages[2])!.result == '{"ok":true}'
}

fn test_connect_validates_the_endpoint_and_builds_an_http_client() {
	if _ := connect('') {
		assert false, 'an empty endpoint must be rejected'
	} else {
		assert err.msg().contains('empty url')
	}
	if _ := connect('ftp://example.com/mcp') {
		assert false, 'a non-http endpoint must be rejected'
	} else {
		assert err.msg().contains('http://')
	}
	mut client := connect('http://127.0.0.1:1/mcp')!
	assert client.transport is HttpTransport
	client.close()
}

fn test_send_notification_writes_to_the_transport() {
	mut transport := &MockTransport{
		incoming: [
			new_response(1, InitializeResult{
				protocol_version: protocol_version
				capabilities:     '{}'
				server_info:      Implementation{
					name:    'mock-server'
					version: '1.0.0'
				}
			}, ResponseError{}).encode(),
		]
	}
	mut client := new_client(transport, ClientConfig{})
	client.initialize()!
	client.send_notification(new_notification('notifications/progress', {
		'progress': '1'
	}))!
	assert transport.sent.len == 3
	sent := decode_notification(transport.sent[2])!
	assert sent.method == 'notifications/progress'
	assert sent.params == '{"progress":"1"}'

	// The initialized notification is sent by the handshake itself.
	client.send_notification(new_notification('notifications/initialized', empty)) or {
		assert err.msg().contains('sent automatically')
		return
	}
	assert false, 'notifications/initialized must be rejected'
}

fn test_read_negotiated_version_reads_the_initialize_result() {
	body := new_response(1, InitializeResult{
		protocol_version: protocol_version_2026_07_28
		capabilities:     '{}'
		server_info:      Implementation{
			name:    's'
			version: '1'
		}
	}, ResponseError{}).encode()
	assert read_negotiated_version(body) == protocol_version_2026_07_28

	// Unreadable envelopes and results that are not InitializeResults yield ''.
	assert read_negotiated_version('not json') == ''
	assert read_negotiated_version('{"jsonrpc":"2.0","id":1,"result":"nope"}') == ''
	assert read_negotiated_version(new_response(1, map[string]string{
		'a': 'b'
	},
		ResponseError{}).encode()) == ''
}

fn test_client_listen_accepts_a_bare_subscription_filter() {
	mut transport := &MockTransport{
		incoming: [
			discover_response_json(),
			build_notification_message(listen_acknowledged_method,
				'{"notifications":{"toolsListChanged":true},"_meta":{"io.modelcontextprotocol/subscriptionId":2}}'),
		]
	}
	mut client := new_client(transport, ClientConfig{
		protocol_version: protocol_version_2026_07_28
	})
	filter := client.listen(SubscriptionFilter{
		tools_list_changed: true
	})!
	assert filter.tools_list_changed
	request := decode_request(transport.sent[1])!
	assert request.method == 'subscriptions/listen'
	assert request.params.contains('"toolsListChanged":true')
}

struct FailingWriter {}

fn (mut w FailingWriter) write(_ []u8) !int {
	return error('mcp test: the stdio writer is broken')
}

fn test_stdio_handler_drains_the_queue_when_a_write_fails() {
	mut server := new_server(name: 'drain', version: '1')
	work := chan string{cap: 4}
	work <- new_request(1, 'ping', empty).encode()
	work <- new_request(2, 'ping', empty).encode()
	work <- new_request(3, 'ping', empty).encode()
	work.close()
	mut output := &StdioOutput{
		writer: &FailingWriter{}
	}
	server.handle_stdio_messages(work, mut output, stdio_session_id, .stdio) or {
		assert err.msg().contains('stdio writer is broken')
		return
	}
	assert false, 'a failed write must end the stdio handler'
}

fn test_process_transport_close_closes_stdin_before_terminating() {
	marker := os.join_path(os.vtmp_dir(), 'mcp_graceful_${os.getpid()}.txt')
	os.rm(marker) or {}
	defer {
		os.rm(marker) or {}
	}
	mut transport := new_process_transport(os.executable(), [stdio_listen_probe, 'graceful', marker],
		0)!
	// close() ends a server that is still running a short time after its stdin was closed.
	// A busy machine can need longer than that to start the child, so wait until it runs.
	ready := transport.receive()!
	assert ready == graceful_exit_probe_ready
	transport.close()
	mut content := ''
	for _ in 0 .. 100 {
		content = os.read_file(marker) or { '' }
		if content != '' {
			break
		}
		time.sleep(10 * time.millisecond)
	}
	assert content == 'graceful-exit'
}

fn test_stdio_server_serves_a_process_until_its_input_ends() {
	request := new_request(1, 'ping', empty).encode()
	stdin_path := os.join_path(os.vtmp_dir(), 'mcp_stdio_${os.getpid()}.in')
	os.write_file(stdin_path, request + '\n')!
	defer {
		os.rm(stdin_path) or {}
	}
	mut process := os.new_process(os.executable())
	process.set_args([stdio_listen_probe, 'server'])
	process.set_stdin_path(stdin_path)
	process.set_redirect_stdio()
	process.run()
	timer := time.new_stopwatch()
	mut output := ''
	for process.is_alive() {
		output += process.stdout_read()
		if timer.elapsed() > 30 * time.second {
			process.signal_kill()
			break
		}
		time.sleep(time.millisecond)
	}
	output += process.stdout_read()
	process.wait()
	code := process.code
	process.close()
	assert code == 0, output
	assert decode_response(output.trim_space())!.result == '{}'
}

fn accept_modes_for(value string) AcceptModes {
	return parse_accept(http.new_header(key: .accept, value: value))
}

fn test_parse_accept_q_zero_refuses_a_media_type() {
	json_refused := accept_modes_for('application/json;q=0')
	assert !json_refused.json
	all_refused := accept_modes_for('*/*;q=0')
	assert !all_refused.json
	assert !all_refused.sse
}

fn test_parse_accept_specific_ranges_override_wildcards() {
	json_only := accept_modes_for('*/*;q=0, application/json')
	assert json_only.json
	assert !json_only.sse
	assert !json_only.prefers_sse()
	sse_only := accept_modes_for('application/json;q=0, */*')
	assert !sse_only.json
	assert sse_only.sse
	assert sse_only.prefers_sse()
}

fn test_parse_accept_prefers_the_higher_q_value() {
	sse_preferred := accept_modes_for('text/event-stream;q=0.9, application/json;q=0.5')
	assert sse_preferred.json
	assert sse_preferred.sse
	assert sse_preferred.prefers_sse()
	equal := accept_modes_for('application/json, text/event-stream')
	assert equal.json
	assert equal.sse
	assert !equal.prefers_sse()
}

fn test_client_2026_merges_reserved_meta_into_an_existing_meta() {
	mut transport := &MockTransport{}
	mut client := new_client(transport, ClientConfig{
		stateless_2026:   true
		protocol_version: protocol_version_2026_07_28
		client_info:      Implementation{
			name:    'c'
			version: '1'
		}
	})
	request := client.inject_stateless_meta(Request{
		id:     '1'
		method: 'tools/call'
		params: '{"name":"echo","_meta":{"progressToken":"tok-1"}}'
	})
	// A single `_meta` member: most JSON parsers keep only one of two and
	// silently drop the other.
	assert request.params.count('"_meta"') == 1, request.params
	meta := json.decode_standard[MetaParams](request.params)!
	assert meta.meta.protocol_version == protocol_version_2026_07_28
	assert meta.meta.progress_token.contains('tok-1')
	assert meta.meta.client_info.len != 0
	assert meta.meta.client_capabilities.len != 0
}

fn test_client_2026_retries_an_input_required_with_only_request_state() {
	mut transport := &MockTransport{
		incoming: [
			Response{
				id:     '2'
				result: '{"supportedVersions":["2026-07-28"],"capabilities":"{}"}'
			}.encode(),
			Response{
				id:     '1'
				result: '{"resultType":"input_required","requestState":"retry-later"}'
			}.encode(),
			Response{
				id:     '3'
				result: '{"resultType":"complete","content":[]}'
			}.encode(),
		]
	}
	mut client := new_client(transport, ClientConfig{
		stateless_2026:   true
		protocol_version: protocol_version_2026_07_28
	})
	reply := client.request_message('tools/call', ToolCallParams{
		name:      'x'
		arguments: '{}'
	})!
	assert reply.error.code == 0
	assert transport.sent.len == 3
	first := decode_request(transport.sent[1])!
	retry := decode_request(transport.sent[2])!
	assert first.id == '1'
	assert retry.id == '3'
	assert retry.id != first.id
	assert retry.params.contains('"requestState":"retry-later"')
	assert !retry.params.contains('"inputResponses"')
}

fn test_client_2026_rejects_an_unknown_result_type() {
	mut transport := &MockTransport{
		incoming: [
			Response{
				id:     '2'
				result: '{"supportedVersions":["2026-07-28"],"capabilities":"{}"}'
			}.encode(),
			Response{
				id:     '1'
				result: '{"resultType":"bogus","tools":[]}'
			}.encode(),
		]
	}
	mut client := new_client(transport, ClientConfig{
		stateless_2026:   true
		protocol_version: protocol_version_2026_07_28
	})
	mut rejected := false
	client.request_message('tools/list', empty) or {
		rejected = true
		assert err.msg().contains('resultType')
	}
	assert rejected
}

fn test_http_error_response_reports_the_status() {
	mut header := http.new_header()
	header.set(.content_type, 'application/json')
	header.set(.www_authenticate, 'Bearer resource_metadata="http://127.0.0.1/.well-known/oauth-protected-resource"')
	response := http.Response{
		status_code: 401
		body:        '{"error":"invalid_token"}'
		header:      header
	}
	mut reported := false
	error_response_messages(response) or {
		reported = true
		assert err.msg().contains('HTTP 401')
		assert err.msg().contains('WWW-Authenticate')
		assert err.msg().contains('invalid_token')
	}
	assert reported

	// A 4xx carrying a real JSON-RPC error keeps it as the answer.
	error_response := http.Response{
		status_code: 400
		body:        '{"jsonrpc":"2.0","id":1,"error":{"code":-32600,"message":"Invalid Request"}}'
		header:      header
	}
	messages := error_response_messages(error_response)!
	assert messages.len == 1
	assert decode_response(messages[0])!.error.code == invalid_request.code
}
