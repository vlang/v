module mcp

import io
import json2 as json
import net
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
		'noisy-before-read' {
			logged := chan bool{cap: 1}
			spawn write_probe_log(logged)
			// Release a blocked parent write even if stderr is never drained.
			mut ready := false
			select {
				_ := <-logged {
					ready = true
				}
				3 * time.second {
				}
			}
			request := os.get_raw_line()
			println(if ready { request.trim_space().len.str() } else { 'stderr blocked' })
			flush_stdout()
		}
		'noisy' {
			eprintln('start-of-log' + 'x'.repeat(2 * 1024 * 1024) + 'end-of-log')
			println(graceful_exit_probe_ready)
			flush_stdout()
		}
		'oversized' {
			println('x'.repeat(12 * 1024))
			println('{"jsonrpc":"2.0","method":"ping"}')
		}
		'graceful' { run_graceful_exit_probe(os.args[3] or { '' }) or { panic(err) } }
		else { panic('expected server or client mode') }
	}
	exit(0)
}

fn write_probe_log(logged chan bool) {
	eprintln('x'.repeat(2 * 1024 * 1024) + 'end-of-log')
	logged <- true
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
	// A final log burst should not prevent graceful shutdown.
	eprintln('x'.repeat(2 * 1024 * 1024))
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

fn test_sse_parser_reads_events_split_across_chunks() {
	body := ': keep-alive\r\n\r\nevent: message\r\n' +
		'data: {"jsonrpc":"2.0","method":"notifications/progress",\r\n' +
		'data: "params":{"progress":0.5}}\r\n\r\n' + 'data: {"jsonrpc":"2.0","id":1,"result":true}\r' +
		'\rdata: {"jsonrpc":"2.0","id":2,"result":false}\n'
	for size in [1, 2, 3, 7, body.len] {
		mut parser := SseParser{}
		mut messages := []string{}
		for start := 0; start < body.len; start += size {
			end := if start + size < body.len { start + size } else { body.len }
			parser.feed(body[start..end], mut messages)!
		}
		parser.finish(mut messages)!
		assert messages.len == 3, 'chunk size ${size}'
		assert decode_notification(messages[0])!.params == '{"progress":0.5}'
		assert decode_response(messages[1])!.result == 'true'
		assert decode_response(messages[2])!.result == 'false'
	}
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
	// The retry is a new request: it takes id 3, after the caller's 1 and the
	// discover probe's 2.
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
			// The retry is a new request, with an id of its own.
			new_response(4, map[string]string{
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
	work := chan StdioWork{cap: 4}
	for id in 1 .. 4 {
		work <- StdioWork{
			raw: new_request(id, 'ping', empty).encode()
		}
	}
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

fn test_process_transport_drains_stderr_while_sending_a_large_frame() ! {
	mut transport := new_process_transport(os.executable(), [stdio_listen_probe, 'noisy-before-read'], 0)!
	defer { transport.close() }
	transport.deadline = time.sys_mono_now() + u64(8 * time.second)
	message := 'x'.repeat(2 * 1024 * 1024)
	transport.send(message)!
	assert transport.receive()! == message.len.str()
}

fn test_process_transport_drains_stderr_and_keeps_recent_diagnostics() ! {
	mut transport := new_process_transport(os.executable(), [stdio_listen_probe, 'noisy'], 0)!
	defer { transport.close() }
	transport.deadline = time.sys_mono_now() + u64(5 * time.second)
	assert transport.receive()! == graceful_exit_probe_ready
	transport.receive() or {
		assert err.msg().contains('process exited')
		assert err.msg().ends_with('end-of-log')
		assert !err.msg().contains('start-of-log')
		assert err.msg().len < 8192
		return
	}
	assert false, 'expected process exit'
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

// ScriptedTransport answers each request with the next body scripted for its
// method, echoing the request id, and with -32601 when none is left.
struct ScriptedTransport {
mut:
	script map[string][]string
	sent   []string
	queue  []string
}

fn (mut t ScriptedTransport) send(message string) ! {
	t.sent << message
	envelope := decode_envelope(message)!
	if envelope.method == '' || is_notification_id(envelope.id) {
		return
	}
	mut bodies := t.script[envelope.method] or { []string{} }
	body := if bodies.len == 0 {
		'"error":{"code":-32601,"message":"Method not found"}'
	} else {
		bodies[0]
	}
	if bodies.len != 0 {
		t.script[envelope.method] = bodies[1..].clone()
	}
	t.queue << '{"jsonrpc":"2.0","id":${envelope.id},${body}}'
}

fn (mut t ScriptedTransport) receive() !string {
	if t.queue.len == 0 {
		return error('no messages queued in ScriptedTransport')
	}
	message := t.queue[0]
	t.queue.delete(0)
	return message
}

fn (mut t ScriptedTransport) close() {}

fn (t &ScriptedTransport) sent_methods() []string {
	return t.sent.map(decode_envelope(it) or { MessageEnvelope{} }.method)
}

const scripted_discover = '"result":{"resultType":"complete","supportedVersions":["2026-07-28"],"capabilities":{"tools":{}},"_meta":{"io.modelcontextprotocol/serverInfo":{"name":"demo","version":"1.2.3"}}}'
const scripted_initialize = '"result":{"protocolVersion":"2025-11-25","capabilities":{},"serverInfo":{"name":"legacy","version":"9"}}'
const scripted_unsupported = '"error":{"code":-32022,"message":"Unsupported protocol version","data":{"supported":["2025-11-25"],"requested":"2026-07-28"}}'

fn scripted_client(script map[string][]string, config ClientConfig) (&ScriptedTransport, Client) {
	mut transport := &ScriptedTransport{
		script: script.clone()
	}
	mut cfg := config
	cfg.protocol_version = protocol_version_2026_07_28
	return transport, new_client(transport, cfg)
}

fn test_client_2026_merges_reserved_keys_into_the_callers_meta() {
	mut transport, mut client := scripted_client({
		'server/discover': [scripted_discover]
		'tools/call':      [
			'"result":{"resultType":"input_required","requestState":"s"}',
			'"result":{"resultType":"complete","content":[]}',
		]
	}, ClientConfig{})
	client.send_request(Request{
		id:     '7'
		method: 'tools/call'
		params: '{"name":"echo","_meta":{"progressToken":"tok-1","io.modelcontextprotocol/clientInfo":{"name":"mine","version":"0"}}}'
	})!
	for raw in transport.sent[1..] {
		params := decode_envelope(raw)!.params
		// One `_meta` member, holding the caller's keys and the reserved ones,
		// on the first request and on its retry.
		assert params.count('"_meta"') == 1, params
		meta := json.decode_standard[map[string]json.Any](params)!['_meta']!.as_map()
		assert meta['progressToken']!.str() == 'tok-1'
		assert meta[meta_protocol_version_key]!.str() == protocol_version_2026_07_28
		assert meta[meta_client_capabilities_key]!.json_str() == '{}'
		// A reserved key the caller set is kept as is, not duplicated.
		assert params.count(meta_client_info_key) == 1
		assert meta[meta_client_info_key]!.as_map()['name']!.str() == 'mine'
	}
	// Params whose `_meta` is empty get the keys inside it.
	request := client.inject_stateless_meta(Request{
		method: 'tools/list'
		params: '{"_meta": { }}'
	})
	assert request.params.count('"_meta"') == 1
	assert request.params.contains(meta_protocol_version_key)
	json.decode_standard[json.Any](request.params)!
}

fn test_client_2026_meta_merge_ignores_values_spelled_like_keys() {
	_, mut client := scripted_client({}, ClientConfig{
		traceparent: '00-0af7651916cd43dd8448eb211c80319c-b7ad6b7169203331-01'
	})
	// A tool named `_meta` comes before the caller's own `_meta` object.
	request := client.inject_stateless_meta(Request{
		method: 'tools/call'
		params: '{"name":"_meta","arguments":{},"_meta":{"progressToken":1}}'
	})
	assert request.params.count('"_meta":') == 1, request.params
	meta := json.decode_standard[map[string]json.Any](request.params)!['_meta']!.as_map()
	assert meta['progressToken']!.int() == 1
	assert meta[meta_protocol_version_key]!.str() == protocol_version_2026_07_28
	// A caller `_meta` value equal to a reserved key name does not hide it.
	traced := client.inject_stateless_meta(Request{
		method: 'tools/list'
		params: '{"_meta":{"note":"traceparent"}}'
	})
	traced_meta := json.decode_standard[map[string]json.Any](traced.params)!['_meta']!.as_map()
	assert traced_meta['note']!.str() == 'traceparent'
	assert traced_meta['traceparent']!.str().starts_with('00-0af7')
}

fn test_client_2026_meta_merge_replaces_a_meta_that_is_not_an_object() {
	_, mut client := scripted_client({}, ClientConfig{})
	for params in ['{"_meta":null}', '{"a":1,"_meta":null}', '{"_meta" : "x" ,"a":[1,{"b":"}"}]}',
		'{"a":{"_meta":2},"_meta":[1,"]"],"b":true}', '{"a":1, "_meta":42 }'] {
		request := client.inject_stateless_meta(Request{
			method: 'tools/list'
			params: params
		})
		assert request.params.count('"_meta"') == 1 + params.count('{"_meta":2}'), request.params
		decoded := json.decode_standard[map[string]json.Any](request.params)!
		meta := decoded['_meta']!.as_map()
		assert meta[meta_protocol_version_key]!.str() == protocol_version_2026_07_28, request.params
		original := json.decode_standard[map[string]json.Any](params)!
		for key, value in original {
			if key != '_meta' {
				assert decoded[key]!.json_str() == value.json_str(), request.params
			}
		}
		assert decoded.len == original.len, request.params
	}
}

fn test_find_top_level_key_matches_member_names_only() {
	assert find_top_level_key('"a":"traceparent","b":1', 'traceparent') == -1
	assert find_top_level_key('"a":"x","traceparent":1', 'traceparent') == 21
	assert find_top_level_key(' "traceparent" : 1', 'traceparent') == 14
	assert find_top_level_key('"a":{"traceparent":1}', 'traceparent') == -1
	assert find_top_level_key('"a":["x","traceparent"]', 'traceparent') == -1
	// An escaped backslash ends the string; an escaped quote does not.
	assert find_top_level_key('"a":"\\\\","traceparent":1', 'traceparent') == 22
	assert find_top_level_key('"a":"\\",\\"traceparent\\":1"', 'traceparent') == -1
	assert has_top_level_result_type('{"description":"resultType"}') == false
	assert has_top_level_result_type('{"description":"x","resultType":"complete"}')
}

fn test_client_2026_mrtr_retries_with_new_ids_and_echoes_request_state() {
	mut transport, mut client := scripted_client({
		'server/discover': [scripted_discover]
		'tools/call':      [
			'"result":{"resultType":"input_required","inputRequests":{"r":{"method":"roots/list"}},"requestState":"S1"}',
			'"result":{"resultType":"input_required","requestState":""}',
			'"result":{"resultType":"input_required","requestState":"retry-later"}',
			'"result":{"resultType":"complete","content":[]}',
		]
	}, ClientConfig{
		roots_handler: fn () string {
			return '{"roots":[]}'
		}
	})
	reply := client.send_request(new_request(10, 'tools/call', ToolCallParams{ name: 'x' }))!
	assert reply.result.contains('"complete"')
	calls := transport.sent[1..].map(decode_request(it)!)
	assert calls.map(it.id) == ['10', '2', '3', '4']
	assert reply.id == '4'
	assert calls[1].params.contains('"inputResponses":{"r":{"roots":[]}}')
	assert calls[1].params.contains('"requestState":"S1"')
	// A state-only result is retried with just the state, even an empty one.
	assert !calls[2].params.contains('inputResponses')
	assert calls[2].params.contains('"requestState":""')
	assert calls[3].params.contains('"requestState":"retry-later"')
	assert !calls[3].params.contains('S1')
}

fn test_client_2026_rejects_invalid_and_unknown_result_types() {
	_, mut client := scripted_client({
		'server/discover': [scripted_discover]
		'tools/call':      ['"result":{"resultType":"input_required"}']
		'tools/list':      ['"result":{"resultType":"bogus","tools":[]}',
			'"result":{"resultType":"task","taskId":"t"}']
	}, ClientConfig{})
	if _ := client.request_message('tools/call', ToolCallParams{ name: 'x' }) {
		assert false, 'expected an error'
	} else {
		assert err.msg().contains('without inputRequests or requestState')
	}
	if _ := client.request_message('tools/list', empty) {
		assert false, 'expected an error'
	} else {
		assert err.msg().contains('unrecognized resultType `bogus`')
	}
	if _ := client.request_message('tools/list', empty) {
		assert false, 'expected an error'
	} else {
		assert err.msg().contains('unrecognized resultType `task`')
	}
	// A client that declares the tasks extension accepts its result type.
	_, mut tasks := scripted_client({
		'server/discover': [scripted_discover]
		'tools/call':      ['"result":{"resultType":"task","taskId":"t"}']
	}, ClientConfig{
		capabilities: '{"extensions":{"io.modelcontextprotocol/tasks":{}}}'
	})
	reply := tasks.request_message('tools/call', ToolCallParams{ name: 'x' })!
	assert reply.result.contains('"taskId"')
}

fn test_client_2026_rejects_a_result_type_that_is_not_a_string() {
	_, mut client := scripted_client({
		'server/discover': [scripted_discover]
		'tools/call':      ['"result":{"resultType":5}', '"result":{"resultType":null}']
		'tools/list':      ['"result":{"resultType":"compl\\u0065te","tools":[]}']
	}, ClientConfig{})
	for _ in 0 .. 2 {
		if _ := client.request_message('tools/call', ToolCallParams{ name: 'x' }) {
			assert false, 'expected an error'
		} else {
			assert err.msg().contains('unrecognized resultType'), err.msg()
		}
	}
	// An escaped string is still read as the kind it spells.
	reply := client.request_message('tools/list', empty)!
	assert reply.result.contains('"tools"')
}

fn test_result_type_of_reads_present_values() {
	assert result_type_of('{"resultType":"input_required"}') == result_type_input_required
	assert result_type_of('{"resultType":5}') == '5'
	assert result_type_of('{"resultType":{"a":1}}') != result_type_complete
}

fn test_client_2026_reads_server_info_from_discover() {
	_, mut client := scripted_client({
		'server/discover': [scripted_discover]
	}, ClientConfig{})
	result := client.initialize()!
	assert result.server_info.name == 'demo'
	assert result.server_info.version == '1.2.3'
	_, mut anonymous := scripted_client({
		'server/discover': ['"result":{"supportedVersions":["2026-07-28"],"capabilities":{}}']
	}, ClientConfig{})
	assert anonymous.initialize()!.server_info.name == ''
	// A malformed top-level member does not hide the reserved one.
	for other in ['"x"', '{"name":5}'] {
		mixed := '{"serverInfo":${other},"_meta":{"io.modelcontextprotocol/serverInfo":{"name":"demo","version":"1"}}}'
		assert server_info_from_discover(mixed).name == 'demo'
	}
	assert server_info_from_discover('{"serverInfo":{"name":"top","version":"2"}}').name == 'top'
}

fn test_client_2026_only_falls_back_to_a_version_it_supports() {
	mut transport, mut client := scripted_client({
		'server/discover': [
			'"error":{"code":-32022,"message":"Unsupported protocol version","data":{"supported":["2099-01-01"],"requested":"2026-07-28"}}',
		]
	}, ClientConfig{})
	if _ := client.initialize() {
		assert false, 'expected an error'
	} else {
		assert err.code() == unsupported_protocol_version.code
	}
	assert transport.sent_methods() == ['server/discover']
	// A 2025-11-25 server is skipped too when the client does not list it.
	mut legacy_transport, mut modern_only := scripted_client({
		'server/discover': [scripted_unsupported]
	}, ClientConfig{
		supported_versions: [protocol_version_2026_07_28]
	})
	if _ := modern_only.initialize() {
		assert false, 'expected an error'
	} else {
		assert err.code() == unsupported_protocol_version.code
	}
	assert legacy_transport.sent_methods() == ['server/discover']
}

fn test_client_2026_falls_back_to_initialize_on_any_legacy_probe_error() {
	for probe_error in ['"error":{"code":-32601,"message":"Method not found"}',
		'"error":{"code":-32602,"message":"Invalid params"}',
		'"error":{"code":-32002,"message":"Server not initialized"}'] {
		mut transport, mut client := scripted_client({
			'server/discover': [probe_error]
			'initialize':      [scripted_initialize]
			'tools/list':      ['"result":{"tools":[]}']
		}, ClientConfig{})
		result := client.initialize()!
		assert result.server_info.name == 'legacy'
		assert !client.is_stateless_2026()
		client.request_message('tools/list', empty)!
		assert transport.sent_methods() == ['server/discover', 'initialize', 'notifications/initialized',
			'tools/list']
		assert decode_request(transport.sent[1])!.decode_params[InitializeParams]()!.protocol_version == protocol_version_2025_11_25
		assert !transport.sent[3].contains('_meta')
	}
	// A modern error other than -32022 is the answer, not a reason to fall back.
	mut transport, mut client := scripted_client({
		'server/discover': ['"error":{"code":-32021,"message":"Missing required client capability"}']
	}, ClientConfig{})
	if _ := client.initialize() {
		assert false, 'expected an error'
	} else {
		assert err.code() == missing_required_client_capability.code
	}
	assert transport.sent_methods() == ['server/discover']
}

fn test_client_2026_runs_initialize_after_a_mid_session_downgrade() {
	mut transport, mut client := scripted_client({
		'server/discover': [scripted_discover]
		'tools/list':      [scripted_unsupported, '"result":{"tools":[]}']
		'initialize':      [scripted_initialize]
	}, ClientConfig{})
	client.initialize()!
	reply := client.request_message('tools/list', empty)!
	assert reply.error.code == 0
	assert transport.sent_methods() == ['server/discover', 'tools/list', 'initialize',
		'notifications/initialized', 'tools/list']
	retry := decode_request(transport.sent[4])!
	assert retry.id != decode_request(transport.sent[1])!.id
	assert !retry.params.contains('_meta')
}

struct DenyHandler {
	body         string
	content_type string
	status       http.Status
}

fn (h DenyHandler) handle(_ http.Request) http.Response {
	mut resp := http.new_response(status: h.status, body: h.body)
	resp.header.set(.content_type, h.content_type)
	resp.header.set(.www_authenticate, 'Bearer resource_metadata="http://x/.well-known/oauth-protected-resource"')
	return resp
}

fn deny_server(handler DenyHandler) !&http.Server {
	mut host := &http.Server{
		addr:                 '127.0.0.1:0'
		handler:              handler
		accept_timeout:       100 * time.millisecond
		show_startup_message: false
	}
	spawn host.listen_and_serve()
	host.wait_till_running(max_retries: 500, retry_period_ms: 10)!
	return host
}

fn test_http_client_reports_an_http_401_with_its_challenge() {
	for content_type, body in {
		'application/json': '{"error":"invalid_token","error_description":"missing bearer token"}'
		'text/plain':       'Unauthorized'
	} {
		mut host := deny_server(DenyHandler{
			status:       .unauthorized
			content_type: content_type
			body:         body
		})!
		url := 'http://${host.addr}/mcp'
		mut legacy := connect(url)!
		if _ := legacy.initialize() {
			assert false, 'expected an error'
		} else {
			assert err is HttpStatusError
			assert err.code() == 401
			assert err.msg().contains('HTTP 401')
			assert err.msg().contains('resource_metadata=')
		}
		mut modern := connect_2026(url, ClientConfig{})!
		if _ := modern.request_message('tools/list', empty) {
			assert false, 'expected an error'
		} else {
			assert err is HttpStatusError, err.msg()
			status := err as HttpStatusError
			assert status.status == 401
			assert status.www_authenticate.starts_with('Bearer ')
		}
		host.close()
	}
	// A JSON-RPC error under a 4xx status is still the answer.
	mut host := deny_server(DenyHandler{
		status:       .bad_request
		content_type: 'application/json'
		body:         '{"jsonrpc":"2.0","id":1,"error":{"code":-32021,"message":"Missing required client capability"}}'
	})!
	mut modern := connect_2026('http://${host.addr}/mcp', ClientConfig{})!
	if _ := modern.initialize() {
		assert false, 'expected an error'
	} else {
		assert err.code() == missing_required_client_capability.code
	}
	host.close()
}

fn test_http_client_reports_a_401_with_a_json_rpc_body_as_an_http_error() {
	for status in [http.Status.unauthorized, .forbidden] {
		mut host := deny_server(DenyHandler{
			status:       status
			content_type: 'application/json'
			body:         '{"jsonrpc":"2.0","id":null,"error":{"code":-32001,"message":"Unauthorized"}}'
		})!
		url := 'http://${host.addr}/mcp'
		mut legacy := connect(url)!
		if _ := legacy.initialize() {
			assert false, 'expected an error'
		} else {
			assert err is HttpStatusError, err.msg()
			http_error := err as HttpStatusError
			assert http_error.status == int(status)
			assert http_error.www_authenticate.starts_with('Bearer ')
			assert http_error.rpc_error.code == -32001
			assert err.msg().contains('HTTP ${int(status)}'), err.msg()
			assert err.msg().contains('Unauthorized'), err.msg()
			assert err.msg().contains('resource_metadata='), err.msg()
		}
		// The probe of a 2026-07-28 client takes it as an authorization
		// failure, not as the answer of a legacy server.
		mut modern := connect_2026(url, ClientConfig{})!
		if _ := modern.initialize() {
			assert false, 'expected an error'
		} else {
			assert err is HttpStatusError, err.msg()
			assert err.code() == int(status)
		}
		assert modern.is_stateless_2026()
		host.close()
	}
}

struct DenyListenHandler {
	status http.Status
	body   string
}

fn (h DenyListenHandler) handle(req http.Request) http.Response {
	envelope := decode_envelope(req.data) or { MessageEnvelope{} }
	if envelope.method != 'subscriptions/listen' {
		mut resp := http.new_response(
			body: new_response(1, DiscoverResult{
				supported_versions: [protocol_version_2026_07_28]
				capabilities:       '{"tools":{"listChanged":true}}'
			}, ResponseError{}).encode().replace('"id":1', '"id":${envelope.id}')
		)
		resp.header.set(.content_type, 'application/json')
		return resp
	}
	mut resp := http.new_response(
		status: h.status
		body:   h.body.replace('ID', envelope.id)
	)
	if h.body != '' {
		resp.header.set(.content_type, 'application/json')
	}
	resp.header.set(.www_authenticate, 'Bearer resource_metadata="http://x/.well-known/oauth-protected-resource"')
	return resp
}

fn test_http_client_listen_reports_an_authorization_failure_with_its_challenge() {
	for status in [http.Status.unauthorized, .forbidden] {
		for body in [
			'{"jsonrpc":"2.0","id":ID,"error":{"code":-32001,"message":"Unauthorized"}}',
			'',
		] {
			mut host := &http.Server{
				addr:                 '127.0.0.1:0'
				handler:              DenyListenHandler{
					status: status
					body:   body
				}
				accept_timeout:       100 * time.millisecond
				show_startup_message: false
			}
			spawn host.listen_and_serve()
			host.wait_till_running(max_retries: 500, retry_period_ms: 10)!
			mut client := connect_2026('http://${host.addr}/mcp', ClientConfig{})!
			if _ := client.listen(SubscriptionListenParams{
				notifications: SubscriptionFilter{
					tools_list_changed: true
				}
			})
			{
				assert false, 'expected an error'
			} else {
				assert err is HttpStatusError, err.msg()
				http_error := err as HttpStatusError
				assert http_error.status == int(status)
				assert http_error.www_authenticate.contains('resource_metadata='), err.msg()
				assert http_error.rpc_error.code == if body == '' { 0 } else { -32001 }
				assert err.msg().contains('HTTP ${int(status)}'), err.msg()
			}
			client.close()
			host.close()
		}
	}
}

fn test_http_timeouts_are_described() {
	timeout := IError(TransportTimeoutError{})
	assert timeout.msg() != ''
	assert timeout.code() == net.err_timed_out_code
	mut transport := new_http_transport('http://127.0.0.1:1/mcp', ClientConfig{})!
	// Without a deadline armed, as for a notification, net's timeout passes.
	unarmed := transport.post_failure(net.err_timed_out)
	assert unarmed !is TransportTimeoutError
	assert unarmed.msg() == net.err_timed_out.msg()
	assert unarmed.code() == net.err_timed_out_code
	transport.timeout = time.second
	assert transport.post_failure(net.err_timed_out) is TransportTimeoutError
	other := error_with_code('refused', 61)
	assert transport.post_failure(other).msg() == 'refused'
}

// stdio_script runs a shell script as a stdio server that logs what it reads
// into a file of its own.
fn stdio_script(name string, script string, config ClientConfig) !(Client, string) {
	log := os.join_path(os.vtmp_dir(), 'mcp_client_${name}_${os.getpid()}.log')
	os.rm(log) or {}
	client := connect_stdio('/bin/sh', ['-c', script, 'sh', log], config)!
	return client, log
}

fn test_stdio_client_times_out_and_cancels_the_request() {
	$if windows {
		return
	}
	discover := '{"jsonrpc":"2.0","id":2,"result":{"supportedVersions":["2026-07-28"],"capabilities":{}}}'
	late := '{"jsonrpc":"2.0","id":1,"result":{"tools":[{"name":"late"}]}}'
	answer := '{"jsonrpc":"2.0","id":3,"result":{"tools":[]}}'
	// The server answers the probe, logs the request and its cancellation,
	// answers the cancelled request late anyway, then answers the next one.
	script := "read l; echo '${discover}'; read a; read b; echo \"\$a\" > \"\$1\"; echo \"\$b\" >> \"\$1\"; echo '${late}'; read c; echo '${answer}'; cat > /dev/null"
	mut client, log := stdio_script('timeout', script,
		protocol_version: protocol_version_2026_07_28
		request_timeout:  time.hour
	)!
	started := time.now()
	if _ := client.request_message('tools/list', empty, timeout: 300 * time.millisecond) {
		assert false, 'expected an error'
	} else {
		assert err is RequestTimeoutError
		assert err.msg().contains('request 1 got no response')
	}
	assert time.since(started) < 10 * time.second
	// The late answer to the cancelled request is dropped, not taken for this one.
	reply := client.request_message('tools/list', empty)!
	assert reply.id == '3'
	assert reply.result == '{"tools":[]}'
	assert client.pending_responses.len == 0
	assert client.timed_out.len == 0
	client.close()
	logged := os.read_file(log)!
	os.rm(log) or {}
	assert logged.contains('"method":"tools/list"')
	assert logged.contains('{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":1,"reason":"Request timed out"}}')
}

fn test_stdio_client_deadline_holds_while_the_server_floods_notifications() {
	$if windows {
		return
	}
	// The probe is sent after the request took id 1.
	discover := '{"jsonrpc":"2.0","id":2,"result":{"supportedVersions":["2026-07-28"],"capabilities":{}}}'
	progress := '{"jsonrpc":"2.0","method":"notifications/progress","params":{"progressToken":1,"progress":1}}'
	// The server never answers the request, but keeps stdout full of
	// notifications until it reads the cancellation.
	script := "read l; echo '${discover}'; read a; yes '${progress}' & read b; echo \"\$b\" > \"\$1\"; kill \$!; cat > /dev/null"
	mut client, log := stdio_script('flood', script,
		protocol_version: protocol_version_2026_07_28
		request_timeout:  200 * time.millisecond
	)!
	started := time.now()
	if _ := client.request_message('tools/list', empty) {
		assert false, 'expected an error'
	} else {
		assert err is RequestTimeoutError, err.msg()
	}
	assert time.since(started) < 5 * time.second
	assert client.notifications.len > 0
	client.close()
	logged := os.read_file(log)!
	os.rm(log) or {}
	assert logged.contains('"method":"notifications/cancelled"')
	assert logged.contains('"requestId":1')
}

fn test_stdio_client_bounds_the_ids_of_timed_out_requests() {
	$if windows {
		return
	}
	discover := '{"jsonrpc":"2.0","id":2,"result":{"supportedVersions":["2026-07-28"],"capabilities":{}}}'
	// The server honours every cancellation and never answers.
	mut client, log := stdio_script('bound', "read l; echo '${discover}'; cat > /dev/null",
		protocol_version: protocol_version_2026_07_28
		request_timeout:  time.hour
	)!
	// Requests take ids 1, 3, 4, ..., max_timed_out_ids + 4; the probe took 2.
	for _ in 0 .. max_timed_out_ids + 3 {
		if _ := client.request_message('tools/list', empty, timeout: time.millisecond) {
			assert false, 'expected an error'
		} else {
			assert err is RequestTimeoutError, err.msg()
		}
	}
	assert client.timed_out.len == max_timed_out_ids
	// The oldest ids went first.
	for gone in ['1', '3', '4'] {
		assert gone !in client.timed_out
	}
	assert '5' in client.timed_out
	assert '${max_timed_out_ids + 4}' in client.timed_out
	client.close()
	os.rm(log) or {}
}

fn test_stdio_client_falls_back_to_initialize_when_the_probe_times_out() {
	$if windows {
		return
	}
	initialized := '{"jsonrpc":"2.0","id":2,"result":{"protocolVersion":"2025-11-25","capabilities":{},"serverInfo":{"name":"slow","version":"1"}}}'
	// The probe and its cancellation get no answer; initialize does.
	mut client, log := stdio_script('probe',
		"read a; read b; read c; echo \"\$b\" > \"\$1\"; echo '${initialized}'; cat >> \"\$1\"",
		protocol_version: protocol_version_2026_07_28
		request_timeout:  300 * time.millisecond
	)!
	result := client.initialize()!
	assert result.server_info.name == 'slow'
	assert !client.is_stateless_2026()
	client.close()
	logged := os.read_file(log)!
	os.rm(log) or {}
	assert logged.contains('"method":"notifications/cancelled","params":{"requestId":1,')
	assert logged.contains('notifications/initialized')
}

// SlowHandler answers `server/discover` at once and every other request late.
struct SlowHandler {}

fn (h SlowHandler) handle(req http.Request) http.Response {
	envelope := decode_envelope(req.data) or { MessageEnvelope{} }
	if envelope.method != 'server/discover' {
		time.sleep(time.second)
	}
	mut resp := http.new_response(
		body: '{"jsonrpc":"2.0","id":${envelope.id},"result":{"supportedVersions":["2026-07-28"],"capabilities":{}}}'
	)
	resp.header.set(.content_type, 'application/json')
	return resp
}

fn test_http_client_times_out_a_request() {
	mut host := &http.Server{
		addr:                 '127.0.0.1:0'
		handler:              SlowHandler{}
		accept_timeout:       100 * time.millisecond
		show_startup_message: false
	}
	spawn host.listen_and_serve()
	host.wait_till_running(max_retries: 500, retry_period_ms: 10)!
	mut client := connect_2026('http://${host.addr}/mcp', request_timeout: 200 * time.millisecond)!
	if _ := client.request_message('tools/list', empty) {
		assert false, 'expected a timeout'
	} else {
		assert err is RequestTimeoutError, err.msg()
	}
	// A longer timeout for one request lets it complete.
	client.request_message('tools/list', empty, timeout: 5 * time.second)!
	host.close()
}

fn test_bind_http_error_answer_files_a_null_or_foreign_id_under_the_request() {
	mut null_id := ['{"jsonrpc":"2.0","error":{"code":-32000,"message":"Bad Request"},"id":null}']
	assert bind_http_error_answer(mut null_id, '7')
	assert null_id == ['{"jsonrpc":"2.0","error":{"code":-32000,"message":"Bad Request"},"id":7}']
	mut foreign := ['{"jsonrpc":"2.0","id":"server-error","error":{"code":-32600,"message":"Bad Request"}}']
	assert bind_http_error_answer(mut foreign, '"a"')
	assert decode_envelope(foreign[0])!.id == '"a"'
	// An answer that carries the request id is left as it is.
	matched := '{"jsonrpc":"2.0","id":7,"error":{"code":-32602,"message":"bad"}}'
	mut both := [null_id[0].replace('"id":7', '"id":null'), matched]
	assert bind_http_error_answer(mut both, '7')
	assert both[0].ends_with('"id":null}')
	// A notification has no id to bind, and a body that is not JSON-RPC is no answer.
	mut notification := ['{"jsonrpc":"2.0","error":{"code":-32000,"message":"x"},"id":null}']
	assert bind_http_error_answer(mut notification, '')
	assert notification[0].ends_with('"id":null}')
	mut oauth := ['{"error":"invalid_token"}']
	assert !bind_http_error_answer(mut oauth, '7')
}

// LegacyHandler mimics the 2025 SDK servers, which reject any request but
// initialize without a session with HTTP 400 and an error that does not carry
// the request id.
struct LegacyHandler {
	error_id string
}

fn (h LegacyHandler) handle(req http.Request) http.Response {
	envelope := decode_envelope(req.data) or { MessageEnvelope{} }
	mut body := ''
	if envelope.method == 'initialize' {
		body = '{"jsonrpc":"2.0","id":${envelope.id},"result":{"protocolVersion":"2025-11-25","capabilities":{},"serverInfo":{"name":"legacy","version":"1"}}}'
	} else if (req.header.get_custom('Mcp-Session-Id') or { '' }) == '' {
		mut resp := http.new_response(
			body: '{"jsonrpc":"2.0","error":{"code":-32000,"message":"Bad Request: Server not initialized"},"id":${h.error_id}}'
		)
		resp.set_status(.bad_request)
		resp.header.set(.content_type, 'application/json')
		return resp
	} else if is_notification_id(envelope.id) {
		mut resp := http.new_response(body: '')
		resp.set_status(.accepted)
		return resp
	} else {
		body = '{"jsonrpc":"2.0","id":${envelope.id},"result":{"tools":[]}}'
	}
	mut resp := http.new_response(body: body)
	resp.header.set(.content_type, 'application/json')
	resp.header.set_custom('Mcp-Session-Id', 'S1') or {}
	return resp
}

fn test_http_client_falls_back_when_the_probe_error_lacks_the_request_id() {
	for error_id in ['null', '"server-error"'] {
		mut host := &http.Server{
			addr:                 '127.0.0.1:0'
			handler:              LegacyHandler{
				error_id: error_id
			}
			accept_timeout:       100 * time.millisecond
			show_startup_message: false
		}
		spawn host.listen_and_serve()
		host.wait_till_running(max_retries: 500, retry_period_ms: 10)!
		mut client := connect_2026('http://${host.addr}/mcp')!
		result := client.initialize()!
		assert result.server_info.name == 'legacy'
		assert result.protocol_version == protocol_version_2025_11_25
		reply := client.request_message('tools/list', empty)!
		assert reply.result == '{"tools":[]}'
		host.close()
	}
}

fn test_stdio_client_never_cancels_a_timed_out_initialize() {
	$if windows {
		return
	}
	mut client, log := stdio_script('initcancel', 'cat > "$1"',
		request_timeout: 300 * time.millisecond
	)!
	if _ := client.initialize() {
		assert false, 'expected a timeout'
	} else {
		assert err is RequestTimeoutError, err.msg()
	}
	client.close()
	logged := os.read_file(log)!
	os.rm(log) or {}
	assert logged.contains('"method":"initialize"')
	assert !logged.contains('notifications/cancelled')
}

// serve_sse_ticks answers `server/discover` at once and the next request with
// an SSE stream that sends a notification every 100 ms for 1.5 s, then closes
// the listener, so that no later test gets its connections.
fn serve_sse_ticks(mut listener net.TcpListener) {
	defer {
		listener.close() or {}
	}
	for _ in 0 .. 2 {
		mut conn := listener.accept() or { return }
		mut buf := []u8{len: 65536}
		n := conn.read(mut buf) or { 0 }
		request := buf[..n].bytestr()
		id := request.all_after('"id":').all_before(',')
		if request.contains('"server/discover"') {
			body := '{"jsonrpc":"2.0","id":${id},"result":{"supportedVersions":["2026-07-28"],"capabilities":{}}}'
			conn.write_string('HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: ${body.len}\r\nConnection: close\r\n\r\n${body}') or {}
			conn.close() or {}
			continue
		}
		conn.write_string('HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nConnection: close\r\n\r\n') or {}
		for _ in 0 .. 15 {
			time.sleep(100 * time.millisecond)
			conn.write_string('data: {"jsonrpc":"2.0","method":"notifications/message","params":{"level":"info","data":"tick"}}\n\n') or {
				break
			}
		}
		conn.close() or {}
	}
}

fn test_http_client_deadline_holds_while_the_server_streams() {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	addr := listener.addr()!
	server := spawn serve_sse_ticks(mut listener)
	mut client := connect_2026('http://${addr}/mcp')!
	client.initialize()!
	started := time.now()
	if _ := client.request_message('tools/list', empty, timeout: 400 * time.millisecond) {
		assert false, 'expected a timeout'
	} else {
		assert err is RequestTimeoutError, err.msg()
	}
	// The stream lasts 1.5 s: a read timeout alone would wait for its end.
	assert time.since(started) < 1200 * time.millisecond
	server.wait()
}

// serve_raw_listen answers `server/discover`, then answers the listen request
// with `answer`, built from its id. Unless the answer ends the response, it
// then waits for the client to drop the connection and reports whether it did.
fn serve_raw_listen(mut listener net.TcpListener, answer fn (id string) string, closed chan bool) {
	defer {
		listener.close() or {}
	}
	for _ in 0 .. 2 {
		mut conn := listener.accept() or { return }
		mut buf := []u8{len: 65536}
		n := conn.read(mut buf) or { 0 }
		request := buf[..n].bytestr()
		id := request.all_after('"id":').all_before(',')
		if request.contains('"server/discover"') {
			body := '{"jsonrpc":"2.0","id":${id},"result":{"supportedVersions":["2026-07-28"],"capabilities":{}}}'
			conn.write_string('HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: ${body.len}\r\nConnection: close\r\n\r\n${body}') or {}
			conn.close() or {}
			continue
		}
		conn.write_string(answer(id)) or {}
		conn.set_read_timeout(5 * time.second)
		mut dropped := false
		conn.read(mut buf) or {
			dropped = err.code() != net.err_timed_out_code
			0
		}
		closed <- dropped
		conn.close() or {}
	}
}

fn test_http_client_close_drops_a_silent_listen_stream() {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	addr := listener.addr()!
	closed := chan bool{cap: 1}
	// A chunked SSE stream that acknowledges, then never sends a keep-alive.
	server := spawn serve_raw_listen(mut listener, fn (id string) string {
		ack := 'data: ' +
			build_notification_message('notifications/subscriptions/acknowledged', '{"notifications":{"toolsListChanged":true},"_meta":{"io.modelcontextprotocol/subscriptionId":${id}}}') +
			'\n\n'
		return 'HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nTransfer-Encoding: chunked\r\n\r\n${ack.len:x}\r\n${ack}\r\n'
	}, closed)
	mut client := connect_2026('http://${addr}/mcp')!
	filter := client.listen(SubscriptionListenParams{
		notifications: SubscriptionFilter{
			tools_list_changed: true
		}
	})!
	assert filter.tools_list_changed
	started := time.now()
	client.close()
	dropped := <-closed
	assert dropped
	assert time.since(started) < 2 * time.second
	server.wait()
}

fn test_http_client_listen_reports_a_json_error_answer() {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	addr := listener.addr()!
	closed := chan bool{cap: 1}
	server := spawn serve_raw_listen(mut listener, fn (id string) string {
		body := '{"jsonrpc":"2.0","id":${id},"error":{"code":-32601,"message":"no listen here"}}'
		return 'HTTP/1.1 404 Not Found\r\nContent-Type: application/json\r\nContent-Length: ${body.len}\r\n\r\n${body}'
	}, closed)
	mut client := connect_2026('http://${addr}/mcp')!
	if _ := client.listen(SubscriptionListenParams{
		notifications: SubscriptionFilter{
			tools_list_changed: true
		}
	})
	{
		assert false, 'expected the error answer'
	} else {
		assert err.msg().contains('no listen here'), err.msg()
	}
	client.close()
	dropped := <-closed
	assert dropped
	server.wait()
}

struct ExpiringSessionHandler {}

fn (_ ExpiringSessionHandler) handle(req http.Request) http.Response {
	envelope := decode_envelope(req.data) or { MessageEnvelope{} }
	session := req.header.get_custom(mcp_session_id_header) or { '' }
	if envelope.method == 'initialize' {
		if session != '' || (req.header.get_custom(mcp_protocol_version_header) or { '' }) != '' {
			return http.new_response(status: .bad_request)
		}
		mut resp := http.new_response(
			body: '{"jsonrpc":"2.0","id":${envelope.id},${scripted_initialize}}'
		)
		resp.header.set(.content_type, 'application/json')
		resp.header.set_custom(mcp_session_id_header, 'S${envelope.id}') or {}
		return resp
	}
	if is_notification_id(envelope.id) {
		return http.new_response(status: .accepted)
	}
	if session == 'S1' {
		return http.new_response(status: .not_found)
	}
	if session == '' {
		return http.new_response(status: .bad_request)
	}
	mut resp := http.new_response(
		body: '{"jsonrpc":"2.0","id":${envelope.id},"result":{"tools":[]}}'
	)
	resp.header.set(.content_type, 'application/json')
	return resp
}

fn test_http_client_reinitializes_after_session_expires_without_replaying_request() {
	mut host := &http.Server{
		addr:                 '127.0.0.1:0'
		handler:              ExpiringSessionHandler{}
		accept_timeout:       100 * time.millisecond
		show_startup_message: false
	}
	spawn host.listen_and_serve()
	host.wait_till_running(max_retries: 500, retry_period_ms: 10)!
	defer {
		host.close()
	}
	mut client := connect('http://${host.addr}/mcp')!
	client.initialize()!
	if _ := client.request_message('tools/list', empty) {
		assert false, 'expected the first session to expire'
	} else {
		assert err is HttpStatusError, err.msg()
		assert err.code() == 404
	}
	reply := client.request_message('tools/list', empty)!
	assert reply.result == '{"tools":[]}'
}

// SessionHandler is a 2025-11-25 server that records the notifications it
// gets and answers `tools/list` late.
struct SessionHandler {
	seen chan string
}

fn (h SessionHandler) handle(req http.Request) http.Response {
	envelope := decode_envelope(req.data) or { MessageEnvelope{} }
	if envelope.method == 'initialize' {
		mut resp := http.new_response(
			body: '{"jsonrpc":"2.0","id":${envelope.id},"result":{"protocolVersion":"2025-11-25","capabilities":{},"serverInfo":{"name":"session","version":"1"}}}'
		)
		resp.header.set(.content_type, 'application/json')
		resp.header.set_custom('Mcp-Session-Id', 'S1') or {}
		return resp
	}
	if is_notification_id(envelope.id) {
		h.seen <- req.data
		mut resp := http.new_response(body: '')
		resp.set_status(.accepted)
		return resp
	}
	// longer than the request timeout of the client
	time.sleep(3 * time.second)
	mut resp := http.new_response(
		body: '{"jsonrpc":"2.0","id":${envelope.id},"result":{"tools":[]}}'
	)
	resp.header.set(.content_type, 'application/json')
	return resp
}

fn test_http_2025_client_cancels_a_timed_out_request() {
	seen := chan string{cap: 8}
	mut host := &http.Server{
		addr:                 '127.0.0.1:0'
		handler:              SessionHandler{
			seen: seen
		}
		accept_timeout:       100 * time.millisecond
		show_startup_message: false
	}
	spawn host.listen_and_serve()
	host.wait_till_running(max_retries: 500, retry_period_ms: 10)!
	mut client := connect_http('http://${host.addr}/mcp', request_timeout: 2 * time.second)!
	client.initialize()!
	initialized := <-seen
	assert initialized.contains('notifications/initialized')
	if _ := client.request_message('tools/list', empty) {
		assert false, 'expected a timeout'
	} else {
		assert err is RequestTimeoutError, err.msg()
	}
	select {
		cancelled := <-seen {
			assert cancelled == '{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":2,"reason":"Request timed out"}}'
		}
		5 * time.second {
			assert false, 'no cancellation was sent'
		}
	}
	host.close()
}
