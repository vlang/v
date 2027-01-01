module websocket

import encoding.base64
import strings

// handshake manages the websocket handshake process
fn (mut ws Client) handshake() ! {
	nonce := get_nonce(ws.nonce_size)!
	seckey := base64.encode_str(nonce)
	mut sb := strings.new_builder(1024)
	defer {
		unsafe { sb.free() }
	}
	sb.write_string('GET ')
	sb.write_string(ws.uri.resource)
	sb.write_string(ws.uri.querystring)
	sb.write_string(' HTTP/1.1\r\nHost: ')
	sb.write_string(ws.uri.authority())
	sb.write_string('\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n')
	sb.write_string('Sec-WebSocket-Key: ')
	sb.write_string(seckey)
	sb.write_string('\r\nSec-WebSocket-Version: 13')
	for key in ws.header.keys() {
		val := ws.header.custom_values(key).join(',')
		sb.write_string('\r\n${key}: ${val}')
	}
	sb.write_string('\r\n\r\n')
	handshake := sb.str()
	handshake_bytes := handshake.bytes()
	ws.debug_log('sending handshake: ${handshake}')
	ws.socket_write(handshake_bytes)!
	ws.read_handshake(seckey)!
}

// handle_server_handshake manages websocket server handshake process
fn (mut s Server) handle_server_handshake(mut c Client) !(string, &ServerClient) {
	msg := c.read_handshake_str() or {
		c.shutdown_socket() or {}
		return err
	}
	handshake_response, client := s.parse_client_handshake(msg, mut c) or {
		if err.code() in [400, 426] {
			status := if err.code() == 426 {
				'426 Upgrade Required\r\nSec-WebSocket-Version: 13\r\nUpgrade: websocket'
			} else {
				'400 Bad Request'
			}
			c.socket_write('HTTP/1.1 ${status}\r\nConnection: close\r\nContent-Length: 0\r\n\r\n'.bytes()) or {}
		}
		c.shutdown_socket() or {}
		return err
	}
	if s.route != '' && client.resource_name.all_before('?') != s.route {
		c.socket_write('HTTP/1.1 404 Not Found\r\nConnection: close\r\nContent-Length: 0\r\n\r\n'.bytes()) or {}
		c.shutdown_socket() or {}
		return error_with_code('websocket route not found', 404)
	}
	return handshake_response, client
}

// parse_client_handshake parses result from handshake process
fn (mut s Server) parse_client_handshake(client_handshake string, mut c Client) !(string, &ServerClient) {
	s.logger.debug('server-> client handshake:\n${client_handshake}')
	lines := client_handshake.split_into_lines()
	if lines.len == 0 {
		return error_with_code('unexpected empty client handshake', 1)
	}
	get_tokens := lines[0].split(' ')
	if get_tokens.len < 3 {
		return error_with_code('unexpected get operation, ${get_tokens}', 1)
	}
	if get_tokens[0].trim_space() != 'GET' {
		return error_with_code("unexpected request '${get_tokens[0]}', expected 'GET'", 2)
	}
	if get_tokens[2].trim_space() != 'HTTP/1.1' {
		return error_with_code("unexpected request ${get_tokens}, expected 'HTTP/1.1'", 3)
	}
	mut seckey := ''
	mut flags := []Flag{}
	mut version := ''
	mut key := ''
	for i in 1 .. lines.len {
		if lines[i].len <= 0 || lines[i] == '\r\n' {
			continue
		}
		keys := lines[i].split_nth(':', 2).map(it.trim_space())
		if keys.len < 2 || keys[0] == '' {
			return error_with_code('malformed header line in client handshake: `${lines[i]}`',
				9)
		}
		match keys[0].to_lower() {
			'upgrade' {
				if keys[1].to_lower() == 'websocket' {
					flags << .has_upgrade
				}
			}
			'connection' {
				if connection_has_upgrade(keys[1]) {
					flags << .has_connection
				}
			}
			'sec-websocket-version' {
				if version != '' || keys[1] == '' {
					return error_with_code('invalid Sec-WebSocket-Version', 400)
				}
				version = keys[1]
			}
			'sec-websocket-key' {
				key = keys[1]
				s.logger.debug('server-> got key: ${key}')
				seckey = create_key_challenge_response(key)!
				s.logger.debug('server-> challenge: ${seckey}, response: ${key}')
				flags << .has_accept
			}
			else {
				// we ignore other headers like protocol for now
			}
		}
	}
	if .has_upgrade !in flags || .has_connection !in flags || .has_accept !in flags {
		return error_with_code('invalid client handshake, ${client_handshake}', 4)
	}
	if version == '' {
		return error_with_code('missing Sec-WebSocket-Version', 400)
	}
	if version != '13' {
		return error_with_code('unsupported Sec-WebSocket-Version', 426)
	}
	server_handshake := 'HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: ${seckey}\r\n\r\n'
	server_client := &ServerClient{
		resource_name: get_tokens[1]
		client_key:    key
		client:        c
		server:        s
	}
	return server_handshake, server_client
}

// max_handshake_len caps the HTTP upgrade request or response, including headers.
// Proxies and browsers routinely add headers, so 1 KiB is not enough.
const max_handshake_len = 16384

// read_handshake_str returns the handshake request or response, up to and
// including the blank line that ends its headers. Bytes after it stay buffered
// for the frame reader.
fn (mut ws Client) read_handshake_str() !string {
	mut msg := []u8{cap: 1024}
	mut buffer := [1]u8{}
	for msg.len < max_handshake_len {
		bytes_read := ws.socket_read_ptr(&buffer[0], 1)!
		if bytes_read == 0 {
			return error_with_code('unexpected no response from handshake', 5)
		}
		msg << buffer[0]
		n := msg.len
		if n > 5 && msg[n - 1] == `\n` && msg[n - 2] == `\r` && msg[n - 3] == `\n`
			&& msg[n - 4] == `\r` {
			return msg.bytestr()
		}
	}
	return error_with_code('handshake is longer than ${max_handshake_len} bytes', 10)
}

// read_handshake reads the handshake result and check if valid
fn (mut ws Client) read_handshake(seckey string) ! {
	mut msg := ws.read_handshake_str()!
	ws.check_handshake_response(msg, seckey)!
}

// check_handshake_response checks the response from handshake and returns
// the response and secure key provided by the websocket client
fn (mut ws Client) check_handshake_response(handshake_response string, seckey string) ! {
	ws.flags.clear()
	ws.debug_log('handshake response:\n${handshake_response}')
	lines := handshake_response.split_into_lines()
	if lines.len == 0 {
		return error_with_code('handshake_handler: empty HTTP status response', 6)
	}
	header := lines[0]
	if !header.starts_with('HTTP/1.1 101') && !header.starts_with('HTTP/1.0 101') {
		return error_with_code('handshake_handler: invalid HTTP status response code, ${header}', 6)
	}
	for i in 1 .. lines.len {
		if lines[i].len <= 0 || lines[i] == '\r\n' {
			continue
		}
		keys := lines[i].split_nth(':', 2).map(it.trim_space())
		if keys.len < 2 || keys[0] == '' {
			return error_with_code('malformed header line in handshake response: `${lines[i]}`',
				9)
		}
		match keys[0].to_lower() {
			'upgrade' {
				if keys[1].to_lower() == 'websocket' {
					ws.flags << .has_upgrade
				}
			}
			'connection' {
				if connection_has_upgrade(keys[1]) {
					ws.flags << .has_connection
				}
			}
			'sec-websocket-accept' {
				ws.debug_log('seckey: ${seckey}')
				challenge := create_key_challenge_response(seckey)!
				ws.debug_log('challenge: ${challenge}, response: ${keys[1]}')
				if keys[1].trim_space() != challenge {
					return error_with_code('handshake_handler: Sec-WebSocket-Accept header does not match computed sha1/base64 response.',
						7)
				}
				ws.flags << .has_accept
			}
			else {}
		}
	}
	if .has_upgrade !in ws.flags || .has_connection !in ws.flags || .has_accept !in ws.flags {
		return error_with_code('invalid websocket HTTP headers', 8)
	}
}

fn connection_has_upgrade(value string) bool {
	for token in value.split(',') {
		if token.trim_space().to_lower() == 'upgrade' {
			return true
		}
	}
	return false
}
