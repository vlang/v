module oauth

import io
import net
import net.http
import json2 as json
import os

fn test_context_posts_a_form_by_default() {
	ctx := Context{
		token_url: 'https://example.com/token'
	}
	assert ctx.token_post_type == .form
}

fn test_context_can_be_asked_to_post_json() {
	ctx := Context{
		token_url:       'https://example.com/token'
		token_post_type: .json
	}
	assert ctx.token_post_type == .json
}

fn test_token_post_type_has_the_two_documented_members() {
	assert TokenPostType.form != TokenPostType.json
	all := [TokenPostType.form, TokenPostType.json]
	assert all.len == 2
}

fn test_context_keeps_the_provider_credentials_it_is_given() {
	ctx := Context{
		token_url:     'https://example.com/token'
		client_id:     'client-id'
		client_secret: 'client-secret'
		redirect_uri:  'https://example.com/callback'
	}
	assert ctx.token_url == 'https://example.com/token'
	assert ctx.client_id == 'client-id'
	assert ctx.client_secret == 'client-secret'
	assert ctx.redirect_uri == 'https://example.com/callback'
	assert Context{}.client_id == ''
	assert Context{}.redirect_uri == ''
	assert Context{}.token_url == ''
}

fn test_request_accepts_four_positional_fields() {
	req := Request{'id', 'secret', 'code', 'state'}
	assert req.client_id == 'id'
	assert req.client_secret == 'secret'
	assert req.code == 'code'
	assert req.state == 'state'
}

fn test_request_keeps_the_authorization_code_it_is_given() {
	req := Request{
		client_id:     'client-id'
		client_secret: 'client-secret'
		code:          'authorization-code'
		state:         'csrf-state'
	}
	assert req.client_id == 'client-id'
	assert req.client_secret == 'client-secret'
	assert req.code == 'authorization-code'
	assert req.state == 'csrf-state'
	assert Request{}.code == ''
	assert Request{}.state == ''
}

const secret_probe = 'OAUTH_SECRET_DO_NOT_LOG_9f8e7d6c'

const expected_body = '{"access_token":"OAUTH_SECRET_DO_NOT_LOG_9f8e7d6c"}'

const probe_arg = '--oauth-get-token-no-secret-probe'

fn testsuite_begin() {
	// The probe runs in a child process so stdout can be captured portably.
	if os.args.len == 3 && os.args[1] == probe_arg {
		run_token_probe(os.args[2])!
		exit(0)
	}
}

fn run_token_probe(post_type string) ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	addr := listener.addr()!
	port := addr.port()!
	spawn fn [mut listener, post_type] () {
		mut conn := listener.accept() or { return }
		defer {
			conn.close() or {}
		}
		mut reader := io.new_buffered_reader(reader: conn)
		defer { reader.free() }
		req := http.parse_request(mut reader) or { panic(err) }
		if post_type == 'json' {
			fields := json.decode[map[string]string](req.data) or { panic(err) }
			assert fields['grant_type'] == 'authorization_code'
			assert fields['redirect_uri'] == 'http://127.0.0.1/callback'
		}
		response := 'HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: ${expected_body.len}\r\nConnection: close\r\n\r\n${expected_body}'
		conn.write_string(response) or {}
	}()
	ctx := Context{
		token_url:       'http://127.0.0.1:${port}/token'
		client_id:       'client-id'
		client_secret:   secret_probe
		redirect_uri:    'http://127.0.0.1/callback'
		token_post_type: if post_type == 'json' { .json } else { .form }
		state:           'probe-state'
	}
	token := ctx.get_token_with_state('authorization-code', 'probe-state')
	assert token == expected_body
	// Deliberately print only the length: any token rendering on stdout fails
	// the parent's assertion.
	println('TOKEN_LEN=${token.len}')
}

fn run_probe(post_type string) (int, string, string) {
	mut p := os.new_process(os.executable())
	p.set_args([probe_arg, post_type])
	p.set_redirect_stdio()
	p.run()
	p.wait()
	code := p.code
	stdout := p.stdout_slurp()
	stderr := p.stderr_slurp()
	p.close()
	return code, stdout, stderr
}

fn test_get_token_does_not_print_the_response_or_secret() {
	for post_type in ['form', 'json'] {
		code, stdout, stderr := run_probe(post_type)
		assert code == 0, '${post_type} probe failed (${code}): ${stdout} ${stderr}'
		assert stdout.trim_space() == 'TOKEN_LEN=${expected_body.len}', '${post_type} printed unexpected stdout: ${stdout}'
		assert !stdout.contains('OAUTH RESPONSE'), '${post_type} leaked the token response'
		assert !stdout.contains(secret_probe), '${post_type} leaked the access token'
		assert stderr == '', '${post_type} printed to stderr: ${stderr}'
	}
}

fn test_try_get_token_rejects_exchange_without_state_validation() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	addr := listener.addr()!
	spawn fn [mut listener] () {
		mut conn := listener.accept() or { return }
		defer {
			conn.close() or {}
		}
		mut req := []u8{len: 4096}
		_ := conn.read(mut req) or { 0 }
		response := 'HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: ${expected_body.len}\r\nConnection: close\r\n\r\n${expected_body}'
		conn.write_string(response) or {}
	}()
	ctx := Context{
		token_url:     'http://127.0.0.1:${addr.port()!}/token'
		client_id:     'client-id'
		client_secret: secret_probe
		redirect_uri:  'http://127.0.0.1/callback'
	}
	if _ := ctx.try_get_token('authorization-code') {
		assert false, 'exchanged an authorization code without validating OAuth state'
	}
}

@[heap]
struct TokenRequestCapture {
mut:
	raw string
}

fn test_try_get_token_with_state_requires_matching_state() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	addr := listener.addr()!
	mut capture := &TokenRequestCapture{}
	spawn fn [mut listener, mut capture] () {
		mut conn := listener.accept() or { return }
		defer {
			conn.close() or {}
		}
		mut req := []u8{len: 4096}
		n := conn.read(mut req) or { 0 }
		response := 'HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: ${expected_body.len}\r\nConnection: close\r\n\r\n${expected_body}'
		conn.write_string(response) or {}
		capture.raw = req[..n].bytestr()
	}()
	expected_state := new_state()
	assert expected_state.len > 0
	assert expected_state != new_state()
	ctx := Context{
		token_url:     'http://127.0.0.1:${addr.port()!}/token'
		client_id:     'client-id'
		client_secret: secret_probe
		redirect_uri:  'http://127.0.0.1/callback'
		state:         expected_state
	}
	ctx.verify_state(expected_state)!
	for bad in ['', 'wrong-state', expected_state + 'x', expected_state[..expected_state.len - 1]] {
		ctx.verify_state(bad) or {
			assert err.msg().len > 0
			continue
		}
		assert false, 'accepted mismatched OAuth state "${bad}"'
		if _ := ctx.try_get_token_with_state('authorization-code', bad) {
			assert false, 'exchanged a code with mismatched OAuth state "${bad}"'
		}
	}
	assert ctx.try_get_token_with_state('authorization-code', expected_state)! == expected_body
	assert capture.raw.contains('state=${expected_state}')
		|| capture.raw.contains('"state":"${expected_state}"'), 'state was not sent to the token endpoint: ${capture.raw}'
}

fn test_try_get_token_propagates_request_errors() {
	for post_type in [TokenPostType.form, TokenPostType.json] {
		ctx := Context{
			token_url:       'not-a-valid-url'
			client_id:       'client-id'
			client_secret:   secret_probe
			redirect_uri:    'http://127.0.0.1/callback'
			token_post_type: post_type
			state:           'csrf-state'
		}
		assert ctx.get_token_with_state('authorization-code', 'csrf-state') == ''
		ctx.try_get_token_with_state('authorization-code', 'csrf-state') or {
			assert err.msg().len > 0
			continue
		}
		assert false, '${post_type}: expected try_get_token to return an error'
	}
}

fn test_token_endpoint_http_errors() ! {
	for post_type in [TokenPostType.form, TokenPostType.json] {
		for status in [302, 400, 500] {
			mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
			defer { listener.close() or {} }
			port := listener.addr()!.port()!
			spawn fn [mut listener, status] () {
				for _ in 0 .. 2 {
					mut conn := listener.accept() or { return }
					mut reader := io.new_buffered_reader(reader: conn)
					req := http.parse_request(mut reader) or { panic(err) }
					reader.free()
					if req.url == '/login' {
						conn.write_string('HTTP/1.1 200 OK\r\nContent-Length: 5\r\nConnection: close\r\n\r\nlogin') or { return }
					} else {
						location := if status == 302 { 'Location: /login\r\n' } else { '' }
						conn.write_string('HTTP/1.1 ${status} Error\r\n${location}Content-Length: ${secret_probe.len}\r\nConnection: close\r\n\r\n${secret_probe}') or { return }
					}
					conn.close() or {}
				}
			}()
			ctx := Context{
				token_url:       'http://127.0.0.1:${port}/token'
				token_post_type: post_type
			}
			assert ctx.get_token('bad') == ''
			ctx.try_get_token('bad') or {
				assert err.msg().contains(status.str())
				assert !err.msg().contains(secret_probe)
				continue
			}
			assert false, 'expected HTTP ${status} to fail for ${post_type}'
		}
	}
}
