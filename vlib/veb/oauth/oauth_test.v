module oauth

import net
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

fn token_endpoint(post_type TokenPostType, status string) !Context {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	addr := listener.addr()!
	port := addr.port()!
	spawn fn [mut listener, status] () {
		defer { listener.close() or {} }
		mut conn := listener.accept() or { return }
		defer {
			conn.close() or {}
		}
		mut req := []u8{len: 4096}
		_ := conn.read(mut req) or { 0 }
		response := 'HTTP/1.1 ${status}\r\nContent-Type: application/json\r\nContent-Length: ${expected_body.len}\r\nConnection: close\r\n\r\n${expected_body}'
		conn.write_string(response) or {}
	}()
	return Context{
		token_url:       'http://127.0.0.1:${port}/token'
		client_id:       'client-id'
		client_secret:   secret_probe
		redirect_uri:    'http://127.0.0.1/callback'
		token_post_type: post_type
	}
}

fn run_token_probe(post_type string) ! {
	ctx := token_endpoint(if post_type == 'json' { TokenPostType.json } else { TokenPostType.form }, '200 OK')!
	token := ctx.get_token('authorization-code')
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

fn test_try_get_token_propagates_request_errors() {
	for post_type in [TokenPostType.form, TokenPostType.json] {
		ctx := Context{
			token_url:       'not-a-valid-url'
			client_id:       'client-id'
			client_secret:   secret_probe
			redirect_uri:    'http://127.0.0.1/callback'
			token_post_type: post_type
		}
		assert ctx.get_token('authorization-code') == ''
		ctx.try_get_token('authorization-code') or {
			assert err.msg().len > 0
			continue
		}
		assert false, '${post_type}: expected try_get_token to return an error'
	}
}

fn test_token_endpoint_http_status() ! {
	for post_type in [TokenPostType.form, TokenPostType.json] {
		success := token_endpoint(post_type, '201 Created')!
		assert success.try_get_token('authorization-code')! == expected_body
		for status in ['400 Bad Request', '500 Internal Server Error'] {
			ctx := token_endpoint(post_type, status)!
			if _ := ctx.try_get_token('authorization-code') {
				assert false, '${post_type} accepted HTTP ${status}'
			} else {
				assert err.msg() == 'oauth: token endpoint returned HTTP ${status.all_before(' ')}'
			}
			fallback := token_endpoint(post_type, status)!
			assert fallback.get_token('authorization-code') == ''
		}
	}
}
