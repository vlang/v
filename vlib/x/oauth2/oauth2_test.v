module oauth2

import net.http
import net.urllib
import time

// test_verifier and test_challenge are the RFC 7636 Appendix B example pair.
const test_verifier = 'dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk'
const test_challenge = 'E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM'

struct CapturedRequest {
	content_type string
	body         string
}

struct TokenEndpointHandler {
mut:
	requests chan CapturedRequest
	status   int
	body     string
	redirect string
}

fn (mut h TokenEndpointHandler) handle(req http.Request) http.Response {
	h.requests <- CapturedRequest{
		content_type: req.header.get(.content_type) or { '' }
		body:         req.data
	}
	mut res := http.Response{}
	if h.redirect != '' && req.url == '/token' {
		// Redirect the token POST to /leak, which would answer with a token.
		res.status_code = 302
		res.header = http.new_header(key: .location, value: h.redirect)
		return res
	}
	res.status_code = h.status
	res.body = h.body
	res.header = http.new_header(key: .content_type, value: 'application/json')
	return res
}

fn test_pkce_rfc7636_appendix_b() {
	pkce := Pkce{
		code_verifier: test_verifier
	}
	assert pkce.challenge() == test_challenge
}

fn test_new_pkce() {
	first := new_pkce()!
	second := new_pkce()!
	assert first.code_verifier.len >= 43
	assert first.code_verifier.len <= 128
	assert first.code_verifier != second.code_verifier
	for c in first.code_verifier {
		assert c.is_alnum() || c in [`-`, `_`, `.`, `~`]
	}
	challenge := first.challenge()
	assert challenge.len == 43
	assert !challenge.contains('=')
}

fn test_authorization_url() {
	config := Config{
		client_id:    'client id'
		redirect_url: 'https://example.com/callback?x=1&y=2'
		auth_url:     'https://authorization.example.com/authorize'
		token_url:    'https://authorization.example.com/token'
		scopes:       ['openid', 'email profile']
	}
	pkce := Pkce{
		code_verifier: test_verifier
	}
	got := config.authorization_url('state value&x=1', pkce)!
	want := 'https://authorization.example.com/authorize?response_type=code&client_id=client+id&redirect_uri=https%3A%2F%2Fexample.com%2Fcallback%3Fx%3D1%26y%3D2&scope=openid+email+profile&state=state+value%26x%3D1&code_challenge=${test_challenge}&code_challenge_method=S256'
	assert got == want
}

fn test_authorization_url_omits_empty_scope() {
	config := Config{
		client_id:    'client'
		redirect_url: 'https://example.com/callback'
		auth_url:     'https://authorization.example.com/authorize'
	}
	pkce := Pkce{
		code_verifier: test_verifier
	}
	got := config.authorization_url('state', pkce)!
	assert !got.contains('scope=')
	assert got.contains('code_challenge_method=S256')
}

fn test_validate_state() {
	assert validate_state('abc123', 'abc123')
	assert !validate_state('abc123', 'abc124')
	assert !validate_state('abc123', 'abc1234')
	assert !validate_state('abc123', '')
}

fn test_http_requires_loopback() {
	pkce := Pkce{
		code_verifier: test_verifier
	}
	config := Config{
		client_id:    'client'
		redirect_url: 'http://127.0.0.1:8080/callback'
		auth_url:     'http://example.com/authorize'
		token_url:    'http://example.com/token'
	}
	config.authorization_url('state', pkce) or {
		assert err.msg().contains('https')
		return
	}
	assert false, 'authorization_url accepted a non-loopback http auth_url'
}

fn test_http_token_url_requires_loopback() {
	config := Config{
		client_id:    'client'
		redirect_url: 'http://127.0.0.1:8080/callback'
		auth_url:     'https://example.com/authorize'
		token_url:    'http://example.com/token'
	}
	config.exchange('code', test_verifier) or {
		assert err.msg().contains('https')
		return
	}
	assert false, 'exchange accepted a non-loopback http token_url'
}

fn test_http_allowed_for_localhost() {
	config := Config{
		client_id:    'client'
		redirect_url: 'http://127.0.0.1:8080/callback'
		auth_url:     'http://localhost:8085/authorize'
	}
	pkce := Pkce{
		code_verifier: test_verifier
	}
	got := config.authorization_url('state', pkce)!
	assert got.starts_with('http://localhost:8085/authorize?')
}

fn test_exchange_and_refresh() {
	requests := chan CapturedRequest{cap: 8}
	mut server := &http.Server{
		addr:                 '127.0.0.1:0'
		handler:              TokenEndpointHandler{
			requests: requests
			status:   200
			body:     '{"access_token":"at-1","token_type":"Bearer","expires_in":3600,"refresh_token":"rt-1","scope":"openid email","id_token":"opaque.id.token"}'
		}
		accept_timeout:       250 * time.millisecond
		show_startup_message: false
	}
	server_thread := spawn server.listen_and_serve()
	server.wait_till_running() or {
		server.stop()
		server_thread.wait()
		panic(err)
	}
	defer {
		server.close()
		server_thread.wait()
	}
	addr := server.addr
	config := Config{
		client_id:     'test-client'
		client_secret: 'test-secret'
		redirect_url:  'http://127.0.0.1:8080/callback'
		auth_url:      'https://auth.example.com/authorize'
		token_url:     'http://${addr}/token'
		scopes:        ['openid', 'email']
	}

	token := config.exchange('auth code', test_verifier)!
	assert token.access_token == 'at-1'
	assert token.token_type == 'Bearer'
	assert token.expires_in? == 3600
	assert token.refresh_token? == 'rt-1'
	assert token.scope? == 'openid email'
	assert token.id_token? == 'opaque.id.token'

	exchange_request := <-requests
	assert exchange_request.content_type == 'application/x-www-form-urlencoded'
	exchange_fields := urllib.parse_query(exchange_request.body)!
	assert exchange_fields.get('grant_type') or { '' } == 'authorization_code'
	assert exchange_fields.get('code') or { '' } == 'auth code'
	assert exchange_fields.get('redirect_uri') or { '' } == 'http://127.0.0.1:8080/callback'
	assert exchange_fields.get('client_id') or { '' } == 'test-client'
	assert exchange_fields.get('client_secret') or { '' } == 'test-secret'
	assert exchange_fields.get('code_verifier') or { '' } == test_verifier

	refreshed := config.refresh('refresh token')!
	assert refreshed.access_token == 'at-1'

	refresh_request := <-requests
	assert refresh_request.content_type == 'application/x-www-form-urlencoded'
	refresh_fields := urllib.parse_query(refresh_request.body)!
	assert refresh_fields.get('grant_type') or { '' } == 'refresh_token'
	assert refresh_fields.get('refresh_token') or { '' } == 'refresh token'
	assert refresh_fields.get('client_id') or { '' } == 'test-client'
	assert refresh_fields.get('client_secret') or { '' } == 'test-secret'
}

fn test_exchange_error_response() {
	requests := chan CapturedRequest{cap: 8}
	mut server := &http.Server{
		addr:                 '127.0.0.1:0'
		handler:              TokenEndpointHandler{
			requests: requests
			status:   400
			body:     '{"error":"invalid_grant","error_description":"authorization code is invalid or expired"}'
		}
		accept_timeout:       250 * time.millisecond
		show_startup_message: false
	}
	server_thread := spawn server.listen_and_serve()
	server.wait_till_running() or {
		server.stop()
		server_thread.wait()
		panic(err)
	}
	defer {
		server.close()
		server_thread.wait()
	}
	addr := server.addr
	config := Config{
		client_id:    'test-client'
		redirect_url: 'http://127.0.0.1:8080/callback'
		auth_url:     'https://auth.example.com/authorize'
		token_url:    'http://${addr}/token'
	}
	config.exchange('bad code', test_verifier) or {
		assert err.msg().contains('400')
		assert err.msg().contains('invalid_grant')
		assert err.msg().contains('authorization code is invalid or expired')
		return
	}
	assert false, 'exchange accepted an error response'
}

fn test_token_request_does_not_follow_redirects() {
	requests := chan CapturedRequest{cap: 8}
	mut server := &http.Server{
		addr:                 '127.0.0.1:0'
		handler:              TokenEndpointHandler{
			requests: requests
			status:   200
			body:     '{"access_token":"leaked"}'
			redirect: '/leak'
		}
		accept_timeout:       250 * time.millisecond
		show_startup_message: false
	}
	server_thread := spawn server.listen_and_serve()
	server.wait_till_running() or {
		server.stop()
		server_thread.wait()
		panic(err)
	}
	defer {
		server.close()
		server_thread.wait()
	}
	addr := server.addr
	config := Config{
		client_id:     'test-client'
		client_secret: 'test-secret'
		redirect_url:  'http://127.0.0.1:8080/callback'
		auth_url:      'https://auth.example.com/authorize'
		token_url:     'http://${addr}/token'
	}
	// /token redirects to /leak, which answers with a valid token. If the
	// redirect were followed, exchange would succeed and leak the secret.
	config.exchange('code', test_verifier) or {
		assert err.msg().contains('302')
		return
	}
	assert false, 'followed the token endpoint redirect'
}

fn test_rejects_missing_state_and_invalid_verifiers() {
	config := Config{
		client_id:    'client'
		redirect_url: 'https://example.com/callback'
		auth_url:     'https://example.com/authorize'
	}
	assert !validate_state('', '')
	if _ := config.authorization_url('', Pkce{ code_verifier: test_verifier }) {
		assert false, 'accepted empty state'
	}
	for verifier in ['', 'a'.repeat(42), 'a'.repeat(129), 'a'.repeat(42) + '+'] {
		if _ := config.authorization_url('state', Pkce{ code_verifier: verifier }) {
			assert false, 'accepted invalid verifier'
		}
		if _ := config.exchange('code', verifier) {
			assert false, 'accepted invalid verifier for exchange'
		} else {
			assert err.msg().contains('PKCE')
		}
	}
	validate_verifier('a'.repeat(124) + '-._~')!
}

fn test_rejects_endpoints_without_host_or_with_fragment() {
	for url in ['https:///authorize', 'https://example.com/authorize#fragment'] {
		if _ := require_https_url(url, 'auth_url') {
			assert false, 'accepted ${url}'
		}
	}
}
