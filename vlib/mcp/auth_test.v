module mcp

import crypto.rsa
import crypto.sha256
import encoding.base64
import json2 as json
import net
import net.http
import net.urllib
import time

// test_rsa_private_key is a fixed 2048 bit RSA key for the private_key_jwt
// tests: generating a key takes long, and the tests only need a consistent pair.
const test_rsa_private_key = '-----BEGIN PRIVATE KEY-----
MIIEvQIBADANBgkqhkiG9w0BAQEFAASCBKcwggSjAgEAAoIBAQDWo5L4sV7dCXf0
VsyiLCK62kBrZ0rgK1PHcZJfb11h/171de1S6motauEKEUOHpgfzFVBcmE3cr1u8
scYrLl5mC635O+fCZHd54QzyoGhm63Cyw0zPkKElrc2c1uR+Gjt1MhMGhHAeyw54
NMtETblp7uSfNl9SnLvL050T+X18UYDynanX8dkdUQF3pRAFrPvGsibjKnBMslot
YIChxgcgjxabTKKQ2Pgz16YX/BS+2pyxVY3eqnvz0NOjTcH05gHfcBwreJqUO7ZZ
nnEgLszWzsh8r4RWDBHbIzNt+UysVCXpHf5HhpMjNdcbx65aUCIA4xSkhfNNNouW
qMyuLvktAgMBAAECggEABRYROIVzewdraUXZSYqENCtR1Xm4I4HDVXmSf2JzMwxL
IsPtoMZfR749oPBxyjgb/h2mLtuJFM6u/NS1nnZV1FM4hyxtPIUG88NqfCFi9/Vi
UUohetWxi+QHeEz7UyWp/Qf3vXLL+V7Uc/LEUlUJLMJ1dnRiY+HE7XqRQVTrLVPx
/pyrdD6YsCTS5186MAj77dVF/m3QIMqfFTXDF05YOSdS1By8nbB9ETtmfMU6oF3v
3n2Vssa4FYkONQvRedrzXCu833WWOC+vkgjMShPQFK6swHXypxrnJobjaWjWCdDT
nSQom8PxCMikZvsaPBl//KRrJ21KGxQXadrGcJyNXQKBgQDlccaAP6gSOFK6eHBS
Ziyk91FhGtE/cw277/TM0tT7zPwxaeJI4QBWgOEWCxHIM6PVo/nEudlt6ibNazwT
5dP37NX0+QwcRrDa3bq7o8tPQUT216eNvzDeb3thq4ihByEa2qMqx4PLU5lWQ1Jc
QhGvHIWICVjKJ/OLStciQ/yVLwKBgQDveyBXb2YkErwq8QIKudkHt0cV8eukzKlr
VNqXcbvgtwxjD4eSfLpXPIeBWfF8lFouAhMPJGsKXoju9aIpFcI4P5E+knN4Pbuw
1f9ZXBAN54FXJP+Jnq1VJG/yrctCiIoCU0Gqy+mXuOqbnLPCpg1Pwdi4UJg4akxQ
6bTvQVE4YwKBgGf3Jfr23TFkVBgqerrbkV8usbFOdYJKn+6IzGQDJH70Y1IAqIhd
a8nGnDdgzK3quFIV+xcpH1yuvOZXsOFTQrkUl95o+xPU9E44KmTb00QWTymKjmGs
QHiKC142W7KbiGSirUy1GwMG3nQ4DRnA1kKCqf76PUFc2P5E6zabl9gBAoGAJUw4
4kVAVDfyxIFavw7o5VG/KYTPHZCehk/l55ZYG4yGylrd04vHfdS4igXXHX8BeI7s
JvyWCzxj+UuaYOm5oQcNeQBYKY77z3PU3DcBbRj0RP1HK0jiWBNfuB0nPgqD7A7J
eG9fxziOmYPTX2p7QkO/nB05R/gOQL/VZTn4C18CgYEAt0iMbwb7IL+2noSY1O1P
dAh58LIcoZ9AHQQBD1t3Vi90iUvmewUaqDFn9Z+xZMsRq8zzUTiERfu9parqch/p
yHPSAIuQ128xXGz4a/RdpZYMAB+KL0HEz8a7v/cnEEVqInzvR0pZ8J667tuwGBoH
7ts+SQL+0kiWQDgv1qqmIC8=
-----END PRIVATE KEY-----'

// AuthTestRequest is one request the auth test server received.
struct AuthTestRequest {
	path          string
	body          string
	authorization string
	content_type  string
}

// AuthTestState is what the auth test server records and how it answers.
// The handler holds a reference, so the test reads the records after the
// server stopped.
@[heap]
struct AuthTestState {
mut:
	requests []AuthTestRequest
	// reject_mcp_posts is how many leading MCP POSTs are answered with 401.
	reject_mcp_posts int
	mcp_posts        int
	token_posts      int
	// idp_response is the body of /idp-token; /token and /resource-token
	// answer with a fixed bearer token.
	idp_response  string
	as_metadata   string
	oidc_metadata string
	pr_metadata   string
}

// AuthTestHandler is a small OAuth authorization server and MCP endpoint.
struct AuthTestHandler {
mut:
	state &AuthTestState
	addr  string
}

fn (mut handler AuthTestHandler) handle(req http.Request) http.Response {
	path := req.url.all_before('?')
	handler.state.requests << AuthTestRequest{
		path:          path
		body:          req.data
		authorization: req.header.get(.authorization) or { '' }
		content_type:  req.header.get(.content_type) or { '' }
	}
	match path {
		'/token', '/resource-token' {
			handler.state.token_posts++
			token := if path == '/token' {
				'test-token-${handler.state.token_posts}'
			} else {
				'mcp-access-token'
			}
			return json_response('{"access_token":"${token}","token_type":"Bearer","expires_in":3600}')
		}
		'/idp-token' {
			handler.state.token_posts++
			if handler.state.idp_response != '' {
				return json_response(handler.state.idp_response)
			}
			mut response := http.Response{}
			response.set_status(.bad_request)
			return response
		}
		'/mcp' {
			return handler.mcp_response(req)
		}
		'/.well-known/oauth-authorization-server' {
			return well_known_response(handler.state.as_metadata)
		}
		'/.well-known/openid-configuration' {
			return well_known_response(handler.state.oidc_metadata)
		}
		else {
			if path.starts_with('/.well-known/oauth-protected-resource') {
				return well_known_response(handler.state.pr_metadata)
			}
		}
	}
	mut response := http.Response{}
	response.set_status(.not_found)
	return response
}

fn (mut handler AuthTestHandler) mcp_response(req http.Request) http.Response {
	handler.state.mcp_posts++
	if handler.state.mcp_posts <= handler.state.reject_mcp_posts {
		mut response := http.Response{}
		response.set_status(.unauthorized)
		response.header = http.new_header_from_map({
			http.CommonHeader.www_authenticate: 'Bearer resource_metadata="http://${handler.addr}/.well-known/oauth-protected-resource"'
		})
		return response
	}
	envelope := decode_envelope(req.data) or { return json_response('') }
	if is_notification_id(envelope.id) {
		mut response := http.Response{}
		response.set_status(.accepted)
		return response
	}
	result := if envelope.method == 'initialize' {
		'{"protocolVersion":"${protocol_version}","capabilities":{},"serverInfo":{"name":"auth-test","version":"1"}}'
	} else {
		'{}'
	}
	return json_response('{"jsonrpc":"2.0","id":${envelope.id},"result":${result}}')
}

fn json_response(body string) http.Response {
	mut response := http.Response{}
	response.set_status(.ok)
	response.header = http.new_header_from_map({
		http.CommonHeader.content_type: 'application/json'
	})
	response.body = body
	return response
}

fn well_known_response(metadata string) http.Response {
	if metadata == '' {
		mut response := http.Response{}
		response.set_status(.not_found)
		return response
	}
	return json_response(metadata)
}

// start_auth_test_server runs AuthTestHandler on a loopback port and returns
// the server, its thread and the `host:port` address.
fn start_auth_test_server(state &AuthTestState) !(&http.Server, thread, string) {
	listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	address := listener.addr()!.str()
	mut server := &http.Server{
		worker_num:           2
		accept_timeout:       100 * time.millisecond
		listener:             listener
		handler:              AuthTestHandler{
			state: state
			addr:  address
		}
		show_startup_message: false
	}
	server_thread := spawn server.listen_and_serve()
	server.wait_till_running(max_retries: 1000, retry_period_ms: 1)!
	return server, server_thread, address
}

fn stop_auth_test_server(mut server http.Server, server_thread thread) {
	server.close()
	server_thread.wait()
}

fn requests_to(state &AuthTestState, path string) []AuthTestRequest {
	return state.requests.filter(it.path == path)
}

fn form_params(body string) !urllib.Values {
	return urllib.parse_query(body)
}

fn test_auth_extensions_capabilities() {
	assert AuthExtensions{}.capabilities() == '{}'
	single := AuthExtensions{
		oauth_client_credentials: true
	}.capabilities()
	decoded := json.decode_standard[ExtensionCapabilities](single)!
	assert oauth_client_credentials_extension in decoded.extensions
	both := AuthExtensions{
		oauth_client_credentials:         true
		enterprise_managed_authorization: true
	}.capabilities()
	decoded_both := json.decode_standard[ExtensionCapabilities](both)!
	assert oauth_client_credentials_extension in decoded_both.extensions
	assert enterprise_managed_authorization_extension in decoded_both.extensions
	assert decoded_both.extensions.len == 2
}

fn test_well_known_urls_follow_rfc8414_and_9728() {
	assert authorization_server_metadata_url('https://auth.example.com')! == 'https://auth.example.com/.well-known/oauth-authorization-server'
	assert authorization_server_metadata_url('https://auth.example.com/tenant1/')! == 'https://auth.example.com/.well-known/oauth-authorization-server/tenant1'
	assert openid_configuration_url('https://auth.example.com/tenant1')! == 'https://auth.example.com/.well-known/openid-configuration/tenant1'
	assert protected_resource_metadata_url('https://mcp.example.com')! == 'https://mcp.example.com/.well-known/oauth-protected-resource'
	assert protected_resource_metadata_url('https://mcp.example.com/mcp')! == 'https://mcp.example.com/.well-known/oauth-protected-resource/mcp'
	if _ := authorization_server_metadata_url('not-a-url') {
		assert false, 'a relative URL has no well-known endpoint'
	} else {
		assert err.msg().contains('absolute URL')
	}
}

fn test_token_response_parsing_and_issuer_validation() {
	token := parse_token_response('{"access_token":"abc","expires_in":60,"iss":"https://as.example"}',
		'https://as.example')!
	assert token.access_token == 'abc'
	assert token.expires_in == 60
	assert token.issuer == 'https://as.example'
	// An iss that contradicts the issuer the client talked to is rejected
	// (RFC 9207).
	if _ := parse_token_response('{"access_token":"abc","iss":"https://evil.example"}',
		'https://as.example') {
		assert false, 'a mismatched iss must be rejected'
	} else {
		assert err.msg().contains('does not match')
	}
	if _ := parse_token_response('{"token_type":"Bearer"}', '') {
		assert false, 'a response without access_token must be rejected'
	} else {
		assert err.msg().contains('access_token')
	}
	// No expected issuer means nothing to compare against.
	assert parse_token_response('{"access_token":"abc","iss":"https://any.example"}', '')!.access_token == 'abc'
}

fn test_form_encoding_and_resource_metadata_challenge() {
	assert encode_form([['grant_type', client_credentials_grant_type], ['scope', 'a b'], ['empty',
		'']]) == 'grant_type=client_credentials&scope=a+b'
	assert resource_metadata_url('Bearer resource_metadata="https://mcp.example.com/.well-known/oauth-protected-resource"') or {
		''
	} == 'https://mcp.example.com/.well-known/oauth-protected-resource'
	assert resource_metadata_url('Bearer resource_metadata=https://a.example/meta, error="invalid_token"') or {
		''
	} == 'https://a.example/meta'
	assert resource_metadata_url('Basic realm="mcp"') == none
	assert resource_metadata_url('Bearer') == none
}

fn test_oauth_client_credentials_client_secret_post() {
	mut state := &AuthTestState{}
	mut server, server_thread, address := start_auth_test_server(state)!
	defer {
		stop_auth_test_server(mut server, server_thread)
	}
	mut creds := OAuthClientCredentials{
		token_endpoint: 'http://${address}/token'
		client_id:      'client-1'
		client_secret:  'secret-1'
		resource:       'https://mcp.example.com/mcp'
		scope:          'mcp:read mcp:write'
	}
	assert creds.access_token()! == 'test-token-1'
	// The cached token is reused while it is fresh.
	assert creds.access_token()! == 'test-token-1'
	assert state.token_posts == 1
	// A refresh forces a new token.
	assert creds.refresh_token()! == 'test-token-2'
	assert state.token_posts == 2
	request := requests_to(state, '/token')[0]
	params := form_params(request.body)!
	assert params.get('grant_type') or { '' } == client_credentials_grant_type
	assert params.get('resource') or { '' } == 'https://mcp.example.com/mcp'
	assert params.get('scope') or { '' } == 'mcp:read mcp:write'
	assert params.get('client_id') or { '' } == 'client-1'
	assert params.get('client_secret') or { '' } == 'secret-1'
	assert params.get('client_assertion') == none
	assert request.content_type.starts_with('application/x-www-form-urlencoded')
	assert request.authorization == ''
}

fn test_oauth_client_credentials_client_secret_basic() {
	mut state := &AuthTestState{}
	mut server, server_thread, address := start_auth_test_server(state)!
	defer {
		stop_auth_test_server(mut server, server_thread)
	}
	mut creds := OAuthClientCredentials{
		token_endpoint: 'http://${address}/token'
		client_id:      'client-1'
		client_secret:  'secret-1'
		auth_method:    client_secret_basic
	}
	assert creds.fetch_token()! == 'test-token-1'
	request := requests_to(state, '/token')[0]
	assert request.authorization == 'Basic ${base64.encode_str('client-1:secret-1')}'
	params := form_params(request.body)!
	assert params.get('grant_type') or { '' } == client_credentials_grant_type
	// The secret travels in the Authorization header, never in the body.
	assert params.get('client_secret') == none
	assert params.get('client_id') == none
}

fn test_oauth_client_credentials_private_key_jwt() {
	mut state := &AuthTestState{}
	mut server, server_thread, address := start_auth_test_server(state)!
	defer {
		stop_auth_test_server(mut server, server_thread)
	}
	mut creds := OAuthClientCredentials{
		token_endpoint:  'http://${address}/token'
		client_id:       'client-1'
		private_key_pem: test_rsa_private_key
	}
	assert creds.fetch_token()! == 'test-token-1'
	request := requests_to(state, '/token')[0]
	params := form_params(request.body)!
	assert params.get('grant_type') or { '' } == client_credentials_grant_type
	assert params.get('client_assertion_type') or { '' } == jwt_bearer_client_assertion_type
	// RFC 7523 section 3: the assertion's sub claim identifies the client,
	// so no client_id is sent next to it.
	assert params.get('client_id') == none
	assert params.get('client_secret') == none
	assertion := params.get('client_assertion') or { '' }
	parts := assertion.split('.')
	assert parts.len == 3
	header := json.decode_standard[JwtHeader](base64.url_decode_str(parts[0]))!
	assert header.alg == 'RS256'
	assert header.typ == 'JWT'
	claims := json.decode_standard[ClientAssertionClaims](base64.url_decode_str(parts[1]))!
	assert claims.iss == 'client-1'
	assert claims.sub == 'client-1'
	assert claims.aud == 'http://${address}/token'
	assert claims.exp > claims.iat
	assert claims.jti != ''
	key := rsa.PrivateKey.from_pem(test_rsa_private_key)!
	signature := base64.url_decode(parts[2])
	valid := key.public_key().verify_pkcs1v15(.sha256, sha256.sum('${parts[0]}.${parts[1]}'.bytes()),
		signature)!
	assert valid, 'the client assertion signature must verify with the public key'
}

fn test_http_transport_sends_bearer_token_and_refreshes_on_401() {
	mut state := &AuthTestState{
		reject_mcp_posts: 1
	}
	mut server, server_thread, address := start_auth_test_server(state)!
	defer {
		stop_auth_test_server(mut server, server_thread)
	}
	mut client := connect_http('http://${address}/mcp', ClientConfig{
		auth: OAuthClientCredentials{
			token_endpoint: 'http://${address}/token'
			client_id:      'client-1'
			client_secret:  'secret-1'
		}
	})!
	client.initialize()!
	client.close()
	mcp_requests := requests_to(state, '/mcp')
	assert mcp_requests.len == 3
	// The rejected request carried the first token, and the retry and every
	// later request carry the refreshed one.
	assert mcp_requests[0].authorization == 'Bearer test-token-1'
	assert mcp_requests[1].authorization == 'Bearer test-token-2'
	assert mcp_requests[2].authorization == 'Bearer test-token-2'
	assert state.token_posts == 2
}

fn test_authorization_server_metadata_discovery() {
	mut state := &AuthTestState{}
	mut server, server_thread, address := start_auth_test_server(state)!
	defer {
		stop_auth_test_server(mut server, server_thread)
	}
	state.as_metadata = '{"issuer":"http://${address}","token_endpoint":"http://${address}/token","token_endpoint_auth_methods_supported":["private_key_jwt"],"authorization_grant_profiles_supported":["${id_jag_grant_profile}"]}'
	state.pr_metadata = '{"resource":"http://${address}/mcp","authorization_servers":["http://${address}"]}'
	metadata := fetch_authorization_server_metadata('http://${address}')!
	assert metadata.issuer == 'http://${address}'
	assert metadata.token_endpoint == 'http://${address}/token'
	assert metadata.supports_id_jag()
	assert metadata.supports_private_key_jwt()
	assert !metadata.supports_client_secret_basic()
	resource_metadata := fetch_protected_resource_metadata('http://${address}/mcp')!
	assert resource_metadata.resource == 'http://${address}/mcp'
	assert resource_metadata.authorization_servers == ['http://${address}']
	// A provider that only knows the issuer discovers the token endpoint.
	mut creds := OAuthClientCredentials{
		issuer:        'http://${address}'
		client_id:     'client-1'
		client_secret: 'secret-1'
	}
	assert creds.fetch_token()! == 'test-token-1'
}

fn test_authorization_server_metadata_falls_back_to_openid_configuration() {
	mut state := &AuthTestState{}
	mut server, server_thread, address := start_auth_test_server(state)!
	defer {
		stop_auth_test_server(mut server, server_thread)
	}
	state.oidc_metadata = '{"issuer":"http://${address}","token_endpoint":"http://${address}/token"}'
	metadata := fetch_authorization_server_metadata('http://${address}')!
	assert metadata.token_endpoint == 'http://${address}/token'
}

// test_id_jag builds an unsigned ID-JAG with the claims of the profile. The
// client never verifies the signature; the resource authorization server does.
fn build_test_id_jag(exp i64) string {
	header := base64.url_encode_str('{"typ":"oauth-id-jag+jwt","alg":"RS256"}')
	claims := json.encode(TestIdJagClaims{
		typ:       id_jag_typ
		jti:       'jti-1'
		iss:       'https://idp.example.com'
		sub:       'user-1'
		email:     'user@example.com'
		aud:       'https://auth.example.com'
		resource:  'https://mcp.example.com/mcp'
		client_id: 'client-1'
		exp:       exp
		iat:       exp - 300
		scope:     'chat.read'
	})
	return '${header}.${base64.url_encode_str(claims)}.not-a-real-signature'
}

struct TestIdJagClaims {
	typ       string
	jti       string
	iss       string
	sub       string
	email     string
	aud       string
	resource  string
	client_id string
	exp       i64
	iat       i64
	scope     string
}

fn test_id_jag_request_and_access_token_exchange() {
	mut state := &AuthTestState{}
	mut server, server_thread, address := start_auth_test_server(state)!
	defer {
		stop_auth_test_server(mut server, server_thread)
	}
	id_jag := build_test_id_jag(time.now().unix() + 300)
	state.idp_response = '{"issued_token_type":"${id_jag_token_type}","access_token":"${id_jag}","token_type":"N_A","expires_in":300}'
	mut grant := IdentityAssertionAuthorizationGrant{
		idp_token_endpoint:      'http://${address}/idp-token'
		resource_token_endpoint: 'http://${address}/resource-token'
		audience:                'https://auth.example.com'
		resource:                'https://mcp.example.com/mcp'
		scope:                   'chat.read'
		subject_token:           'id-token-value'
		client_id:               'client-1'
		client_secret:           'secret-1'
	}
	claims := decode_identity_assertion_jwt(id_jag)!
	assert claims.typ == id_jag_typ
	assert claims.email == 'user@example.com'
	assert claims.resource == 'https://mcp.example.com/mcp'
	assert grant.request_id_jag()! == id_jag
	idp_params := form_params(requests_to(state, '/idp-token')[0].body)!
	assert idp_params.get('grant_type') or { '' } == token_exchange_grant_type
	assert idp_params.get('requested_token_type') or { '' } == id_jag_token_type
	assert idp_params.get('audience') or { '' } == 'https://auth.example.com'
	assert idp_params.get('resource') or { '' } == 'https://mcp.example.com/mcp'
	assert idp_params.get('scope') or { '' } == 'chat.read'
	assert idp_params.get('subject_token') or { '' } == 'id-token-value'
	assert idp_params.get('subject_token_type') or { '' } == id_token_token_type
	assert idp_params.get('client_id') or { '' } == 'client-1'
	assert idp_params.get('client_secret') or { '' } == 'secret-1'
	assert grant.exchange_id_jag(id_jag)! == 'mcp-access-token'
	resource_params := form_params(requests_to(state, '/resource-token')[0].body)!
	assert resource_params.get('grant_type') or { '' } == jwt_bearer_grant_type
	assert resource_params.get('assertion') or { '' } == id_jag
	assert resource_params.get('client_id') or { '' } == 'client-1'
	assert resource_params.get('client_secret') or { '' } == 'secret-1'
}

fn test_id_jag_rejects_an_expired_grant() {
	mut grant := IdentityAssertionAuthorizationGrant{
		resource_token_endpoint: 'http://127.0.0.1:1/resource-token'
	}
	expired := build_test_id_jag(time.now().unix() - 10)
	if _ := grant.exchange_id_jag(expired) {
		assert false, 'an expired ID-JAG must be rejected'
	} else {
		assert err.msg().contains('expired')
	}
	// A token that is not a JWT is rejected before any request.
	if _ := grant.exchange_id_jag('not-a-jwt') {
		assert false, 'a malformed ID-JAG must be rejected'
	} else {
		assert err.msg().contains('compact JWT')
	}
}

fn test_identity_assertion_grant_uses_the_subject_token_type() {
	mut grant := IdentityAssertionAuthorizationGrant{
		subject_token_type: refresh_token_token_type
	}
	assert normalize_subject_token_type(grant.subject_token_type) == refresh_token_token_type
	grant.subject_token_type = ''
	assert normalize_subject_token_type(grant.subject_token_type) == id_token_token_type
}
