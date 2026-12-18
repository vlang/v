// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module oauth2

import crypto.subtle
import json2
import net.http
import net.urllib

// max_token_response_size caps the token endpoint response body kept in memory.
// Token responses are tiny; a larger body is treated as an error instead of
// being buffered without bound.
const max_token_response_size = 1 << 20

// Config holds the client registration and endpoint settings of an OAuth 2.0
// authorization-code client (RFC 6749 section 2.2).
pub struct Config {
pub:
	// client_id identifies the client at the authorization server.
	client_id string
	// client_secret is optional and only for confidential clients. Public
	// clients (native apps, single-page apps) must leave it empty.
	client_secret string
	// redirect_url is the registered URI that receives the authorization code.
	redirect_url string
	// auth_url is the authorization server's authorization endpoint.
	auth_url string
	// token_url is the authorization server's token endpoint.
	token_url string
	// scopes are the access scopes requested in the authorization request.
	scopes []string
}

// Token is a successful token endpoint response (RFC 6749 section 5.1).
// Fields the server did not send stay `none`.
//
// The module does not validate `token_type`: check it before using
// `access_token`, and only send it as a bearer token when it is 'Bearer'.
// `id_token` is an opaque OpenID Connect ID token. It is NOT verified here:
// callers that rely on its claims MUST verify its signature and claims
// themselves. This module deliberately has no JWT verification path, because
// OIDC ID tokens need RSA, which vlib does not provide yet.
pub struct Token {
pub:
	access_token  string
	token_type    string
	expires_in    ?int
	refresh_token ?string
	scope         ?string
	id_token      ?string
}

// OAuthError is a failed token endpoint response. `code` and `description`
// carry the OAuth `error` and `error_description` members when the server sent
// them (RFC 6749 section 5.2).
pub struct OAuthError {
	Error
pub:
	status_code int
	code        string
	description string
}

// msg returns a human readable description of the failed token request.
pub fn (e OAuthError) msg() string {
	mut message := 'oauth2: token request failed with status ${e.status_code}'
	if e.code != '' {
		message += ': ${e.code}'
	}
	if e.description != '' {
		message += ': ${e.description}'
	}
	return message
}

// validate_state compares the `returned` state from the authorization
// redirect with the `expected` state that was sent in the authorization
// request, in constant time for equal lengths. Empty state values are rejected.
//
// Callers MUST call it after every redirect and MUST reject the response,
// without exchanging its code, when it returns false. This is what prevents an
// attacker from injecting a code from another authorization request (CSRF).
// Use an unpredictable, non-empty state value.
pub fn validate_state(expected string, returned string) bool {
	return expected != '' && subtle.constant_time_compare(expected.bytes(), returned.bytes()) == 1
}

// authorization_url builds the URL to send the user agent to, to start the
// authorization-code flow with PKCE (RFC 6749 section 4.1.1, RFC 7636
// section 4.3).
//
// `state` must be an unpredictable value that the caller keeps for the later
// validate_state check. The URL always requests the S256 code challenge method;
// the insecure 'plain' method is never used.
pub fn (c Config) authorization_url(state string, pkce Pkce) !string {
	if c.client_id == '' {
		return error('oauth2: client_id is required')
	}
	if c.redirect_url == '' {
		return error('oauth2: redirect_url is required')
	}
	if state == '' {
		return error('oauth2: state is required')
	}
	validate_verifier(pkce.code_verifier)!
	require_https_url(c.auth_url, 'auth_url')!
	mut params := [
		'response_type=code',
		'client_id=${urllib.query_escape(c.client_id)}',
		'redirect_uri=${urllib.query_escape(c.redirect_url)}',
	]
	if c.scopes.len > 0 {
		params << 'scope=${urllib.query_escape(c.scopes.join(' '))}'
	}
	params << 'state=${urllib.query_escape(state)}'
	params << 'code_challenge=${urllib.query_escape(pkce.challenge())}'
	params << 'code_challenge_method=S256'
	separator := if c.auth_url.contains('?') { '&' } else { '?' }
	return c.auth_url + separator + params.join('&')
}

// exchange trades the authorization code received at `redirect_url` for an
// access token (RFC 6749 section 4.1.3, RFC 7636 section 4.5).
//
// `verifier` must be the code_verifier of the Pkce that built the authorization
// URL. Call validate_state on the redirect's state before calling this.
pub fn (c Config) exchange(code string, verifier string) !Token {
	if code == '' {
		return error('oauth2: authorization code is empty')
	}
	validate_verifier(verifier)!
	if c.client_id == '' {
		return error('oauth2: client_id is required')
	}
	if c.redirect_url == '' {
		return error('oauth2: redirect_url is required')
	}
	require_https_url(c.token_url, 'token_url')!
	mut fields := [
		'grant_type=authorization_code',
		'code=${urllib.query_escape(code)}',
		'redirect_uri=${urllib.query_escape(c.redirect_url)}',
		'client_id=${urllib.query_escape(c.client_id)}',
		'code_verifier=${urllib.query_escape(verifier)}',
	]
	if c.client_secret != '' {
		fields << 'client_secret=${urllib.query_escape(c.client_secret)}'
	}
	return c.token_request(fields)
}

// refresh obtains a new access token with a refresh token (RFC 6749 section 6).
pub fn (c Config) refresh(refresh_token string) !Token {
	if refresh_token == '' {
		return error('oauth2: refresh token is empty')
	}
	if c.client_id == '' {
		return error('oauth2: client_id is required')
	}
	require_https_url(c.token_url, 'token_url')!
	mut fields := [
		'grant_type=refresh_token',
		'refresh_token=${urllib.query_escape(refresh_token)}',
		'client_id=${urllib.query_escape(c.client_id)}',
	]
	if c.client_secret != '' {
		fields << 'client_secret=${urllib.query_escape(c.client_secret)}'
	}
	return c.token_request(fields)
}

// RFC 7636 section 4.1 permits only 43 to 128 unreserved ASCII characters.
fn validate_verifier(verifier string) ! {
	if verifier.len < 43 || verifier.len > 128 {
		return error('oauth2: invalid PKCE verifier length')
	}
	for ch in verifier {
		if !ch.is_alnum() && ch !in [`-`, `.`, `_`, `~`] {
			return error('oauth2: invalid PKCE verifier character')
		}
	}
}

// require_https_url rejects endpoints that would carry the client secret, the
// authorization code or tokens in cleartext.
//
// Plain http is allowed only for loopback hosts, where traffic never leaves the
// machine: local test servers, and native apps that receive the code on a
// loopback redirect (RFC 8252 section 7.3).
fn require_https_url(url string, name string) ! {
	parsed := urllib.parse(url) or {
		return error('oauth2: invalid ${name} `${url}`: ${err}')
	}
	if parsed.hostname() == '' || url.contains('#') {
		return error('oauth2: ${name} must have a host and no fragment')
	}
	if parsed.scheme == 'https' {
		return
	}
	if parsed.scheme == 'http' && parsed.hostname() in ['localhost', '127.0.0.1'] {
		return
	}
	return error('oauth2: ${name} must use https:// (http:// is allowed only for localhost or 127.0.0.1): `${url}`')
}

// TokenErrorResponse is the RFC 6749 section 5.2 error envelope.
struct TokenErrorResponse {
pub mut:
	code        string @[json: 'error']
	description string @[json: 'error_description']
}

// token_request posts `fields` as a form to the token endpoint and decodes the
// response. Non-200 responses become an OAuthError.
fn (c Config) token_request(fields []string) !Token {
	res := http.fetch(
		method:             .post
		url:                c.token_url
		data:               fields.join('&')
		header:             http.new_header(
			key:   .content_type
			value: 'application/x-www-form-urlencoded'
		)
		stop_copying_limit: i64(max_token_response_size) + 1
		// A redirect would resend the form (including client_secret and the
		// authorization code) to whatever host the Location names.
		allow_redirect:     false
	)!
	if res.body.len > max_token_response_size {
		return error('oauth2: token response body exceeds ${max_token_response_size} bytes')
	}
	if res.status_code != 200 {
		parsed := json2.decode[TokenErrorResponse](res.body) or { TokenErrorResponse{} }
		return &OAuthError{
			status_code: res.status_code
			code:        parsed.code
			description: parsed.description
		}
	}
	token := json2.decode[Token](res.body) or {
		return error('oauth2: invalid token response: ${err}')
	}
	if token.access_token == '' {
		return error('oauth2: token response has no access_token')
	}
	return token
}
