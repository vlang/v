module oauth

import crypto.rand as crypto_rand
import crypto.subtle
import encoding.base64
import net.http
import json2 as json

pub enum TokenPostType {
	form
	json
}

pub struct Context {
pub:
	token_url       string
	client_id       string
	client_secret   string
	token_post_type TokenPostType = .form
	redirect_uri    string
	// state is the expected OAuth `state` for the current authorization flow.
	// Generate it with new_state(), store it in the user's session before
	// redirecting to the provider, and verify the callback's `state` against
	// it before exchanging the authorization code.
	state string
}

pub struct Request {
pub:
	client_id     string
	client_secret string
	code          string
	state         string
}

const state_byte_length = 24

// new_state generates an unpredictable, URL-safe OAuth `state` value from a
// cryptographic random source. Keep it in the user's session until the callback.
pub fn new_state() string {
	random_bytes := crypto_rand.bytes(state_byte_length) or { panic(err) }
	return base64.url_encode_str(random_bytes.bytestr())
}

// verify_state compares the `state` returned in the OAuth callback with the
// expected `ctx.state` in constant time. Empty states are always rejected.
pub fn (ctx &Context) verify_state(returned string) ! {
	if ctx.state == '' || returned == '' {
		return error('oauth: missing state')
	}
	if subtle.constant_time_compare(ctx.state.bytes(), returned.bytes()) != 1 {
		return error('oauth: state mismatch')
	}
}

// get_token_with_state validates the callback `state` and exchanges an
// authorization code, returning an empty string on an error.
// Use try_get_token_with_state to handle the error explicitly.
pub fn (ctx &Context) get_token_with_state(code string, returned_state string) string {
	return ctx.try_get_token_with_state(code, returned_state) or { return '' }
}

// try_get_token_with_state verifies the callback `state` against `ctx.state`
// in constant time before posting `code` and `state` to `token_url`.
// The response body is never logged, because it carries the access token.
pub fn (ctx &Context) try_get_token_with_state(code string, returned_state string) !string {
	ctx.verify_state(returned_state)!
	return ctx.exchange_code(code)!
}

// get_token exchanges an authorization code and returns an empty string on a request error,
// after the caller has verified the callback `state` with verify_state. Prefer
// get_token_with_state, which performs that check itself.
pub fn (ctx &Context) get_token(code string) string {
	return ctx.try_get_token(code) or { return '' }
}

// try_get_token exchanges an authorization `code` after the caller has verified
// the callback `state` with verify_state. It fails when `ctx.state` is empty so
// a code is never exchanged without a configured state. Prefer
// try_get_token_with_state, which performs the state check itself.
pub fn (ctx &Context) try_get_token(code string) !string {
	if ctx.state == '' {
		return error('oauth: missing state')
	}
	return ctx.exchange_code(code)!
}

struct JsonTokenRequest {
	client_id     string
	client_secret string
	code          string
	state         string
	grant_type    string
	redirect_uri  string
}

fn (ctx &Context) exchange_code(code string) !string {
	oauth_request := Request{
		client_id:     ctx.client_id
		client_secret: ctx.client_secret
		code:          code
		state:         ctx.state
	}

	is_json := ctx.token_post_type == .json
	data := if is_json {
		request := JsonTokenRequest{
			client_id:     ctx.client_id
			client_secret: ctx.client_secret
			code:          code
			state:         ctx.state
			grant_type:    'authorization_code'
			redirect_uri:  ctx.redirect_uri
		}
		json.encode(request)
	} else {
		http.url_encode_form_data({
			'client_id':     ctx.client_id
			'client_secret': ctx.client_secret
			'code':          code
			'grant_type':    'authorization_code'
			'redirect_uri':  ctx.redirect_uri
			'state':         ctx.state
		})!
	}
	_ = oauth_request
	content_type := if is_json { 'application/json' } else { 'application/x-www-form-urlencoded' }
	resp := http.fetch(
		method:         .post
		url:            ctx.token_url
		data:           data
		header:         http.new_header(key: .content_type, value: content_type)
		allow_redirect: false
	)!
	if resp.status_code < 200 || resp.status_code >= 300 {
		return error('OAuth token endpoint returned HTTP ${resp.status_code}')
	}
	return resp.body
}