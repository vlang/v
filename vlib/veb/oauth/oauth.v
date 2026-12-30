module oauth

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
}

pub struct Request {
pub:
	client_id     string
	client_secret string
	code          string
	state         string
}

struct JsonTokenRequest {
	client_id     string
	client_secret string
	code          string
	state         string
	grant_type    string
	redirect_uri  string
}

// get_token exchanges an authorization code and returns an empty string on a request error.
// Use try_get_token to handle the error explicitly.
pub fn (ctx &Context) get_token(code string) string {
	return ctx.try_get_token(code) or { return '' }
}

// try_get_token exchanges an authorization `code` for a token by posting to
// `token_url` with the client credentials and redirect URI from the context.
// It does not follow redirects.
// It returns the response body (usually JSON containing the access token), or
// an error for transport failures and non-2xx responses. Errors omit the body
// because it may contain credentials.
pub fn (ctx &Context) try_get_token(code string) !string {
	is_json := ctx.token_post_type == .json
	data := if is_json {
		request := JsonTokenRequest{
			client_id:     ctx.client_id
			client_secret: ctx.client_secret
			code:          code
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
			//'scope':         bot
			'redirect_uri':  ctx.redirect_uri
		})
	}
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
