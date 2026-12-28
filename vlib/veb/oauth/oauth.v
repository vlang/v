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
// It returns the response body (usually JSON containing the access token), or
// an error when the request fails. The response body is never logged, because
// it carries the access token.
pub fn (ctx &Context) try_get_token(code string) !string {
	oauth_request := Request{
		client_id:     ctx.client_id
		client_secret: ctx.client_secret
		code:          code
		grant_type:    'authorization_code'
		redirect_uri:  ctx.redirect_uri
	}

	js := json.encode(oauth_request)
	if ctx.token_post_type == .json {
		resp := http.post_json(ctx.token_url, js)!
		return resp.body
	} else {
		resp := http.post_form(ctx.token_url, {
			'client_id':     ctx.client_id
			'client_secret': ctx.client_secret
			'code':          code
			'grant_type':    'authorization_code'
			//'scope':         bot
			'redirect_uri':  ctx.redirect_uri
		})!
		return resp.body
	}
}
