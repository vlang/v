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

// get_token exchanges an authorization code and returns an empty string on request or HTTP errors.
// Use try_get_token to handle the error explicitly.
pub fn (ctx &Context) get_token(code string) string {
	return ctx.try_get_token(code) or { return '' }
}

// try_get_token exchanges an authorization `code` for a token by posting to
// `token_url` with the client credentials and redirect URI from the context.
// It returns the response body for HTTP 2xx responses. Other statuses produce
// an error with the status code, omitting the potentially sensitive response body.
pub fn (ctx &Context) try_get_token(code string) !string {
	oauth_request := Request{
		client_id:     ctx.client_id
		client_secret: ctx.client_secret
		code:          code
		//        state: csrf
	}

	js := json.encode(oauth_request)
	resp := if ctx.token_post_type == .json {
		http.post_json(ctx.token_url, js)!
	} else {
		http.post_form(ctx.token_url, {
			'client_id':     ctx.client_id
			'client_secret': ctx.client_secret
			'code':          code
			'grant_type':    'authorization_code'
			//'scope':         bot
			'redirect_uri':  ctx.redirect_uri
		})!
	}
	if resp.status_code < 200 || resp.status_code >= 300 {
		return error('oauth: token endpoint returned HTTP ${resp.status_code}')
	}
	return resp.body
}
