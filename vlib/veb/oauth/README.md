## Description

`veb.oauth` helps a `veb` application exchange an OAuth authorization code
for an access token.

- `Context{token_url, client_id, client_secret, redirect_uri, token_post_type}`
  describes the OAuth provider. `try_get_token(code)` posts the code to
  `token_url` and returns the response body (usually JSON containing the
  access token) for HTTP 2xx responses. It returns an error if the request fails
  or the endpoint returns another status. HTTP errors include the status code
  and omit the response body. `get_token(code)` returns an empty string on either error.
- `Request{client_id, client_secret, code, state}` describes an incoming
  callback request.
- `TokenPostType` selects whether the token request is sent as `.form`
  (the default) or `.json`.

```v norun
import veb.oauth

fn main() {
	ctx := oauth.Context{
		token_url:     'https://oauth.example.com/token'
		client_id:     'client-id'
		client_secret: 'client-secret'
		redirect_uri:  'http://localhost:8080/callback'
	}
	token := ctx.try_get_token('authorization-code') or { panic(err) }
	assert token.len > 0
}
```
