## Description

`veb.oauth` helps a `veb` application exchange an OAuth authorization code
for an access token.

- `Context{token_url, client_id, client_secret, redirect_uri, token_post_type}`
  describes the OAuth provider. `try_get_token(code)` posts the code to
  `token_url` and returns the response body (usually JSON containing the
  access token), or an error for transport failures and non-2xx responses.
  `get_token(code)` returns an empty string on request errors.
- Both formats send `grant_type=authorization_code` and the configured `redirect_uri`.
- `Request{client_id, client_secret, code, state}` accepts four positional values.
  `Context` supplies the grant type and redirect URI when building the token request.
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
