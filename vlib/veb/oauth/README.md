## Description

`veb.oauth` helps a `veb` application exchange an OAuth authorization code
for an access token.

- `Context{token_url, client_id, client_secret, redirect_uri, token_post_type, state}`
  describes the OAuth provider and the expected `state` for the current flow.
  `try_get_token_with_state(code, returned_state)` validates the callback's
  `state` in constant time against `ctx.state`, includes `state` in the token
  request, posts the code to `token_url` and returns the response body (usually
  JSON containing the access token), or an error when the request fails.
  `get_token_with_state(code, returned_state)` returns an empty string on errors.
  `try_get_token(code)` / `get_token(code)` are for callers that already verified
  the callback state with `verify_state(returned_state)`; they fail when
  `ctx.state` is empty. Token responses are never logged.
- `Request{client_id, client_secret, code, state}` describes an incoming
  callback request.
- Both formats send `grant_type=authorization_code` and the configured `redirect_uri`.
- `TokenPostType` selects whether the token request is sent as `.form`
  (the default) or `.json`.

Generate an unpredictable state with `oauth.new_state()` and store it in the
user's session before redirecting to the provider; on the callback, load it into
`Context.state` and pass the returned `state` to `try_get_token_with_state`:

```v ignore
import veb.oauth

fn main() {
	state := oauth.new_state()
	// Store `state` in the user's session before redirecting to the provider.
	ctx := oauth.Context{
		token_url:     'https://oauth.example.com/token'
		client_id:     'client-id'
		client_secret: 'client-secret'
		redirect_uri:  'http://localhost:8080/callback'
		state:         state
	}
	token := ctx.try_get_token_with_state('authorization-code', state) or {
		panic(err)
	}
	assert token.len > 0
}
```
