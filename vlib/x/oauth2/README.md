# x.oauth2

`x.oauth2` implements the OAuth 2.0 authorization-code flow with PKCE
(RFC 6749 and RFC 7636) for native and server-side clients. It covers the
parts a client app owns: building the authorization URL, validating the
redirect `state`, and exchanging or refreshing tokens at the token endpoint.

It does not run a browser or an HTTP callback listener, and it does not verify
OpenID Connect ID tokens (see the security notes).

## Usage

```v
import crypto.rand
import encoding.hex
import x.oauth2

fn main() {
	config := oauth2.Config{
		client_id:    'my-client'
		redirect_url: 'http://127.0.0.1:8080/callback'
		auth_url:     'https://authorization-server.example.com/authorize'
		token_url:    'https://authorization-server.example.com/token'
		scopes:       ['openid', 'email']
	}

	pkce := oauth2.new_pkce() or { panic(err) }
	state := hex.encode(rand.bytes(32) or { panic(err) }) // Save in the session.
	authorization_url := config.authorization_url(state, pkce) or { panic(err) }
	println('Open this URL: ${authorization_url}')

	// After the redirect to redirect_url:
	// returned_state := ...
	// if !oauth2.validate_state(state, returned_state) {
	//     panic('state mismatch: possible CSRF attack')
	// }
	// token := config.exchange(code, pkce.code_verifier) or { panic(err) }
}
```

`Config.exchange` posts the code and PKCE verifier to `token_url` and decodes
the token response. `Config.refresh` does the same with a refresh token.
`client_secret` is optional; set it only for confidential clients.

## Security notes

- Generate a fresh unpredictable state for each request. Empty states are rejected.
- Always call `validate_state` with the `state` you sent and the `state` you got
  back, and reject the redirect when it returns false. Skipping it enables
  login CSRF: an attacker could inject an authorization code from their own
  account.
- PKCE always uses S256 (`code_challenge_method=S256`). The insecure `plain`
  method is not supported. Verifiers must contain 43 to 128 unreserved ASCII characters.
- `auth_url` and `token_url` require an HTTPS host without a fragment. Plain HTTP is accepted
  only for `localhost` and `127.0.0.1`, for local test servers and for native
  apps that receive the code on a loopback redirect (RFC 8252 section 7.3).
- `Token.id_token` is an opaque string. This module does not verify it: its
  signature and claims must be checked by the caller, with a library that
  supports the issuer's signing algorithm (OIDC commonly needs RSA).
- Check `Token.token_type` before using the access token; only send it as a
  bearer token when it is `Bearer`.
