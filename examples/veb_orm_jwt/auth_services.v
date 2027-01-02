module main

import time
import veb.auth
import x.crypto.jwt

const jwt_issuer = 'veb_orm_jwt'
const jwt_ttl_seconds = 3600
// A fixed verifier used to equalize login timing when the username is unknown.
const dummy_password_hash = 'pbkdf2-sha256$v1$600000$766c616e672d64756d6d792d70617373776f72642d73616c74$84073472e34c1db40fc75b61455a6be5bc505c84804af6359fcf9e471c81b67c'

struct UserClaims {
	jwt.StandardClaims
pub mut:
	name string
}

fn (ctx &Context) bearer_token() string {
	auth_header := ctx.get_custom_header('Authorization') or { '' }
	if auth_header.starts_with('Bearer ') {
		return auth_header['Bearer '.len..].trim_space()
	}
	return ''
}

fn (mut app App) make_token(user User) !string {
	now := time.now().unix()
	claims := UserClaims{
		StandardClaims: jwt.StandardClaims{
			sub: user.subject
			iss: jwt_issuer
			iat: now
			exp: now + jwt_ttl_seconds
		}
		name:           user.username
	}
	return jwt.sign_with_secret(claims, app.jwt_secret, jwt.SignOptions{
		algorithm: .hs256
	})
}

fn (mut app App) verify_token(token string) !UserClaims {
	if token == '' {
		return error('missing token')
	}
	verified := jwt.verify_with_secret[UserClaims](token, app.jwt_secret, jwt.VerifyOptions{
		algorithm:       .hs256
		expected_issuer: jwt_issuer
	})!
	// `jwt` only checks `exp` when it is present, without it a token would never expire.
	if verified.claims.exp == none {
		return error('token has no expiration time')
	}
	return verified.claims
}

// authenticate returns the active user that the bearer token of the request belongs to.
fn (mut app App) authenticate(ctx &Context) !User {
	claims := app.verify_token(ctx.bearer_token()) or {
		return http_error(.unauthorized, 'invalid token: ${err.msg()}')
	}
	subject := claims.sub or { return http_error(.unauthorized, 'invalid token: no subject') }
	users := sql app.db {
		select from User where subject == subject && active == true
	}!
	return users[0] or { return http_error(.unauthorized, 'invalid token: unknown user') }
}

fn (mut app App) service_auth(username string, password string) !string {
	users := sql app.db {
		select from User where username == username
	}!
	if users.len == 0 {
		auth.compare_password_with_hash(password, '', dummy_password_hash)
		return http_error(.unauthorized, 'invalid username or password')
	}
	user := users[0]
	if !auth.compare_password_with_hash(password, '', user.password_hash) {
		return http_error(.unauthorized, 'invalid username or password')
	}
	if !user.active {
		return http_error(.forbidden, 'user is not active')
	}
	return app.make_token(user)
}
